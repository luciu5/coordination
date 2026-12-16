#' @include Stackelberg.R
NULL

# Both role games recover costs before solving. Reproduce observed prices
# from a perturbed start with all structural primitives held fixed.
.coord_fit_prices <- function(result, model) {
  prices <- result@prices
  result@pricePre <- calcPrices(result, TRUE)
  result@pricePost <- calcPrices(result, FALSE)
  tmp <- result
  tmp@priceStart <- pmax(prices * 1.17 + 0.031, .Machine$double.eps^0.25)
  chk <- tryCatch(calcPrices(tmp, TRUE), error = function(e) NULL)
  rel <- if (is.null(chk)) Inf else max(abs(chk / prices - 1))
  if (!is.finite(rel) || rel > 2e-7) stop(model, " baseline reproduction exceeds tolerance")
  result@diagnostics$baselineReproduction <- max(abs(chk - prices))
  result@diagnostics$baselineReproductionRelative <- rel
  result@diagnostics$baselineReproductionPrices <- chk
  result@diagnostics$solverStatus <- list(pre = "converged", post = "converged")
  result
}

# Joint price equations and dispatch.
.sk_price_root <- function(object, preMerger, subset, start = NULL, ...) {
  n <- length(object@shares)
  st <- .sk_state(object, preMerger, subset)
  real <- .coordination_real_object(object)
  if (is.null(start)) start <- if (preMerger) object@priceStart else {
    p <- object@pricePost
    if (length(p) != n || any(!is.finite(p[subset])) ||
        (!real && any(p[subset] <= 0))) object@priceStart else p
  }
  start <- as.numeric(start)[subset]
  if (length(start) != sum(subset) || any(!is.finite(start)) ||
      (!real && any(start <= 0))) start <- object@prices[subset]
  costs <- st$costs[subset]
  beta <- .sk_beta(object)
  groups <- .coord_firms(st$owner, subset)
  d <- object@slopes$meanval[subset]
  outside <- object@priceOutside
  sign <- if (isTRUE(object@output)) 1 else -1
  target <- function(p) {
    shares <- numeric(n)
    shares[subset] <- .coord_logit(p, d, beta, outside)
    h <- .sk_h(shares, st$owner, st$leaders, object@conduct, subset, groups)
    costs + sign * h[subset] / abs(beta)
  }
  foc <- function(z) {
    p <- if (real) z else exp(z)
    if (any(!is.finite(p)) || (!real && any(p <= 0))) return(rep(1e6, length(p)))
    tg <- try(target(p), silent = TRUE)
    if (inherits(tg, "try-error") || any(!is.finite(tg))) return(rep(1e6, length(p)))
    ## Negative cost/value primitives can imply a negative target during
    ## intermediate steps even when the equilibrium price is positive. The
    ## FOC remains well defined there; a logarithm of the target does not.
    if (real) (p - tg) / pmax(abs(p), 1) else 1 - tg / p
  }
  ctl <- object@control.equ
  maxit <- as.integer(ctl$maxit %||% 300L)
  if (!is.finite(maxit) || maxit < 20) maxit <- 300L
  tol <- as.numeric(ctl$tol %||% 1e-10)
  if (!is.finite(tol) || tol <= 0) tol <- 1e-10
  initial <- if (real) start else log(start)
  .coord_price_root(initial, foc, list(ftol = tol, maxit = maxit), ctl,
                    "Stackelberg", if (real) identity else exp, tolerance = 2e-10)
}

.sk_logit_real_root <- function(object, preMerger, subset) {
  object@control.equ <- .coordination_set_price_domain(object@control.equ, "real")
  if (identical(object@conduct, "bertrand")) return(.sk_price_root(object, preMerger, subset))
  .sk_cournot_firm_root(object, preMerger, subset)
}

.sk_cournot_firm_root <- function(object, preMerger, subset) {
  st <- .sk_state(object, preMerger, subset)
  z <- .coordination_logit_quantity_state(
    object, st$costs, st$owner, st$leaders, subset, game = "stackelberg"
  )
  p <- z$prices[subset]
  full <- st$prices
  full[subset] <- p
  tmp <- object
  if (!preMerger) tmp@subset <- subset
  if (preMerger) tmp@pricePre <- full else tmp@pricePost <- full
  dollar <- as.numeric(calcMargins(tmp, preMerger = preMerger, level = TRUE))
  price_foc <- p - st$costs[subset] - (if (object@output) 1 else -1) * dollar[subset]
  if (any(!is.finite(price_foc)) || max(abs(price_foc)) > 2e-10) {
    stop("Stackelberg Logit Cournot price FOC exceeds tolerance")
  }
  diag <- stackelberg_residuals(tmp, preMerger)
  if (!is.finite(diag$max) || diag$max > 2e-7) {
    stop("Stackelberg Logit Cournot residual exceeds tolerance")
  }
  p
}

.ces_price_root <- function(object, preMerger, subset, start = NULL, ...) {
  st <- .ces_active_state(object, preMerger, subset)
  n <- length(object@shares)
  if (is.null(start)) {
    start <- if (preMerger) object@priceStart else object@prices
    if (length(start) != n || any(!is.finite(start[subset])) || any(start[subset] <= 0)) start <- object@prices
  }
  start <- as.numeric(start)[subset]; costs <- st$costs[subset]
  if (length(start) != sum(subset) || any(!is.finite(start)) || any(start <= 0)) start <- object@prices[subset]
  groups <- .coord_firms(st$owner, subset)
  target <- function(p) {
    pp <- rep(NA_real_, n); pp[subset] <- p
    d <- .ces_demand_from_prices(object, pp, subset)
    mm <- .ces_multipliers(d$revenue, st$owner, st$leaders, st$gamma, object@conduct, subset, groups)$margins[subset]
    costs / pmax(1 - mm, 1e-12)
  }
  foc <- function(z) {
    p <- exp(z); tg <- try(target(p), silent = TRUE)
    if (inherits(tg, "try-error") || any(!is.finite(tg)) || any(tg <= 0)) return(rep(1e6, length(p)))
    log(p / tg)
  }
  ctl <- object@control.equ; maxit <- as.integer(ctl$maxit %||% 500L)
  if (!is.finite(maxit) || maxit < 20) maxit <- 500L
  tol <- as.numeric(ctl$tol %||% 1e-11); if (!is.finite(tol) || tol <= 0) tol <- 1e-11
  .coord_price_root(log(start), foc, list(ftol = tol, xtol = tol, maxit = maxit),
                    ctl, "Stackelberg CES", exp, iterations = 10L)
}

#' Solve the closed-form Stackelberg price equations.
#' @rdname StackelbergLogit
#' @export
setMethod("calcPrices", "StackelbergLogit", function(object, preMerger = TRUE,
                                                       isMax = FALSE, subset,
                                                       method = c("analytic", "implicit"), ...) {
  subset <- .sk_active(object, preMerger, subset)
  method <- match.arg(method)
  if (.coord_mixed_retention(object, preMerger, subset)) {
    out <- rep(NA_real_, length(subset))
    out[subset] <- .coord_retained_root(object, preMerger, subset)
    names(out) <- object@labels
    return(out)
  }
  if (.coordination_real_object(object)) {
    p <- if (method == "implicit") {
      .sk_implicit_price_root(object, preMerger, subset)
    } else {
      .sk_logit_real_root(object, preMerger, subset)
    }
  } else {
    positive <- try(
      if (method == "implicit") {
        .sk_implicit_price_root(object, preMerger, subset)
      } else if (object@conduct == "cournot") {
        firm <- try(.sk_cournot_firm_root(object, preMerger, subset), silent = TRUE)
        if (!inherits(firm, "try-error") && all(firm > 0)) firm else
          .sk_price_root(object, preMerger, subset, ...)
      } else {
        .sk_price_root(object, preMerger, subset, ...)
      },
      silent = TRUE
    )
    if (inherits(positive, "try-error") && !isTRUE(object@output) &&
        method == "analytic") {
      real <- try(.sk_logit_real_root(object, preMerger, subset), silent = TRUE)
      .coordination_rethrow_or_classify(
        positive, real, object, preMerger, which(subset)
      )
    }
    if (inherits(positive, "try-error")) {
      .coordination_stop_try_error(positive)
    }
    p <- positive
  }
  out <- rep(NA_real_, length(object@shares))
  out[subset] <- p
  names(out) <- object@labels
  out
})

#' @rdname StackelbergLogit
setMethod("calcPrices", "StackelbergCES", function(object, preMerger = TRUE,
                                                       isMax = FALSE, subset,
                                                       method = c("analytic", "implicit"), ...) {
  subset <- .sk_active(object, preMerger, subset); method <- match.arg(method)
  if (.coord_mixed_retention(object, preMerger, subset)) {
    out <- rep(NA_real_, length(subset)); out[subset] <- .coord_retained_root(object, preMerger, subset)
    names(out) <- object@labels; return(out)
  }
  p <- if (method == "implicit") .ces_implicit_price_root(object, preMerger, subset) else
    .ces_price_root(object, preMerger, subset, ...)
  out <- rep(NA_real_, length(object@shares)); out[subset] <- p
  names(out) <- object@labels; out
})

# Independent leader equations with a nested follower equilibrium.
.sk_implicit_price_root <- function(object, preMerger, subset) {
  st <- .sk_state(object, preMerger, subset)
  real_bertrand <- .coordination_real_object(object) &&
    identical(object@conduct, "bertrand")
  li <- which(subset & st$owner %in% st$leaders)
  fi <- which(subset & !(st$owner %in% st$leaders))
  n <- length(object@shares); M <- object@mktSize
  if (!length(li)) {
    return(if (.coordination_real_object(object)) {
      .sk_logit_real_root(object, preMerger, subset)
    } else {
      .sk_price_root(object, preMerger, subset)
    })
  }
  if (object@conduct == "bertrand") {
    p0 <- if (preMerger) object@priceStart else object@pricePost
    if (length(p0) != n || any(!is.finite(p0[li])) ||
        (!real_bertrand && any(p0[li] <= 0))) p0 <- object@prices
    start <- p0[li]
  } else {
    s0 <- calcShares(object, preMerger, revenue = FALSE)
    start <- M * s0[li]
  }
  candidate <- function(a) {
    z <- try({
      if (object@conduct == "bertrand") {
        ff <- stackelberg_followers(object, a, preMerger = preMerger, subset = subset)
        p <- ff$prices
        q <- ff$quantities
      } else {
        q <- .sk_cournot_follower_solution(object, a, preMerger, subset)
        s <- q / M
        p <- object@priceOutside + (log(s / (1 - sum(s))) - object@slopes$meanval) / .sk_beta(object)
      }
      tmp <- object
      if (!preMerger) tmp@subset <- subset
      if (preMerger) tmp@pricePre <- p else tmp@pricePost <- p
      R <- .sk_implicit_response_at(tmp, preMerger, subset)
      g <- .sk_leader_foc_with_response(tmp, preMerger, subset, R = R)
      scale <- if (object@conduct == "bertrand") {
        q[li]
      } else if (.coordination_real_object(object)) {
        # A level derivative at tiny output can already be at machine
        # precision. Bound amplification of roundoff in the leader solve.
        pmax(q[li], .Machine$double.eps^(1/3))
      } else {
        p[li]
      }
      eq <- g / pmax(scale, 1e-10)
      list(eq = eq, p = p, q = q)
    }, silent = TRUE)
    if (inherits(z, "try-error") || any(!is.finite(z$eq))) {
      list(eq = rep(1e6, length(li)), p = rep(NA_real_, n), q = rep(NA_real_, n))
    } else z
  }
  action <- function(z) if (real_bertrand) z else exp(z)
  initial <- if (real_bertrand) start else log(start)
  foc <- function(z) candidate(action(z))$eq
  .sk_solve_leader(initial, foc, action, candidate, subset, object@prices, start,
                   list(ftol = 1e-9, maxit = 500L), 8L, "implicit Stackelberg",
                   real_bertrand)
}

# Solve the leader equations after fully solving the follower Nash game at
# each proposed leader action.  This route deliberately uses the raw-profit
# Jacobian response, so it is an independent diagnostic of the closed-form
# joint price equations used by the analytic route.
.ces_implicit_price_root <- function(object, preMerger, subset) {
  st <- .ces_active_state(object, preMerger, subset); n <- length(object@shares)
  active <- which(subset); li <- active[st$owner[active] %in% st$leaders]
  fi <- active[!(st$owner[active] %in% st$leaders)]
  if (!length(li) || !length(fi)) return(.ces_price_root(object, preMerger, subset))
  if (object@conduct == "bertrand") {
    start <- if (preMerger) object@priceStart else object@pricePost
    if (length(start) != n || any(!is.finite(start[li])) || any(start[li] <= 0)) start <- object@prices
    start <- start[li]
  } else {
    dd <- .ces_demand_from_prices(object, st$prices, subset)
    start <- dd$quantities[li]
  }
  candidate <- function(a) {
    ff <- try(.ces_stackelberg_followers(object, a, preMerger = preMerger,
                                         subset = subset), silent = TRUE)
    if (inherits(ff, "try-error")) return(list(eq = rep(1e6, length(li)), p = rep(NA_real_, n), q = rep(NA_real_, n)))
    tmp <- object
    if (preMerger) tmp@pricePre <- ff$prices else tmp@pricePost <- ff$prices
    R <- try(.sk_implicit_response_at(tmp, preMerger, subset), silent = TRUE)
    if (inherits(R, "try-error")) return(list(eq = rep(1e6, length(li)), p = ff$prices, q = ff$quantities))
    g <- try(.ces_reduced_leader_foc(tmp, preMerger, subset, R = R), silent = TRUE)
    if (inherits(g, "try-error") || any(!is.finite(g))) return(list(eq = rep(1e6, length(li)), p = ff$prices, q = ff$quantities))
    scale <- if (object@conduct == "bertrand") ff$quantities[li] else ff$prices[li]
    list(eq = as.numeric(g) / pmax(scale, .Machine$double.xmin), p = ff$prices, q = ff$quantities)
  }
  foc <- function(z) candidate(exp(z))$eq
  ctl <- object@control.equ; maxit <- as.integer(ctl$maxit %||% 500L)
  if (!is.finite(maxit) || maxit < 20) maxit <- 500L
  .sk_solve_leader(log(start), foc, exp, candidate, subset, object@prices, start,
                   list(ftol = 1e-9, xtol = 1e-9, maxit = maxit), 6L,
                   "implicit Stackelberg CES")
}

# A nested follower solve can make a Broyden step leave the demand domain.
# Use least squares on the same raw-profit equations as a second start.
.sk_solve_leader <- function(initial, foc, action, candidate, subset, prices, start,
                             control, iterations, model, real = FALSE) {
  fallback <- function() {
    loss <- function(z) sum(foc(z)^2)
    opt <- tryCatch({
      if (real) {
        stats::optim(initial, loss, method = "BFGS", control = list(maxit = 1000L))
      } else {
        stats::optim(initial, loss, method = "L-BFGS-B",
                     lower = log(.Machine$double.eps^0.25),
                     upper = log(max(c(start, prices, 1), na.rm = TRUE) * 1e4),
                     control = list(maxit = 1000L))
      }
    }, error = function(e) NULL)
    opt$par
  }
  z <- .coord_solve_root(initial, foc, control, paste(model, "leader solver failed"),
    fallback, accept = function(fit) fit$termcd <= 2 && .coord_small(fit$fvec, 2e-7))
  z <- .coord_refine_root(z, foc, iterations, 1e-10)
  got <- candidate(action(z))
  .coord_check_root(got$p[subset], got$eq, 2e-7,
                    paste(model, "leader residual exceeds tolerance"))
}

# Follower equilibria conditional on leader actions.
.sk_cournot_follower_solution <- function(object, leaderQuantities,
                                          preMerger = TRUE, subset = NULL) {
  subset <- .sk_active(object, preMerger, subset)
  st <- .sk_state(object, preMerger, subset)
  n <- length(object@shares); M <- object@mktSize
  beta <- .sk_beta(object)
  li <- which(subset & st$owner %in% st$leaders)
  fi <- which(subset & !(st$owner %in% st$leaders))
  q <- rep(0, n)
  q[li] <- as.numeric(leaderQuantities)
  if (length(q[li]) != length(li) || any(!is.finite(q[li])) || any(q[li] <= 0)) {
    stop("leader quantities must be finite and positive")
  }
  leftover <- 1 - sum(q[li]) / M
  if (!is.finite(leftover) || leftover <= 0) {
    stop("leader quantities must leave a positive quantity share for followers and the outside good")
  }
  fs <- split(fi, st$owner[fi])
  tf <- numeric(length(fs)); names(tf) <- names(fs)
  logu <- rep(NA_real_, n)
  delta <- object@slopes$meanval
  for (f in names(fs)) {
    ix <- fs[[f]]
    arg <- delta[ix] + beta * (st$costs[ix] - object@priceOutside) - 1
    if (any(!is.finite(arg))) stop("non-finite follower inverse-demand primitive")
    ma <- max(arg)
    logA <- ma + log(sum(exp(arg - ma)))
    ## The new log-domain helper is used by the explicit real-rate path.
    ## Preserve the established positive-domain iteration byte-for-byte in
    ## behavior for historical callers.
    if (.coordination_real_object(object)) {
      t <- .coordination_log_w_exp(logA)
    } else {
      t <- if (logA < 0) exp(logA) else max(logA - log1p(logA), 1e-8)
      for (it in seq_len(100L)) {
        step <- (log(t) + t - logA) / (1 / t + 1)
        tn <- t - step
        if (!is.finite(tn) || tn <= 0) tn <- t / 2
        if (abs(tn - t) <= 1e-13 * (1 + abs(t))) {
          t <- tn
          break
        }
        t <- tn
      }
    }
    if (!is.finite(t) || t <= 0) stop("follower quantity closed form failed")
    if (!.coordination_real_object(object) &&
        abs(log(t) + t - logA) > 1e-8) {
      stop("follower quantity closed form failed")
    }
    tf[f] <- t
    logu[ix] <- arg - t
  }
  s0 <- leftover / (1 + sum(tf))
  q[fi] <- M * s0 * exp(logu[fi])
  if (any(!is.finite(q[fi])) || any(q[fi] <= 0) || sum(q) >= M) stop("follower solution leaves no positive outside share")
  q
}

#' Return follower choices at fixed leader actions.
#' @rdname StackelbergLogit
#' @param subset Optional logical post-state active-product vector. Partial
#'   pre-merger subsets are unsupported.
#' @export
stackelberg_followers <- function(object, leaderActions, preMerger = TRUE, start = NULL,
                                  subset = NULL) {
  if (methods::is(object, "StackelbergCES")) {
    return(.ces_stackelberg_followers(object, leaderActions, preMerger, start, subset))
  }
  if (!methods::is(object, "StackelbergLogit")) stop("object must be a StackelbergLogit")
  subset <- .sk_active(object, preMerger, subset)
  if (.coord_mixed_retention(object, preMerger, subset)) {
    return(.coord_retained_followers(object, leaderActions, preMerger, start, subset))
  }
  st <- .sk_state(object, preMerger, subset)
  real_bertrand <- .coordination_real_object(object) &&
    identical(object@conduct, "bertrand")
  leaderProducts <- which(subset & st$owner %in% st$leaders)
  followerProducts <- which(subset & !(st$owner %in% st$leaders))
  if (length(leaderActions) == length(object@shares)) leaderActions <- leaderActions[leaderProducts]
  leaderActions <- as.numeric(leaderActions)
  if (length(leaderActions) != length(leaderProducts) ||
      any(!is.finite(leaderActions)) ||
      (!real_bertrand && any(leaderActions <= 0))) {
    stop(if (real_bertrand) {
      "leaderActions must be finite rates for every active leader product"
    } else "leaderActions must be positive actions for every active leader product")
  }
  if (!length(followerProducts)) {
    if (object@conduct == "bertrand") {
      p <- rep(NA_real_, length(subset)); p[subset] <- 0; p[leaderProducts] <- leaderActions
      z <- object
      if (!preMerger) z@subset <- subset
      if (preMerger) z@pricePre <- p else z@pricePost <- p
      q <- calcQuantities(z, preMerger = preMerger)
    } else {
      q <- rep(NA_real_, length(subset)); q[subset] <- 0; q[leaderProducts] <- leaderActions
      s <- q / object@mktSize
      s0 <- 1 - sum(s[subset])
      if (!is.finite(s0) || s0 <= 0) stop("leader quantities must leave a positive outside share")
      p <- object@priceOutside + (log(s / s0) - object@slopes$meanval) / .sk_beta(object)
    }
    return(list(choices = if (object@conduct == "bertrand") p else q,
                prices = p, quantities = q,
                residuals = numeric(), leaderProducts = leaderProducts,
                followerProducts = followerProducts, converged = TRUE))
  }
  if (object@conduct == "cournot") {
    ## The audited inverse-demand FOCs reduce each follower firm to a scalar
    ## Lambert-W equation.  This remains well behaved for sizable leader
    ## deviations as long as leaders leave a positive outside share.
    q <- .sk_cournot_follower_solution(object, leaderActions, preMerger, subset)
    s <- q / object@mktSize
    p <- object@priceOutside + (log(s / (1 - sum(s))) - object@slopes$meanval) / .sk_beta(object)
    this <- object
    if (!preMerger) this@subset <- subset
    if (preMerger) this@pricePre <- p else this@pricePost <- p
    r <- .sk_raw_foc(this, q[subset], preMerger, subset)
    if (max(abs(r[match(followerProducts, which(subset))]), na.rm = TRUE) > 1e-6) {
      stop("follower equilibrium residual exceeds tolerance")
    }
    return(list(choices = q, prices = p, quantities = q,
                shares = s, residuals = r,
                leaderProducts = leaderProducts, followerProducts = followerProducts,
                converged = TRUE))
  }
  if (is.null(start)) {
    start <- st$prices[followerProducts]
    if (any(!is.finite(start)) || (!real_bertrand && any(start <= 0)))
      start <- object@prices[followerProducts]
  }
  start <- as.numeric(start)
  if (!real_bertrand) start <- pmax(start, .Machine$double.eps^0.25)
  if (length(start) != length(followerProducts)) stop("start must match follower products")
  action <- function(z) if (real_bertrand) z else exp(z)
  groups <- .coord_firms(st$owner, subset)
  beta <- .sk_beta(object)
  d <- object@slopes$meanval[subset]
  outside <- object@priceOutside
  ## Divide the price profit gradient by sigma*q_j algebraically. Tiny shares
  ## otherwise make the raw gradient appear zero at arbitrarily high prices.
  ## This is the same FOC, with no division by an underflowed quantity.
  fixed <- function(z) {
    p <- rep(NA_real_, length(subset))
    p[leaderProducts] <- leaderActions
    p[followerProducts] <- action(z)
    if (any(!is.finite(p[subset]))) return(rep(1e6, length(followerProducts)))
    s <- numeric(length(subset))
    s[subset] <- .coord_logit(p[subset], d, beta, outside)
    mu <- p - st$costs
    weightedMargin <- .coord_totals(mu * s, groups)
    1 + beta * (mu[followerProducts] - weightedMargin[st$owner[followerProducts]])
  }
  initial <- if (real_bertrand) start else log(start)
  # Tight refinement keeps numerical noise out of finite-difference responses.
  z <- .coord_solve_root(initial, fixed, list(ftol = 1e-14, xtol = 1e-14, maxit = 400L),
    "follower equilibrium solver failed",
    accept = function(fit) fit$termcd <= 2 || .coord_small(fit$fvec, 1e-9))
  z <- .coord_refine_root(z, fixed, 6L)
  normalized <- fixed(z)
  # Preserve the firm-labelled array returned by the original follower map.
  if (length(normalized) > 1L) {
    normalized <- array(normalized, length(normalized),
                        dimnames = list(st$owner[followerProducts]))
  }
  followers <- .coord_check_root(action(z), normalized, 2e-10,
                                 "follower equilibrium residual exceeds tolerance")
  p <- rep(NA_real_, length(subset))
  p[leaderProducts] <- leaderActions
  p[followerProducts] <- followers
  q <- object@mktSize * .coord_logit_shares(object, p, subset)
  r <- .sk_raw_foc(object, p[subset], preMerger, subset)[match(followerProducts, groups$active)]
  choices <- p
  list(choices = choices, prices = p, quantities = q,
       shares = q / object@mktSize, residuals = r,
       normalizedResiduals = normalized,
       leaderProducts = leaderProducts, followerProducts = followerProducts,
       converged = TRUE)
}

.ces_stackelberg_followers <- function(object, leaderActions, preMerger = TRUE, start = NULL,
                                       subset = NULL) {
  st <- .ces_active_state(object, preMerger, subset); subset <- st$subset; n <- length(object@shares)
  active <- which(subset); li <- active[st$owner[active] %in% st$leaders]; fi <- active[!(st$owner[active] %in% st$leaders)]
  la <- as.numeric(leaderActions); if (length(la) == n) la <- la[li]
  if (length(la) != length(li) || any(!is.finite(la)) || any(la <= 0)) stop("leaderActions must be positive actions for every active leader product")
  if (object@conduct == "bertrand") {
    p <- rep(NA_real_, n); p[li] <- la
    if (!length(fi)) {
      d <- .ces_demand_from_prices(object, p, subset)
      return(list(choices = p, prices = p, quantities = d$quantities,
                  shares = d$quantityShare, residuals = numeric(), leaderProducts = li,
                  followerProducts = fi, converged = TRUE))
    }
    if (is.null(start)) {
      base <- if (preMerger) object@pricePre else object@pricePost
      start <- base[fi]; if (any(!is.finite(start)) || any(start <= 0)) start <- object@prices[fi]
    }
  } else {
    q <- rep(NA_real_, n); q[li] <- la
    if (!length(fi)) {
      d <- .ces_demand_from_quantities(object, q, subset)
      return(list(choices = q, prices = d$prices, quantities = q,
                  shares = d$quantityShare, residuals = numeric(), leaderProducts = li,
                  followerProducts = fi, converged = TRUE))
    }
    if (is.null(start)) {
      base <- .ces_demand_from_prices(object, st$prices, subset)$quantities
      start <- base[fi]
    }
  }
  start <- pmax(as.numeric(start), .Machine$double.eps^0.25)
  if (length(start) != length(fi)) stop("start must match follower products")
  fixed <- function(z) {
    a <- exp(z)
    if (object@conduct == "bertrand") {
      pp <- p; pp[fi] <- a
      raw <- .ces_raw_foc(object, pp[subset], preMerger, subset)[match(fi, active)]
      dd <- .ces_demand_from_prices(object, pp, subset)
      raw / pmax(dd$quantities[fi], .Machine$double.xmin)
    } else {
      qq <- q; qq[fi] <- a
      raw <- .ces_raw_foc(object, qq[subset], preMerger, subset)[match(fi, active)]
      dd <- .ces_demand_from_quantities(object, qq, subset)
      raw / pmax(dd$prices[fi], .Machine$double.xmin)
    }
  }
  z <- .coord_solve_root(log(start), fixed, list(ftol = 1e-14, xtol = 1e-14, maxit = 500L),
    "CES follower equilibrium solver failed",
    accept = function(fit) fit$termcd <= 2 || .coord_small(fit$fvec, 1e-8))
  z <- .coord_refine_root(z, fixed, 8L, 1e-14)
  a <- .coord_check_root(exp(z), fixed(z), 2e-10,
                         "CES follower equilibrium normalized residual exceeds tolerance")
  if (object@conduct == "bertrand") {
    p[fi] <- a; d <- .ces_demand_from_prices(object, p, subset)
    r <- .ces_raw_foc(object, p[subset], preMerger, subset)[match(fi, active)]
    list(choices = p, prices = p, quantities = d$quantities, shares = d$quantityShare,
         residuals = r, leaderProducts = li, followerProducts = fi, converged = TRUE)
  } else {
    q[fi] <- a; d <- .ces_demand_from_quantities(object, q, subset)
    r <- .ces_raw_foc(object, q[subset], preMerger, subset)[match(fi, active)]
    list(choices = q, prices = d$prices, quantities = q, shares = d$quantityShare,
         residuals = r, leaderProducts = li, followerProducts = fi, converged = TRUE)
  }
}
