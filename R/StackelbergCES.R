#' @include Stackelberg.R
NULL

# Noncooperative Stackelberg games with CES demand.
#
# This file contains the CES specialization of the common Stackelberg API.
# The equations here use unconditional revenue shares and antitrust's CES
# expenditure normalization.  In particular, no Logit quantity-share formula
# is reused for CES calibration or strategic derivatives.

.ces_active_state <- function(object, preMerger = TRUE, subset = NULL) {
  subset <- .sk_active(object, preMerger, subset)
  st <- .sk_state(object, preMerger, subset)
  list(subset = subset, owner = st$owner, leaders = st$leaders,
       prices = st$prices, costs = st$costs,
       gamma = .ces_gamma(object), E = as.numeric(object@mktSize),
       p0 = as.numeric(object@priceOutside))
}

.ces_demand_from_quantities <- function(object, quantities, subset) {
  n <- length(object@shares)
  g <- .ces_gamma(object); h <- g - 1
  q <- as.numeric(quantities)
  if (length(q) != n || any(!is.finite(q[subset])) || any(q[subset] <= 0)) {
    stop("CES quantities must be finite and positive on active products")
  }
  A <- as.numeric(object@slopes$meanval)
  if (length(A) != n || any(!is.finite(A[subset])) || any(A[subset] <= 0)) {
    stop("CES mean values are unavailable on active products")
  }
  ## The scalar w inversion is done in log space.  It has a unique root for
  ## every finite positive quantity vector because nominal expenditure is E.
  lse <- function(z) {
    m <- max(z)
    m + log(sum(exp(z - m)))
  }
  logB <- lse((1 / g) * log(A[subset]) + (h / g) * log(q[subset]))
  logc0 <- (1 - g) * log(object@priceOutside)
  E <- object@mktSize
  f <- function(y) {
    lse(c(logc0 + g * y, logB + y)) - log(E)
  }
  hi <- min((log(E) - logc0) / g, log(E) - logB) + log(2)
  while (f(hi) < 0) hi <- hi + log(2)
  lo <- hi - log(2)
  while (f(lo) > 0) lo <- lo - log(2)
  root <- stats::uniroot(f, c(lo, hi), tol = 1e-14)$root
  logw <- root
  logp <- logw + (log(A[subset]) - log(q[subset])) / g
  p <- rep(NA_real_, n); p[subset] <- exp(logp)
  ## Revenue shares follow directly from p*q/E and are more stable than
  ## re-evaluating a nearly singular power expression.
  r <- rep(0, n); r[subset] <- p[subset] * q[subset] / E
  logr0 <- logc0 + g * logw - log(E)
  r0 <- exp(logr0)
  if (!is.finite(r0) || r0 <= 0) stop("CES inverse demand produced an invalid outside share")
  rsum <- sum(r[subset])
  if (!is.finite(rsum) || abs(r0 + rsum - 1) > 2e-8) stop("CES inverse demand expenditure identity failed")
  sden <- r0 / object@priceOutside + sum(r[subset] / p[subset])
  s <- rep(0, n); s[subset] <- (r[subset] / p[subset]) / sden
  list(prices = p, revenue = r, quantityShare = s, quantities = q,
       r0 = r0, quantityOutside = (r0 / object@priceOutside) / sden,
       w = exp(logw))
}

.ces_multipliers <- function(r, owner, leaders, gamma, conduct, subset,
                             groups = .coord_firms(owner, subset)) {
  if (!any(subset)) stop("CES requires at least one active product")
  R <- .coord_totals(r, groups)
  leader <- groups$firms %in% leaders
  h <- gamma - 1
  r0 <- 1 - sum(r[subset])
  if (!is.finite(r0) || r0 <= 0) stop("CES requires a positive outside revenue share")
  H <- 1 + h * r0
  mult <- rep(NA_real_, length(owner))
  names(mult) <- names(owner)
  if (conduct == "bertrand") {
    af <- h * R / (1 - R + h * (1 - R + R^2))
    B <- sum(R[!leader] * af[!leader])
    if (!is.finite(B) || B >= 1) stop("invalid CES follower-sector response multiplier")
    phi <- 1 / (1 - B)
    margins <- 1 / (1 + h * (1 - R))
    margins[leader] <- 1 / (gamma - h * phi * R[leader])
    mult[subset] <- margins[groups$index]
    list(margins = mult, R = R, r0 = r0, H = H, a = af, B = B, phi = phi)
  } else {
    # Cournot margins depend on the outside expenditure share and the
    # aggregate quantity response of all follower firms.
    b <- h / (gamma * H)
    af <- h * (H - 2 * R + gamma * h * r0 * R / H) / (H * (H + (gamma - 2) * R))
    C <- sum(R[!leader] * af[!leader])
    if (!is.finite(1 + C) || 1 + C <= 0) stop("invalid CES follower-sector quantity response multiplier")
    margins <- 1 / gamma + b * R
    margins[leader] <- 1 / gamma + b * R[leader] / (1 + C)
    mult[subset] <- margins[groups$index]
    list(margins = mult, R = R, r0 = r0, H = H, b = b, a = af, C = C)
  }
}

#' Stackelberg CES firm-margin multipliers
#'
#' Compute the CES firm-level margin multipliers used by the Stackelberg
#' equilibrium equations. This helper is public so downstream packages can
#' reuse the same validated equilibrium coefficients.
#'
#' @param r Product revenue shares, including only positive shares for active
#'   products.
#' @param owner One firm ID per product.
#' @param leaders Firm IDs that choose in the first stage.
#' @param gamma CES elasticity, strictly greater than one.
#' @param conduct Either \code{"bertrand"} or \code{"cournot"}.
#' @param subset Logical vector indicating active products.
#' @return A list with product-level \code{margins}, firm revenue shares
#'   \code{R}, the outside revenue share \code{r0}, and conduct-specific
#'   response diagnostics.
#' @examples
#' stackelberg_ces_multipliers(
#'   r = c(.20, .18, .16), owner = c("A", "B", "C"), leaders = "A",
#'   gamma = 3, conduct = "bertrand", subset = rep(TRUE, 3)
#' )$margins
#' @export
stackelberg_ces_multipliers <- function(r, owner, leaders, gamma, conduct,
                                        subset) {
  .ces_multipliers(r, owner, leaders, gamma, conduct, subset)
}

.ces_calibration <- function(object, prices, margins, owner, leaders, weights,
                              fixed = NULL, control = list()) {
  n <- length(prices)
  usable <- is.finite(margins) & margins > 0 & is.finite(weights) & weights > 0 &
    is.finite(prices) & prices > 0
  if (is.null(fixed) && !any(usable)) stop("no usable positive observed margins; supply a positive fixed 'gamma'")
  objective <- function(gamma) {
    if (!is.finite(gamma) || gamma <= 1) return(Inf)
    z <- .ces_multipliers(object@shares, owner, leaders, gamma, object@conduct, rep(TRUE, n))$margins
    if (!any(usable)) return(0)
    sum(weights[usable] * (log(1 / margins[usable]) - log(1 / z[usable]))^2)
  }
  if (!is.null(fixed)) {
    g <- as.numeric(fixed)
    return(list(gamma = g, objective = objective(g), usable = usable,
                lower = g, upper = g, boundary = FALSE, expanded = FALSE,
                grid = g, gridObjective = objective(g)))
  }
  lower <- as.numeric(control$lower %||% control$lowerGamma %||% (1 + 1e-7))
  upper <- as.numeric(control$upper %||% control$upperGamma %||% 100)
  if (length(lower) != 1L || !is.finite(lower) || lower <= 1) lower <- 1 + 1e-7
  if (length(upper) != 1L || !is.finite(upper) || upper <= lower) upper <- max(100, lower * 2)
  explicitUpper <- !is.null(control$upper) || !is.null(control$upperGamma)
  maxUpper <- as.numeric(control$maxUpper %||% control$maxGamma %||% 1e6)
  if (!is.finite(maxUpper) || maxUpper <= upper) maxUpper <- upper
  gridN <- as.integer(control$grid %||% 121L)
  if (!is.finite(gridN) || gridN < 21) gridN <- 121L
  expanded <- FALSE
  repeat {
    gy <- seq(log(lower - 1), log(upper - 1), length.out = gridN)
    gg <- exp(gy) + 1
    go <- vapply(gg, objective, numeric(1))
    if (explicitUpper || which.min(go) != length(go) || upper >= maxUpper) break
    newUpper <- min(maxUpper, max(upper * 2, 1 + 2 * (upper - 1)))
    if (newUpper <= upper * (1 + 1e-12)) break
    upper <- newUpper; expanded <- TRUE
  }
  gy <- seq(log(lower - 1), log(upper - 1), length.out = gridN)
  gg <- exp(gy) + 1; go <- vapply(gg, objective, numeric(1))
  ## Refine every grid local minimum.  This keeps the bounded search
  ## transparent and does not rely on an unverified global-unimodality claim.
  idx <- which(go <= c(Inf, go[-length(go)]) & go <= c(go[-1], Inf))
  if (!length(idx)) idx <- which.min(go)
  candidates <- list()
  for (i in idx) {
    if (i == 1L || i == length(gg)) {
      candidates[[length(candidates) + 1L]] <- c(gg[i], go[i])
    } else {
      opt <- try(stats::optimize(function(y) objective(exp(y) + 1),
                                  c(gy[i - 1L], gy[i + 1L]),
                                  tol = as.numeric(control$reltol %||% 1e-11)), silent = TRUE)
      if (!inherits(opt, "try-error") && is.finite(opt$objective)) {
        candidates[[length(candidates) + 1L]] <- c(exp(opt$minimum) + 1, opt$objective)
      }
    }
  }
  cand <- do.call(rbind, candidates)
  win <- cand[which.min(cand[, 2]), ]
  boundary <- abs(win[1] - lower) <= 1e-8 * (1 + lower) ||
    abs(win[1] - upper) <= 1e-8 * (1 + upper)
  list(gamma = win[1], objective = win[2], usable = usable,
       lower = lower, upper = upper, boundary = boundary, expanded = expanded,
       grid = gg, gridObjective = go)
}

.ces_make_diagnostics <- function(object, gamma, implied, calibration, observed) {
  list(
    demandparam = gamma, gamma = gamma, observedMargins = observed,
    impliedMargins = implied, residuals = observed - implied,
    weights = object@weights, usable = calibration$usable,
    ownerPre = object@firmOwnerPre, ownerPost = object@firmOwnerPost,
    leadersPre = object@leadersPre, leadersPost = object@leadersPost,
    calibration = calibration,
    solverStatus = list(pre = "not-run", post = "not-run"),
    inadmissible = character()
  )
}

#' @rdname StackelbergLogit
setMethod("calcSlopes", "StackelbergCES", function(object, ...) {
  if (.coord_mixed_retention(object, TRUE)) return(.coord_retained_slopes(object))
  n <- length(object@shares); prices <- object@prices
  if (length(object@gammaFixed) == 1L && is.finite(object@gammaFixed) && object@gammaFixed > 1) {
    fit <- .ces_calibration(object, prices, .sk_observed(object), object@firmOwnerPre,
                            object@leadersPre, object@weights, fixed = object@gammaFixed,
                            control = object@control.slopes)
  } else {
    fit <- .ces_calibration(object, prices, .sk_observed(object), object@firmOwnerPre,
                            object@leadersPre, object@weights, control = object@control.slopes)
  }
  g <- fit$gamma; h <- g - 1; r0 <- 1 - sum(object@shares)
  A <- (object@shares / r0) * (prices / object@priceOutside)^h
  names(A) <- object@labels
  object@slopes <- list(alpha = 1 / sum(object@shares) - 1, gamma = g, meanval = A)
  object@priceOutside <- as.numeric(object@priceOutside)
  object@mktSize <- object@insideSize / (1 - r0)
  implied <- .ces_multipliers(object@shares, object@firmOwnerPre, object@leadersPre,
                              g, object@conduct, rep(TRUE, n))$margins
  d <- .ces_make_diagnostics(object, g, implied, fit, .sk_observed(object))
  d$fixedGamma <- is.finite(object@gammaFixed) && object@gammaFixed > 1
  object@diagnostics <- modifyList(object@diagnostics, d)
  object
})

#' @rdname StackelbergLogit
setMethod("calcMC", "StackelbergCES", function(object, preMerger = TRUE) {
  mc <- if (preMerger) object@mcPre else object@mcPost
  if (!length(mc)) stop("Stackelberg CES marginal costs are not initialized")
  names(mc) <- object@labels; mc
})

#' @rdname StackelbergLogit
setMethod("calcMargins", "StackelbergCES", function(object, preMerger = TRUE, level = FALSE) {
  if (.coord_mixed_retention(object, preMerger)) return(.coord_retained_margins(object, preMerger, level))
  st <- .ces_active_state(object, preMerger)
  d <- .ces_demand_from_prices(object, st$prices, st$subset)
  m <- .ces_multipliers(d$revenue, st$owner, st$leaders, st$gamma,
                        object@conduct, st$subset)
  out <- m$margins
  out[!st$subset] <- NA_real_
  if (level) out <- out * st$prices
  names(out) <- object@labels; out
})

# Raw CES profit derivatives use the demand Jacobian or inverse demand.
.ces_raw_foc <- function(object, action, preMerger = TRUE, subset = NULL,
                         st = .ces_active_state(object, preMerger, subset),
                         retention = .coord_retention(object, preMerger),
                         groups = .coord_firms(st$owner, st$subset)) {
  ix <- groups$active
  a <- rep(NA_real_, length(st$owner))
  a[ix] <- action
  if (object@conduct == "bertrand") {
    d <- .ces_demand_from_prices(object, a, st$subset)
    mu <- d$prices - st$costs
    profits <- .coord_totals(retention * mu * d$quantities, groups)
    # dq_i/dp_j = q_i ((gamma-1) r_j - gamma 1[i=j]) / p_j
    own <- retention[ix] * d$quantities[ix]
    diversion <- (st$gamma - 1) * d$revenue[ix] * profits[groups$index]
    return(as.numeric(own + (diversion - st$gamma * own * mu[ix]) / a[ix]))
  }
  d <- .ces_demand_from_quantities(object, a, st$subset)
  h <- st$gamma - 1
  b <- h / (st$gamma * (1 + h * d$r0))
  Rf <- .coord_totals(retention * d$revenue, groups)[groups$index]
  p <- d$prices[ix]
  as.numeric(retention[ix] * (p - st$costs[ix] - p / st$gamma) - b * p * Rf)
}

.ces_direct_gradients <- function(object, preMerger = TRUE, subset = NULL) {
  st <- .ces_active_state(object, preMerger, subset); subset <- st$subset; active <- which(subset)
  d <- if (object@conduct == "bertrand") .ces_demand_from_prices(object, st$prices, subset) else {
    q <- rep(NA_real_, length(object@shares)); dd <- .ces_demand_from_prices(object, st$prices, subset)
    q[subset] <- dd$quantities[subset]; .ces_demand_from_quantities(object, q, subset)
  }
  firms <- intersect(st$leaders, unique(st$owner[active])); ans <- list()
  retention <- .coord_retention(object, preMerger)
  if (object@conduct == "bertrand") {
    for (f in firms) {
      own <- which(subset & st$owner == f); v <- numeric(length(active))
      for (jj in seq_along(active)) {
        j <- active[jj]
        dq <- d$quantities[own] / d$prices[j] * (-st$gamma * (own == j) + (st$gamma - 1) * d$revenue[j])
        v[jj] <- sum(retention[own] * ((own == j) * d$quantities[own] + (d$prices[own] - st$costs[own]) * dq))
      }
      ans[[f]] <- v
    }
  } else {
    h <- st$gamma - 1; b <- h / (st$gamma * (1 + h * d$r0));
    for (f in firms) {
      own <- which(subset & st$owner == f); v <- numeric(length(active))
      for (jj in seq_along(active)) {
        j <- active[jj]
        K <- -d$prices[own] / (st$gamma * d$quantities[own]) * (own == j) -
          b * d$prices[own] * d$prices[j] / st$E
        v[jj] <- sum(retention[own] * ((own == j) * (d$prices[own] - st$costs[own]) + d$quantities[own] * K))
      }
      ans[[f]] <- v
    }
  }
  list(values = ans, active = active, leaders = firms)
}

.ces_reduced_leader_foc <- function(object, preMerger = TRUE, subset = NULL, R = NULL) {
  st <- .ces_active_state(object, preMerger, subset); subset <- st$subset; active <- which(subset)
  li <- active[st$owner[active] %in% st$leaders]; fi <- active[!(st$owner[active] %in% st$leaders)]
  if (!length(li)) return(numeric(0))
  if (is.null(R)) R <- .ces_stackelberg_response(object, preMerger, "analytic")
  dg <- .ces_direct_gradients(object, preMerger, subset)$values
  out <- numeric(length(li)); names(out) <- object@labels[li]
  for (kk in seq_along(li)) {
    k <- li[kk]; f <- st$owner[k]; direct <- dg[[f]]
    out[kk] <- direct[match(k, active)]
    if (length(fi)) out[kk] <- out[kk] + sum(direct[match(fi, active)] * R[, kk])
  }
  out
}
