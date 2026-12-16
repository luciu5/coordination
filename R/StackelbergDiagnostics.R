# Differentiate raw profit gradients at fixed costs. Use relative steps for
# positive actions so a small quantity never crosses zero in the Jacobian.
.sk_implicit_response_at <- function(object, preMerger = TRUE, subset = NULL) {
  ces <- methods::is(object, "StackelbergCES")
  st <- if (ces) .ces_active_state(object, preMerger, subset) else .sk_state(object, preMerger, subset)
  subset <- st$subset
  if (.coord_mixed_retention(object, preMerger, subset))
    return(.coord_retained_response(object, preMerger, subset))
  active <- which(subset)
  leader <- st$owner[active] %in% st$leaders
  labels <- object@labels[active]
  dims <- list(labels[!leader], labels[leader])
  if (!any(leader) || all(leader)) return(matrix(numeric(), sum(!leader), sum(leader), dimnames = dims))

  action <- if (object@conduct == "bertrand") {
    st$prices[active]
  } else if (ces) {
    .ces_demand_from_prices(object, st$prices, subset)$quantities[active]
  } else {
    object@mktSize * .coord_logit_shares(object, st$prices, subset, inverse = object@conduct == "cournot")[active]
  }
  raw <- if (ces) .ces_raw_foc else .sk_raw_foc
  retention <- .coord_retention(object, preMerger)
  groups <- .coord_firms(st$owner, subset)
  fn <- function(a) raw(object, a, preMerger, subset, st, retention, groups)
  signed <- object@conduct == "bertrand" && .coordination_real_object(object)
  if (!signed && any(action < 1e-4)) {
    # Differentiate in log actions, then recover derivatives in levels.
    J <- numDeriv::jacobian(function(z) fn(exp(z)), log(action))
    J <- sweep(J, 2L, action, "/")
  } else {
    J <- numDeriv::jacobian(fn, action, method.args = if (signed) list() else list(zero.tol = 0))
  }
  ans <- try(-solve(J[!leader, !leader, drop = FALSE], J[!leader, leader, drop = FALSE]), silent = TRUE)
  if (inherits(ans, "try-error") || any(!is.finite(ans)))
    stop(if (ces) "CES follower FOC Jacobian is singular" else "follower FOC Jacobian is singular")
  dimnames(ans) <- dims
  ans
}

#' Compute follower reactions by the audited formula or an implicit Jacobian.
#' @rdname StackelbergLogit
#' @export
stackelberg_response <- function(object, preMerger = TRUE,
                                 method = c("analytic", "implicit")) {
  method <- match.arg(method)
  if (methods::is(object, "StackelbergCES")) {
    return(.ces_stackelberg_response(object, preMerger, method))
  }
  if (!methods::is(object, "StackelbergLogit")) stop("object must be a StackelbergLogit or StackelbergCES")
  subset <- .sk_active(object, preMerger)
  st <- .sk_state(object, preMerger, subset)
  li <- which(subset & st$owner %in% st$leaders)
  fi <- which(subset & !(st$owner %in% st$leaders))
  out <- matrix(numeric(), nrow = length(fi), ncol = length(li),
                dimnames = list(object@labels[fi], object@labels[li]))
  if (!length(fi) || !length(li)) return(out)
  if (method == "analytic" && !.coord_mixed_retention(object, preMerger, subset)) {
    s <- .coord_logit_shares(object, st$prices, subset, inverse = object@conduct == "cournot")
    M <- object@mktSize
    if (object@conduct == "bertrand") {
      fs <- .coord_totals(s, .coord_firms(st$owner, subset))
      ff <- setdiff(names(fs), st$leaders)
      B <- if (length(ff)) sum(fs[ff]^2 / (1 - fs[ff] + fs[ff]^2)) else 0
      phi <- 1 / (1 - B)
      for (r in seq_along(fi)) {
        f <- st$owner[fi[r]]; d <- 1 - fs[f] + fs[f]^2
        out[r, ] <- (fs[f] / d) * phi * s[li]
      }
    } else {
      s0 <- 1 - sum(s[subset]); sf <- sum(s[fi])
      q <- M * s
      out[,] <- -q[fi] / (M * (s0 + sf))
    }
    return(out)
  }
  ## Raw-profit FOC derivatives hold costs fixed.  The resulting Jacobian is
  ## the independent implicit diagnostic for the closed-form response.
  .sk_implicit_response_at(object, preMerger, subset)
}

.ces_stackelberg_response <- function(object, preMerger = TRUE, method = "analytic") {
  method <- match.arg(method, c("analytic", "implicit"))
  if (.coord_mixed_retention(object, preMerger)) method <- "implicit"
  st <- .ces_active_state(object, preMerger)
  subset <- st$subset
  li <- which(subset & st$owner %in% st$leaders)
  fi <- which(subset & !(st$owner %in% st$leaders))
  out <- matrix(numeric(), nrow = length(fi), ncol = length(li),
                dimnames = list(object@labels[fi], object@labels[li]))
  if (!length(fi) || !length(li)) return(out)
  if (method == "implicit") return(.sk_implicit_response_at(object, preMerger, subset))
  d <- .ces_demand_from_prices(object, st$prices, subset)
  m <- .ces_multipliers(d$revenue, st$owner, st$leaders, st$gamma, object@conduct, subset)
  a <- m$a[st$owner[fi]]
  if (object@conduct == "bertrand") {
    out[,] <- outer(st$prices[fi] * a * m$phi, d$revenue[li] / st$prices[li])
  } else {
    out[,] <- -outer(d$quantities[fi] * a, st$prices[li]) / (st$E * (1 + m$C))
  }
  out
}

#' Expose leader and follower first-order-condition residuals.
#' @rdname StackelbergLogit
#' @export
stackelberg_residuals <- function(object, preMerger = TRUE,
                                  prices = NULL, quantities = NULL) {
  ces <- methods::is(object, "StackelbergCES")
  if (!ces && !methods::is(object, "StackelbergLogit"))
    stop("object must be a StackelbergLogit or StackelbergCES")
  raw_foc <- if (ces) .ces_raw_foc else .sk_raw_foc
  reduced_foc <- if (ces) .ces_reduced_leader_foc else .sk_reduced_leader_foc
  subset <- .sk_active(object, preMerger)
  st <- .sk_state(object, preMerger, subset)
  n <- length(object@shares)
  tmp <- object
  if (object@conduct == "bertrand") {
    if (!is.null(quantities)) stop("quantities are unsupported for Bertrand residuals")
    if (is.null(prices)) prices <- st$prices[subset] else {
      prices <- as.numeric(prices)
      if (length(prices) == n) prices <- prices[subset]
      if (length(prices) != sum(subset) || any(!is.finite(prices)) ||
          (!.coordination_real_object(object) && any(prices <= 0))) {
        stop(if (.coordination_real_object(object)) {
          "prices must be finite and have full or active-product length"
        } else "prices must be positive and have full or active-product length")
      }
    }
    full <- st$prices
    full[subset] <- prices
    if (preMerger) tmp@pricePre <- full else tmp@pricePost <- full
    g <- raw_foc(tmp, prices, preMerger, subset)
    qscale <- if (ces) .ces_demand_from_prices(tmp, full, subset)$quantities[subset] else
      object@mktSize * .coord_logit_shares(tmp, full, subset)[subset]
  } else {
    if (!is.null(prices)) stop("prices are unsupported for Cournot residuals; supply quantities")
    if (is.null(quantities)) {
      quantities <- if (ces) .ces_demand_from_prices(object, st$prices, subset)$quantities[subset] else
        object@mktSize * .coord_logit_shares(object, st$prices, subset, inverse = object@conduct == "cournot")[subset]
    } else {
      quantities <- as.numeric(quantities)
      if (length(quantities) == n) quantities <- quantities[subset]
      if (length(quantities) != sum(subset) || any(!is.finite(quantities)) || any(quantities <= 0)) {
        stop("quantities must be positive and have full or active-product length")
      }
    }
    qfull <- rep(0, n); qfull[subset] <- quantities
    if (ces) {
      tmpPrice <- .ces_demand_from_quantities(tmp, qfull, subset)$prices
    } else {
      s <- qfull / object@mktSize; s0 <- 1 - sum(s[subset])
      if (!is.finite(s0) || s0 <= 0) stop("quantities must leave a positive outside share")
      tmpPrice <- object@priceOutside + (log(s / s0) - object@slopes$meanval) / .sk_beta(object)
    }
    if (preMerger) tmp@pricePre <- tmpPrice else tmp@pricePost <- tmpPrice
    g <- raw_foc(tmp, quantities, preMerger, subset)
    qscale <- tmpPrice[subset]
  }
  li <- st$owner[subset] %in% st$leaders
  ## Followers use their raw Nash FOCs.  Leaders use reduced-profit FOCs,
  ## including the fixed-cost follower reaction.  This is the relevant
  ## Stackelberg stationarity diagnostic.
  leader <- reduced_foc(tmp, preMerger, subset)
  follower <- g[!li]
  all <- rep(NA_real_, length(g))
  all[li] <- leader
  all[!li] <- follower
  undefinedNormalized <- rep(FALSE, length(g))
  if (object@conduct == "cournot" && .coordination_real_object(object)) {
    undefinedNormalized <- qscale == 0
    qscale[undefinedNormalized] <- NA_real_
  }
  qscale <- pmax(abs(qscale), .Machine$double.xmin)
  normalizedLeader <- leader / qscale[li]
  normalizedFollower <- follower / qscale[!li]
  normalizedAll <- rep(NA_real_, length(g))
  normalizedAll[li] <- normalizedLeader
  normalizedAll[!li] <- normalizedFollower
  peak <- function(x) if (length(x)) max(abs(x)) else 0
  normalizedPeak <- function(x, undefined) if (any(undefined)) NA_real_ else peak(x)
  out <- list(
    leader = leader, follower = follower, all = all,
    maxLeader = peak(leader), maxFollower = peak(follower), max = peak(all),
    normalizedLeader = normalizedLeader, normalizedFollower = normalizedFollower,
    normalizedAll = normalizedAll,
    maxNormalizedLeader = normalizedPeak(normalizedLeader, undefinedNormalized[li]),
    maxNormalizedFollower = normalizedPeak(normalizedFollower, undefinedNormalized[!li]),
    maxNormalized = normalizedPeak(normalizedAll, undefinedNormalized),
    leaderProducts = which(subset)[li], followerProducts = which(subset)[!li],
    status = "evaluated"
  )
  if (.coordination_real_object(object)) {
    out$undefined_normalized_zero <- setNames(
      undefinedNormalized, object@labels[subset]
    )
  }
  out
}

# Avoid reporting agreement when both routes would use the same equations.
.sk_comparison_unavailable <- function(object, pre, active) {
  owner <- if (pre) object@firmOwnerPre else object@firmOwnerPost
  leaders <- if (pre) object@leadersPre else object@leadersPost
  leader <- owner[active] %in% leaders
  if (!any(leader) || all(leader)) return("Independent comparison requires active leaders and followers")
  if (.coord_mixed_retention(object, pre, active))
    return("Retention varies within an active firm, so both methods use retained profits")
  NULL
}

.sk_implicit_diagnostic <- function(object, pre) {
  target <- if (pre) object@pricePre else object@pricePost
  prices <- rep(NA_real_, length(target))
  difference <- NA_real_
  status <- "not-run"
  active <- .coord_chain_subset(object, pre)
  if (isTRUE(object@control.equ$implicitCheck %||% TRUE) &&
      is.null(.sk_comparison_unavailable(object, pre, active))) {
    fit <- try(calcPrices(object, pre, subset = active, method = "implicit"), silent = TRUE)
    if (inherits(fit, "try-error") || any(!is.finite(fit[active]))) {
      status <- "failed"
      difference <- Inf
    } else {
      status <- "converged"
      prices <- fit
      difference <- max(abs(prices[active] - target[active]))
    }
  }
  key <- if (pre) "Pre" else "Post"
  object@diagnostics$implicit[[tolower(key)]] <- prices
  object@diagnostics$implicit[[paste0("status", key)]] <- status
  object@diagnostics$implicit[[paste0("maxDifference", key)]] <- difference
  object
}
