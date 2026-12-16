#' @include Stackelberg.R
NULL

# Logit action multipliers, calibration and profit derivatives.
.sk_h <- function(shares, owner, leaders, conduct = c("bertrand", "cournot"),
                  subset = rep(TRUE, length(shares)),
                  groups = .coord_firms(owner, subset)) {
  conduct <- match.arg(conduct)
  shares <- as.numeric(shares)
  if (length(shares) != length(owner) || length(subset) != length(shares)) {
    stop("shares, ownership, and subset must have equal lengths")
  }
  if (any(!is.finite(shares[subset])) || any(shares[subset] <= 0) ||
      sum(shares[subset]) >= 1) {
    stop("Stackelberg Logit requires positive active shares with a positive outside share")
  }
  s0 <- 1 - sum(shares[subset])
  firmS <- .coord_totals(shares, groups)
  leader <- groups$firms %in% leaders
  fs <- firmS[!leader]
  if (conduct == "bertrand") {
    B <- sum(fs^2 / (1 - fs + fs^2))
    if (!is.finite(B) || B >= 1) stop("invalid follower-sector Bertrand response multiplier")
    phi <- 1 / (1 - B)
    firmH <- 1 / (1 - firmS)
    firmH[leader] <- 1 / (1 - phi * firmS[leader])
  } else {
    # A quantity leader faces the residual market including follower output.
    firmH <- 1 + firmS / s0
    firmH[leader] <- 1 + firmS[leader] / (s0 + sum(fs))
  }
  h <- rep(NA_real_, length(shares))
  h[subset] <- firmH[groups$index]
  if (any(!is.finite(h[subset])) || any(h[subset] <= 0)) {
    stop("Stackelberg Logit produced a non-positive action multiplier")
  }
  h
}

#' Stackelberg Logit firm-action multipliers
#'
#' Compute the closed-form product-level action multipliers used by the
#' Stackelberg Logit best responses. This helper is public so downstream
#' packages can reuse the same validated equilibrium coefficients.
#'
#' @param shares Unconditional product shares, with a positive outside share.
#' @param owner One firm ID per product.
#' @param leaders Firm IDs that choose in the first stage.
#' @param conduct Either \code{"bertrand"} or \code{"cournot"}.
#' @param subset Logical vector indicating active products.
#' @return A numeric vector of product-level action multipliers; inactive
#'   products are \code{NA}.
#' @examples
#' stackelberg_logit_h(shares = c(.20, .18, .16),
#'                    owner = c("A", "B", "C"), leaders = "A")
#' @export
stackelberg_logit_h <- function(shares, owner, leaders,
                                conduct = c("bertrand", "cournot"),
                                subset = rep(TRUE, length(shares))) {
  .sk_h(shares, owner, leaders, conduct, subset)
}

.sk_margin_from_h <- function(h, prices, alpha) h / (alpha * prices)

.sk_beta <- function(object) {
  beta <- object@slopes$alpha
  if (length(beta) != 1L || !is.finite(beta) || beta == 0) {
    stop("StackelbergLogit demand coefficient is unavailable")
  }
  as.numeric(beta)
}

.sk_calibration <- function(object, h) {
  prices <- object@prices
  obs <- .sk_observed(object)
  weights <- as.numeric(object@weights)
  if (!length(weights)) weights <- rep(1, length(prices))
  usable <- is.finite(obs) & obs > 0 & is.finite(weights) & weights > 0 &
    is.finite(prices) & prices > 0 & is.finite(h) & h > 0
  if (!any(usable)) stop("no usable positive observed margins; supply a positive 'alpha'")
  x <- h / prices
  den <- sum(weights[usable] * x[usable]^2)
  if (!is.finite(den) || den <= 0) stop("observed margins do not identify a positive Logit price coefficient")
  lambda <- sum(weights[usable] * x[usable] * obs[usable]) / den
  if (!is.finite(lambda) || lambda <= 0) stop("calibrated inverse price coefficient is not positive")
  list(alpha = 1 / lambda, usable = usable, lambda = lambda)
}

.sk_make_diagnostics <- function(object, alpha, h, implied, usable = logical()) {
  observed <- .sk_observed(object)
  list(
    demandparam = alpha,
    alpha = alpha,
    beta = if (object@output) -alpha else alpha,
    observedMargins = observed,
    impliedMargins = implied,
    residuals = observed - implied,
    weights = object@weights,
    usable = usable,
    ownerPre = object@firmOwnerPre,
    ownerPost = object@firmOwnerPost,
    leadersPre = object@leadersPre,
    leadersPost = object@leadersPost,
    solverStatus = list(pre = "not-run", post = "not-run"),
    inadmissible = character()
  )
}

#' Calibrate the Logit coefficient for a Stackelberg model.
#' @rdname StackelbergLogit
#' @export
setMethod("calcSlopes", "StackelbergLogit", function(object, ...) {
  if (.coord_mixed_retention(object, TRUE)) return(.coord_retained_slopes(object))
  h <- .sk_h(object@shares, object@firmOwnerPre, object@leadersPre,
             object@conduct, rep(TRUE, length(object@shares)))
  if (length(object@alphaFixed) == 1L && is.finite(object@alphaFixed) && object@alphaFixed > 0) {
    a <- as.numeric(object@alphaFixed)
    usable <- is.finite(.sk_observed(object)) & is.finite(object@weights) & object@weights > 0
  } else {
    fit <- .sk_calibration(object, h)
    a <- fit$alpha
    usable <- fit$usable
  }
  beta <- if (isTRUE(object@output)) -a else a
  meanval <- log(object@shares / (1 - sum(object@shares))) -
    beta * (object@prices - object@priceOutside)
  names(meanval) <- object@labels
  object@slopes <- list(alpha = beta, meanval = meanval)
  object@priceOutside <- as.numeric(object@priceOutside)
  implied <- .sk_margin_from_h(h, object@prices, a)
  d <- .sk_make_diagnostics(object, a, h, implied, usable)
  d$fixedAlpha <- is.finite(object@alphaFixed) && object@alphaFixed > 0
  object@diagnostics <- modifyList(object@diagnostics, d)
  object@mktSize <- object@insideSize / sum(object@shares)
  object
})

#' Return the persistent Stackelberg marginal-cost/value primitive.
#' @rdname StackelbergLogit
#' @export
setMethod("calcMC", "StackelbergLogit", function(object, preMerger = TRUE) {
  mc <- if (preMerger) object@mcPre else object@mcPost
  if (!length(mc)) stop("Stackelberg marginal costs are not initialized")
  names(mc) <- object@labels
  mc <- as.numeric(mc)
  names(mc) <- object@labels
  mc
})

#' Compute hard-role Stackelberg multipliers or proportional margins.
#' @rdname StackelbergLogit
#' @export
setMethod("calcMargins", "StackelbergLogit", function(object, preMerger = TRUE,
                                                        level = FALSE) {
  if (.coord_mixed_retention(object, preMerger)) return(.coord_retained_margins(object, preMerger, level))
  st <- .sk_state(object, preMerger)
  if (preMerger) st$prices <- object@pricePre
  shares <- calcShares(object, preMerger = preMerger, revenue = FALSE)
  h <- .sk_h(shares, st$owner, st$leaders, object@conduct, st$subset)
  a <- abs(.sk_beta(object))
  dollar <- h / a
  .coord_logit_margins(object, st, dollar, level)
})

setMethod("calcShares", "StackelbergLogit", function(object, preMerger = TRUE,
                                                     revenue = FALSE, ...) {
  if (isTRUE(revenue)) {
    st <- .sk_state(object, preMerger)
    if (any(st$prices[st$subset] <= 0)) {
      out <- rep(NA_real_, length(object@shares))
      names(out) <- object@labels
      attr(out, "diagnostics") <- list(
        revenue_share_undefined = st$subset,
        nonpositive_active_price = st$subset & st$prices <= 0
      )
      return(out)
    }
  }
  active <- .coord_chain_subset(object, preMerger)
  if (preMerger && !all(active)) {
    return(.coord_promoted_logit_shares(object, active, revenue))
  }
  callNextMethod()
})

# Differentiate each firm's retained profit with respect to its own actions.
# The signed inverse-demand coefficient and payoff orientation cover inputs.
.sk_raw_foc <- function(object, action, preMerger = TRUE, subset = NULL,
                        st = .sk_state(object, preMerger, subset),
                        retention = .coord_retention(object, preMerger),
                        groups = .coord_firms(st$owner, st$subset)) {
  ix <- groups$active
  beta <- .sk_beta(object)
  M <- object@mktSize
  sigma <- if (isTRUE(object@output)) 1 else -1
  r <- retention[ix]
  meanval <- object@slopes$meanval[ix]
  if (object@conduct == "bertrand") {
    s <- .coord_logit(action, meanval, beta, object@priceOutside)
    mu <- action - st$costs[ix]
    weighted <- numeric(length(st$owner))
    weighted[ix] <- r * mu * s
    H <- .coord_totals(weighted, groups)[groups$index]
    return(as.numeric(sigma * M * s * (r + beta * (r * mu - H))))
  }
  s <- action / M
  s0 <- 1 - sum(s)
  if (any(!is.finite(s)) || any(s <= 0) || s0 <= 0) return(rep(1e6, length(ix)))
  p <- object@priceOutside + (log(s / s0) - meanval) / beta
  weighted <- numeric(length(st$owner))
  weighted[ix] <- r * s
  sf <- .coord_totals(weighted, groups)[groups$index]
  as.numeric(sigma * (r * (p - st$costs[ix]) + (r + sf / s0) / beta))
}

.sk_leader_foc_with_response <- function(object, preMerger = TRUE, subset = NULL, R = NULL) {
  subset <- .sk_active(object, preMerger, subset)
  st <- .sk_state(object, preMerger, subset)
  n <- length(object@shares)
  s <- .coord_logit_shares(object, st$prices, subset, inverse = object@conduct == "cournot")
  M <- object@mktSize
  beta <- .sk_beta(object)
  sigma <- if (isTRUE(object@output)) 1 else -1
  retention <- .coord_retention(object, preMerger)
  li <- which(subset & st$owner %in% st$leaders)
  fi <- which(subset & !(st$owner %in% st$leaders))
  ans <- setNames(rep(NA_real_, n), object@labels)
  if (!length(li)) return(numeric(0))
  if (is.null(R)) {
    R <- if (length(fi)) stackelberg_response(object, preMerger = preMerger, method = "analytic") else matrix(numeric(0), 0, length(li))
  }
  mu <- st$prices - st$costs
  if (object@conduct == "bertrand") {
    for (f in unique(st$owner[li])) {
      own <- which(subset & st$owner == f)
      H <- sum(retention[own] * mu[own] * s[own])
      ## Derivative with respect to a foreign product's price has no direct
      ## revenue term: it is only -beta*s_j times the leader's weighted
      ## margin.  Own products additionally carry the direct s_k term.
      direct <- sigma * (-M * s * beta * H)
      direct[own] <- sigma * M * s[own] * (retention[own] + beta * (retention[own] * mu[own] - H))
      for (k in own) {
        col <- match(k, li)
        ans[k] <- direct[k] + if (length(fi)) sum(direct[fi] * R[, col]) else 0
      }
    }
  } else {
    s0 <- 1 - sum(s[subset])
    K <- matrix(0, n, n)
    K[subset, subset] <- outer(which(subset), which(subset),
      ## p=(log(s/s0)-delta)/beta, so the inverse-demand derivative carries
      ## the signed coefficient directly (beta=-a for output).
      FUN = function(i, k) ((i == k) / s[i] + 1 / s0) / (beta * M))
    q <- M * s
    for (f in unique(st$owner[li])) {
      own <- which(subset & st$owner == f)
      direct <- sigma * as.numeric(crossprod(retention[own] * q[own], K[own, , drop = FALSE]))
      direct[own] <- direct[own] + sigma * retention[own] * mu[own]
      for (k in own) {
        col <- match(k, li)
        ans[k] <- direct[k] + if (length(fi)) sum(direct[fi] * R[, col]) else 0
      }
    }
  }
  ans[li]
}

.sk_reduced_leader_foc <- function(object, preMerger = TRUE, subset = NULL) {
  .sk_leader_foc_with_response(object, preMerger, subset, R = NULL)
}
