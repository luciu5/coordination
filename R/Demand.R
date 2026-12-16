# Group active products in order of first appearance. The integer index also
# expands firm-level results to products without using firm IDs as positions.
.coord_firms <- function(owner, subset) {
  active <- which(subset)
  ids <- as.character(owner[active])
  firms <- unique(ids)
  list(active = active, firms = firms, index = match(ids, firms))
}

.coord_totals <- function(x, groups) {
  values <- x[groups$active]
  if (length(values) != length(groups$firms)) {
    values <- as.vector(rowsum(values, groups$index, reorder = FALSE))
  }
  setNames(values, groups$firms)
}

# Utility is relative to the outside good, whose scaled utility is zero.
.coord_logit <- function(prices, meanval, beta, outside) {
  u <- meanval + beta * (prices - outside)
  shift <- max(0, u)
  inside <- exp(u - shift)
  inside / (exp(-shift) + sum(inside))
}

.coord_logit_shares <- function(object, prices, subset, inverse = FALSE) {
  p <- as.numeric(prices)
  n <- length(object@shares)
  # Cournot diagnostics evaluate inverse demand at proposed quantities.
  # The implied rates may cross zero even with a positive solution domain.
  real <- inverse || .coordination_real_object(object)
  if (length(p) != n || any(!is.finite(p[subset])) || (!real && any(p[subset] <= 0))) {
    stop(if (real) "Logit prices must be finite on active products" else
      "Logit prices must be finite and positive on active products")
  }
  beta <- object@slopes$alpha
  d <- object@slopes$meanval
  if (length(beta) != 1L || !is.finite(beta) || length(d) != n) stop("Logit slopes are unavailable")
  shares <- numeric(n)
  shares[subset] <- .coord_logit(p[subset], d[subset], beta, object@priceOutside)
  setNames(shares, object@labels)
}

# All CES role games use expenditure shares. Compute the outside term
# directly to avoid subtracting nearly equal numbers when demand is high.
.ces_demand_from_prices <- function(object, prices, subset) {
  p <- as.numeric(prices)
  n <- length(object@shares)
  if (length(p) != n || any(!is.finite(p[subset])) || any(p[subset] <= 0)) {
    stop("CES prices must be finite and positive on active products")
  }
  A <- as.numeric(object@slopes$meanval)
  if (length(A) != n || any(!is.finite(A[subset])) || any(A[subset] <= 0)) {
    stop("CES mean values are unavailable on active products")
  }
  h <- .ces_gamma(object) - 1
  z <- A[subset] * p[subset]^(-h)
  outz <- object@priceOutside^(-h)
  den <- outz + sum(z)
  r <- q <- s <- numeric(n)
  r[subset] <- z / den
  r0 <- outz / den
  q[subset] <- object@mktSize * r[subset] / p[subset]
  sden <- r0 / object@priceOutside + sum(r[subset] / p[subset])
  s[subset] <- (r[subset] / p[subset]) / sden
  list(prices = p, revenue = r, quantityShare = s, quantities = q, r0 = r0,
       quantityOutside = (r0 / object@priceOutside) / sden)
}

.ces_gamma <- function(object) {
  g <- object@slopes$gamma
  if (length(g) != 1L || !is.finite(g) || g <= 1) stop("CES elasticity is unavailable")
  as.numeric(g)
}

# A zero input rate has a dollar markdown but no proportional margin.
.coord_logit_margins <- function(object, st, dollar, level) {
  out <- if (level) dollar else {
    ans <- rep(NA_real_, length(st$prices))
    ok <- st$subset & is.finite(st$prices) & st$prices != 0
    ans[ok] <- dollar[ok] / st$prices[ok]
    ans
  }
  out[!st$subset] <- NA_real_
  names(out) <- object@labels
  if (.coordination_real_object(object) ||
      any(st$prices[st$subset] <= 0)) {
    attr(out, "diagnostics") <- list(
      normalized_undefined_zero = st$subset & st$prices == 0,
      signed_negative_price = st$subset & st$prices < 0,
      dollar_margin = dollar
    )
  }
  out
}
