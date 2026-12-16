# Deterministic exact core-fringe games.  These classes are deliberately
# separate from StackelbergLogit/StackelbergCES: every active product solves
# the same simultaneous hard-role equilibrium, with no sequential leader.

#' @export
#' @noRd
setClass(
  "CoreFringeLogit", contains = "Logit",
  representation = representation(
    conduct = "character", corePre = "character", corePost = "character",
    firmOwnerPre = "character", firmOwnerPost = "character",
    diagnostics = "list", alphaFixed = "numeric"
  ),
  prototype = prototype(conduct = "bertrand", corePre = character(),
                        corePost = character(), firmOwnerPre = character(),
                        firmOwnerPost = character(), diagnostics = list(),
                        alphaFixed = NA_real_),
  validity = function(object) {
    n <- length(object@shares)
    if (length(object@conduct) != 1L || !object@conduct %in% c("bertrand", "cournot"))
      return("'conduct' must be 'bertrand' or 'cournot'")
    if (length(object@firmOwnerPre) != n || length(object@firmOwnerPost) != n)
      return("ownership vectors must have one ID per product")
    if (anyNA(object@firmOwnerPre) || anyNA(object@firmOwnerPost) ||
        any(!nzchar(object@firmOwnerPre)) || any(!nzchar(object@firmOwnerPost)))
      return("firm ownership IDs must be non-missing and non-empty")
    if (any(!object@corePre %in% unique(object@firmOwnerPre)) ||
        any(!object@corePost %in% unique(object@firmOwnerPost)))
      return("core IDs must occur in the corresponding ownership vector")
    if (length(object@alphaFixed) != 1L ||
        (!is.na(object@alphaFixed) && (!is.finite(object@alphaFixed) || object@alphaFixed <= 0)))
      return("'alphaFixed' must be a positive scalar or NA before calibration")
    TRUE
  }
)

#' @export
#' @noRd
setClass(
  "CoreFringeCES", contains = "CES",
  representation = representation(
    conduct = "character", corePre = "character", corePost = "character",
    firmOwnerPre = "character", firmOwnerPost = "character",
    diagnostics = "list", gammaFixed = "numeric"
  ),
  prototype = prototype(conduct = "bertrand", corePre = character(),
                        corePost = character(), firmOwnerPre = character(),
                        firmOwnerPost = character(), diagnostics = list(),
                        gammaFixed = NA_real_),
  validity = function(object) {
    n <- length(object@shares)
    if (length(object@conduct) != 1L || !object@conduct %in% c("bertrand", "cournot"))
      return("'conduct' must be 'bertrand' or 'cournot'")
    if (!isTRUE(object@output)) return("CoreFringeCES currently supports output markets only")
    if (length(object@firmOwnerPre) != n || length(object@firmOwnerPost) != n)
      return("ownership vectors must have one ID per product")
    if (anyNA(object@firmOwnerPre) || anyNA(object@firmOwnerPost) ||
        any(!nzchar(object@firmOwnerPre)) || any(!nzchar(object@firmOwnerPost)))
      return("firm ownership IDs must be non-missing and non-empty")
    if (any(!object@corePre %in% unique(object@firmOwnerPre)) ||
        any(!object@corePost %in% unique(object@firmOwnerPost)))
      return("core IDs must occur in the corresponding ownership vector")
    if (length(object@gammaFixed) != 1L ||
        (!is.na(object@gammaFixed) && (!is.finite(object@gammaFixed) || object@gammaFixed <= 1)))
      return("'gammaFixed' must be greater than one or NA before calibration")
    if (length(object@priceOutside) != 1L || !is.finite(object@priceOutside) ||
        object@priceOutside <= 0) return("priceOutside must be positive for CoreFringeCES")
    TRUE
  }
)

.cf_ids <- function(x, name, n = NULL) {
  if (is.null(x)) return(character())
  if (is.matrix(x) || is.array(x) || !is.atomic(x) || is.list(x) ||
      (length(x) && anyNA(x))) stop("'", name, "' must be a non-missing ID vector")
  if (!is.null(n) && length(x) != n) stop("'", name, "' must have length ", n)
  as.character(x)
}

.cf_owner_matrix <- function(ids) {
  z <- outer(ids, ids, FUN = "==") * 1
  dimnames(z) <- list(ids, ids)
  z
}

.cf_subset <- function(subset, n) {
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset))
    stop("subset must be a logical vector with at least one TRUE and no NA values")
  subset
}

.cf_stop_matrix <- function(x, name) {
  if (is.matrix(x) || is.array(x))
    stop("'", name, "' matrix controls are unsupported; supply a named list of scalar controls")
}

.cf_roles <- function(owner, core, subset) {
  active <- which(subset)
  cp <- active[owner[active] %in% core]
  fp <- active[!(owner[active] %in% core)]
  list(coreProducts = cp, fringeProducts = fp,
       coreFirms = intersect(core, unique(owner[active])),
       fringeFirms = setdiff(unique(owner[active]), core))
}

.cf_validate_inputs <- function(prices, shares, margins, n) {
  prices <- as.numeric(prices); shares <- as.numeric(shares); margins <- as.numeric(margins)
  if (length(prices) != n || length(shares) != n || length(margins) != n)
    stop("prices, shares, and margins must have the same length")
  if (any(!is.finite(prices)) || any(prices <= 0)) stop("prices must be finite and positive")
  if (any(!is.finite(shares)) || any(shares <= 0) || sum(shares) >= 1)
    stop("shares must be positive unconditional shares summing to less than one")
  list(prices = prices, shares = shares, margins = margins)
}

.cf_logit_h <- function(shares, owner, core, conduct, subset,
                        groups = .coord_firms(owner, subset)) {
  s <- as.numeric(shares); active <- which(subset); s0 <- 1 - sum(s[active])
  if (!is.finite(s0) || s0 <= 0) stop("Logit requires a positive outside share")
  firms <- groups$firms
  fs <- .coord_totals(s, groups)
  h <- rep(NA_real_, length(s)); h[active] <- 1
  cf <- intersect(core, firms)
  if (length(cf)) {
    inCore <- seq_along(owner) %in% active & owner %in% cf
    if (conduct == "bertrand") h[inCore] <- 1 / (1 - fs[owner[inCore]])
    else h[inCore] <- 1 + fs[owner[inCore]] / s0
  }
  if (any(!is.finite(h[active])) || any(h[active] <= 0)) stop("invalid core-fringe Logit action multiplier")
  list(h = h, firmShares = fs, outside = s0)
}

.cf_logit_margins <- function(shares, owner, core, conduct, subset, prices, alpha) {
  z <- .cf_logit_h(shares, owner, core, conduct, subset)
  z$h / (alpha * prices)
}

.cf_ces_margins <- function(revenue, owner, core, conduct, gamma, subset,
                            groups = .coord_firms(owner, subset)) {
  active <- groups$active
  R <- .coord_totals(revenue, groups)
  r0 <- 1 - sum(revenue[active]); h <- gamma - 1; H <- 1 + h * r0
  out <- rep(NA_real_, length(owner)); out[active] <- 1 / gamma
  cf <- intersect(core, names(R))
  if (length(cf)) {
    inCore <- seq_along(owner) %in% active & owner %in% cf
    if (conduct == "bertrand") out[inCore] <-
      1 / (gamma - h * R[owner[inCore]])
    else {
      b <- h / (gamma * H)
      out[inCore] <- 1 / gamma + b * R[owner[inCore]]
    }
  }
  if (any(!is.finite(out[active])) || any(out[active] <= 0) || any(out[active] >= 1))
    stop("invalid CoreFringe CES Lerner margins")
  list(margins = out, firmRevenue = R, outside = r0, H = H)
}

.cf_logit_calibrate <- function(object, h, fixed = NULL) {
  obs <- object@diagnostics$observedMargins; p <- object@prices; w <- object@weights
  use <- is.finite(obs) & obs > 0 & is.finite(w) & w > 0 & is.finite(p) & p > 0 & is.finite(h) & h > 0
  if (is.null(fixed) && !any(use)) stop("no usable positive observed margins; supply a positive 'alpha'")
  if (!is.null(fixed)) return(list(alpha = as.numeric(fixed), usable = use, objective = NA_real_))
  x <- h / p; den <- sum(w[use] * x[use]^2); lam <- sum(w[use] * x[use] * obs[use]) / den
  if (!is.finite(lam) || lam <= 0) stop("observed margins do not identify a positive Logit price coefficient")
  list(alpha = 1 / lam, usable = use, objective = sum(w[use] * (obs[use] - x[use] * lam)^2))
}

.cf_ces_calibrate <- function(object, fixed = NULL) {
  obs <- object@diagnostics$observedMargins; w <- object@weights; p <- object@prices
  use <- is.finite(obs) & obs > 0 & is.finite(w) & w > 0 & is.finite(p) & p > 0
  if (is.null(fixed) && !any(use)) stop("no usable positive observed margins; supply a positive fixed 'gamma'")
  objective <- function(g) {
    if (!is.finite(g) || g <= 1) return(Inf)
    mm <- .cf_ces_margins(object@shares, object@firmOwnerPre, object@corePre,
                          object@conduct, g, rep(TRUE, length(p)))$margins
    if (!any(use)) return(0)
    sum(w[use] * (log(1 / obs[use]) - log(1 / mm[use]))^2)
  }
  if (!is.null(fixed)) return(list(gamma = as.numeric(fixed), usable = use, objective = objective(fixed)))
  lower <- as.numeric(object@control.slopes$lower %||% (1 + 1e-7))
  upper <- as.numeric(object@control.slopes$upper %||% 100)
  if (length(lower) != 1L || !is.finite(lower) || lower <= 1) lower <- 1 + 1e-7
  if (length(upper) != 1L || !is.finite(upper) || upper <= lower) upper <- 100
  opt <- stats::optimize(objective, c(lower, upper), tol = as.numeric(object@control.slopes$reltol %||% 1e-10))
  list(gamma = opt$minimum, usable = use, objective = opt$objective,
       lower = lower, upper = upper)
}

.cf_state <- function(object, preMerger, subset = NULL) {
  n <- length(object@shares)
  if (is.null(subset)) subset <- .coord_chain_subset(object, preMerger)
  subset <- .cf_subset(subset, n)
  state <- if (preMerger) {
    list(subset = subset, owner = object@firmOwnerPre, core = object@corePre,
         prices = object@pricePre, costs = object@mcPre)
  } else {
    list(subset = subset, owner = object@firmOwnerPost, core = object@corePost,
         prices = object@pricePost, costs = object@mcPost)
  }
  c(state, .cf_roles(state$owner, state$core, subset))
}

.cf_logit_root <- function(object, preMerger, subset, start = NULL) {
  st <- .cf_state(object, preMerger, subset); n <- length(object@shares); a <- abs(object@slopes$alpha)
  sigma <- if (isTRUE(object@output)) 1 else -1
  real <- .coordination_real_object(object)
  if (is.null(start)) start <- if (preMerger) object@priceStart else object@pricePost
  if (length(start) != n || any(!is.finite(start[subset])) ||
      (!real && any(start[subset] <= 0))) start <- object@prices
  start <- as.numeric(start[subset])
  if (!real) start <- pmax(start, .Machine$double.eps^0.25)
  groups <- .coord_firms(st$owner, subset)
  target <- function(p) {
    full <- rep(NA_real_, n); full[subset] <- p
    s <- .coord_logit_shares(object, full, subset)
    z <- .cf_logit_h(s, st$owner, st$core, object@conduct, subset, groups)
    st$costs[subset] + sigma * z$h[subset] / a
  }
  foc <- function(x) {
    p <- if (real) x else exp(x)
    tg <- try(target(p), silent = TRUE)
    if (inherits(tg, "try-error") || any(!is.finite(tg))) return(rep(1e6, length(p)))
    (p - tg) / pmax(abs(p), 1)
  }
  ctl <- object@control.equ; maxit <- as.integer(ctl$maxit %||% 500L); tol <- as.numeric(ctl$tol %||% 1e-11)
  if (!is.finite(maxit) || maxit < 20) maxit <- 500L; if (!is.finite(tol) || tol <= 0) tol <- 1e-11
  initial <- if (real) start else log(start)
  .coord_price_root(initial, foc, list(ftol = tol, xtol = tol, maxit = maxit),
                    ctl, "CoreFringe Logit", if (real) identity else exp)
}

.cf_logit_real_root <- function(object, preMerger, subset) {
  if (identical(object@conduct, "bertrand")) {
    st <- .cf_state(object, preMerger, subset)
    start <- as.numeric(st$costs) - 1 / abs(object@slopes$alpha)
    candidate <- object
    candidate@control.equ <- .coordination_set_price_domain(
      candidate@control.equ, "real")
    return(.cf_logit_root(candidate, preMerger, subset, start = start))
  }
  st <- .cf_state(object, preMerger, subset)
  z <- .coordination_logit_quantity_state(
    object, st$costs, st$owner, st$core, subset, game = "core_fringe"
  )
  p <- z$prices[subset]
  full <- st$prices
  full[subset] <- p
  tmp <- object
  if (!preMerger) tmp@subset <- subset
  if (!.coordination_real_object(tmp)) {
    tmp@control.equ <- .coordination_set_price_domain(
      tmp@control.equ, "real"
    )
  }
  if (preMerger) tmp@pricePre <- full else tmp@pricePost <- full
  dollar <- as.numeric(calcMargins(tmp, preMerger = preMerger, level = TRUE))
  price_foc <- p - st$costs[subset] + dollar[subset]
  if (any(!is.finite(price_foc)) || max(abs(price_foc)) > 2e-10) {
    stop("CoreFringe real Logit Cournot price FOC exceeds tolerance")
  }
  diag <- core_fringe_residuals(tmp, preMerger)
  if (!is.finite(diag$max) || diag$max > 2e-7) {
    stop("CoreFringe real Logit Cournot residual exceeds tolerance")
  }
  p
}

.cf_ces_root <- function(object, preMerger, subset, start = NULL) {
  st <- .cf_state(object, preMerger, subset); n <- length(object@shares); g <- object@slopes$gamma
  if (is.null(start)) start <- if (preMerger) object@priceStart else object@pricePost
  if (length(start) != n || any(!is.finite(start[subset])) || any(start[subset] <= 0)) start <- object@prices
  start <- pmax(as.numeric(start[subset]), .Machine$double.eps^0.25)
  groups <- .coord_firms(st$owner, subset)
  target <- function(p) {
    full <- rep(NA_real_, n); full[subset] <- p; d <- .ces_demand_from_prices(object, full, subset)
    m <- .cf_ces_margins(d$revenue, st$owner, st$core, object@conduct, g, subset, groups)$margins[subset]
    st$costs[subset] / pmax(1 - m, 1e-12)
  }
  foc <- function(x) {
    p <- exp(x)
    tg <- try(target(p), silent = TRUE)
    if (inherits(tg, "try-error") || any(!is.finite(tg)) || any(tg <= 0)) return(rep(1e6, length(p)))
    log(p / tg)
  }
  ctl <- object@control.equ; maxit <- as.integer(ctl$maxit %||% 500L); tol <- as.numeric(ctl$tol %||% 1e-11)
  if (!is.finite(maxit) || maxit < 20) maxit <- 500L; if (!is.finite(tol) || tol <= 0) tol <- 1e-11
  .coord_price_root(log(start), foc, list(ftol = tol, xtol = tol, maxit = maxit),
                    ctl, "CoreFringe CES", exp)
}

.cf_constructor <- function(kind, prices, shares, margins, ownerPre, ownerPost, corePre,
                             corePost, conduct, output, insideSize, normIndex, priceOutside,
                             mcDelta, subset, priceStart, labels, weights, alpha, gamma,
                             control.slopes, control.equ, ownerPostMissing, corePostMissing,
                             price_domain, dots, revenueRetentionPre,
                             revenueRetentionPost) {
  n <- length(prices); z <- .cf_validate_inputs(prices, shares, margins, n)
  prices <- z$prices; shares <- z$shares; margins <- z$margins
  price_domain <- .coordination_validate_price_domain(
    price_domain, kind, output, conduct
  )
  if (length(dots)) stop("unsupported core-fringe arguments: ", paste(names(dots), collapse = ", "))
  .cf_stop_matrix(control.slopes, "control.slopes")
  .cf_stop_matrix(control.equ, "control.equ")
  control.equ <- .coordination_set_price_domain(control.equ, price_domain)
  if (length(normIndex) != 1L || !is.na(normIndex)) stop("core-fringe requires normIndex=NA and an explicit outside good")
  if (!is.finite(insideSize) || length(insideSize) != 1L || insideSize <= 0) stop("insideSize must be positive")
  ownerPre <- .cf_ids(ownerPre, "ownerPre", n); ownerPost <- .cf_ids(ownerPost, "ownerPost", n)
  corePre <- .cf_ids(corePre, "corePre")
  if (any(!corePre %in% unique(ownerPre))) stop("corePre contains an unknown firm ID")
  if (corePostMissing || is.null(corePost)) {
    if (ownerPostMissing || identical(ownerPost, ownerPre)) corePost <- corePre
    else stop("corePost must be supplied when ownerPost changes the ownership partition")
  } else corePost <- .cf_ids(corePost, "corePost")
  if (any(!corePost %in% unique(ownerPost))) stop("corePost contains an unknown firm ID")
  subset <- .cf_subset(subset, n); mcDelta <- as.numeric(mcDelta)
  if (length(mcDelta) != n || any(!is.finite(mcDelta))) stop("mcDelta must be a finite vector matching prices")
  priceStart <- as.numeric(priceStart)
  if (length(priceStart) != n || any(!is.finite(priceStart)) || any(priceStart <= 0)) stop("priceStart must be finite and positive")
  labels <- as.character(labels); if (length(labels) != n) stop("labels must have one value per product")
  weights <- as.numeric(weights)
  if (length(weights) != n || any(!is.finite(weights)) || any(weights < 0)) stop("weights must be finite and non-negative")
  if (kind == "logit") {
    if (length(priceOutside) != 1L || !is.finite(priceOutside) || priceOutside < 0) stop("priceOutside must be finite and non-negative")
    if (!is.null(gamma)) stop("'gamma' is only supported for demand='ces'")
    if (!is.null(alpha) && (length(alpha) != 1L || !is.finite(alpha) || alpha <= 0)) stop("'alpha' must be positive")
    parentMargins <- if (all(is.na(margins))) {
      .cf_logit_margins(shares, ownerPre, corePre, conduct, rep(TRUE, n), prices,
                        if (is.null(alpha)) 1 else alpha)
    } else margins
    result <- suppressWarnings(new("CoreFringeLogit", prices = prices, shares = shares, margins = parentMargins,
      diversion = matrix(NA_real_, n, n), normIndex = NA_real_, ownerPre = .cf_owner_matrix(ownerPre), ownerPost = .cf_owner_matrix(ownerPost),
      insideSize = insideSize, output = isTRUE(output), mcDelta = mcDelta, subset = subset, weights = weights,
      priceOutside = priceOutside, priceStart = priceStart, shareInside = sum(shares), mktSize = insideSize / sum(shares), labels = labels,
      conduct = conduct, corePre = corePre, corePost = corePost, firmOwnerPre = ownerPre, firmOwnerPost = ownerPost,
      diagnostics = list(observedMargins = margins, price_domain = price_domain),
      alphaFixed = if (is.null(alpha)) NA_real_ else as.numeric(alpha)))
    if (length(control.slopes)) result@control.slopes <- control.slopes
    if (length(control.equ)) result@control.equ <- control.equ
    result <- antitrust::setRetention(result, revenueRetentionPre, revenueRetentionPost)
    result <- calcSlopes(result); a <- result@diagnostics$demandparam
    hp <- .cf_logit_h(shares, ownerPre, corePre, conduct, rep(TRUE, n))$h
    result@mcPre <- if (isTRUE(output)) prices * (1 - result@diagnostics$impliedMargins) else prices + hp / a
    if (any(!is.finite(result@mcPre))) stop("baseline marginal costs are not finite")
    result@mcPost <- result@mcPre * (1 + mcDelta)
    if (any(!is.finite(result@mcPost[subset]) | result@mcPost[subset] <= 0)) stop("post marginal costs must be finite and positive on active products")
    return(.cf_finish_fit(result, "CoreFringe Logit"))
  }
  if (!isTRUE(output)) stop("CoreFringeCES currently supports output markets only")
  if (!is.null(alpha)) stop("'alpha' is only supported for demand='logit'")
  if (length(priceOutside) != 1L || !is.finite(priceOutside) || priceOutside <= 0) stop("CoreFringe CES requires a positive priceOutside")
  if (is.null(gamma) && all(is.na(margins))) stop("all margins are missing; supply a positive fixed 'gamma'")
  if (!is.null(gamma) && (length(gamma) != 1L || !is.finite(gamma) || gamma <= 1)) stop("'gamma' must be greater than one")
  result <- suppressWarnings(new("CoreFringeCES", prices = prices, shares = shares, margins = if (all(is.na(margins))) rep(.5, n) else margins,
    diversion = matrix(NA_real_, n, n), normIndex = NA_real_, ownerPre = .cf_owner_matrix(ownerPre), ownerPost = .cf_owner_matrix(ownerPost), insideSize = insideSize,
    output = TRUE, mcDelta = mcDelta, subset = subset, weights = weights, priceOutside = priceOutside, priceStart = priceStart,
    shareInside = sum(shares), mktSize = insideSize / sum(shares), labels = labels, conduct = conduct, corePre = corePre, corePost = corePost,
    firmOwnerPre = ownerPre, firmOwnerPost = ownerPost,
    diagnostics = list(observedMargins = margins, price_domain = price_domain),
    gammaFixed = if (is.null(gamma)) NA_real_ else as.numeric(gamma)))
  if (length(control.slopes)) result@control.slopes <- control.slopes
  if (length(control.equ)) result@control.equ <- control.equ
  result <- antitrust::setRetention(result, revenueRetentionPre, revenueRetentionPost)
  result <- calcSlopes(result); g <- result@diagnostics$demandparam; mm <- result@diagnostics$impliedMargins
  result@mcPre <- prices * (1 - mm)
  if (any(!is.finite(result@mcPre) | result@mcPre <= 0)) stop("baseline CES marginal costs must be finite and positive")
  result@mcPost <- result@mcPre * (1 + mcDelta)
  if (any(!is.finite(result@mcPost[subset]) | result@mcPost[subset] <= 0)) stop("post marginal costs must be finite and positive on active products")
  .cf_finish_fit(result, "CoreFringe CES")
}

.cf_finish_fit <- function(result, model) {
  result <- .coord_fit_prices(result, model)
  result@diagnostics$counterfactual <- core_fringe_residuals(result, FALSE)
  result@diagnostics$baseline <- core_fringe_residuals(result, TRUE)
  result@diagnostics$maxCoreFOCResidual <- result@diagnostics$baseline$maxCoreFOCResidual
  result@diagnostics$maxFringeFOCResidual <- result@diagnostics$baseline$maxFringeFOCResidual
  result@diagnostics$maxCoreFOCResidualPre <- result@diagnostics$baseline$maxCoreFOCResidual
  result@diagnostics$maxFringeFOCResidualPre <- result@diagnostics$baseline$maxFringeFOCResidual
  result@diagnostics$residualsPre <- result@diagnostics$baseline
  result@diagnostics$residualsPost <- result@diagnostics$counterfactual
  result@diagnostics$activeRoles <- result@diagnostics$baseline$activeRoles
  result@diagnostics$rolesPre <- result@diagnostics$baseline$activeRoles
  result@diagnostics$rolesPost <- result@diagnostics$counterfactual$activeRoles
  result@diagnostics$maxCoreFOCResiduals <- c(pre = result@diagnostics$baseline$maxCoreFOCResidual,
                                              post = result@diagnostics$counterfactual$maxCoreFOCResidual)
  result@diagnostics$maxFringeFOCResiduals <- c(pre = result@diagnostics$baseline$maxFringeFOCResidual,
                                                post = result@diagnostics$counterfactual$maxFringeFOCResidual)
  result
}

#' @noRd
#' @export
core_fringe <- function(prices, shares, margins = rep(NA_real_, length(prices)), ownerPre,
                        ownerPost = ownerPre, corePre = character(), corePost = NULL,
                        demand = c("logit", "ces"), conduct = c("bertrand", "cournot"), output = TRUE,
                        insideSize = 1, normIndex = NA, priceOutside = NULL,
                        mcDelta = rep(0, length(prices)), subset = rep(TRUE, length(prices)),
                        priceStart = prices, labels = paste0("Prod", seq_along(prices)),
                        weights = rep(1, length(prices)), alpha = NULL, gamma = NULL,
                        control.slopes = list(), control.equ = list(),
                        price_domain = NULL,
                        revenueRetentionPre = rep(1, length(prices)),
                        revenueRetentionPost = revenueRetentionPre, ...) {
  demand <- match.arg(demand)
  conduct <- match.arg(conduct)
  ownerPostMissing <- missing(ownerPost)
  corePostMissing <- missing(corePost)
  if (!is.logical(output) || length(output) != 1L || is.na(output)) stop("'output' must be one logical value")
  if (is.null(priceOutside)) priceOutside <- if (demand == "ces") 1 else 0
  .cf_constructor(demand, prices, shares, margins, ownerPre, ownerPost, corePre, corePost, conduct, output,
                  insideSize, normIndex, priceOutside, mcDelta, subset, priceStart, labels, weights, alpha, gamma,
                  control.slopes, control.equ, ownerPostMissing, corePostMissing,
                  price_domain, list(...),
                  revenueRetentionPre, revenueRetentionPost)
}

setMethod("calcSlopes", "CoreFringeLogit", function(object, ...) {
  if (.coord_mixed_retention(object, TRUE)) return(.coord_retained_slopes(object))
  h <- .cf_logit_h(object@shares, object@firmOwnerPre, object@corePre, object@conduct, rep(TRUE, length(object@shares)))$h
  fit <- .cf_logit_calibrate(object, h, if (is.finite(object@alphaFixed)) object@alphaFixed else NULL)
  a <- fit$alpha
  beta <- if (isTRUE(object@output)) -a else a
  meanval <- log(object@shares / (1 - sum(object@shares))) - beta * (object@prices - object@priceOutside)
  object@slopes <- list(alpha = beta, meanval = setNames(meanval, object@labels))
  object@mktSize <- object@insideSize / sum(object@shares)
  implied <- h / (a * object@prices)
  object@diagnostics <- modifyList(object@diagnostics, list(
    demandparam = a, alpha = a, beta = beta, impliedMargins = implied,
    residuals = object@diagnostics$observedMargins - implied,
    usable = fit$usable, calibration = fit, fixedAlpha = is.finite(object@alphaFixed)))
  object
})

setMethod("calcSlopes", "CoreFringeCES", function(object, ...) {
  if (.coord_mixed_retention(object, TRUE)) return(.coord_retained_slopes(object))
  fit <- .cf_ces_calibrate(object, if (is.finite(object@gammaFixed)) object@gammaFixed else NULL)
  g <- fit$gamma
  r0 <- 1 - sum(object@shares)
  A <- (object@shares / r0) * (object@prices / object@priceOutside)^(g - 1)
  object@slopes <- list(alpha = 1 / sum(object@shares) - 1, gamma = g,
                        meanval = setNames(A, object@labels))
  object@mktSize <- object@insideSize / sum(object@shares)
  implied <- .cf_ces_margins(object@shares, object@firmOwnerPre, object@corePre,
                             object@conduct, g, rep(TRUE, length(object@shares)))$margins
  object@diagnostics <- modifyList(object@diagnostics, list(
    demandparam = g, gamma = g, impliedMargins = implied,
    residuals = object@diagnostics$observedMargins - implied,
    usable = fit$usable, calibration = fit, fixedGamma = is.finite(object@gammaFixed)))
  object
})

.cf_costs <- function(object, preMerger = TRUE) {
  costs <- if (preMerger) object@mcPre else object@mcPost
  if (!length(costs)) stop("CoreFringe marginal costs are not initialized")
  setNames(costs, object@labels)
}
setMethod("calcMC", "CoreFringeLogit", .cf_costs)
setMethod("calcMC", "CoreFringeCES", .cf_costs)

setMethod("calcMargins", "CoreFringeLogit", function(object, preMerger = TRUE, level = FALSE) {
  if (.coord_mixed_retention(object, preMerger)) return(.coord_retained_margins(object, preMerger, level))
  st <- .cf_state(object, preMerger)
  d <- .coord_logit_shares(object, st$prices, st$subset)
  a <- abs(object@slopes$alpha)
  h <- .cf_logit_h(d, st$owner, st$core, object@conduct, st$subset)$h
  dollar <- h / a
  .coord_logit_margins(object, st, dollar, level)
})
setMethod("calcMargins", "CoreFringeCES", function(object, preMerger = TRUE, level = FALSE) {
  if (.coord_mixed_retention(object, preMerger)) return(.coord_retained_margins(object, preMerger, level))
  st <- .cf_state(object, preMerger)
  d <- .ces_demand_from_prices(object, st$prices, st$subset)
  out <- .cf_ces_margins(d$revenue, st$owner, st$core, object@conduct, object@slopes$gamma, st$subset)$margins
  out[!st$subset] <- NA_real_
  if (level) out <- out * st$prices
  names(out) <- object@labels
  out
})

setMethod("calcShares", "CoreFringeLogit", function(object, preMerger = TRUE,
                                                    revenue = FALSE, ...) {
  if (isTRUE(revenue)) {
    st <- .cf_state(object, preMerger)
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

setMethod("calcPrices", "CoreFringeLogit", function(object, preMerger = TRUE, isMax = FALSE, subset, ...) {
  if (isTRUE(isMax)) stop("isMax = TRUE is not implemented for CoreFringeLogit")
  if (missing(subset)) subset <- .coord_chain_subset(object, preMerger)
  subset <- .cf_subset(subset, length(object@shares))
  if (.coord_mixed_retention(object, preMerger, subset)) {
    out <- rep(NA_real_, length(subset)); out[subset] <- .coord_retained_root(object, preMerger, subset)
    names(out) <- object@labels; return(out)
  }
  if (.coordination_real_object(object)) {
    p <- .cf_logit_real_root(object, preMerger, subset)
  } else {
    positive <- try(.cf_logit_root(object, preMerger, subset), silent = TRUE)
    if (inherits(positive, "try-error") && !isTRUE(object@output)) {
      real <- try(.cf_logit_real_root(object, preMerger, subset), silent = TRUE)
      .coordination_rethrow_or_classify(
        positive, real, object, preMerger, which(subset)
      )
    }
    if (inherits(positive, "try-error")) {
      .coordination_stop_try_error(positive)
    }
    p <- positive
  }
  out <- rep(NA_real_, length(object@shares)); out[subset] <- p
  if (preMerger && all(.coord_chain_subset(object, TRUE))) out[!subset] <- object@prices[!subset]
  names(out) <- object@labels
  out
})
setMethod("calcPrices", "CoreFringeCES", function(object, preMerger = TRUE, isMax = FALSE, subset, ...) {
  if (isTRUE(isMax)) stop("isMax = TRUE is not implemented for CoreFringeCES")
  if (missing(subset)) subset <- .coord_chain_subset(object, preMerger)
  subset <- .cf_subset(subset, length(object@shares))
  if (.coord_mixed_retention(object, preMerger, subset)) {
    out <- rep(NA_real_, length(subset)); out[subset] <- .coord_retained_root(object, preMerger, subset)
    names(out) <- object@labels; return(out)
  }
  p <- .cf_ces_root(object, preMerger, subset)
  out <- rep(NA_real_, length(object@shares))
  out[subset] <- p
  if (preMerger && all(.coord_chain_subset(object, TRUE))) out[!subset] <- object@prices[!subset]
  names(out) <- object@labels
  out
})

# Simultaneous role FOC diagnostics.  The raw Logit derivatives are retained
# for Bertrand/Cournot, while CES reports the equivalent Lerner FOC wedge.
#' @noRd
#' @export
core_fringe_residuals <- function(object, preMerger = TRUE, prices = NULL) {
  if (!methods::is(object, "CoreFringeLogit") && !methods::is(object, "CoreFringeCES")) stop("object must be a CoreFringeLogit or CoreFringeCES")
  st <- .cf_state(object, preMerger); n <- length(object@shares)
  allowReal <- methods::is(object, "CoreFringeLogit") &&
    .coordination_real_object(object)
  if (!is.null(prices)) {
    p <- as.numeric(prices)
    if (length(p) == n) p <- p[st$subset]
    bad <- length(p) != sum(st$subset) || any(!is.finite(p)) ||
      (!allowReal && any(p <= 0))
    if (bad) stop(if (allowReal) {
      "prices must be finite and have full or active-product length"
    } else {
      "prices must be positive and have full or active-product length"
    })
    full <- st$prices; full[st$subset] <- p
  } else full <- st$prices
  if (.coord_mixed_retention(object, preMerger, st$subset)) {
    tmp <- object
    if (preMerger) tmp@pricePre <- full else tmp@pricePost <- full
    raw <- full - st$costs - .coord_retained_margins(tmp, preMerger, TRUE)
    core <- raw[st$coreProducts]; fringe <- raw[st$fringeProducts]; all <- raw[st$subset]
    nr <- all / pmax(abs(full[st$subset]), 1)
    return(list(core = core, fringe = fringe, all = all,
      maxCore = max(c(0, abs(core))), maxFringe = max(c(0, abs(fringe))),
      max = max(abs(all)), maxCoreFOCResidual = max(c(0, abs(core))),
      maxFringeFOCResidual = max(c(0, abs(fringe))), normalizedAll = nr,
      maxNormalized = max(abs(nr)), coreProducts = st$coreProducts,
      fringeProducts = st$fringeProducts,
      activeRoles = .cf_roles(st$owner, st$core, st$subset), status = "evaluated"))
  }
  if (methods::is(object, "CoreFringeLogit")) {
    s <- .coord_logit_shares(object, full, st$subset)
    z <- .cf_logit_h(s, st$owner, st$core, object@conduct, st$subset)
    a <- abs(object@slopes$alpha)
    sig <- if (isTRUE(object@output)) 1 else -1
    mu <- full - st$costs
    raw <- rep(NA_real_, n)
    if (object@conduct == "bertrand") for (f in unique(st$owner[st$subset])) {
      ix <- which(st$subset & st$owner == f)
      if (f %in% st$core) {
        H <- sum(mu[ix] * s[ix])
        raw[ix] <- sig * object@mktSize * s[ix] *
          (1 + (if (isTRUE(object@output)) -a else a) * (mu[ix] - H))
      } else {
        ## Fringe products are atomistic MonCom firms, including when an ID
        ## happens to label more than one such product.
        raw[ix] <- sig * (mu[ix] - sig * z$h[ix] / a)
      }
    } else raw[st$subset] <- sig * (mu[st$subset] - sig * z$h[st$subset] / a)
  } else {
    d <- .ces_demand_from_prices(object, full, st$subset)
    z <- .cf_ces_margins(d$revenue, st$owner, st$core, object@conduct, object@slopes$gamma, st$subset)
    raw <- full - st$costs - full * z$margins
  }
  core <- raw[st$coreProducts]; fringe <- raw[st$fringeProducts]; all <- raw[which(st$subset)]
  names(core) <- object@labels[st$coreProducts]; names(fringe) <- object@labels[st$fringeProducts]
  names(all) <- object@labels[which(st$subset)]
  scale <- if (allowReal) {
    pmax(abs(full[st$subset]), 1)
  } else {
    pmax(abs(full[st$subset]), .Machine$double.xmin)
  }
  nr <- all / scale
  list(core = core, fringe = fringe, all = all,
       maxCore = if (length(core)) max(abs(core), na.rm = TRUE) else 0,
       maxFringe = if (length(fringe)) max(abs(fringe), na.rm = TRUE) else 0,
       max = if (length(all)) max(abs(all), na.rm = TRUE) else 0,
       maxCoreFOCResidual = if (length(core)) max(abs(core), na.rm = TRUE) else 0,
       maxFringeFOCResidual = if (length(fringe)) max(abs(fringe), na.rm = TRUE) else 0,
       normalizedAll = nr, maxNormalized = if (length(nr)) max(abs(nr), na.rm = TRUE) else 0,
       coreProducts = st$coreProducts, fringeProducts = st$fringeProducts,
       activeRoles = .cf_roles(st$owner, st$core, st$subset), status = "evaluated")
}

#' @noRd
#' @export
core_fringe_simulate <- function(object, ownerPost = object@firmOwnerPost, corePost = NULL,
                                  mcDelta = object@mcDelta, subset = object@subset,
                                  revenueRetentionPost = antitrust::getRetention(object, FALSE), ...) {
  object <- antitrust::setRetention(object, retentionPost = revenueRetentionPost)
  if (!methods::is(object, "CoreFringeLogit") && !methods::is(object, "CoreFringeCES")) stop("object must be a CoreFringeLogit or CoreFringeCES")
  if (length(list(...))) stop("unsupported core-fringe simulation arguments: ", paste(names(list(...)), collapse = ", "))
  if (!is.null(names(ownerPost))) {
    ownerPost <- .coord_ownership(ownerPost, object@labels, .coord_chain_subset(object, TRUE),
                                 object@firmOwnerPost)
  }
  n <- length(object@shares)
  ownerSame <- identical(as.character(ownerPost), object@firmOwnerPost)
  ownerPost <- .cf_ids(ownerPost, "ownerPost", n)
  if (is.null(corePost)) {
    if (!ownerSame) stop("corePost must be supplied when ownerPost changes the ownership partition")
    corePost <- object@corePost
  } else corePost <- .cf_ids(corePost, "corePost")
  if (any(!corePost %in% unique(ownerPost))) stop("corePost contains an unknown firm ID")
  subset <- .cf_subset(subset, n)
  mcDelta <- as.numeric(mcDelta)
  if (length(mcDelta) != n || any(!is.finite(mcDelta))) stop("mcDelta must be a finite vector matching prices")
  out <- object
  out@firmOwnerPost <- ownerPost
  out@corePost <- corePost
  out@ownerPost <- .cf_owner_matrix(ownerPost)
  out@subset <- subset
  out@mcDelta <- mcDelta
  out@mcPost <- object@mcPre * (1 + mcDelta)
  if (any(!is.finite(out@mcPost[subset]) | out@mcPost[subset] <= 0)) stop("post marginal costs must be finite and positive on active products")
  out@pricePost <- calcPrices(out, FALSE, subset = subset)
  d <- out@diagnostics
  d$ownerPost <- ownerPost
  d$corePost <- corePost
  d$mcDelta <- mcDelta
  d$subset <- subset
  d$solverStatus$post <- "converged"
  d$counterfactual <- core_fringe_residuals(out, FALSE)
  d$residualsPost <- d$counterfactual
  d$impliedMarginsPost <- calcMargins(out, FALSE)
  d$rolesPost <- d$activeRoles <- d$counterfactual$activeRoles
  d$maxCoreFOCResidualPost <- d$counterfactual$maxCoreFOCResidual
  d$maxFringeFOCResidualPost <- d$counterfactual$maxFringeFOCResidual
  d$maxCoreFOCResiduals <- c(pre = d$maxCoreFOCResidualPre, post = d$maxCoreFOCResidualPost)
  d$maxFringeFOCResiduals <- c(pre = d$maxFringeFOCResidualPre, post = d$maxFringeFOCResidualPost)
  out@diagnostics <- d
  out
}
