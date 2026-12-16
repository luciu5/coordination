#' Firm-level noncooperative Stackelberg games
#'
#' The common \code{stackelberg()} API supports output-market Logit and CES
#' demand, Bertrand or Cournot conduct, explicit firm ownership, and separate
#' leader sets before and after an intervention.  The classes extend the
#' corresponding \code{antitrust} demand classes.
#'
#' @seealso Compare leader assignments under \dQuote{Does it matter who leads?} in \code{vignette("role-games", package = "coordination")}.
#' @name StackelbergLogit
#' @details The follower response matrix has follower-product rows and
#' leader-product columns. For follower first-order conditions F = 0 it equals
#' minus the inverse follower-action Jacobian times the leader-action Jacobian.
#' Actions are prices under Bertrand and quantities under Cournot.
#' @rdname StackelbergLogit
#' @aliases StackelbergLogit-class StackelbergCES-class
#' @exportClass StackelbergLogit
setClass(
  Class = "StackelbergLogit",
  contains = "Logit",
  representation = representation(
    conduct = "character",
    leadersPre = "character",
    leadersPost = "character",
    firmOwnerPre = "character",
    firmOwnerPost = "character",
    diagnostics = "list",
    alphaFixed = "numeric"
  ),
  prototype = prototype(
    conduct = "bertrand",
    leadersPre = character(),
    leadersPost = character(),
    firmOwnerPre = character(),
    firmOwnerPost = character(),
    diagnostics = list(),
    alphaFixed = NA_real_
  ),
  validity = function(object) {
    n <- length(object@shares)
    if (length(object@conduct) != 1L || !object@conduct %in% c("bertrand", "cournot")) {
      return("'conduct' must be 'bertrand' or 'cournot'")
    }
    if (length(object@firmOwnerPre) != n || length(object@firmOwnerPost) != n) {
      return("'firmOwnerPre' and 'firmOwnerPost' must have one ID per product")
    }
    if (anyNA(object@firmOwnerPre) || anyNA(object@firmOwnerPost) ||
        any(!nzchar(object@firmOwnerPre)) || any(!nzchar(object@firmOwnerPost))) {
      return("firm ownership IDs must be non-missing and non-empty")
    }
    if (any(!object@leadersPre %in% unique(object@firmOwnerPre)) ||
        any(!object@leadersPost %in% unique(object@firmOwnerPost))) {
      return("leader IDs must occur in the corresponding firm ownership vector")
    }
    ## During construction an uncensored object carries NA here until
    ## calcSlopes calibrates alpha.  Publicly returned objects always have a
    ## finite positive demand parameter.
    if (length(object@alphaFixed) != 1L ||
        (!is.na(object@alphaFixed) &&
         (!is.finite(object@alphaFixed) || object@alphaFixed <= 0))) {
      return("'alphaFixed' must be a positive scalar or NA before calibration")
    }
    TRUE
  }
)

#' @rdname StackelbergLogit
#' @exportClass StackelbergCES
setClass(
  Class = "StackelbergCES",
  contains = "CES",
  representation = representation(
    conduct = "character",
    leadersPre = "character",
    leadersPost = "character",
    firmOwnerPre = "character",
    firmOwnerPost = "character",
    diagnostics = "list",
    gammaFixed = "numeric"
  ),
  prototype = prototype(
    conduct = "bertrand",
    leadersPre = character(),
    leadersPost = character(),
    firmOwnerPre = character(),
    firmOwnerPost = character(),
    diagnostics = list(),
    gammaFixed = NA_real_
  ),
  validity = function(object) {
    n <- length(object@shares)
    if (length(object@conduct) != 1L || !object@conduct %in% c("bertrand", "cournot")) {
      return("'conduct' must be 'bertrand' or 'cournot'")
    }
    if (!isTRUE(object@output)) return("StackelbergCES currently supports output markets only")
    if (length(object@firmOwnerPre) != n || length(object@firmOwnerPost) != n) {
      return("'firmOwnerPre' and 'firmOwnerPost' must have one ID per product")
    }
    if (anyNA(object@firmOwnerPre) || anyNA(object@firmOwnerPost) ||
        any(!nzchar(object@firmOwnerPre)) || any(!nzchar(object@firmOwnerPost))) {
      return("firm ownership IDs must be non-missing and non-empty")
    }
    if (any(!object@leadersPre %in% unique(object@firmOwnerPre)) ||
        any(!object@leadersPost %in% unique(object@firmOwnerPost))) {
      return("leader IDs must occur in the corresponding firm ownership vector")
    }
    if (length(object@gammaFixed) != 1L ||
        (!is.na(object@gammaFixed) &&
         (!is.finite(object@gammaFixed) || object@gammaFixed <= 1))) {
      return("'gammaFixed' must be greater than one or NA before calibration")
    }
    if (length(object@priceOutside) != 1L || !is.finite(object@priceOutside) ||
        object@priceOutside <= 0) return("priceOutside must be positive for StackelbergCES")
    TRUE
  }
)

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x[[1L]]

.sk_stop_matrix <- function(x, name) {
  if (is.matrix(x) || is.array(x)) {
    stop("'", name, "' matrix controls are unsupported; supply a named list of scalar controls")
  }
}

.sk_ids <- function(x, name, n = NULL) {
  if (is.null(x)) return(character())
  if (is.matrix(x) || is.array(x)) {
    stop("'", name, "' must be a firm-ID vector; partial-control matrices are unsupported")
  }
  if (!is.atomic(x) || is.list(x) || (length(x) && anyNA(x))) {
    stop("'", name, "' must be a non-missing firm-ID vector")
  }
  if (!is.null(n) && length(x) != n) stop("'", name, "' must have length ", n)
  as.character(x)
}

.sk_owner_matrix <- function(ids) {
  out <- outer(ids, ids, FUN = "==") * 1
  dimnames(out) <- list(ids, ids)
  out
}

.sk_active <- function(object, preMerger, subset) {
  n <- length(object@shares)
  if (missing(subset) || is.null(subset)) {
    subset <- .coord_chain_subset(object, preMerger)
  }
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset)) {
    stop("'subset' must be a logical vector with at least one active product")
  }
  if (preMerger && !identical(unname(subset), unname(.coord_chain_subset(object, TRUE)))) {
    stop("partial pre-merger subsets are unsupported; use subset only for the post state")
  }
  subset
}

.sk_state <- function(object, preMerger = TRUE, subset) {
  subset <- .sk_active(object, preMerger, subset)
  if (preMerger) {
    owner <- object@firmOwnerPre
    leaders <- object@leadersPre
    prices <- object@pricePre
    if (length(prices) != length(owner)) prices <- object@prices
    costs <- object@mcPre
  } else {
    owner <- object@firmOwnerPost
    leaders <- object@leadersPost
    prices <- object@pricePost
    if (length(prices) != length(owner)) prices <- object@prices
    costs <- object@mcPost
  }
  if (length(prices) != length(owner)) stop("equilibrium prices are not initialized")
  list(subset = subset, owner = owner, leaders = leaders, prices = prices,
       costs = costs)
}

.sk_observed <- function(object) {
  z <- object@diagnostics$observedMargins
  if (is.null(z)) object@margins else z
}

#' Construct a firm-level noncooperative Stackelberg Logit or CES model.
#'
#' `stackelberg()` is intentionally a namespaced coordination constructor;
#' antitrust's legacy linear/log-linear `stackelberg()` remains unchanged.
#' @rdname StackelbergLogit
#' @param prices Positive observed product prices.
#' @param revenueRetentionPre,revenueRetentionPost Positive finite product
#'   revenue-retention fractions. Effective costs are physical costs divided
#'   by retention; changing retention weights does not itself change costs.
#' @param shares Unconditional product shares: quantity shares for Logit and
#'   revenue shares for CES.  Their sum must be below one.
#' @param margins Optional positive observed proportional margins.  Missing
#'   moments are omitted from calibration.
#' @param ownerPre,ownerPost Firm ID vectors assigning every product to one
#'   firm before and after the intervention.
#' @param leadersPre,leadersPost Firm IDs that choose at the first stage.
#'   Changed post ownership requires explicit \code{leadersPost}.
#' @param demand Either \code{"logit"} or \code{"ces"}.
#' @param conduct Either \code{"bertrand"} or \code{"cournot"}.
#' @param output Logical; CES currently supports output markets only.
#' @param insideSize Inside quantity for Logit and inside expenditure for CES.
#' @param normIndex Use \code{NA} to retain an explicit outside good.
#' @param priceOutside Positive fixed outside price for CES; nonnegative for
#'   Logit.
#' @param mcDelta Proportional marginal-cost changes in the post state.
#' @param subset Logical vector of active post products.
#' @param priceStart Positive starting prices for equilibrium solvers.
#' @param labels Product labels.
#' @param weights Nonnegative calibration weights.
#' @param alpha Positive magnitude. A signed output slope of -1.5 requires 1.5 here.
#' @param gamma Optional CES elasticity, which must exceed one.
#' @param price_domain Input Logit Bertrand and Cournot default to finite real counterfactual rates.
#'   Set \code{price_domain = "positive"} to require positive rates.
#'   Output markets and CES use the positive domain.
#' @param control.slopes,control.equ Named calibration and equilibrium solver
#'   controls. Set \code{control.equ$implicitCheck = FALSE} to skip the
#'   optional nested implicit equilibrium diagnostic while retaining all
#'   analytic and baseline reproduction checks. Use
#'   \code{checkEquilibrium(object, level = "full")} to run independent
#'   price and follower-response comparisons on demand.
#' @param ... Reserved arguments; unsupported demand controls are rejected.
#' @export
stackelberg <- function(prices, shares, margins = rep(NA_real_, length(prices)),
                        ownerPre, ownerPost = ownerPre, leadersPre,
                        leadersPost = NULL, demand = c("logit", "ces"),
                        conduct = c("bertrand", "cournot"), output = TRUE,
                        insideSize = 1, normIndex = NA, priceOutside = 0,
                        mcDelta = rep(0, length(prices)),
                        subset = rep(TRUE, length(prices)), priceStart = prices,
                        labels = paste0("Prod", seq_along(prices)),
                        weights = rep(1, length(prices)), alpha = NULL,
                        gamma = NULL, control.slopes = list(),
                        control.equ = list(),
                        price_domain = NULL,
                        revenueRetentionPre = rep(1, length(prices)),
                        revenueRetentionPost = revenueRetentionPre, ...) {
  dots <- list(...)
  if (length(dots)) stop("unsupported Stackelberg arguments: ", paste(names(dots), collapse = ", "))
  ownerPostWasMissing <- missing(ownerPost)
  priceOutsideWasMissing <- missing(priceOutside)
  demand <- match.arg(demand)
  conduct <- match.arg(conduct)
  price_domain <- .coordination_validate_price_domain(
    price_domain, demand, output, conduct
  )
  if (!is.logical(output) || length(output) != 1L || is.na(output)) {
    stop("'output' must be one logical value")
  }
  .sk_stop_matrix(control.slopes, "control.slopes")
  .sk_stop_matrix(control.equ, "control.equ")
  ces <- demand == "ces"
  if (ces) {
    if (priceOutsideWasMissing) priceOutside <- 1
    if (!output) stop("StackelbergCES currently supports output markets only")
    if (!is.null(alpha)) stop("'alpha' is only supported for demand='logit'; supply 'gamma' for CES")
  } else {
    control.equ <- .coordination_set_price_domain(control.equ, price_domain)
  }
  n <- length(prices)
  prices <- as.numeric(prices); shares <- as.numeric(shares)
  margins <- as.numeric(margins)
  if (length(prices) != n || length(shares) != n || length(margins) != n) {
    stop("prices, shares, and margins must have the same length")
  }
  if (any(!is.finite(prices)) || any(prices <= 0)) stop("prices must be finite and positive")
  if (any(!is.finite(shares)) || any(shares <= 0) || sum(shares) >= 1) {
    if (ces) stop("CES shares must be positive unconditional revenue shares summing to less than one")
    stop("shares must be positive unconditional shares summing to less than one")
  }
  if (length(normIndex) != 1L || !is.na(normIndex)) {
    if (ces) stop("Stackelberg CES requires normIndex=NA and an explicit outside good")
    stop("Stackelberg Logit requires an explicit outside good and normIndex=NA")
  }
  if (ces && (length(priceOutside) != 1L || !is.finite(priceOutside) || priceOutside <= 0)) {
    stop("Stackelberg CES requires a positive priceOutside")
  }
  if (length(priceOutside) != 1L || !is.finite(priceOutside) || priceOutside < 0) {
    stop("'priceOutside' must be one finite non-negative value")
  }
  ownerPre <- .sk_ids(ownerPre, "ownerPre", n)
  ownerPost <- .sk_ids(ownerPost, "ownerPost", n)
  leadersPre <- .sk_ids(leadersPre, "leadersPre")
  if (any(!leadersPre %in% unique(ownerPre))) stop("leadersPre contains an unknown firm ID")
  if (is.null(leadersPost)) {
    if (!ownerPostWasMissing && !identical(ownerPost, ownerPre)) {
      stop("leadersPost must be supplied when ownerPost changes the ownership partition")
    }
    leadersPost <- leadersPre
  } else {
    leadersPost <- .sk_ids(leadersPost, "leadersPost")
  }
  if (any(!leadersPost %in% unique(ownerPost))) stop("leadersPost contains an unknown firm ID")
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset)) stop("subset must be a logical vector with at least one TRUE and no NA values")
  mcDelta <- as.numeric(mcDelta)
  if (length(mcDelta) != n || any(!is.finite(mcDelta))) stop("mcDelta must be a finite vector matching prices")
  priceStart <- as.numeric(priceStart)
  if (length(priceStart) != n || any(!is.finite(priceStart)) || any(priceStart <= 0)) stop("priceStart must be finite and positive")
  labels <- as.character(labels)
  if (length(labels) != n) stop("labels must have one value per product")
  weights <- as.numeric(weights)
  if (length(weights) != n || any(!is.finite(weights)) || any(weights < 0)) stop("weights must be finite and non-negative")
  if (!is.finite(insideSize) || length(insideSize) != 1L || insideSize <= 0) stop("insideSize must be positive")

  # Parent classes require margins even for a fixed demand parameter. Keep
  # the actual observations separately for calibration and diagnostics.
  allMissing <- all(is.na(margins))
  if (ces) {
    model <- "StackelbergCES"
    if (!is.null(gamma) && (length(gamma) != 1L || !is.finite(gamma) || gamma <= 1))
      stop("'gamma' must be a finite elasticity greater than one")
    if (allMissing && is.null(gamma)) stop("all margins are missing; supply a positive fixed 'gamma'")
    impliedPlaceholder <- .ces_multipliers(shares, ownerPre, leadersPre,
      if (is.null(gamma)) 2 else as.numeric(gamma), conduct, rep(TRUE, n))$margins
  } else {
    model <- "StackelbergLogit"
    if (!is.null(gamma)) stop("'gamma' is reserved for CES and is unsupported with demand='logit'")
    .validate_role_alpha(alpha)

    hPre <- .sk_h(shares, ownerPre, leadersPre, conduct, rep(TRUE, n))
    impliedPlaceholder <- .sk_margin_from_h(hPre, prices, if (is.null(alpha)) 1 else alpha)
    if (allMissing && is.null(alpha)) stop("all margins are missing; supply a positive fixed 'alpha'")
  }
  parentMargins <- if (allMissing) impliedPlaceholder else margins
  result <- suppressWarnings(new(model,
    prices = prices, shares = shares, margins = parentMargins,
    diversion = matrix(NA_real_, n, n), normIndex = NA_real_,
    ownerPre = .sk_owner_matrix(ownerPre), ownerPost = .sk_owner_matrix(ownerPost),
    insideSize = insideSize, output = isTRUE(output), mcDelta = mcDelta,
    subset = subset, weights = weights, priceOutside = priceOutside,
    priceStart = priceStart, shareInside = sum(shares),
    mktSize = insideSize / sum(shares), labels = labels,
    conduct = conduct, leadersPre = leadersPre, leadersPost = leadersPost,
    firmOwnerPre = ownerPre, firmOwnerPost = ownerPost,
    diagnostics = list(observedMargins = margins)
  ))
  if (ces) {
    if (!is.null(gamma)) result@gammaFixed <- as.numeric(gamma)
    result@diagnostics$parentMargins <- parentMargins
    result@diagnostics$marginProvenance <- if (allMissing) "fixed_gamma_placeholder" else "observed"
  } else {
    if (!is.null(alpha)) result@alphaFixed <- as.numeric(alpha)
    result@diagnostics$price_domain <- price_domain
  }
  if (length(control.slopes)) result@control.slopes <- control.slopes
  if (length(control.equ)) result@control.equ <- control.equ
  result <- antitrust::setRetention(result, revenueRetentionPre, revenueRetentionPost)
  result <- calcSlopes(result)
  ## Costs are fixed at the baseline hard-role FOCs and then shocked
  ## proportionally.  No post-equilibrium FOC is used to reinvert costs.
  a <- result@diagnostics$demandparam
  result@mcPre <- if (isTRUE(output)) prices * (1 - result@diagnostics$impliedMargins) else prices + hPre / a
  if (ces && any(!is.finite(result@mcPre) | result@mcPre <= 0))
    stop("baseline CES marginal costs must be finite and positive")
  if (any(!is.finite(result@mcPre))) stop("baseline marginal costs are not finite")
  result@mcPost <- result@mcPre * (1 + mcDelta)
  if (ces) .sk_check_ces_costs(result)
  result <- .coord_fit_prices(result, if (ces) "Stackelberg CES" else "Stackelberg Logit")
  result@diagnostics$residualsPre <- stackelberg_residuals(result, TRUE)
  result@diagnostics$residualsPost <- stackelberg_residuals(result, FALSE)
  ## Run the independent implicit leader route as a diagnostic.  A failure is
  ## reported in diagnostics while preserving the analytic equilibrium as the
  ## constructor's result.
  result <- .sk_implicit_diagnostic(result, TRUE)
  result <- .sk_implicit_diagnostic(result, FALSE)
  if (ces) {
    result@control.equ <- .coordination_set_price_domain(result@control.equ, price_domain)
    result@diagnostics$price_domain <- price_domain
  }
  result
}

.sk_check_ces_costs <- function(object) {
  costs <- object@mcPost[object@subset]
  if (any(!is.finite(costs) | costs <= 0))
    stop("CES post marginal costs must be finite and positive on active products")
}

#' Apply ownership and proportional marginal-cost counterfactuals.
#' @rdname StackelbergLogit
#' @export
stackelberg_simulate <- function(object, ownerPost = object@firmOwnerPost,
                                 leadersPost = NULL, mcDelta = object@mcDelta,
                                 subset = object@subset,
                                 revenueRetentionPost = antitrust::getRetention(object, FALSE), ...) {
  dots <- list(...)
  if (length(dots)) stop("unsupported Stackelberg simulation arguments: ", paste(names(dots), collapse = ", "))
  if (!methods::is(object, "StackelbergLogit") && !methods::is(object, "StackelbergCES")) {
    stop("object must be a StackelbergLogit or StackelbergCES")
  }
  object <- antitrust::setRetention(object, retentionPost = revenueRetentionPost)
  if (!is.null(names(ownerPost))) {
    ownerPost <- .coord_ownership(ownerPost, object@labels, .coord_chain_subset(object, TRUE),
                                 object@firmOwnerPost)
  }
  n <- length(object@shares)
  ownerPostWasSame <- identical(as.character(ownerPost), object@firmOwnerPost)
  ownerPost <- .sk_ids(ownerPost, "ownerPost", n)
  if (is.null(leadersPost)) {
    if (!ownerPostWasSame) {
      stop("leadersPost must be supplied when ownerPost changes the ownership partition")
    }
    leadersPost <- object@leadersPost
  } else leadersPost <- .sk_ids(leadersPost, "leadersPost")
  if (any(!leadersPost %in% unique(ownerPost))) stop("leadersPost contains an unknown firm ID")
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset)) stop("subset must be a logical vector with at least one TRUE and no NA values")
  mcDelta <- as.numeric(mcDelta)
  if (length(mcDelta) != n || any(!is.finite(mcDelta))) stop("mcDelta must be a finite vector matching prices")
  out <- object
  out@firmOwnerPost <- ownerPost
  out@leadersPost <- leadersPost
  out@ownerPost <- .sk_owner_matrix(ownerPost)
  out@mcDelta <- mcDelta
  out@subset <- subset
  out@mcPost <- object@mcPre * (1 + mcDelta)
  if (methods::is(out, "StackelbergCES")) .sk_check_ces_costs(out)
  out@pricePost <- calcPrices(out, FALSE, subset = subset)
  out@diagnostics$ownerPost <- ownerPost
  out@diagnostics$leadersPost <- leadersPost
  out@diagnostics$mcDelta <- mcDelta
  out@diagnostics$subset <- subset
  out@diagnostics$residualsPost <- stackelberg_residuals(out, FALSE)
  out@diagnostics$counterfactual <- out@diagnostics$residualsPost
  out@diagnostics$solverStatus$post <- "converged"
  .sk_implicit_diagnostic(out, FALSE)
}


.validate_role_alpha <- function(alpha) {
  if (!is.null(alpha) && (!is.numeric(alpha) || length(alpha) != 1L ||
                          !is.finite(alpha) || alpha <= 0)) {
    stop("'alpha' must be a positive Logit magnitude. For a signed output slope of -1.5, supply alpha = 1.5. The output argument determines the sign.")
  }
}
