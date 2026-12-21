#' Simulate a counterfactual path in a native coordination game
#'
#' Apply an antitrust counterfactual to a model returned by
#' \code{\link{stackelberg}} or \code{\link{core_fringe}}. The proposal starts
#' at the fitted baseline. Every later step uses the preceding step's solved
#' prices, marginal costs, firm ownership, active products, roles and revenue
#' retention. No demand parameters are recalibrated.
#'
#' @param object A native Stackelberg or core-fringe model.
#' @param ownerPost A \code{\link[antitrust:Counterfactual-class]{Counterfactual}} proposal.
#' @param revenueRetentionPost Optional revenue retention for the first step.
#'   Later steps retain this vector. Use \code{stackelberg_simulate()} or
#'   \code{core_fringe_simulate()} for the original one-step interface.
#' @param ... Reserved.
#' @details Use \code{ownership} for a full positional firm-ID vector or a
#'   named vector of partial updates keyed by active product label. Ownership
#'   matrices are unsupported. \code{costs} accepts proportional changes in
#'   the same full or named form. \code{exit} removes products by label or
#'   index, or supplies a logical active-product mask. An exit persists.
#'   \code{leader} applies to Stackelberg models, and \code{core} to
#'   core-fringe models. Each accepts firm IDs, product labels or indices,
#'   or a logical product mask. With an omitted role field, each active firm
#'   inherits a role if it contains a surviving product of a firm that held
#'   that role before the step. Supply explicit roles to change that rule.
#'   Use \code{character(0)} for no leaders or no core firms.
#'   These games keep fixed product dimensions and do not support entry.
#' @return The solved native model for one step or an antitrust
#'   \code{\link[antitrust:CounterfactualPath-class]{CounterfactualPath}} for multiple steps. Resume
#'   the path with \code{antitrust::simulate(path, next_change)} using only
#'   the new steps. Reusing a proposal repeats all its changes. Each step
#'   compares with the previous state. A cost-only step has no new merging
#'   parties, so its merging-party price index is undefined.
#' @seealso See \dQuote{Follow a merger with cost savings} in \code{vignette("role-games", package = "coordination")}.
#' @examples
#' fit <- core_fringe(
#'   prices = c(2, 2.25, 2.5), shares = c(.34, .25, .18),
#'   ownerPre = c("A", "B", "C"), corePre = "A", alpha = 1.4
#' )
#' merger <- antitrust::counterfactual(ownership = c(Prod2 = "A"), label = "Merger")
#' proposal <- antitrust::add_step(merger, costs = c(Prod2 = -.10), label = "Saving")
#' path <- antitrust::simulate(fit, proposal)
#' saving <- antitrust::result_at(path, "Saving")
#' antitrust::calcPrices(saving, preMerger = FALSE)
#' round(antitrust::calcPrices(path), 3)
#' @name coordination-counterfactuals
#' @importClassesFrom antitrust Counterfactual CounterfactualPath StructuralFit
#' @importMethodsFrom antitrust simulate simulate_steps validate_counterfactual
#' @include Stackelberg.R CoreFringe.R
NULL

methods::setClassUnion("CoordinationRoleModel",
                      c("StackelbergLogit", "StackelbergCES",
                        "CoreFringeLogit", "CoreFringeCES"))
setClass("CoordinationPathFit", contains = "StructuralFit")

.coord_chain_subset <- function(object, preMerger) {
  if (!preMerger) return(object@subset)
  active <- attr(object, "antitrust_subset_pre", exact = TRUE)
  if (is.null(active)) rep(TRUE, length(object@shares)) else active
}

.coord_promoted_logit_shares <- function(object, active, revenue) {
  prices <- object@pricePre
  shares <- .coord_logit_shares(object, prices, active)
  if (revenue) {
    spending <- prices[active] * shares[active]
    shares[active] <- spending / (sum(spending) + object@priceOutside * (1 - sum(shares)))
  }
  shares
}

.coord_named_update <- function(values, labels, active, baseline, field) {
  keys <- names(values)
  if (is.null(keys)) return(values)
  if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys) ||
      anyNA(labels) || any(!nzchar(labels)) || anyDuplicated(labels)) {
    stop("named '", field, "' requires unique, non-empty product labels")
  }
  if (any(!keys %in% labels[active])) {
    stop("named '", field, "' references an unknown or inactive product: ",
         paste(setdiff(keys, labels[active]), collapse = ", "))
  }
  baseline[match(keys, labels)] <- values
  baseline
}

.coord_ownership <- function(value, labels, active, baseline) {
  if (is.null(value)) return(baseline)
  ids <- .coord_ids(value, "ownerPost")
  if (any(!nzchar(ids)) || (is.numeric(value) && any(!is.finite(value)))) {
    stop("'ownerPost' must supply non-empty firm IDs")
  }
  names(ids) <- names(value)
  ids <- .coord_named_update(ids, labels, active, baseline, "ownership")
  .coord_ids(ids, "ownerPost", length(labels))
}

.coord_path_roles <- function(value, owner, labels, active, inherited) {
  if (is.null(value)) return(inherited)
  if (is.logical(value)) {
    value <- .coord_named_update(value, labels, active, rep(FALSE, length(labels)), "role")
    if (length(value) != length(labels) || anyNA(value)) {
      stop("a logical role mask must match the fitted products and contain no missing values")
    }
    value <- which(value)
  }
  if (is.numeric(value)) {
    if (any(!is.finite(value)) || any(value < 1L | value > length(labels) | value != trunc(value))) {
      stop("numeric post roles must be valid product indices")
    }
    if (any(!active[value])) stop("post roles must identify active products")
    return(unique(owner[value]))
  }
  value <- .coord_ids(value, "post role")
  candidates <- unique(owner[active])
  if (all(value %in% candidates)) return(unique(value))
  if (all(value %in% labels[active])) return(unique(owner[match(value, labels)]))
  stop("post roles must identify active firms or active products")
}

.coord_path_active <- function(exit, labels, active) {
  if (is.null(exit)) return(active)
  n <- length(labels)
  if (is.logical(exit)) return(.cf_subset(active & .cf_subset(exit, n), n))
  if (is.character(exit)) exit <- match(exit, labels)
  if (!is.numeric(exit) || any(!is.finite(exit)) ||
      any(exit < 1L | exit > n | exit != trunc(exit))) {
    stop("'exit' must contain valid product indices or labels")
  }
  active[exit] <- FALSE
  .cf_subset(active, n)
}

.coord_path_state <- function(object, preMerger) {
  active <- .coord_chain_subset(object, preMerger)
  prices <- if (preMerger) object@pricePre else object@pricePost
  prices[!active] <- NA_real_
  costs <- if (preMerger) object@mcPre else object@mcPost
  owner <- if (preMerger) object@firmOwnerPre else object@firmOwnerPost
  retention <- antitrust::getRetention(object, preMerger)
  # The initial state mirrors the fitted premerger outcome. Later states
  # mirror the preceding postmerger outcome, without recalibrating demand.
  d <- object@diagnostics
  d$ownerPre <- d$ownerPost <- owner
  d$mcDelta <- numeric(length(prices))
  d$subset <- active
  residuals <- if (preMerger) d$residualsPre else d$residualsPost
  d$residualsPre <- d$residualsPost <- residuals
  if (!is.null(d$counterfactual)) d$counterfactual <- residuals
  status <- if (preMerger) d$solverStatus$pre else d$solverStatus$post
  d$solverStatus <- list(pre = status, post = status)
  if (methods::is(object, "StackelbergLogit") || methods::is(object, "StackelbergCES")) {
    role <- if (preMerger) object@leadersPre else object@leadersPost
    object@leadersPre <- object@leadersPost <- role
    d$leadersPre <- d$leadersPost <- role
    from <- if (preMerger) "Pre" else "Post"
    to <- if (preMerger) "Post" else "Pre"
    d$implicit[[tolower(to)]] <- d$implicit[[tolower(from)]]
    for (key in c("status", "maxDifference")) {
      d$implicit[[paste0(key, to)]] <- d$implicit[[paste0(key, from)]]
    }
  } else {
    role <- if (preMerger) object@corePre else object@corePost
    object@corePre <- object@corePost <- role
    d$corePre <- d$corePost <- role
    d$baseline <- residuals
    d$rolesPre <- d$rolesPost <- d$activeRoles <- residuals$activeRoles
    for (key in c("maxCoreFOCResidual", "maxFringeFOCResidual")) {
      value <- residuals[[key]]
      d[[key]] <- d[[paste0(key, "Pre")]] <- d[[paste0(key, "Post")]] <- value
      d[[paste0(key, "s")]] <- c(pre = value, post = value)
    }
    if (!is.null(d$impliedMarginsPost)) d$impliedMarginsPost <- calcMargins(object, preMerger)
  }
  object@diagnostics <- d
  object@pricePre <- object@pricePost <- object@priceStart <- prices
  object@mcPre <- object@mcPost <- costs
  object@firmOwnerPre <- object@firmOwnerPost <- owner
  object@ownerPre <- object@ownerPost <- .coord_owner_matrix(owner)
  object@mcDelta <- numeric(length(prices))
  object@subset <- active
  attr(object, "antitrust_subset_pre") <- active
  antitrust::setRetention(object, retentionPre = retention, retentionPost = retention)
}

.coord_path_step <- function(object, step, revenueRetentionPost = NULL) {
  changes <- step@changes
  labels <- object@labels
  active <- object@subset
  pre_owner <- object@firmOwnerPre
  owner <- .coord_ownership(changes$ownership, labels, active, pre_owner)
  subset <- .coord_path_active(changes$exit, labels, active)
  change <- changes$costs
  if (is.null(change)) change <- numeric(length(labels))
  if (!is.numeric(change) || any(!is.finite(change)) || any(change <= -1)) {
    stop("'costs' must be finite proportional changes greater than -1")
  }
  change <- .coord_named_update(change, labels, active, numeric(length(labels)), "costs")
  if (is.null(revenueRetentionPost)) revenueRetentionPost <- antitrust::getRetention(object)

  if (methods::is(object, "StackelbergLogit") || methods::is(object, "StackelbergCES")) {
    inherited <- unique(owner[subset & pre_owner %in% object@leadersPre])
    leaders <- .coord_path_roles(changes$leader, owner, labels, subset, inherited)
    stackelberg_simulate(object, ownerPost = owner, leadersPost = leaders,
                        mcDelta = change, subset = subset,
                        revenueRetentionPost = revenueRetentionPost)
  } else {
    inherited <- unique(owner[subset & pre_owner %in% object@corePre])
    core <- .coord_path_roles(changes$core, owner, labels, subset, inherited)
    core_fringe_simulate(object, ownerPost = owner, corePost = core,
                         mcDelta = change, subset = subset,
                         revenueRetentionPost = revenueRetentionPost)
  }
}

.coord_path_steps <- function(initial, steps, revenueRetentionPost = NULL) {
  results <- vector("list", length(steps))
  state <- initial
  for (i in seq_along(steps)) {
    results[[i]] <- .coord_path_step(state, steps[[i]],
                                    if (i == 1L) revenueRetentionPost else NULL)
    if (i < length(steps)) state <- .coord_path_state(results[[i]], preMerger = FALSE)
  }
  results
}

setMethod("validate_counterfactual", "CoordinationPathFit", function(object, counterfactual) {
  if (!methods::is(counterfactual, "Counterfactual")) stop("supply a Counterfactual proposal")
  allowed <- c("ownership", "costs", "exit", object@spec$role)
  for (step in counterfactual@steps) {
    unknown <- setdiff(names(step@changes), allowed)
    if (length(unknown)) {
      stop("this native coordination model does not support counterfactual field(s): ",
           paste(unknown, collapse = ", "))
    }
  }
  invisible(counterfactual)
})

setMethod("simulate_steps", "CoordinationPathFit", function(object, last_result, steps, ...) {
  initial <- .coord_path_state(last_result, preMerger = FALSE)
  list(results = .coord_path_steps(initial, steps))
})

#' @rdname coordination-counterfactuals
#' @exportMethod simulate
setMethod("simulate", "CoordinationRoleModel",
          function(object, ownerPost = NULL, revenueRetentionPost = NULL, ...) {
  if (length(list(...))) stop("unsupported arguments for native coordination simulation")
  demand <- if (methods::is(object, "Logit")) "logit" else "ces"
  role <- if (methods::is(object, "StackelbergLogit") || methods::is(object, "StackelbergCES")) {
    "leader"
  } else "core"
  initial <- .coord_path_state(object, preMerger = TRUE)
  fit <- new("CoordinationPathFit", spec = list(demand = demand, role = role), model = initial)
  validate_counterfactual(fit, ownerPost)
  results <- .coord_path_steps(initial, ownerPost@steps, revenueRetentionPost)
  if (length(results) == 1L) return(results[[1L]])
  new("CounterfactualPath", initial = initial, steps = ownerPost@steps,
      results = results, diagnostics = list(fit = fit))
})
