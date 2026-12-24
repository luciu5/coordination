# Help is maintained in man/supportedModels.Rd and man/coordination-checks.Rd.
#' @noRd
#' @include PriceLeadershipClasses.R RoleCounterfactuals.R
#' @export
supportedModels <- function() {
  roles <- expand.grid(demand = c("logit", "ces"), conduct = c("bertrand", "cournot"),
                       interface = c("stackelberg", "core_fringe"), stringsAsFactors = FALSE)
  roles$input <- "margins or coefficient"
  other <- data.frame(demand = c("logit", "blp", "logit", "logit", "logit_nests",
                                  "ces", "ces_nests", "linear", "loglin"),
    conduct = rep(c("price_leadership", "grim_trigger"), c(3, 6)),
    interface = c("ple", "ple.blp", "ple_equilibrium", rep("calcProducerSurplusGrimTrigger", 6)),
    input = c("observations", "observations and slopes", "primitives", rep("Bertrand market", 6)))
  m <- rbind(roles, other)
  m$calibrate <- m$interface %in% c("stackelberg", "core_fringe", "ple", "ple.blp")
  m$specify <- m$interface == "ple_equilibrium"
  m$alm <- m$conduct == "grim_trigger" & m$demand %in% c("logit", "logit_nests", "ces")
  m$path <- m$interface %in% c("stackelberg", "core_fringe")
  m$ownership <- m$costs <- m$exit <- m$path | m$interface %in% c("ple", "ple.blp")
  m$simulate <- m$path
  m$entry <- m$quality <- m$tariff <- m$quota <- FALSE
  m$welfare <- m$path
  m$validation <- ifelse(m$path, "role_stationarity",
    ifelse(m$conduct == "grim_trigger", "incentive_slack", "pricing_and_incentives"))
  m$full_check <- ifelse(m$interface == "stackelberg", "follower_response",
    ifelse(m$conduct == "price_leadership", "leader_optimum", "none"))
  m$diagnostics <- ifelse(m$path, "role residuals",
    ifelse(m$conduct == "grim_trigger", "portfolio incentives", "pricing and incentives"))
  m
}

#' @noRd
#' @importFrom antitrust checkEquilibrium
#' @export
antitrust::checkEquilibrium

methods::setOldClass(c("GrimPayoffs", "data.frame"))
methods::setOldClass("LeadershipSolution")
methods::setClassUnion("LeadershipModel", c("PriceLeadership", "PriceLeadershipBLP"))

.coord_row <- function(stage, check, product = NA_character_, value = NA_real_,
                       tolerance = NA_real_, status = NULL, message = "") {
  if (is.null(status)) status <- ifelse(is.finite(value) & abs(value) <= tolerance, "pass", "fail")
  data.frame(stage, check, product, value = as.numeric(value), tolerance, status, message,
             stringsAsFactors = FALSE, row.names = NULL)
}

.coord_check <- function(stage, tolerance, expr) {
  if (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance <= 0) stop("Invalid tolerance")
  tryCatch(expr, error = function(e)
    .coord_row(stage, "evaluation", status = "error", message = conditionMessage(e)))
}

# Run the two comparisons separately so one failed solve cannot hide
# stationarity results or a successful response comparison.
.sk_full_checks <- function(x, pre, stage, tol) {
  active <- .coord_chain_subset(x, pre)
  reason <- .sk_comparison_unavailable(x, pre, active)
  if (!is.null(reason)) {
    return(.coord_row(stage, "independent_comparison", status = "unavailable", message = reason))
  }
  compare <- function(check, difference) {
    tryCatch({
      value <- max(abs(difference))
      if (!is.finite(value)) stop("Non-finite discrepancy")
      .coord_row(stage, check, value = value, tolerance = tol)
    }, error = function(e)
      .coord_row(stage, check, tolerance = tol, status = "error", message = conditionMessage(e)))
  }
  target <- if (pre) x@pricePre else x@pricePost
  rbind(compare("implicit_prices",
                calcPrices(x, pre, subset = active, method = "implicit")[active] - target[active]),
        compare("follower_response",
                stackelberg_response(x, pre, "analytic") - stackelberg_response(x, pre, "implicit")))
}

.role_checks <- function(x, pre, stage, tol, level) {
  .coord_check(stage, tol, {
    active <- which(.coord_chain_subset(x, pre))
    p <- (if (pre) x@pricePre else x@pricePost)[active]
    if (any(!is.finite(p)) || (!.coordination_real_object(x) && any(p <= 0)))
      return(.coord_row(stage, "price_domain", status = "fail"))
    stack <- methods::is(x, "StackelbergLogit") || methods::is(x, "StackelbergCES")
    if (stack) {
      r <- stackelberg_residuals(x, pre)
      role <- ifelse(active %in% r$leaderProducts, "leader", "follower")
    } else {
      r <- core_fringe_residuals(x, pre)
      role <- ifelse(active %in% r$coreProducts, "core", "fringe")
    }
    # Some signed-rate normalizations are undefined at zero.
    raw <- !is.finite(r$normalizedAll)
    residual <- ifelse(raw, r$all, r$normalizedAll)
    rows <- .coord_row(stage, paste0(role, "_stationarity"), x@labels[active],
               abs(residual), tol, message = ifelse(raw, "level residual", "normalized residual"))
    if (stack && level == "full") rows <- rbind(rows, .sk_full_checks(x, pre, stage, tol))
    rows
  })
}

#' @noRd
#' @exportMethod checkEquilibrium
setMethod("checkEquilibrium", "CoordinationRoleModel",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    level <- match.arg(level)
    rbind(.role_checks(object, TRUE, "pre", tolerance, level),
          .role_checks(object, FALSE, "post", tolerance, level))
  })

#' @noRd
#' @exportMethod checkEquilibrium
setMethod("checkEquilibrium", "CounterfactualPath",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    # A policy path can start at a role model but store tariff fits.
    native <- function(x) methods::is(x, "CoordinationRoleModel")
    if (!native(object@initial) || !all(vapply(object@results, native, logical(1))))
      return(callNextMethod())
    level <- match.arg(level)
    steps <- lapply(seq_along(object@results), function(i)
      .role_checks(object@results[[i]], FALSE, paste0("step_", i), tolerance, level))
    do.call(rbind, c(list(.role_checks(object@initial, TRUE, "pre", tolerance, level)), steps))
  })

.incentives <- function(stage, firms, gain, tol) {
  .coord_row(stage, "incentive_slack", firms, gain, tol,
    ifelse(is.na(gain), "unavailable", ifelse(!is.finite(gain), "error",
      ifelse(gain < -tol, "unsustainable", "pass"))),
    "Discounted gain from cooperation")
}

.ple_checks <- function(g, s, p, stage, level, tol) {
  a <- which(g$active)
  b <- s$bertrand
  idx <- g$coalition
  fringe <- setdiff(a, idx)
  rows <- rbind(
    .coord_row(stage, "bertrand", as.character(a),
      (b[a] - g$costs[a] - ple_markup(g, b, a)) / pmax(1, abs(b[a])), tol),
    .coord_row(stage, "common_markup", as.character(idx),
      (p[idx] - b[idx] - g$direction * s$supermarkup) / pmax(1, abs(p[idx])), tol))
  if (length(fringe))
    rows <- rbind(rows, .coord_row(stage, "fringe_response", as.character(fringe),
      (p[fringe] - g$costs[fringe] - ple_markup(g, p, fringe)) / pmax(1, abs(p[fringe])), tol))
  pay <- s$payoffs
  if (level == "full") {
    evaluate <- ple_evaluator(g, b, s$timingParam)
    fresh <- evaluate(s$supermarkup)
    rows <- rbind(rows, .coord_row(stage, "portfolio_payoffs", g$firms,
      apply(abs(fresh$payoffs - pay), 1, max), tol))
    # Observed conduct can be inconsistent with supplied timing. Only a
    # solved game has a predicted leader choice to reproduce.
    if (stage != "pre" && !anyNA(s$timingParam)) {
      optimum <- ple_solution(g, s$timingParam)$supermarkup
      rows <- rbind(rows, .coord_row(stage, "leader_choice", g$leader,
                    (s$supermarkup - optimum) / max(1, abs(optimum)), tol))
    }
    pay <- fresh$payoffs
  }
  gain <- (pay[, "Coord"] - pay[, "Punish"]) / (1 - s$timingParam) +
    pay[, "Punish"] - pay[, "Defect"]
  rbind(rows, .incentives(stage, g$firms, gain, tol))
}

#' @noRd
#' @exportMethod checkEquilibrium
setMethod("checkEquilibrium", "LeadershipModel",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    level <- match.arg(level)
    spec <- object@leadership
    rbind(.coord_check("pre", tolerance, .ple_checks(ple_object_market(object, TRUE),
            spec$pre, object@pricePre, "pre", level, tolerance)),
          .coord_row("pre", "timing", status = if (spec$timingSource == "unidentified")
            "unavailable" else "info", message = paste(spec$status, spec$timingSource, sep = ", ")),
          .coord_row("pre", "margin_discrepancy", object@labels, spec$marginResidual,
                     status = ifelse(is.na(spec$marginResidual), "unavailable", "info")),
          .coord_check("post", tolerance, .ple_checks(ple_object_market(object, FALSE),
            spec$post, object@pricePost, "post", level, tolerance)))
  })

#' @noRd
#' @exportMethod checkEquilibrium
setMethod("checkEquilibrium", "LeadershipSolution",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    level <- match.arg(level)
    .coord_check("solution", tolerance, {
      z <- attr(object, "primitives")
      g <- ple_market(ple_logit(z$quality, z$alpha, TRUE), z$costs, ple_owners(z$owner),
                      z$coalition, z$leader, rep(TRUE, length(z$costs)), 1, z$costs - 1/z$alpha)
      .ple_checks(g, object, object$prices, "solution", level, tolerance)
    })
  })

#' @noRd
#' @exportMethod checkEquilibrium
setMethod("checkEquilibrium", "GrimPayoffs",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    match.arg(level)
    stage <- "portfolio"
    .coord_check(stage, tolerance, {
      ids <- attr(object, "portfolios")
      if (!setequal(names(ids), rownames(object))) stop("Use the complete portfolio table")
      gain <- (object$Coord - object$Punish) / (1 - object$Discount) + object$Punish - object$Defect
      if (any(!is.finite(gain)) || any(object$Discount < 0 | object$Discount >= 1))
        stop("Invalid portfolio payoff or discount factor")
      totals <- rowsum(gain, ids[rownames(object)])
      .incentives(stage, rownames(totals), totals[, 1], tolerance)
    })
  })

# Subsets without the complete payoff table cannot establish a portfolio IC.
#' @export
`[.GrimPayoffs` <- function(x, ...) {
  out <- NextMethod("[")
  if (inherits(out, "GrimPayoffs")) {
    if (is.null(attr(x, "portfolios")) || !setequal(names(out), names(x)) || !setequal(rownames(out), rownames(x))) {
      class(out) <- "data.frame"
      attr(out, "portfolios") <- NULL
    } else attr(out, "portfolios") <- attr(x, "portfolios")
  }
  out
}
