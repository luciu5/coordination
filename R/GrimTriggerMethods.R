#' @importClassesFrom antitrust AntitrustFit Bertrand
NULL

#' @title Grim Trigger Sustainability Analysis
#' @name GrimTrigger-methods
#' @docType methods
#' @aliases calcProducerSurplusGrimTrigger calcProducerSurplusGrimTrigger,Bertrand-method
#'
#' @description \code{calcProducerSurplusGrimTrigger} is a method that
#' may be used to explore how a merger affects firms' incentives to collude.
#'
#' @details Coalition products jointly internalize each other's payoffs.
#' Each participating firm can deviate for one period by changing prices
#' on its entire portfolio while rivals keep their collusive prices fixed.
#' All firms then play ordinary Bertrand forever. At a common discount factor
#' d, cooperation is sustainable when C/(1-d) is at least D+dB/(1-d),
#' using firm-level cooperation, deviation and punishment profits C, D and B.
#' The critical factor is (D-C)/(D-B) when D exceeds B. Different product
#' factors require summing the discounted payoff differences within the firm.
#' For all products j of a participant, including those outside the agreement,
#' compute \code{(Coord - Punish) / (1 - Discount) + Punish - Defect} by row.
#' The incentive constraint holds if the sum for that firm is nonnegative.
#' Missing market size gives per-unit-of-market-size payoffs.
#'
#' @return \code{calcProducerSurplusGrimTrigger} returns a \code{GrimPayoffs} data frame with rows
#' equal to the number of products produced by any firm participating in
#' the coalition and the following six columns
#'
#'     \item{Coalition:}{Whether this product participates directly in joint pricing.}
#'     \item{Discount:}{The user-supplied discount factor}
#'     \item{Coord:}{Single period producer surplus from coordinating}
#'     \item{Defect:}{Single period producer surplus from defecting}
#'     \item{Punish:}{Single period producer surplus from punishing using Bertrand price}
#'     \item{IC:}{TRUE if the discounted producer surplus from coordinating across all firm products are
#'     at least as large as the surplus from a one-period portfolio deviation and receiving
#'     discounted Bertrand surplus for all subsequent periods under Grim Trigger.}
#'
#' @param object An \code{\link[antitrust:AntitrustFit-class]{AntitrustFit}}
#'   or a solved static Bertrand model. Supported demand includes Logit
#'   (including nested and ALM), CES (including nested and ALM), linear and
#'   log-linear. Linear and log-linear games require every product to remain active. AIDS price-change
#'   fits and specialized conduct classes lack this fixed-rival response implementation.
#'   BLP demand can have multiple portfolio profit maxima. Grim Trigger does
#'   not yet verify the best deviation and punishment prices for this demand.
#'   Logit joint pricing of every active product requires an outside good
#'   for a finite interior optimum.
#' @param preMerger Select the baseline (\code{TRUE}) or the post-merger
#'   outcome (\code{FALSE}). An \code{AntitrustFit} supplies the baseline.
#'   To evaluate a merger, call \code{antitrust::simulate()} and pass its
#'   solved result with \code{preMerger = FALSE}. After product combination,
#'   use the replacement product's index in the solved lineup and supply one
#'   discount factor per stored product. Exited offerings are inactive.
#' @param coalition A length c vector of integers indicating the index of the products participating in the coalition.
#' @param discount A length k vector of values in [0,1) that
#' represent the product-specific discount factor for all products
#' produced by firms participating in the coalition. Missing factors are allowed for outsiders.
#' @param isCollusion TRUE recalculates demand and cost parameters under
#' the assumption that the coalition specified in \sQuote{coalition} is
#' operating pre-merger. This requires original observations before market
#' promotion and equal baseline retention across each pair of jointly priced
#' products. Subsequent retention changes enter the scenario payoffs.
#' FALSE (the default) uses demand
#' and cost parameters calculated from the \sQuote{ownerPre} matrix.
#' @param ... Additional argument to pass to calcPrices
#' @references \insertRef{mansley2023}{coordination}
#' @seealso Compare partial and full agreements under \dQuote{What if the agreement covers both portfolios?} in \code{vignette("grim-trigger", package = "coordination")}.
#' \code{\link{ple}} for the price leadership (partial coordination) model
#' @examples
#' fit <- antitrust::calibrate(
#'   "logit", "bertrand",
#'   prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
#'   margins = c(.40, .38, .35, .25), ownerPre = c("A", "A", "B", "C"),
#'   insideSize = 1000
#' )
#' # Test a coalition of A and B. A's payoff includes both its products.
#' calcProducerSurplusGrimTrigger(fit, coalition = c(1, 3), discount = rep(.8, 4))
#' @keywords methods
setGeneric (
  name= "calcProducerSurplusGrimTrigger",
  def=function(object,...){standardGeneric("calcProducerSurplusGrimTrigger")}
)

#' @rdname GrimTrigger-methods
#' @export
setMethod("calcProducerSurplusGrimTrigger", "AntitrustFit",
          function(object, coalition, discount, preMerger = TRUE, isCollusion = FALSE, ...) {
  if (!isTRUE(preMerger)) {
    stop("An AntitrustFit describes the baseline market. ",
         "For post-merger payoffs, call antitrust::simulate() and use the solved model.",
         call. = FALSE)
  }
  if (!methods::is(object@model, "Bertrand")) {
    stop("Grim Trigger requires an ordinary static Bertrand demand fit", call. = FALSE)
  }
  calcProducerSurplusGrimTrigger(object@model, coalition = coalition, discount = discount,
                               preMerger = TRUE, isCollusion = isCollusion, ...)
})


# With no outside good, a common price shift leaves all Logit quantities
# unchanged. A controller of every active product has no interior optimum.
grim_check_joint_pricing <- function(object, ownership) {
  if (methods::is(object, "Logit") && !methods::is(object, "CES") &&
      !is.na(object@normIndex) && all(ownership == 1))
    stop("Fully pooled Logit pricing without an outside good has no finite interior optimum")
}

## Coordinated effects using Grim Trigger strategies
## and optimal defection
#'@rdname GrimTrigger-methods
#'@export
setMethod(
  f= "calcProducerSurplusGrimTrigger",
  signature= "Bertrand",
  definition= function(object,coalition,discount,preMerger=TRUE,isCollusion=FALSE,...){

    # Other conduct subclasses can override calcPrices or price-cost recovery.
    if (methods::is(object, "LogitBLP"))
      stop("Grim Trigger does not support BLP demand: global portfolio responses are unverified")
    if (!class(object)[1] %in% c("Logit", "LogitNests", "LogitNestsALM", "LogitALM",
                                 "CES", "CESNests", "CESALM", "Linear", "LogLin"))
      stop("Grim Trigger requires an ordinary static Bertrand demand fit")
    originalCoalition <- coalition
    n <- length(object@labels)
    coalition <- ple_indices(coalition, n)
    if (length(discount) != n || any(discount < 0 | discount >= 1, na.rm = TRUE))
      stop("discount must contain one factor in [0,1) or NA per product")
    promoted <- attr(object, "antitrust_subset_pre", exact = TRUE)
    if (isCollusion && !is.null(promoted))
      stop("Historical coalition recalibration needs the original observed market before promotion")
    if (preMerger && !is.null(promoted) && !all(promoted)) {
      # For a promoted market the measured baseline still contains every
      # product. Use the parent's masked scenario methods for the active game.
      object@subset <- promoted
      object@ownerPost <- object@ownerPre
      object@mcPost <- object@mcPre
      object@pricePost <- object@pricePre
      object <- antitrust::setRetention(object, retentionPost = antitrust::getRetention(object, TRUE))
      preMerger <- FALSE
    }
    active <- if (preMerger) rep(TRUE, n) else object@subset
    if (!all(active) && methods::is(object, "Linear"))
      stop("Grim Trigger with linear or log-linear demand requires all products to remain active")
    coalition <- intersect(coalition, which(active))
    if (!length(coalition)) stop("No active coalition products")
    field <- if (preMerger) "ownerPre" else "ownerPost"
    owner <- ple_owners(methods::slot(object, field))
    participants <- unique(owner[coalition])
    involved <- active & owner %in% participants
    if (anyNA(discount[involved])) stop("Missing discount factor for a participating firm's portfolio")
    if (isCollusion) {
      original <- object@ownerPre
      object@ownerPre[originalCoalition, originalCoalition] <- 1
      grim_check_joint_pricing(object, object@ownerPre)
      retained <- antitrust::getRetention(object, TRUE)
      if (any(object@ownerPre != 0 & outer(retained, retained, "!=")))
        stop("Historical coalition recalibration requires equal retention across jointly priced products")
      object <- calcSlopes(object)
      # Pooling changes the calibration FOCs. Recover effective costs at
      # observed prices before applying the scenario's shocks and retention.
      object@pricePre <- object@prices
      margin <- calcMargins(object, preMerger = TRUE, level = FALSE)
      direction <- if (object@output) 1 else -1
      object@mcPre <- object@prices * (1 - direction * margin)
      object <- antitrust::initialize_cost_state(object)
      object@mcPre <- calcMC(object, TRUE)
      object@mcPost <- calcMC(object, FALSE)
      object@ownerPre <- original
    }
    priceField <- if (preMerger) "pricePre" else "pricePost"
    cost <- if (preMerger) object@mcPre else object@mcPost
    retention <- antitrust::getRetention(object, preMerger)
    direction <- if (object@output) 1 else -1
    if ("mktSize" %in% methods::slotNames(object) && is.na(object@mktSize)) {
      warning("Missing market size: reporting profits per unit of market size")
      object@mktSize <- 1
    }
    profit <- function(p) {
      methods::slot(object, priceField) <- p
      q <- calcQuantities(object, preMerger)
      direction * retention * (p - cost) * q
    }
    # Re-solve punishment under actual ownership, including after recalibration.
    pooled <- object
    ownership <- methods::slot(pooled, field)
    ownership[coalition, coalition] <- 1
    grim_check_joint_pricing(object, ownership[active, active, drop = FALSE])
    punishment <- profit(calcPrices(object, preMerger, subset = active, ...))
    methods::slot(pooled, field) <- ownership
    collusive <- calcPrices(pooled, preMerger, subset = active, ...)
    cooperate <- profit(collusive)
    defect <- rep(NA_real_, n)
    IC <- rep(NA, n)
    for (firm in participants) {
      j <- which(active & owner == firm)
      if (identical(ownership, methods::slot(object, field))) {
        defect[j] <- cooperate[j]
        IC[j] <- TRUE
        next
      }
      scale <- pmax(abs(collusive[j]), abs(collusive[j] - cost[j]), .Machine$double.eps)
      # The whole demand system remains present as the deviator varies its
      # portfolio prices. Divide by initial payoff scale for currency invariance.
      magnitude <- max(sum(abs(cooperate[j])), .Machine$double.eps)
      loss <- function(z) -sum(profit(replace(collusive, j, z * scale))[j]) / magnitude
      positive <- methods::is(object, "CES") || methods::is(object, "LogLin")
      trial <- function(x) if (positive) exp(x) else x
      z <- collusive[j] / scale
      fit <- stats::optim(if (positive) log(z) else z, function(x) loss(trial(x)), method = "BFGS",
                          control = list(reltol = 1e-13), hessian = TRUE)
      if (fit$convergence || any(eigen(fit$hessian, symmetric = TRUE, only.values = TRUE)$values < -1e-7))
        stop("Unable to verify a local optimum for the deviating firm ", firm)
      deviating <- replace(collusive, j, trial(fit$par) * scale)
      if (methods::is(object, "Linear")) {
        evaluated <- object
        methods::slot(evaluated, priceField) <- deviating
        if (any(calcQuantities(evaluated, preMerger)[active] < 0))
          stop("Interior deviation implies negative quantities; a constrained boundary solve is required")
      }
      defect[j] <- profit(deviating)[j]
      d <- discount[j]
      IC[j] <- sum((cooperate[j] - punishment[j]) / (1 - d) + punishment[j] - defect[j]) >= 0
    }
    out <- data.frame(Coalition = seq_len(n) %in% coalition, Discount = discount,
                      Coord = cooperate, Defect = defect, Punish = punishment,
                      IC = IC, row.names = object@labels)
    structure(out[involved, , drop = FALSE], class = c("GrimPayoffs", "data.frame"),
              portfolios = setNames(owner[involved], object@labels[involved]))
  }
)
