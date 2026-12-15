#' Calibrate a price leadership model from observed prices, shares and margins
#' @name PriceLeadership-Functions
#' @description Coalition firms add a common amount to Bertrand prices in output
#' markets and subtract it in input markets. Fringe firms best respond.
#' The leader chooses its most
#' profitable sustainable markup given one-period portfolio deviations and
#' permanent reversion to ordinary Bertrand prices.
#' @param prices A length k vector of observed product prices.
#' @param shares A length k vector of observed quantity shares, measured against the same market total.
#' @param margins Observed proportional product margins. \code{ple} needs at least one
#'   coalition margin and one fringe margin. With supplied BLP demand, coalition
#'   margins identify the level supermarkup. Omitting them assumes zero.
#' @param diversions A k x k matrix of diversion ratios with diagonal
#'   elements equal to -1. Stored for reference. The calibration uses margin moments.
#' @param coalitionPre At least two distinct product indices defining the
#'   pre-merger coordinating coalition. Products not in this vector are treated as fringe.
#'   Include every active product of each participating firm in each state.
#' @param coalitionPost At least two distinct product indices in the post-merger
#'   coalition. Products not in this vector are treated as fringe.
#' @param timingParam Common discount factor or vector named by firm, in (0,1).
#'   Missing timing permits calibration under the common binding-factor restriction.
#' @param leader,leaderPost Firm identifier choosing the common markup in each state.
#'   Defaults to the first coalition product's owner and the successor of its portfolio.
#' @param insideSize An integer equal to total pre-merger units sold.
#'   If shares sum to one, this also equals the size of the market.
#' @param normIndex An integer equalling the index (position) of the
#'   inside product whose mean valuation will be normalized to zero. Default
#'   is 1, unless \sQuote{shares} sum to less than 1, in which case the default is
#'   NA and an outside good is assumed to exist.
#' @param ownerPre EITHER a vector of length k whose values
#'   indicate which firm produced a product pre-merger OR
#'   a k x k binary matrix of exclusive pre-merger ownership.
#' @param ownerPost EITHER a vector of length k whose values
#'   indicate which firm produced a product after the merger OR
#'   a k x k binary matrix of exclusive post-merger ownership.
#' @param output a length 1 logical vector equal to TRUE if simulation performed
#'   on output market, FALSE if simulation performed on input market. Default TRUE.
#' @param mcDelta A vector of length k where each element equals the
#'   proportional change in a product's marginal costs due to
#'   the merger. Default is 0, which assumes that the merger does not
#'   affect any products' marginal cost.
#' @param subset A vector of length k where each element equals TRUE if
#'   the product indexed by that element should be included in the
#'   post-merger simulation and FALSE if it should be excluded. Default is a
#'   length k vector of TRUE.
#' @param priceOutside A length 1 vector indicating the price of the
#'   outside good. Default is 0.
#' @param priceStart A length k vector of starting values used to solve for
#'   equilibrium price. Default is the \sQuote{prices} vector.
#' @param isMax If TRUE, checks to see whether computed price equilibrium
#'   locally maximizes firm profits and raises an error for a positive curvature direction. Default is FALSE.
#' @param control.slopes Reserved. For BLP, supply contractionTol and contractionMaxIter
#'   in slopes. Logit uses closed-form fringe margin calibration.
#' @param control.equ Named controls for \code{\link[nleqslv]{nleqslv}} in price responses.
#' @param labels A k-length vector of labels. Default is "Prod#", where
#'   \sQuote{#} is a number between 1 and the length of \sQuote{prices}.
#' @param ... Reserved. Unused constructor arguments raise an error.
#'
#' @details Logit uses observed fringe portfolio margins to recover price
#' sensitivity. Given a candidate markup, the inverse calculation recovers
#' fringe Bertrand prices and coalition costs. Coalition margins select the
#' candidate by least squares in proportional margins. Inspect residuals with
#' \code{calcPriceLeadershipParams()}. A positive markup strictly below the
#' leader optimum identifies a common factor only under a binding constraint.
#' At the unconstrained optimum, critical factors are bounds. A changed state
#' with unidentified timing requires caller-supplied factors. The pre-merger
#' result describes observed conduct, so supplied timing can imply negative slack.
#' With known timing the post-merger game optimizes the markup even if
#' ownership is unchanged. To separate a change in conduct from a transaction,
#' solve a second scenario with unchanged ownership, costs, leader and coalition
#' under the same timing. Compare the two post-state price vectors using
#' \code{antitrust::calcPrices(fit, preMerger = FALSE)}. The price leadership
#' vignette illustrates this comparison.
#' With BLP, supply demand coefficients and integration information. Mean
#' utilities are recovered or reused by antitrust. Without a coalition margin
#' the BLP constructor assumes a zero pre-merger markup for cost recovery.
#' Heterogeneous portfolio first-order conditions may have multiple roots.
#' A search over draw-specific markup scales rejects detected profitable
#' deviations. This finite check does not prove global optimality.
#' @return A PriceLeadership (Logit) or PriceLeadershipBLP (random-coefficient)
#' S4 object. Supermarkups are in currency per unit.
#' @references Mansley et al. (2023), A Price Leadership Model for Merger
#' Analysis. \doi{10.1016/j.ijindorg.2023.102975}.
#' @seealso For a no-deal comparison, see \dQuote{A zero-markup boundary} in \code{vignette("price-leadership", package = "coordination")}.
#' \code{\link{ple_equilibrium}}, \code{\link{calcSlack}}
#' @examples
#' fit <- ple(c(10, 12, 11, 9), c(.25, .20, .18, .17),
#'            c(.40, NA, .35, .25), ownerPre = c("A", "A", "B", "C"),
#'            coalitionPre = 1:3, leader = "A", insideSize = 1000,
#'            ownerPost = c("A", "A", "B", "B"), coalitionPost = 1:4)
#' calcPriceLeadershipParams(fit)$critical
#' @export
ple <- function(
  prices,
  shares,
  margins,
  diversions = NULL,
  ownerPre,
  ownerPost = ownerPre,
  coalitionPre,
  coalitionPost = coalitionPre,
  timingParam = NA_real_,
  normIndex = if (abs(sum(shares) - 1) <= 8 * .Machine$double.eps) 1L else NA_integer_,
  insideSize = NA_real_,
  output = TRUE,
  mcDelta = rep(0,length(prices)),
  subset = rep(TRUE,length(prices)),
  priceOutside = 0,
  priceStart = prices,
  isMax = FALSE,
  control.slopes,
  control.equ,
  labels = paste("Prod",1:length(prices),sep=""),
  ...,
  leader = NULL, leaderPost = NULL
){

  ## Check required arguments (before creating object)
  if(missing(coalitionPre)){
    stop("'coalitionPre' must be specified (vector of product indices in pre-merger coordinating coalition)")
  }

  shareInside <- ple_inside_share(shares, normIndex)
  nprods <- length(prices)

  # Check margin availability
  coalitionMargins <- margins[coalitionPre]
  fringe <- setdiff(1:nprods, coalitionPre)
  fringeMargins <- margins[fringe]

  if(all(is.na(coalitionMargins))){
    stop("At least one coalition margin must be supplied for calibration")
  }

  if(all(is.na(fringeMargins))){
    stop("At least one fringe margin must be supplied for calibration")
  }

  ## Check post-merger coalition
  if(length(coalitionPost) < 2){
    stop("'coalitionPost' must contain at least 2 products")
  }

  ## Create object - validity method will check coalition, timingParam, etc.
  result <- new("PriceLeadership",
                prices = prices,
                shares = shares,
                margins = margins,
                normIndex = normIndex,
                ownerPre = ownerPre,
                ownerPost = ownerPost,
                output = output,
                insideSize = insideSize,
                mcDelta = mcDelta,
                subset = subset,
                priceOutside = priceOutside,
                priceStart = priceStart,
                shareInside = shareInside,
                labels = labels,
                coalitionPre = coalitionPre,
                coalitionPost = coalitionPost,
                timingParam = timingParam
  )

  if(!is.null(diversions)){result@diversion <- diversions}

  if (!missing(control.slopes) && length(control.slopes))
    stop("control.slopes is unused. For BLP use contractionTol and contractionMaxIter in slopes.")
  if(!missing(control.equ)){
    result@control.equ <- control.equ
  }

  if (length(list(...))) stop("Unrecognized constructor arguments")
  ple_init(result, leader, leaderPost, if (missing(control.equ)) list() else control.equ, isMax)
}

#' Price leadership results and incentive constraints
#'
#' @name leadership-results
#' @param object A fitted PriceLeadership or PriceLeadershipBLP object.
#' @param preMerger Select the pre-merger (TRUE) or post-merger state.
#' @param ... For regime-specific prices, margins or surplus, pass
#'   \code{firm} to identify a deviator. Other arguments are described below.
#' @param regime Fitted leadership, ordinary Bertrand, joint pricing, or unilateral deviation.
#' @param firm Owner identifier of the deviating firm.
#' @param level TRUE for currency per unit, FALSE for a proportion of price.
#' @param constrained TRUE for the fitted markup, FALSE for the unconstrained leader optimum.
#' @param control Include coalition cross-ownership in the returned matrix.
#' @param exclude Optional logical vector of products excluded from joint control.
#' @details \code{calcPrices}, \code{calcMargins}, and \code{calcProducerSurplus} accept
#' \code{regime = "constrained"} (default, fitted leadership), \code{"bertrand"}
#' (static punishment), \code{"coordination"} (joint pricing of coalition products)
#' or \code{"deviation"} (one firm's optimal response to fixed leadership prices).
#' Level margins use currency per unit and proportional margins divide by price.
#' Surplus uses market quantities when available, otherwise shares per customer.
#' For \code{calcSupermarkup}, \code{constrained = FALSE} (default) gives the
#' unconstrained leader optimum. \code{TRUE} gives the fitted markup.
#' \code{ownerToMatrix(control = TRUE)} pools coalition control. A logical
#' \code{exclude} removes products from pooling while preserving their ownership.
#' @return \code{calcPriceLeadershipParams} returns prices, level supermarkup,
#' one-period firm payoffs per consumer, critical discount factors, full slack
#' and the timing parameters used. It also reports pre-merger calibration
#' residuals (implied minus observed proportional margin, so 0.01 means
#' one percentage point above the observation) and the source of
#' the pre-merger markup. \code{observedSharesPre} and \code{impliedSharesPre}
#' are quantity shares at observed prices, and \code{shareResidualPre} is their
#' difference (implied less observed). Both price vectors retain product labels
#' and report \code{NA} for exits. \code{calcSlack} returns firm-level discounted slack
#' per consumer. With unidentified timing it warns and returns the immediate
#' cooperation payoff less deviation payoff. This difference alone cannot
#' establish whether coordination is sustainable.
#' @seealso For margin discrepancies and critical factors, see \dQuote{What observations identify} in \code{vignette("price-leadership", package = "coordination")}.
#' \code{\link{ple}}, \code{\link{ple_equilibrium}}
#' @examples
#' fit <- ple(
#'   prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
#'   margins = c(.40, NA, .35, .25), ownerPre = c("A", "A", "B", "C"),
#'   coalitionPre = 1:3, leader = "A", insideSize = 1000,
#'   ownerPost = c("A", "A", "B", "B"), coalitionPost = 1:4
#' )
#' calcPriceLeadershipParams(fit)[c("supermarkup", "critical")]
NULL

#' @rdname leadership-results
#' @export
setGeneric("calcPriceLeadershipParams", function(object, ...) standardGeneric("calcPriceLeadershipParams"))
#' @rdname leadership-results
#' @export
setGeneric("calcSupermarkup", function(object, ...) standardGeneric("calcSupermarkup"))

ple_state <- function(object, preMerger = TRUE, ...) {
  if (length(list(...))) stop("Unrecognized leadership result arguments")
  spec <- object@leadership
  ans <- if (preMerger) spec$pre else spec$post
  ans$markupSourcePre <- spec$markupSource
  ans$timingSource <- spec$timingSource
  ans$calibrationStatusPre <- spec$status
  ans$marginResidualPre <- spec$marginResidual
  ans$observedSharesPre <- setNames(object@shares, object@labels)
  ans$impliedSharesPre <- spec$impliedShares
  if (!is.null(spec$impliedShares))
    ans$shareResidualPre <- spec$impliedShares - ans$observedSharesPre
  inactive <- if (preMerger) rep(FALSE, length(object@labels)) else !object@subset
  ans$prices <- setNames(replace(ans$prices, inactive, NA_real_), object@labels)
  ans$bertrand <- setNames(replace(ans$bertrand, inactive, NA_real_), object@labels)
  ans
}
ple_prices <- function(object, preMerger = TRUE, regime = "constrained", firm = NULL, ...) {
  if (length(list(...))) stop("Unrecognized price regime arguments")
  state <- ple_state(object, preMerger)
  g <- ple_object_market(object, preMerger)
  p <- switch(match.arg(regime, c("constrained", "bertrand", "deviation", "coordination")),
    constrained = state$prices, bertrand = state$bertrand,
    deviation = {
      if (length(firm) != 1L || !firm %in% g$firms) stop("Specify a coalition firm for deviation")
      ple_response(g, state$prices, which(g$active & g$owner == firm))
    },
    coordination = {
      g$owner[g$coalition] <- paste(g$owner, collapse = "|")
      ple_response(g, state$prices, which(g$active))
    })
  setNames(replace(p, !g$active, NA_real_), object@labels)
}
ple_margins <- function(object, preMerger = TRUE, level = FALSE, ...) {
  p <- ple_prices(object, preMerger, ...)
  cost <- if (preMerger) object@mcPre else object@mcPost
  (if (object@output) 1 else -1) * (p - cost) / if (level) 1 else p
}
ple_surplus <- function(object, preMerger = TRUE, ...) {
  g <- ple_object_market(object, preMerger)
  p <- ple_prices(object, preMerger, ...)
  size <- object@mktSize
  if (is.na(size)) {
    warning("Missing insideSize: reporting surplus per potential customer")
    size <- 1
  }
  setNames(replace(ple_profits(g, p) * size, !g$active, NA_real_), object@labels)
}
ple_supermarkup <- function(object, preMerger = TRUE, constrained = FALSE, ...) {
  state <- ple_state(object, preMerger)
  if (constrained) return(state$supermarkup)
  if (!is.null(state$unconstrained)) return(state$unconstrained)
  ple_solution(ple_object_market(object, preMerger), .999999)$unconstrained
}
#' @rdname leadership-results
#' @export
calcSlack <- function(object, preMerger = TRUE, ...) {
  s <- ple_state(object, preMerger)
  if (anyNA(s$timingParam)) {
    warning("Timing parameter not specified: returning one-period cooperation less deviation profit")
    return(setNames(s$payoffs[, "Coord"] - s$payoffs[, "Defect"], rownames(s$payoffs)))
  }
  s$slackValues
}

#' @rdname leadership-results
#' @export
setMethod("calcPrices", "PriceLeadership", ple_prices)

#' @rdname leadership-results
#' @export
setMethod("calcPrices", "PriceLeadershipBLP", ple_prices)

#' @rdname leadership-results
#' @export
setMethod("calcMargins", "PriceLeadership", ple_margins)

#' @rdname leadership-results
#' @export
setMethod("calcMargins", "PriceLeadershipBLP", ple_margins)

#' @rdname leadership-results
#' @export
setMethod("calcProducerSurplus", "PriceLeadership", ple_surplus)

#' @rdname leadership-results
#' @export
setMethod("calcProducerSurplus", "PriceLeadershipBLP", ple_surplus)

#' @rdname leadership-results
#' @export
setMethod("calcSupermarkup", "PriceLeadership", ple_supermarkup)

#' @rdname leadership-results
#' @export
setMethod("calcSupermarkup", "PriceLeadershipBLP", ple_supermarkup)

#' @rdname leadership-results
#' @export
setMethod("calcPriceLeadershipParams", "PriceLeadership", ple_state)

#' @rdname leadership-results
#' @export
setMethod("calcPriceLeadershipParams", "PriceLeadershipBLP", ple_state)

#' @rdname leadership-results
#' @export
setMethod("ownerToMatrix", "PriceLeadership", ple_control)

#' @rdname leadership-results
#' @export
setMethod("ownerToMatrix", "PriceLeadershipBLP", ple_control)

#' @rdname leadership-results
#' @export
setMethod("calcSlopes", "PriceLeadership", ple_calibrate)

#' @rdname leadership-results
#' @export
setMethod("calcSlopes", "PriceLeadershipBLP", ple_calibrate)

#' @rdname leadership-results
#' @export
setMethod("calcMC", "PriceLeadership", function(object, preMerger = TRUE) if (preMerger) object@mcPre else object@mcPost)

#' @rdname leadership-results
#' @export
setMethod("calcMC", "PriceLeadershipBLP", function(object, preMerger = TRUE) if (preMerger) object@mcPre else object@mcPost)
