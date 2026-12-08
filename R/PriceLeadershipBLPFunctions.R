## Price Leadership with BLP (random-coefficients) demand.
##
## PriceLeadershipBLP extends antitrust's LogitBLP. The BLP mean-utility
## recovery (calcMeanval) and integration-rule selection (calcBLPintegration)
## are provided by antitrust as public API; this file adds only the
## coordinated-effects layer (supermarkup / timing / IC calibration) on top,
## reusing the PriceLeadership methods via inheritance/delegation.


#'@rdname PriceLeadership-Functions
#'@param integration BLP integration rule for \code{ple.blp}: one of
#'  \code{"auto"}, \code{"gauss-hermite"}, \code{"monte-carlo"}, or
#'  \code{"provided"}.
#'@param nNodes Number of Gauss-Hermite quadrature nodes (when
#'  \code{integration = "gauss-hermite"}).
#'@param nDraws Number of Monte Carlo draws (when
#'  \code{integration = "monte-carlo"}).
#'@param consDraws Optional user-supplied one-dimensional BLP integration points.
#'@param integrationPoints Optional user-supplied matrix of standardized BLP
#'  integration points. Each row is one consumer draw and each column is an
#'  active heterogeneous factor; use this for two-dimensional integration.
#'@param integrationWeights Optional non-negative weights for supplied BLP
#'  integration points; normalized to sum to one.
#'@param slopes For \code{ple.blp}, a list of pre-calibrated BLP demand
#'  parameters (e.g. \code{alpha}/\code{alphaMean}, \code{sigma},
#'  \code{sigmaNest}). Omit \code{meanval} to invert the observed shares.
#'  Supplied mean utilities must reproduce those shares at observed prices
#'  using the specified integration rule (maximum absolute log-share error
#'  of \code{1e-8}). Failed share inversion stops calibration.
#'@export
ple.blp <- function(
  prices,
  shares,
  margins = NULL,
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
  integration = c("auto", "gauss-hermite", "monte-carlo", "provided"),
  nNodes = NULL,
  nDraws = NULL,
  consDraws = NULL,
  integrationPoints = NULL,
  integrationWeights = NULL,
  slopes,
  control.slopes,
  control.equ,
  labels = paste("Prod",1:length(prices),sep=""),
  ...,
  leader = NULL, leaderPost = NULL
){

  shareInside <- ple_inside_share(shares, normIndex)
  nprods <- length(prices)
  integration_missing <- missing(integration)
  integration <- match.arg(integration)

  if (!is.list(slopes)) {
    stop("'slopes' must be a list of BLP demand parameters.")
  }
  stored_rule <- slopes$integration
  stored_factor_order <- slopes$factorOrder
  stored_nodes_per_axis <- slopes$nodesPerAxis
  stored_n_nodes <- slopes$nNodes
  if (!missing(nDraws) && identical(integration, "auto")) {
    ## Preserve the historical meaning of nDraws in the legacy public API.
    integration <- "monte-carlo"
  }
  if (!is.null(nDraws) && !identical(integration, "monte-carlo")) {
    stop("'nDraws' is only valid with integration = 'monte-carlo'; use 'nNodes' for Gauss-Hermite.")
  }
  if (!is.null(nNodes) && !identical(integration, "gauss-hermite")) {
    stop("'nNodes' is only valid with integration = 'gauss-hermite'.")
  }
  ## calcMeanval() retains both the canonical matrix and the legacy numeric
  ## price-draw alias on a fitted multidimensional object.  Treat that
  ## materialized state as canonical when it is passed back into ple.blp().
  canonical_points <- !is.null(slopes$integrationPoints) &&
    isTRUE(slopes$integrationWeightsNormalized)
  if (canonical_points) {
    slopes$consDraws <- NULL
    slopes$draws <- NULL
  }
  slopes_points <- if (!is.null(slopes$integrationPoints)) {
    "integrationPoints"
  } else {
    c(
      if (!is.null(slopes$consDraws)) "consDraws",
      if (!is.null(slopes$draws)) "draws"
    )
  }
  if (!is.null(integrationPoints) && length(slopes_points)) {
    stop("BLP integration points were supplied both in 'slopes' and the explicit integration-point argument.")
  }
  if (!is.null(consDraws) && length(slopes_points)) {
    stop("BLP integration points were supplied both in 'slopes' and 'consDraws'.")
  }
  if (!is.null(integrationPoints) && !is.null(consDraws)) {
    stop("supply BLP integration points through either 'integrationPoints' or 'consDraws', not both.")
  }
  if (!is.null(integrationWeights) &&
      (!is.null(slopes$integrationWeights) || !is.null(slopes$drawWeights))) {
    stop("BLP integration weights were supplied both in 'slopes' and 'integrationWeights'.")
  }

  if (!is.null(integrationPoints)) slopes$integrationPoints <- integrationPoints
  if (!is.null(consDraws)) slopes$consDraws <- consDraws
  if (!is.null(integrationWeights)) slopes$integrationWeights <- integrationWeights
  if (!is.null(nNodes)) slopes$nNodes <- nNodes
  if (!is.null(nDraws)) slopes$nDraws <- nDraws
  supplied_points <- if (!is.null(slopes$integrationPoints)) {
    slopes$integrationPoints
  } else if (!is.null(slopes$draws)) {
    slopes$draws
  } else {
    slopes$consDraws
  }
  if (!is.null(slopes$nDraws) && !is.null(supplied_points) &&
      slopes$nDraws != if (is.matrix(supplied_points)) {
        nrow(supplied_points)
      } else {
        length(supplied_points)
      }) {
    stop("'nDraws' must equal the number of supplied BLP integration points.")
  }
  if (!is.null(slopes$nDraws) && isTRUE(integration_missing) &&
      is.null(slopes$integrationPoints) && is.null(slopes$consDraws) &&
      is.null(slopes$draws)) {
    integration <- "monte-carlo"
  }
  slopes$integration <- integration
  integration_result <- calcBLPintegration(slopes)
  ## Keep the canonical antitrust representation: a one-dimensional rule is
  ## stored as numeric consDraws, while a multidimensional rule is stored as
  ## matrix integrationPoints.  Passing a matrix through consDraws makes the
  ## shared antitrust materializer reject it as an ambiguous legacy alias.
  if (is.null(integration_result$integrationPoints)) {
    slopes$consDraws <- as.numeric(integration_result$draws)
    slopes$integrationPoints <- NULL
  } else {
    slopes$integrationPoints <- integration_result$integrationPoints
    slopes$consDraws <- NULL
  }
  ## Remove the alternate legacy alias after canonicalization so a supplied
  ## matrix can never be reinterpreted as one-dimensional draws downstream.
  slopes$draws <- NULL
  slopes$drawWeights <- integration_result$weights
  slopes$integrationWeights <- integration_result$weights
  slopes$integrationWeightsNormalized <- TRUE
  reused_rule <- canonical_points && isTRUE(integration_missing) &&
    length(stored_rule) == 1L &&
    stored_rule %in% c("gauss-hermite", "monte-carlo", "provided")
  rule <- if (reused_rule) stored_rule else integration_result$rule
  factor_order <- if (reused_rule && !is.null(stored_factor_order)) {
    stored_factor_order
  } else {
    integration_result$factorOrder
  }
  nodes_per_axis <- if (reused_rule && !is.null(stored_nodes_per_axis)) {
    stored_nodes_per_axis
  } else {
    integration_result$nodesPerAxis
  }
  slopes$integration <- rule
  slopes$factorOrder <- factor_order
  slopes$nodesPerAxis <- nodes_per_axis
  slopes$nNodes <- if (identical(rule, "gauss-hermite")) {
    if (!is.null(nodes_per_axis)) nodes_per_axis else stored_n_nodes
  } else {
    NULL
  }
  nDraws <- integration_result$nDraws
  slopes$nDraws <- nDraws

  # Logit requires a finite margin on construction. Without observed
  # margins keep that fact separately and materialize the implied margins
  # after calibration under the zero-wedge assumption.
  if (!is.null(margins) && length(margins) != nprods)
    stop("margins must contain one observation per product")
  marginsProvided <- !is.null(margins) && !all(is.na(margins))
  marginsForClass <- if(marginsProvided) margins else rep(1 / nprods, nprods)

  ## Create object - validity method will check coalition, slopes, set defaults, etc.
  ## Note: slopes contains pre-calibrated BLP demand parameters
  result <- new("PriceLeadershipBLP",
                prices = prices,
                shares = shares,
                margins = marginsForClass,
                normIndex = normIndex,
                ownerPre = ownerPre,
                ownerPost = ownerPost,
                coalitionPre = coalitionPre,
                coalitionPost = coalitionPost,
                timingParam = timingParam,
                insideSize = insideSize,
                output = output,
                mcDelta = mcDelta,
                subset = subset,
                priceOutside = priceOutside,
                priceStart = priceStart,
                shareInside = shareInside,
                slopes = slopes,
                nDraws = nDraws,
                labels = labels)

  if(!marginsProvided){
    result@margins <- rep(NA_real_, nprods)
  }

  if (!missing(control.slopes) && length(control.slopes))
    stop("control.slopes is unused. For BLP use contractionTol and contractionMaxIter in slopes.")
  if(!missing(control.equ)){
    result@control.equ <- control.equ
  }

  if (length(list(...))) stop("Unrecognized constructor arguments")
  ple_init(result, leader, leaderPost, if (missing(control.equ)) list() else control.equ, isMax)
}
