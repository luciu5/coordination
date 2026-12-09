#' Coordinated effects and strategic conduct in merger analysis
#'
#' Use \code{\link{ple}} for observed margins or \code{\link{ple_equilibrium}}
#' for known costs and demand. Evaluate repeated-game sustainability with
#' \code{\link{calcProducerSurplusGrimTrigger}} on a static Bertrand fit.
#' Use \code{\link{stackelberg}} for strategic followers or
#' \code{\link{core_fringe}} for an atomistic fringe. The role games support
#' \link[=coordination-counterfactuals]{counterfactual paths}.
#'
#' @examples
#' fit <- core_fringe(
#'   prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
#'   margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
#'   corePre = c("A", "B"), insideSize = 1000
#' )
#' proposal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
#' antitrust::calcPriceDelta(antitrust::simulate(fit, proposal))
#'
#' @importClassesFrom antitrust Logit LogitBLP Bertrand CES
#' @importMethodsFrom antitrust calcPrices calcMargins calcSlopes calcMC calcProducerSurplus calcShares calcQuantities ownerToMatrix ownerToVec calcMeanval
#' @importFrom antitrust calcBLPintegration
#' @importFrom methods setClass setGeneric setMethod new prototype validObject callNextMethod selectMethod
#' @importFrom stats optim setNames
#' @importFrom utils modifyList
#' @importFrom BB BBsolve
#' @importFrom nleqslv nleqslv
#' @importFrom numDeriv genD
#' @keywords internal
"_PACKAGE"
