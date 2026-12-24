#' Counterfactual Analysis of Collusion, Price Leadership, and Strategic Conduct
#'
#' Assess whether a merger changes the incentive to deviate from coordinated
#' pricing. For noncooperative counterfactuals, distinguish firms that move
#' sequentially from strategic firms facing a competitive fringe.
#'
#' Use \code{\link{ple}} for observed margins or \code{\link{ple_equilibrium}}
#' for known costs and demand. Evaluate repeated-game sustainability with
#' \code{\link{calcProducerSurplusGrimTrigger}} on a static Bertrand fit.
#' Use \code{\link{stackelberg}} for strategic followers or
#' \code{\link{core_fringe}} for an atomistic fringe. The role games support
#' \link[=coordination-counterfactuals]{counterfactual paths}.
#' Use \code{\link{role_spec}()} with \code{\link{calibrate_model}()} to fit
#' a Stackelberg or core-fringe baseline. Use \code{\link{compare}()} to
#' compare solved role games or changes along their counterfactual paths.
#'
#' @details Choose a model with \code{\link{supportedModels}()} and read the
#' introductory guide with \code{vignette("coordination", package = "coordination")}.
#' Use \code{\link{checkEquilibrium}()} on a result or complete payoff table.
#'
#' \describe{
#' \item{Logit coefficients}{Supply positive magnitudes to the two role games.
#' Use a negative coefficient for output demand in \code{ple_equilibrium()}.}
#' \item{Roles}{Use firm IDs in constructors. In shared scenarios, named
#' ownership changes use product labels.}
#' \item{Coalitions}{Supply product indices. PLE requires entire portfolios.
#' Grim Trigger allows partial coverage and evaluates whole-firm deviations.}
#' \item{Patience}{PLE accepts a common factor or a vector named by owner.
#' Grim Trigger expects one entry per product.}
#' \item{Shares}{The role games take unconditional quantity shares and inside
#' units for Logit, revenue shares and inside expenditure for CES.}
#' }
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
#' @importFrom Rdpack insert_ref
#' @importFrom antitrust calcBLPintegration
#' @importFrom methods setClass setGeneric setMethod new prototype validObject callNextMethod selectMethod
#' @importFrom stats optim setNames
#' @importFrom utils modifyList
#' @importFrom BB BBsolve
#' @importFrom nleqslv nleqslv
#' @importFrom numDeriv genD
#' @keywords internal
"_PACKAGE"
