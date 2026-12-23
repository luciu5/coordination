#' MillerCoors and US beer price leadership
#'
#' SABMiller and Molson Coors combined their US operations in the
#' MillerCoors joint venture. In the five-brewer model, Anheuser-Busch
#' InBev (ABI) leads the domestic brewers in setting a common markup above
#' Bertrand prices. Modelo and Heineken remain outside the coalition.
#'
#' The example compares the common markup before and after the joint
#' venture. As in Table 1, the outside option accounts for half the market.
#' The example fits a simple Logit model with a common timing parameter and
#' holds marginal costs constant.
#'
#' The paper uses nested demand and additional calibration targets,
#' including diversion between domestic and foreign beers. Compare the
#' fitted markups with the paper's estimates for the scenario without
#' efficiency gains. Both sets of estimates are model predictions.
#'
#' On June 5, 2008, the DOJ announced it had closed its investigation of the
#' proposed US joint venture without a challenge.
#' \href{https://www.justice.gov/archive/opa/pr/2008/June/08-ag-503.html}{DOJ closing statement}.
#'
#' @format Five rows with premerger \code{brewer}, postmerger owner
#' \code{post}, 2007 dollar \code{price}, conditional volume \code{share}
#' and calibrated marginal \code{cost} in the same units as price.
#' @source \insertCite{mansley2023;textual}{coordination}, Table 1 supplies prices, conditional volume shares,
#' calibrated costs, coalition membership and the outside share. Table 4
#' supplies the benchmark supermarkups before and after the joint venture.
#' @references \insertAllCited{}
#' @seealso \code{\link{ple}}, \code{\link{calcSupermarkup}}
#' @examples
#' d <- millerCoors
#' fit <- with(d, ple(prices = price, shares = share * 0.5,
#'   margins = 1 - cost / price, ownerPre = brewer, ownerPost = post,
#'   coalitionPre = 1:3, coalitionPost = 1:3, leader = "ABI"))
#' fitted <- vapply(c(TRUE, FALSE), function(pre) {
#'   calcSupermarkup(fit, preMerger = pre, constrained = TRUE)
#' }, numeric(1))
#' data.frame(period = c("Before", "After"), fitted, paper = c(1.20, 1.73))
"millerCoors"
