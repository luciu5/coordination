#' MillerCoors and US beer price leadership
#'
#' SABMiller and Molson Coors combined their US operations in MillerCoors.
#' In this five-brewer model, ABI leads the domestic brewers in setting a
#' common markup above Bertrand prices. Modelo and Heineken remain outside
#' the coalition.
#'
#' The example assigns half the market to the outside option as in Table 1.
#' It fits plain Logit with a common timing parameter and holds costs fixed.
#' The paper uses nested demand and additional calibration targets, including
#' diversion between domestic and foreign beer. Its no-efficiency results
#' provide a model comparison. Neither series measures realized merger effects.
#'
#' On June 5, 2008, the DOJ announced it had closed its investigation of the
#' proposed US joint venture without a challenge.
#' \href{https://www.justice.gov/archive/opa/pr/2008/June/08-ag-503.html}{DOJ closing statement}.
#'
#' @format Five rows with premerger \code{brewer}, postmerger owner
#' \code{post}, 2007 dollar \code{price}, conditional volume \code{share}
#' and calibrated marginal \code{cost} in the same units as price.
#' @source Mansley, Miller, Sheu and Weinberg (2023), A price leadership
#' model for merger analysis, Tables 1 and 4,
#' \doi{10.1016/j.ijindorg.2023.102975}.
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
