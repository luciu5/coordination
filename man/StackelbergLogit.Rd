\name{StackelbergLogit}
\alias{StackelbergLogit-class}
\alias{StackelbergCES-class}
\alias{stackelberg}
\alias{stackelberg_followers}
\alias{stackelberg_response}
\alias{stackelberg_residuals}
\alias{stackelberg_simulate}
\alias{calcSlopes,StackelbergLogit-method}
\alias{calcMargins,StackelbergLogit-method}
\alias{calcMC,StackelbergLogit-method}
\alias{calcPrices,StackelbergLogit-method}
\alias{calcSlopes,StackelbergCES-method}
\alias{calcMargins,StackelbergCES-method}
\alias{calcMC,StackelbergCES-method}
\alias{calcPrices,StackelbergCES-method}
\title{Firm-level Stackelberg Logit and CES games}
\description{
  Constructs and analyzes a noncooperative firm-level Stackelberg game with
  Logit or CES demand.  \code{StackelbergLogit} and \code{StackelbergCES}
  extend \code{antitrust}'s corresponding demand classes.  This API is separate from the legacy linear/log-linear
  \code{antitrust::stackelberg} constructor and from coordination's
  PriceLeadership model.
}
\usage{
stackelberg(prices, shares, margins = rep(NA_real_, length(prices)), ownerPre,
  ownerPost = ownerPre, leadersPre, leadersPost = NULL,
  demand = c("logit", "ces"), conduct = c("bertrand", "cournot"),
  output = TRUE, insideSize = 1, normIndex = NA, priceOutside = 0,
  mcDelta = rep(0, length(prices)), subset = rep(TRUE, length(prices)),
  priceStart = prices, labels = paste0("Prod", seq_along(prices)),
  weights = rep(1, length(prices)), alpha = NULL, gamma = NULL,
  control.slopes = list(), control.equ = list(),
  price_domain = NULL,
  revenueRetentionPre = rep(1, length(prices)),
  revenueRetentionPost = revenueRetentionPre, ...)
stackelberg_followers(object, leaderActions, preMerger = TRUE, start = NULL,
  subset = NULL)
stackelberg_response(object, preMerger = TRUE,
  method = c("analytic", "implicit"))
stackelberg_residuals(object, preMerger = TRUE, prices = NULL,
  quantities = NULL)
stackelberg_simulate(object,
  ownerPost = object@firmOwnerPost, leadersPost = NULL,
  mcDelta = object@mcDelta, subset = object@subset,
  revenueRetentionPost = antitrust::getRetention(object, FALSE), ...)
}
\arguments{
  \item{prices}{Observed product prices, or an active/full price vector for
    residual diagnostics.}
  \item{shares, margins}{Observed unconditional
    quantity shares for Logit or revenue shares for CES, and proportional observed margins.}
  \item{ownerPre, ownerPost}{One firm ID per product before and after the
    intervention. For \code{stackelberg_simulate()}, a named post-ownership
    vector may update only the listed products. Partial-control matrices are
    unsupported.}
  \item{leadersPre, leadersPost}{Firm IDs that choose in the first stage.
    Changed post ownership requires an explicit \code{leadersPost}.}
  \item{conduct}{Either \code{"bertrand"} or \code{"cournot"}.}
  \item{demand}{Either \code{"logit"} or output-market \code{"ces"}.}
  \item{output}{Logical output-market indicator. CES requires \code{TRUE};
    Logit retains its output/input sign convention.}
  \item{insideSize}{Observed inside quantity for Logit and inside expenditure
    (nominal market size) for CES.}
  \item{normIndex}{Must be \code{NA}; this API uses an explicit outside good.}
  \item{priceOutside}{Fixed outside-good price. The displayed default of zero
    applies to Logit. For \code{demand = "ces"}, omit \code{priceOutside}
    to use 1 or supply a strictly positive price. Explicit zero is invalid.}
  \item{mcDelta}{Proportional marginal-cost/value changes for the post state.}
  \item{revenueRetentionPre,revenueRetentionPost}{Positive finite fractions of
    gross revenue retained by each product's seller. Values above one denote
    subsidies. Costs and observed margins use effective cost (physical cost
    divided by retention). Changing retention does not itself change the
    effective-cost slots; supply the corresponding \code{mcDelta} as well.
    Retention is distinct from ownership. Mixed retention within a firm uses
    weighted profit equations and implicit follower responses.}
  \item{subset}{Products active in the post state.}
  \item{priceStart}{Positive starting prices for equilibrium solving.}
  \item{labels}{Product labels.}
  \item{alpha}{Optional positive Logit magnitude. A signed output coefficient of
  -1.5 requires \code{alpha = 1.5}. The model uses a negative signed slope for
  output demand and a positive slope for input supply. Omit to fit from margins.}
  \item{gamma}{Optional CES elasticity, strictly greater than one. If omitted,
    it is calibrated from all usable positive observed margins.}
  \item{price_domain}{Input Logit Bertrand and Cournot default to finite real counterfactual rates.
Set \code{price_domain = "positive"} to require positive rates.
Output markets and CES use the positive domain.}
  \item{weights}{Nonnegative product weights used by WLS calibration.}
  \item{control.slopes, control.equ}{Optional named solver-control lists.
    Set \code{control.equ$implicitCheck = FALSE} to skip the optional nested
    implicit equilibrium diagnostic. Simulation refreshes the post-merger check
    for each scenario. The independent comparison requires active leaders
    and followers and uniform retention within each active firm. Other scenarios
    report the check as unrun. Use
    \code{checkEquilibrium(object, level = "full")} to run independent
    price and follower-response comparisons on demand.}
  \item{object}{A \code{StackelbergLogit} or \code{StackelbergCES} object.}
  \item{leaderActions}{Prices for Bertrand or quantities for Cournot, one per
    active leader product.}
  \item{method}{Analytic or implicit-Jacobian follower response route.
    Rows correspond to follower products and columns to leader products. For
    follower first-order conditions F = 0 the matrix equals minus the inverse
    follower-action Jacobian times the leader-action Jacobian. Actions are
    prices for Bertrand and quantities for Cournot.}
  \item{preMerger}{Whether the pre-intervention state is selected.}
  \item{start}{Optional follower-action starting values.}
  \item{quantities}{Optional active or full quantity vector for Cournot
    residual diagnostics.}
  \item{...}{Reserved. Unsupported constructor and counterfactual arguments raise an error.}
}
\value{
  \code{stackelberg} returns a \code{StackelbergLogit} or \code{StackelbergCES}
  object.  The follower,
  response, and residual helpers return lists or matrices containing full
  choices, prices, quantities, responses, and diagnostics.
}
\seealso{
Compare leader assignments under \dQuote{Does it matter who leads?} in \code{vignette("role-games", package = "coordination")}.
\link{coordination-counterfactuals}, \link[antitrust]{Logit-class},
  \link[antitrust]{stackelberg}}
\examples{
fit <- coordination::stackelberg(
  prices = c(2, 2.25, 2.5), shares = c(.34, .25, .18),
  ownerPre = c("A", "B", "C"), leadersPre = "A", alpha = 1.4
)
merged <- stackelberg_simulate(fit, ownerPost = c(Prod2 = "A"), leadersPost = "A")
antitrust::calcPrices(merged, preMerger = FALSE)
stackelberg_residuals(merged, preMerger = FALSE)$max
}
