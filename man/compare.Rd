\name{compare}
\alias{compare}
\alias{comparison_data,StackelbergLogit-method}
\alias{comparison_data,StackelbergCES-method}
\alias{comparison_data,CoreFringeLogit-method}
\alias{comparison_data,CoreFringeCES-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\usage{
compare(..., outcomes = c("price", "quantity", "profit", "consumer_welfare",
  "government_revenue"), market = TRUE, reference = c("auto", "initial",
  "previous", "final"), tier = NULL, scenario = NULL,
  index = c("paasche", "laspeyres"), from = NULL, to = NULL)
}
\arguments{
\item{...}{A solved result or named results.}
\item{outcomes}{Outcomes to report. Use \code{"price"} for prices.}
\item{market}{Aggregate by market or use \code{FALSE} for individual products.}
\item{reference}{Compare final levels, changes from the initial state or changes
from the preceding state. Auto selects initial for one input and final for several.}
\item{tier}{Optional tier identifier.}
\item{scenario}{A label or a named vector indexed by input names.}
\item{index}{Use target (Paasche) or reference (Laspeyres) weights.}
\item{from,to}{Optional step numbers or unique labels. Zero denotes the initial state.}
}
\details{
Compare Stackelberg and core-fringe Logit or CES equilibria and their
counterfactual paths. Price leadership and Grim Trigger use separate
incentive summaries and do not support this comparison.
}
\value{A comparison table as described in \code{\link[antitrust]{compare}}.}
\examples{
fit <- core_fringe(
  prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
  margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
  corePre = c("A", "B"), insideSize = 1000
)
proposal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
result <- antitrust::simulate(fit, proposal)
compare(result, outcomes = "price", market = FALSE, reference = "initial")
}
