\name{compare}
\alias{compare}
\alias{comparison_data,StackelbergLogit-method}
\alias{comparison_data,StackelbergCES-method}
\alias{comparison_data,CoreFringeLogit-method}
\alias{comparison_data,CoreFringeCES-method}
\title{Compare solved predictions}
\description{Use \code{\link[antitrust]{compare}} for side-by-side final predictions
from named results or changes from the initial state of one path.}
\details{Compare Stackelberg and core-fringe Logit or CES equilibria. Repeated-game incentive constraints and price leadership have separate summaries.
Use \code{market = FALSE} for individual products. For within-object changes
supply \code{reference = "initial"} or \code{reference = "previous"}.
See \code{\link[antitrust]{compare}} for arguments and the result schema.}
