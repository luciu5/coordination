\name{role_spec}
\alias{role_spec}
\alias{calibrate_model}
\alias{specify_model}
\title{Choose a noncooperative role game for calibration}
\usage{
role_spec(game, demand = "logit", conduct = "bertrand")
}
\arguments{
\item{game}{Either \code{"stackelberg"} or \code{"core_fringe"}.}
\item{demand}{Either \code{"logit"} or \code{"ces"}.}
\item{conduct}{Either \code{"bertrand"} or \code{"cournot"}.}
}
\description{
Choose the game before providing observations to the shared
\code{\link[antitrust]{calibrate_model}} generic.
}
\details{
Supply named baseline inputs as in \code{\link{stackelberg}} or
\code{\link{core_fringe}}, including firm IDs for leaders or core firms.
Estimate the slope using margins or supply a positive Logit magnitude
\code{alpha} or CES elasticity \code{gamma}. Simulate changes to ownership,
costs or roles separately. Structural construction with
\code{\link[antitrust]{specify_model}} is unavailable for these games.
}
\value{A \code{coordination_role_spec} containing the game, demand and conduct.
Calibration returns the same object as the corresponding role constructor.}
\examples{
spec <- role_spec("stackelberg")
fit <- calibrate_model(spec, prices = c(2, 2.2, 2.4, 2.6),
  shares = c(.15, .10, .10, .08), ownerPre = c("A", "A", "B", "C"),
  leadersPre = "A", alpha = 1.5)
}
