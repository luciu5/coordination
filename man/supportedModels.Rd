\name{supportedModels}
\alias{supportedModels}
\title{Discover coordination models and scenario capabilities}
\usage{supportedModels()}
\description{List supported combinations without constructing a game.}
\value{One row per demand, conduct and interface. Calibration means observed
inputs are supported. Specification means demand and costs can both be supplied.
ALM refers to accepted static markets for Grim Trigger. Ownership, cost and
exit flags describe direct changes. For Grim Trigger first simulate the
underlying market. Path indicates support for sequential counterfactuals.}
\examples{
coordination::supportedModels()
}
