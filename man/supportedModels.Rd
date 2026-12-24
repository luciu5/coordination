\name{supportedModels}
\alias{supportedModels}
\title{Discover coordination models and scenario capabilities}
\usage{supportedModels()}
\description{List supported combinations without constructing a game.}
\details{Use \code{\link{role_spec}()} with \code{\link{calibrate_model}()} to fit
a Stackelberg or core-fringe baseline. Use \code{\link{compare}()} to
compare solved role games or changes along their counterfactual paths.}
\value{One row per demand, conduct and interface. Calibration means observed
inputs are supported. Specification means demand and costs can both be supplied.
ALM refers to accepted static markets for Grim Trigger. Ownership, cost and
exit flags describe direct changes. For Grim Trigger first simulate the
underlying market. Path indicates support for sequential counterfactuals.
The logical columns \code{path}, \code{ownership}, \code{costs},
\code{entry}, \code{exit}, \code{quality}, \code{tariff} and \code{quota}
indicate support for sequential scenarios and individual changes.
\code{welfare} indicates consumer compensating variation for a solved
scenario with suitable inputs. Flags do not guarantee every combination.
\code{validation} identifies the main economic condition checked by
\code{checkEquilibrium()}. \code{full_check} names the extra test for
eligible cases or \code{none}. Neither column certifies a particular solution.
Here \code{simulate} denotes shared simulation for role games. Repeated-game incentives use separate interfaces.}
\examples{
coordination::supportedModels()
}
