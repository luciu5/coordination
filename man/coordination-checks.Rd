\name{coordination-checks}
\alias{coordination-checks}
\alias{checkEquilibrium}
\alias{checkEquilibrium,CoordinationRoleModel-method}
\alias{checkEquilibrium,LeadershipModel-method}
\alias{checkEquilibrium,CounterfactualPath-method}
\alias{checkEquilibrium,LeadershipSolution-method}
\alias{checkEquilibrium,GrimPayoffs-method}
\title{Check strategic choices and incentives}
\description{Check stored strategic outcomes and distinguish pricing errors from incentives to deviate.}
\usage{
checkEquilibrium(object, level = c("basic", "full"), tolerance = 1e-6)
}
\arguments{
\item{object}{A supported coordination result.}
\item{level}{Basic checks or additional Stackelberg and price leadership checks.}
\item{tolerance}{A positive finite numerical tolerance.}
}
\details{
Use the generic on a role game, a path, a fitted price leadership
model, a known-primitives solution or a complete Grim Trigger payoff table.
The role methods check normalized leader and follower or core and fringe
conditions. A level residual replaces an undefined signed-rate normalization.
Full Stackelberg checks solve the implicit equilibrium again and compare
its prices with the stored active prices. They also compare the analytic
and implicit follower responses at the stored prices. Each value is the
largest absolute difference, compared with \code{tolerance}. These checks
run even if \code{implicitCheck} was disabled at construction. A stage
with only one active role or unequal retention within an active firm
reports \code{unavailable} for the independent comparison.
Both levels check the same core-fringe conditions. Paths check the initial
baseline and each solved step. Other games use the parent path method.

Leadership checks cover the Bertrand baseline, the common markup, fringe
responses and each firm's discounted incentive slack. Full checks also
recompute portfolio payoffs and reproduce the leader's optimum for a solved
game with known timing. They cannot establish global optimality. Historical
timing and proportional margin discrepancies are reported separately.
Supplied PLE discount factors lie in (0, 1). Grim Trigger also allows zero.
PLE reports implied minus observed proportional margins, while core-fringe
calibration stores observed minus implied in \code{diagnostics$residuals}.
In both cases 0.01 is one percentage point. The Bertrand margin column in
\code{antitrust::calcDiagnostics()} uses \code{100 * (1 - observed / implied)}.

For Grim Trigger the product column identifies each firm by its first
product index. Gains are summed within the portfolio after discounting.
Only the complete table retains the information needed for this check.
A negative slack beyond tolerance is reported as unsustainable, distinct
from numerical failure. Missing timing is unavailable. Use the original
IC column for an exact weak inequality without a numerical tolerance.
}
\value{A data frame with stage, check, product or firm, value, tolerance, status and message. Status can be pass, fail, error, info, unsustainable or unavailable.}
\seealso{
See \dQuote{Check the result} in \code{vignette("coordination", package = "coordination")}.
}
\examples{
game <- ple_equilibrium(c(3, 3, 1), -1.5, c(0, 0, 1.25),
                        LETTERS[1:3], 1:3, "A", .4)
checkEquilibrium(game, "full")
}
