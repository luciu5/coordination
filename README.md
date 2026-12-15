# coordination

The package models how mergers change pricing incentives when firms can
coordinate repeatedly, move sequentially or compete against an atomistic
fringe. Demand, costs and ownership conventions build on the R package
**antitrust**.

[Release notes](NEWS.md) · [Report a bug](https://github.com/luciu5/coordination/issues/new?template=bug_report.yml)

Start with [Leadership, coordination and merger effects](vignettes/coordination.Rmd) to choose a game. Run `coordination::supportedModels()` for a table of interfaces and supported changes.

## Development installation

With Pandoc available (included with RStudio), run this once in a fresh R
session. The last install rebuilds the guides even if that revision is already installed. Use antitrust 1.0.1 or later.

```r
install.packages(c("remotes", "knitr", "rmarkdown"))
remotes::install_github("luciu5/antitrust", upgrade = "never")
remotes::install_github("luciu5/coordination", build_vignettes = TRUE,
                        force = TRUE, upgrade = "never")
browseVignettes("coordination")
```

For an installation without guides, omit `build_vignettes = TRUE` and
`force = TRUE`. Pandoc is then optional.

## Choose a workflow

| Model | Use it to study | Workflow |
| --- | --- | --- |
| Firm-level Stackelberg | Strategic leaders who anticipate followers' responses under Logit or output CES, with Bertrand or Cournot actions | Fit with `coordination::stackelberg()`. Apply an antitrust `counterfactual()` with `antitrust::simulate()` and use `add_step()` for a path. |
| Core-fringe | A simultaneous strategic core facing an atomistic fringe under Logit or output CES | Fit with `core_fringe()`. Use the same antitrust counterfactual workflow for one change or a path. |
| Price leadership equilibrium | Coordinated pricing and firm-level incentive constraints with Logit or BLP demand | Use the model-specific `ple()` or `ple.blp()` constructor and read `calcPriceLeadershipParams()`. For known Logit primitives, use `ple_equilibrium()`. |
| Grim Trigger sustainability | A coalition's deviation and punishment payoffs in a repeated game | Fit an ordinary static Bertrand market with `antitrust::calibrate()` and pass the fit to `calcProducerSurplusGrimTrigger()`. For merger payoffs, pass the solved result of `antitrust::simulate()`. |

Stackelberg and core-fringe support the shared antitrust scenario and path
methods. The established price leadership and Grim Trigger interfaces have
their own scenario arguments and results. For the noncooperative role model,
qualify `coordination::stackelberg()` because antitrust also exports a quantity
model named `stackelberg()`.

## A small ownership scenario

This illustrative core-fringe game has two strategic core firms and two firms
using the atomistic MonCom fringe condition. A acquires B. C and D remain fringe.
Prices are currency per unit, and unconditional quantity shares sum to .80,
leaving a .20 outside share. This is a deterministic scenario, not an estimate
of whether coordination occurs.

```r
library(coordination)
fit <- coordination::core_fringe(
  prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
  margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
  corePre = c("A", "B"), conduct = "bertrand", insideSize = 1000
)
proposal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
merger <- antitrust::simulate(fit, proposal)
antitrust::checkEquilibrium(merger)
data.frame(
  price_pre = antitrust::calcPrices(fit, preMerger = TRUE),
  price_post = antitrust::calcPrices(merger, preMerger = FALSE)
)
```

A passing check means the pricing equations hold within tolerance. Compare
each price with its fitted pre-merger value. The
[role-games guide](https://github.com/luciu5/coordination/blob/main/vignettes/role-games.Rmd) explains
how A inherits its core role, how to specify a different role, and how to
check and continue a simulation.

## Task guides

Coordination's source guides are linked below. The
[antitrust R-universe page](https://luciu5.r-universe.dev/antitrust) provides
rendered guides for the shared dependency. An ordinary installation does not
require a document builder.

| Question | Guide |
| --- | --- |
| What do prices and margins identify about leadership? | [Prices, timing and identification](https://github.com/luciu5/coordination/blob/main/vignettes/price-leadership.Rmd) |
| Can participating firms sustain coordination? | [Grim Trigger](https://github.com/luciu5/coordination/blob/main/vignettes/grim-trigger.Rmd) |
| How do leader/core roles affect an ownership scenario? | [Noncooperative roles](https://github.com/luciu5/coordination/blob/main/vignettes/role-games.Rmd) |

## Model-specific notes

Price leadership supports BLP demand. Grim Trigger supports Logit and CES
(including nested and ALM), linear and log-linear demand. For BLP, a stationary
portfolio price can miss a profitable deviation, so that model is outside the
Grim Trigger implementation.

Refit earlier price-leadership objects to obtain comparisons under the current
regime. Both leadership constructors use ordinary Bertrand reference prices and
the same default leadership regime. Named discount factors refer to the original
owner IDs. The price-leadership guide reproduces a published positive-markup
equilibrium.

All teaching examples use public APIs and in-memory inputs. The
[model reference](https://github.com/luciu5/coordination/blob/main/doc/coordination-model-reference.md)
covers identification, portfolio deviations and deterministic BLP integration.

## References

Mansley, Miller, Sheu and Weinberg (2023).
[A Price Leadership Model for Merger Analysis](https://doi.org/10.1016/j.ijindorg.2023.102975).
