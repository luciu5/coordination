# coordination

Would a merger make collusion easier to sustain? Would the same merger
raise prices if one firm moved first and its rivals followed?

`coordination` builds on [antitrust](https://github.com/oligopod/antitrust)
to study these counterfactuals. Compare the incentives to follow a price
leader or to deviate from a collusive agreement. For noncooperative markets,
model firms that move in sequence or face a competitive fringe.

[Release notes](NEWS.md) · [Report a bug](https://github.com/oligopod/coordination/issues/new?template=bug_report.yml)

Start with [Leadership, coordination and merger effects](vignettes/coordination.Rmd) to choose a game. Run `coordination::supportedModels()` for a table of interfaces and supported changes.

## Installation

In a fresh R session, install from [R-universe](https://oligopod.r-universe.dev/packages).

```r
install.packages("coordination", repos = c(
  oligopod = "https://oligopod.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
))
```

For GitHub development builds, use the [shared installer](https://github.com/oligopod/ioverse).
It builds guides with Pandoc by default. Set `build_vignettes = FALSE` to skip them.

```r
source("https://raw.githubusercontent.com/oligopod/ioverse/main/tools/install_ioverse.R")
install_ioverse("coordination")
```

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

For Stackelberg and core-fringe games, choose the game with
`coordination::role_spec()` and pass the specification and baseline data to
`coordination::calibrate_model()`. The direct constructors fit the same games.
Use `antitrust::simulate()` for changes and `compare()` for solved predictions.
Use `antitrust::calibrate()` for the simultaneous Bertrand benchmark.

## A small ownership scenario

A and B set prices strategically. C and D take the market demand index as
given. A buys B. The shares sum to .80, leaving .20 for the outside good.

```r
library(coordination)
fit <- coordination::core_fringe(
  prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
  margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
  corePre = c("A", "B"), conduct = "bertrand", insideSize = 1000
)
proposal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
merger <- antitrust::simulate(fit, proposal)
round(100 * antitrust::calcPriceDelta(merger), 2)
```

A raises its two prices by 8.34% and 9.10%. C and D sell more at unchanged
prices because their costs and atomistic Logit markups stay fixed. Under
simultaneous Bertrand pricing, the same rivals raise prices by 0.81% and
0.93%. The [role-games guide](vignettes/role-games.Rmd)
compares the four games and checks their pricing conditions.

## Task guides

Coordination's source guides are linked below. The
[antitrust documentation site](https://oligopod.github.io/antitrust/) provides
rendered guides for the shared dependency. An ordinary installation does not
require a document builder.

| Question | Guide |
| --- | --- |
| Which coordination or role model fits my question? | [Leadership, coordination and merger effects](vignettes/coordination.Rmd) |
| What do prices and margins identify about leadership? | [Prices, timing and identification](vignettes/price-leadership.Rmd) |
| Can participating firms sustain coordination? | [Grim Trigger](vignettes/grim-trigger.Rmd) |
| How do leader/core roles affect an ownership scenario? | [Noncooperative roles](vignettes/role-games.Rmd) |

## Model-specific notes

- **Discount factors.** Supplied `ple()` timing factors must be strictly
  between zero and one. Grim Trigger also permits zero.
- **Margin diagnostics.** Price leadership reports implied minus observed
  proportional margins. Core-fringe calibration reports observed minus implied.
  A difference of 0.01 is one percentage point. For Bertrand models,
  `antitrust::calcDiagnostics()` reports 100 times (1 - observed / implied).
- **BLP support.** Price leadership supports BLP demand. Grim Trigger supports
  Logit and CES (including nested and ALM), linear, and log-linear demand; BLP
  is excluded because a stationary portfolio price can miss a profitable
  deviation.
- **Price-leadership conventions.** Both leadership constructors use ordinary
  Bertrand reference prices and the same default leadership regime (refit
  earlier objects to compare under the current regime). Named discount factors
  refer to original owner IDs; the price-leadership guide reproduces a
  published positive-markup equilibrium.
- **Reference and examples.** All teaching examples use public APIs and
  in-memory inputs. The
  [model reference](https://github.com/oligopod/coordination/blob/main/doc/coordination-model-reference.md)
  covers identification, portfolio deviations, and deterministic BLP
  integration.

## References

Mansley, Miller, Sheu and Weinberg (2023).
[A Price Leadership Model for Merger Analysis](https://doi.org/10.1016/j.ijindorg.2023.102975).
