# coordination

The package models how mergers change pricing incentives when firms can
coordinate repeatedly, move sequentially or compete against an atomistic
fringe. Demand, costs and ownership conventions build on the R package
**antitrust**.

## Development installation

Install the compatible antitrust candidate before coordination.

```r
remotes::install_github("luciu5/antitrust")
remotes::install_github("luciu5/coordination")
```

## Available games

| Model | Public entry point | Demand and conduct |
| --- | --- | --- |
| Price leadership equilibrium | `ple()`, `ple.blp()` | Coordinated pricing with Logit or BLP demand |
| Grim Trigger sustainability | `calcProducerSurplusGrimTrigger()` | Repeated-game analysis for static Bertrand Logit (including nested and ALM), CES (including nested and ALM), linear and log-linear demand |
| Firm-level Stackelberg | `stackelberg()` | Noncooperative leader/follower Logit or output CES, Bertrand or Cournot |
| Core-fringe | `core_fringe()` | A noncooperative strategic core and fringe, Logit or output CES |

The role games are separate from coordinated PLE and from antitrust's legacy
quantity Stackelberg model. Their examples use explicit firm and role IDs.

## A small ownership scenario

This illustrative core-fringe game has two strategic core firms and two firms
using the atomistic MonCom fringe condition. A acquires B; C and D remain fringe.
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
merger <- coordination::core_fringe_simulate(
  fit, ownerPost = c("A", "A", "C", "D"), corePost = "A"
)
data.frame(
  price_pre = antitrust::calcPrices(fit, preMerger = TRUE),
  price_post = antitrust::calcPrices(merger, preMerger = FALSE)
)
```

Read price changes relative to each product's fitted pre-merger price. The
[role-games guide](https://github.com/luciu5/coordination/blob/main/vignettes/role-games.Rmd) explains the fringe assumption,
explicit post-merger role IDs and equilibrium diagnostics.

## Task guides

The source guides remain available while rendered documentation is prepared.
An ordinary installation does not require a document builder.

| Question | Guide |
| --- | --- |
| What do prices and margins identify about leadership? | [Prices, timing and identification](https://github.com/luciu5/coordination/blob/main/vignettes/price-leadership.Rmd) |
| Can participating firms sustain coordination? | [Grim Trigger](https://github.com/luciu5/coordination/blob/main/vignettes/grim-trigger.Rmd) |
| How do leader/core roles affect an ownership scenario? | [Noncooperative roles](https://github.com/luciu5/coordination/blob/main/vignettes/role-games.Rmd) |

## Migrating from antitrust

Use `coordination::ple()` or `coordination::ple.blp()` for observed
prices, shares and margins. For known Logit primitives use
`coordination::ple_equilibrium()`. Fit ordinary Bertrand demand using
`antitrust::logit()` and pass that object to
`coordination::calcProducerSurplusGrimTrigger(fit, coalition, discount)`.
BLP demand is supported for price leadership. Grim Trigger excludes BLP because a
stationary portfolio price can miss a profitable deviation under heterogeneous demand.
Refit earlier leadership objects to obtain new regime payoffs. Both leadership
constructors now use ordinary Bertrand reference prices and the same default
leadership regime. Named discount factors refer to the original owner IDs.
The worked guide reproduces a published positive-markup equilibrium.

Qualify `coordination::stackelberg()` for a firm-role Logit/CES game.
The legacy `antitrust::stackelberg()` has a different demand and conduct
contract. Input Logit role games allow signed counterfactual rates by default.

The [model reference](https://github.com/luciu5/coordination/blob/main/doc/coordination-model-reference.md) retains the longer
identification, portfolio and deterministic BLP notes. All teaching examples use
public APIs and in-memory inputs; no Bayesian fitting toolchain is required.

## Contributor release certification

The coordinated-release minimum is `antitrust >= 0.99.43`. Maintainers can select
**Release certification** in the workflow and supply a full 40-character
antitrust candidate SHA. That workflow verifies the selected source and records
requested and resolved revisions. Those certification inputs are separate from
the ordinary installation commands above.

## References

Mansley, Miller, Sheu and Weinberg (2023).
[A Price Leadership Model for Merger Analysis](https://doi.org/10.1016/j.ijindorg.2023.102975).
