# Coordination and role games: model reference

This reference supplements the short [PLE identification](../vignettes/price-leadership.Rmd),
[Grim Trigger](../vignettes/grim-trigger.Rmd) and [role-game](../vignettes/role-games.Rmd)
guides. It documents existing behavior; it does not introduce new economic APIs.

## Price leadership and identification

The [published PLE model](https://doi.org/10.1016/j.ijindorg.2023.102975)
uses ordinary Bertrand prices under the firms' actual ownership as its
reference. Leadership adds a common currency amount to output prices or subtracts it
from input prices.
Each deviator best responds with its entire portfolio against fixed rivals.
Timing enters through the difference between leadership and punishment
profits in all future periods. The price-leadership vignette reproduces
Section 2.2 and shows how to distinguish binding common timing, lower
bounds, and a zero-markup identification boundary. When timing is supplied,
compare the solved deal with a solved no-deal benchmark at the same discount
factors. Observed prices may differ from both predictions.

## Grim Trigger portfolio comparison

With a common factor delta in a firm portfolio, sum single-period coordinated,
deviation and punishment profit as C,D,P. Continued coordination is preferred
when C/(1-delta) is at least D+delta*P/(1-delta). Full portfolios matter even when only
some products appear in the coalition index. Product-level factors are processed
inside the actual portfolio comparison; a scalar threshold must not be applied
without its common-factor assumption. isCollusion=TRUE changes the calibration assumption and
recalculates demand/cost, not just an output label.

## Noncooperative roles and rate domains

Stackelberg is sequential: leaders anticipate strategic followers. Core-fringe is
simultaneous with strategic core and atomistic fringe conditions. Neither is a
coordinating PLE coalition. Both use explicit firm IDs. Native one-step functions require post roles when
ownership changes. Shared paths inherit roles from surviving products unless overridden. Logit uses unconditional quantity shares and inside quantity;
CES uses unconditional revenue shares and inside expenditure, with positive
outside-good price. CES input markets are unsupported.

The shared validation code and independent signed-rate tests support price_domain
real for input Logit Bertrand and Cournot in both games. Output real-domain and
CES real-domain requests are rejected. This concerns counterfactual rates;
constructor observations and remaining model conditions still apply. At zero rates,
normalized margins can be undefined while dollar markdowns remain meaningful.
Signed revenue totals can also make revenue-share normalizations undefined.

FOC residuals establish numerical stationarity to a scale/tolerance; they do not
prove global uniqueness, existence outside the solved cell or empirical adequacy.
Follower response matrices are derivatives of the follower equilibrium with respect
to leader actions, not causal estimates from data. Native retention changes alter
portfolio profit weights; effective-cost changes must be supplied consistently.
trade performs the explicit physical/effective-cost conversion for its supported
promotion route.

## Deterministic BLP extension

This example uses public ple.blp and Gauss–Hermite integration, with
pre-calibrated BLP parameters. The following code is an advanced recipe; the short
PLE guide intentionally does not require it.

```r
shares <- c(.35, .25, .25, .15)
prices <- c(.93, .88, 1.10, 1.02)
alpha <- -5.767013
fit <- coordination::ple.blp(
  prices = prices, shares = shares,
  ownerPre = c("Bank1", "Bank2", "Bank3", "Fringe"),
  ownerPost = c("Bank1", "Bank2", "Bank3", "Fringe"),
  coalitionPre = 1:3, coalitionPost = 1:3, insideSize = 1000,
  integration = "gauss-hermite",
  slopes = list(alphaMean = alpha, alpha = alpha, sigma = .5,
                sigmaNest = 1)
)
```

Unchanged ownership is intentional here, so the ownership warning is expected.
Without a coalition margin this example assumes a zero pre-merger markup.
Gauss–Hermite and supplied-node rules are deterministic. Monte Carlo integration
requires explicit RNG/seed provenance; it is not needed by these teaching guides.
No inference, HMC or bridge sampling is implied by a deterministic price solve.
