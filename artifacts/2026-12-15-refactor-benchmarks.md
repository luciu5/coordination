# Coordination refactor benchmarks

The verified Stackelberg constructors ran between 2.4 and 8.0 times faster
in this local comparison. Core-fringe results were mixed. All 33 cases
matched the baseline within the absolute comparison tolerance of 1e-7.
The largest observed absolute difference was 3.02e-14.

## Stackelberg constructors

Each cell gives median elapsed milliseconds for nine runs after one warm-up.
The four-product market starts with four firms. The twelve-product market
starts with six firms owning two products each. In both markets A leads
and acquires B. The verification switch controls the two independent
equilibrium solves performed by the constructor.

| Products | Demand | Conduct | Before, on | After, on | Before, off | After, off |
|---:|---|---|---:|---:|---:|---:|
| 4 | Logit | Bertrand | 423 | 53 | 128 | 25 |
| 4 | Logit | Cournot | 190 | 48 | 36 | 18 |
| 4 | CES | Bertrand | 183 | 61 | 46 | 25 |
| 4 | CES | Cournot | 256 | 105 | 36 | 26 |
| 12 | Logit | Bertrand | 727 | 109 | 173 | 41 |
| 12 | Logit | Cournot | 443 | 76 | 34 | 21 |
| 12 | CES | Bertrand | 388 | 105 | 71 | 38 |
| 12 | CES | Cournot | 532 | 198 | 57 | 35 |

All implicit solves converged. Switching verification off left the fitted
postmerger prices unchanged in all eight markets. With the refactor,
verification increased construction time by a factor of 2.1 to 5.7.
It remains enabled by default. For repeated simulations, use
`control.equ = list(implicitCheck = FALSE)` and run
`checkEquilibrium(x, level = "full")` on selected results. Full checks
also compare follower responses.

## Other workloads

Each pair gives milliseconds before and after the refactor. A shock workload
runs four separate cost changes on the twelve-product fit with constructor
verification disabled.

| Demand and conduct | Core-fringe fit, 4 products | Core-fringe fit, 12 products | Core-fringe shocks | Stackelberg shocks |
|---|---:|---:|---:|---:|
| Logit Bertrand | 29 → 25 | 46 → 54 | 51 → 51 | 344 → 67 |
| Logit Cournot | 30 → 29 | 61 → 48 | 61 → 48 | 40 → 17 |
| CES Bertrand | 20 → 17 | 44 → 41 | 25 → 27 | 83 → 35 |
| CES Cournot | 25 → 26 | 24 → 25 | 40 → 44 | 96 → 58 |

The constrained three-firm price leadership example took 39 ms before and
30 ms after. Its prices, payoffs, slack, and supermarkup matched exactly.

## Reproduction and limits

The baseline was coordination commit `0a10fca40111b0655ea4c1e5127cc9bc9a89bdab`.
Both versions used R 4.6.2 on Linux with antitrust 1.0.1 from
`58a6e784df567131a44e84b0614c64324e275d28`. Install each coordination
version into its own library and point `R_LIBS` at the corresponding
library for each command. Run from the refactored checkout.

```sh
COORD_REPS=9 Rscript --vanilla artifacts/benchmark-refactor.R /tmp/baseline.rds
COORD_REPS=9 Rscript --vanilla artifacts/benchmark-refactor.R /tmp/candidate.rds /tmp/baseline.rds
```

The script compares prices, costs, shares, margins, diagnostic lists,
Stackelberg responses and follower results, shocked prices, and the
leadership solution. Timing excludes extraction and comparison. The two
versions ran sequentially on a shared host during package checks. Treat
small timing differences cautiously. These deterministic fixtures do not
establish performance across all markets.
