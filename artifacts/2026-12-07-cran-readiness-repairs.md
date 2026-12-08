# CRAN readiness repairs, December 7, 2026

Release decision: hold submission of coordination 0.1.0. The independently
reproduced local economic defects have been addressed. A compatible CRAN
dependency, a connected incoming check and certification of the actual release
candidate on the remote platform matrix are outstanding.

## Scope and revisions

The starting coordination revision was
`fbdac5ea73fdb4ffd17572dada6736f647e4cfd4`. Source, tests, documentation and
workflow repairs are in `42a8272e22ab3223fb27fa2c9199fe8a9cd0cc00`.
All R runs used antitrust 0.99.43.9000 from the pinned source revision
`02492f22d9a9bbb7b0cc43a575372f4b0e2a91a0`. The earlier independent assessment
and the coordinated-pricing validation report remain available under
`artifacts/`. The package version and dependency minimum are unchanged.
The prior positive-markup implementation and role-game equilibrium equations
remain the basis for these tests.

## Findings and decisions

| Issue and location | Consequence | Repair and verification |
| --- | --- | --- |
| Grim Trigger historical calibration, `R/GrimTriggerMethods.R` | A persistent Bertrand cost state gave different IC decisions under two equivalent constructor paths. | At observed prices, recover effective costs from margins under pooled ownership. Initialize that cost state before applying scenario cost shocks and retention. At a discount factor of .53, both constructors now return TRUE for firm 2, with the same threshold .5139374. The regression checks all three payoffs against independent pooled-cost calculations before and after shocks. |
| BLP Grim Trigger, same method | A profitable unilateral deviation invalidated the reported sustainable outcome. A local maximum was insufficient. | Exclude mixed Logit from this method and test the three-product counterexample. BLP price leadership retains its separate response checks and documented finite-search limitation. |
| Market size and calibration, `R/LeadershipGame.R` and the two PLE constructors | Conflicting BLP mean utilities or incomplete share inversion formerly produced 29.79 or 557.04 units from an observed 1,000. An inconsistent inside normalization in ordinary Logit produced 1,250. | Match inside normalization to full-market shares and outside normalization to a positive outside share. Check mean utilities at observed prices with the actual draws and weights. Stop on failed inversion or maximum absolute log-share error above 1e-8. Expose observed and implied pre-merger shares and their differences. Deterministic fixtures using heterogeneous demand now invert their observations. |
| Prices after exit, `R/PriceLeadershipFunctions.R` | The leadership result table gave an inactive product a finite leadership and punishment price. | Both reference vectors preserve product labels and mark exits with NA. Tests reconcile both regimes to `calcPrices()` for Logit and BLP. |
| Stackelberg scenario diagnostics, `R/StackelbergLogit.R` and `R/StackelbergCES.R` | A merger moved a price by 1.22516 while the diagnostic retained its baseline solution. Misspelled cost shocks could silently disappear. | Refresh scenario residuals and the implicit solve after simulation. Mark disabled or inapplicable checks unrun with missing values. Reject unrecognized arguments for both demand families. Tests check the stored solution and discrepancy against the simulated market. |
| Submission metadata | Retired macOS runner and incomplete citation. | Updated the ARM runner to `macos-15` and added the paper's DOI to DESCRIPTION. |

## Independent review and closure

A fresh reviewer inspected the changes and ran separate economic calculations.
The following additional findings were resolved before checking the final source.

- Unequal historical retention within a jointly priced portfolio invalidated
  the shared slope calibration. In the reviewer's exact Logit example, the
  first product's observed retained profit was 772.73 and the original repair
  reported 791.64. Historical recalibration now requires equal retention on
  jointly priced product pairs. Different retention across unrelated firms or
  after the merger remains admissible. With heterogeneous post-merger
  retention, independent FOCs and scalar deviations reproduced the three
  payoffs within 2.5e-9 relative error.
- A promoted market could silently reuse old observations for historical
  calibration or reintroduce an exited product into the ordinary pre-period
  game. Historical calibration now requires the original observed fit.
  Ordinary promoted pre-period evaluation applies the actual active mask,
  ownership, costs, prices and retention. Both Logit and CES reproduced the
  predecessor's post-period payoffs and decisions, even after changing the
  subsequent scenario.
- When every active Logit product is controlled jointly and there is no outside
  option, a common price shift leaves quantities unchanged. The fully pooled
  interior profit optimum does not exist. Historical and ordinary pooled
  evaluations now reject that case.
- A market with one remaining strategic role could use a common solver for
  both Stackelberg methods and report zero discrepancy as independent
  confirmation. The independent comparison now requires active leaders and
  followers as well as uniform retention within each active firm.

The reviewer accepted the repairs at `42a8272`. Six BLP cases with different
inside reference products and supplied or inverted mean utilities reproduced
shares within 4e-16 and total inside quantity of 1,000. Separate portfolio
optimization agreed with the tested Stackelberg Logit prices within 0.000003
and CES core-fringe prices within 0.000002. The Mansley et al. benchmark
retained a constrained supermarkup of 0.5572117, an unconstrained optimum of
0.8416635 and a binding constraint for firm 3 at .40.
[Published model](https://doi.org/10.1016/j.ijindorg.2023.102975)

## Verification

Host: Ubuntu 22.04.5 LTS, x86_64, R 4.6.2, roxygen2 8.0.0 and pkgdown 2.2.1.
The source archive was built with vignettes from a fresh Git archive of the
implementation commit. Tarball SHA-256:
`74abdb5abbae17d664ce742a855ad50d3ba86609c4f34235020ec8ccb707ff08`.
The tarball includes the three rendered articles and excludes repository
audits, CI configuration and submission comments.

| Check | Outcome |
| --- | --- |
| Roxygen regeneration | Generated help refreshed. Manually maintained Stackelberg help edited directly. |
| Full test suite | 837 passed, zero failed, errors or skips, 27.84 s. All 32 fixture warnings concerned identical pre/post ownership. Previous independent baseline: 775 passes and 19 warnings. |
| Vignettes rendered independently | Grim Trigger 1.85 s, price leadership 1.46 s, role games 0.77 s. |
| Local pkgdown website | Built in 16.78 s. Scanned 20 HTML pages and 670 local links, asset references and fragments; zero unresolved. |
| Source build with vignettes | Completed in 25.45 s. |
| Ordinary tarball check | Status OK in 63.38 s, including all examples, tests, Rd checks, vignette rebuilds and PDF manual. Previous independent baseline 59.95 s. These wall-clock times include machine load. |
| Tarball check with `--as-cran` and incoming disabled | Zero errors, zero warnings and two notes in 67.39 s. Network time could not be verified and HTML Tidy was unavailable. |
| Unmodified `--as-cran` | Stopped at incoming feasibility because the CRAN index hostname could not be resolved, including on a retry with network permission. |
| Hosted Windows, macOS ARM and R-devel | Not executed on this revision. |

Reproduction commands, from the candidate checkout, with the pinned antitrust
library on `R_LIBS`. Use separate empty working directories for each tarball
check. `qa` denotes an absolute scratch directory.

```sh
Rscript -e 'roxygen2::roxygenise()'
R CMD INSTALL -l "$qa/lib" .
Rscript -e 'd <- as.data.frame(testthat::test_local(reporter="silent")); print(colSums(d[,c("failed","error","warning","skipped","passed")]))'
Rscript -e 'for(f in list.files("vignettes",pattern="Rmd$",full.names=TRUE)) print(system.time(rmarkdown::render(f,envir=new.env())))'
Rscript -e 'pkgdown::build_site(install=FALSE,new_process=FALSE)'
git archive 42a8272 | tar -x -C "$qa/source"
(cd "$qa/build" && R CMD build ../source)
(cd "$qa/check" && R CMD check ../build/coordination_0.1.0.tar.gz)
(cd "$qa/offline" && _R_CHECK_CRAN_INCOMING_=false R CMD check --as-cran ../build/coordination_0.1.0.tar.gz)
(cd "$qa/incoming" && R CMD check --as-cran ../build/coordination_0.1.0.tar.gz)
```

Before submission, check against a published antitrust satisfying the minimum
0.99.43 in a clean library. CRAN currently lists 0.99.33. Run the connected
incoming check and the pinned Linux release/devel, Windows and macOS ARM
matrix on the release revision. No remote workflow or submission was initiated.
[CRAN dependency record](https://cran.r-project.org/package=antitrust)
