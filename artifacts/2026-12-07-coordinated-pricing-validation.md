# Coordinated pricing validation, December 7, 2026

## Release assessment

The former Logit example could return an additional markup of zero with coalition prices materially above ordinary Bertrand prices. It also allowed rivals to adjust during a one-period deviation. Both mechanisms change the quantities a practitioner would report. The revised Logit solver reproduces the three-firm example in Section 2.2 of Mansley, Miller, Sheu and Weinberg (2023). The Grim Trigger repair changes an actual sustainability decision. Heterogeneous-demand results still require judgment about competing local optima. CRAN submission remains contingent on the shared dependency and platform checks.

Primary reference: [A Price Leadership Model for Merger Analysis, Section 2.2 and Section 3](https://www.nathanhmiller.org/plemodel.pdf), [journal DOI](https://doi.org/10.1016/j.ijindorg.2023.102975). The numerical replication covers the illustrative three-firm game. The empirical beer calibration and the paper's multiple supermarkup groups were outside this exercise.

## Inventory and evidence

Reviewed the starting main revision c45b427efb6a7dbe34be215069273f40fd2d6bbc, README, DESCRIPTION, NAMESPACE, sixteen Rd files, three vignettes, model reference, package and model roxygen, price-leadership classes and methods, Grim Trigger, the role-game contracts and their existing economic tests, and the release workflow. Checked the shared quantity, price, BLP share/Jacobian, marginal cost and retention conventions against antitrust. The Stackelberg and core-fringe production equations were outside the repairs.

| Location | Verified issue, severity and economic impact | Resolution and evidence |
|---|---|---|
| PriceLeadershipFunctions, prices and markup | Critical. A pooled control matrix embedded some joint pricing at a zero markup. The unconstrained post comparison returned zero by construction. | Ordinary ownership determines Bertrand prices. The coalition adds a common currency amount and fringe firms respond. The known-primitives solver and the observations-led constructor use the same game. |
| Leadership profit, deviation and timing | Critical. Re-solving prices inside the profit calculation erased the intended payoff regimes. The sustainable upper endpoint alone did not determine leader optimality. | Evaluate payoffs at each supplied vector. A deviator changes every own price and keeps rival prices fixed. Maximize the specified leader's profit on the assumed connected sustainable interval with a single-peaked objective. Check the published unconstrained optimum separately. |
| Logit slope and cost recovery | High. Single-product fringe shares and coordinated prices can imply the wrong price coefficient and costs. | Use the fringe firm's total share. Invert ordinary portfolio conditions at the candidate reference prices. A five-product synthetic market with two fringe products recovers known costs and the slope. Report implied minus observed margin residuals when moments disagree. |
| Timing and merged entities | High. Binding at one firm was treated as estimating every firm's patience. | Report critical values with firm IDs. Estimate one common factor only under the binding restriction. Individual factors are scenario inputs. Require named coverage for changed portfolios. Distinguish zero markup, bounds and an observed markup above the leader optimum in the diagnostics. |
| BLP and output units | High. Subtracting proportional margins produced a purported currency markup invariant to the unit of account. Missing observed margins left invalid S4 objects. | Invert level costs using integrated demand derivatives. The test transforms prices, costs and coefficients between dollars and cents and checks the Logit limit. Mark no-anchor recovery as an assumed zero wedge and preserve that fact on refitting. |
| Grim Trigger fixed rivals | Critical. All-product re-equilibration understated deviation profit. | Independently maximizing single-product profit gives 1259.5448 and 944.5288. Firm 2's threshold moves from about .48215 to .54778. The test rejects sustainability at .50. |
| Grim Trigger output and portfolios | High. Coalition indices recycled and missing outsider factors contaminated a portfolio comparison. The pre/post inequality differed at equality. | Return a logical membership flag per product and calculate the weak discounted inequality within each participating portfolio. Test outsiders, partial coalitions, exit, scale and exact single-firm indifference. Pre-existing collusion uses the historical coalition before applying the post active mask. |
| Reference and guides | High. The normalization, regime defaults, empirical interpretation and BLP return contract were misleading. Role-game help blurred CES revenue and Logit quantity shares. | Regenerated PLE and Grim help, preserved manual role-game reference pages, added the follower-response Jacobian and fringe pricing condition. The guides cover a positive markup, ownership/efficiency changes, critical factors, the zero boundary, and BLP. README explains migration and the two noncooperative role games. |
| Release metadata | Medium. Development Remotes pin appeared in the tarball, repo-only files entered builds and an S4 parent link lacked its package. | Pin the tested dependency in CI, qualify the Rd link and exclude repository-only material. Configure Linux release/devel, Windows release and macOS release CI. Remote runs remain outstanding. |

## Numerical benchmarks

The replicated Section 2.2 market has quality (3, 3, 1), price coefficient -1.5, cost (0, 0, 1.25), zero outside utility, three single-product firms, leader 1 and common discount factor .4. Ordinary prices are (1.167844, 1.167844, 1.929257). The unconstrained optimum is 0.84166. At the constrained optimum of 0.557212, firm 3's discounted slack is zero and firms 1 and 2 each have slack of 0.043922 per potential consumer. An independent quantity formula, scalar price optimization for each deviation and scalar maximization of leader profit provide the oracles. The post-merger vignette and its efficiency variation are additional scenarios constructed from these primitives.

## Independent review and limitations

A fresh reviewer compared the implementation against the paper and constructed independent counterexamples. Review changed the implementation in the following ways.

- When fitted timing made observed conduct infeasible, copying the observed result into an unchanged post state could report a post equilibrium with negative slack. Solving the post game at supplied timing lowers the four-product example's markup from .69284 to about .02706 at a discount factor of .01.
- In the two-type BLP example, selling at price 2 earned .18023 while a stationary price earned .05832. Markup-scale portfolio challenges now reject the dominated root. Finite checks cannot prove global optimality for all mixtures. The leader search also assumes a connected feasible interval and single-peaked profit. Applications outside these conditions require additional search and validation.
- Margins used for BLP object validity are kept distinct from the observations used in calibration. Also repaired the inherited diversion slot and clarified unused calibration arguments.
- The Grim method explicitly rejects incompatible conduct and AIDS price-change fits. Those interfaces can re-solve prices or use cached changes during a demand evaluation. With unknown market size the evaluated demand uses one unit of market size. Linear and log-linear games with exits need a reduced demand or boundary solver. The package reports the limitation instead of returning a spurious payoff.
- An unchanged coalition consisting of a single firm now returns the exact indifference decision. The historical coalition and active products are tracked separately during a post-merger recalibration.

One-period nonlinear deviation searches return numerical portfolio optima. Specialized conduct, constrained linear demand boundaries, general global BLP certification, and replication of a second empirical PLE application remain separate research tasks. The reviewer did not provide external replication or cross-platform certification.

## Reproducing the local validation

The final library used antitrust 0.99.43.9000 installed from a Git archive of 02492f22d9a9bbb7b0cc43a575372f4b0e2a91a0. The host ran Ubuntu 22.04.5 x86_64, R 4.6.2, roxygen2 8.0.0 and pkgdown 2.2.1. Package version remained 0.1.0. Implementation and reference changes are in 998ab62, guides and release configuration in 8aa01e7, and the post-exit scale check in 3dc83d5.

The following commands reproduce the checks with the candidate dependency installed. Run the build and tarball checks in separate scratch directories. The local source archive SHA-256 was ed0dd462b4c237de44f321f789aecc643b78127d0de49c3ce47e936e3fabef3a.

```sh
Rscript -e 'roxygen2::roxygenise()'
R CMD INSTALL -l "$R_LIBS" .
Rscript -e 'd <- as.data.frame(testthat::test_local(reporter="silent")); print(colSums(d[,c("failed","error","warning","skipped","passed")]))'
Rscript -e 'for (f in list.files("vignettes", pattern="Rmd$", full.names=TRUE)) print(system.time(rmarkdown::render(f, envir=new.env())))'
Rscript -e 'pkgdown::build_site(install=FALSE,new_process=FALSE)'
R CMD build ../src
R CMD check ../checked-build/coordination_0.1.0.tar.gz
R CMD check --as-cran ../checked-build/coordination_0.1.0.tar.gz
_R_CHECK_CRAN_INCOMING_=false R CMD check --as-cran ../checked-build/coordination_0.1.0.tar.gz
```

The original suite reported 743 passing expectations and 15 warnings. The final suite recorded 775 passing expectations, zero failures, zero errors, zero skips and 19 warnings in 25.70 seconds. The final warnings were pre/post ownership equality in deliberately unchanged fixtures. Separate renders took 2.02 seconds (Grim Trigger), 1.86 seconds (price leadership) and 0.75 seconds (role games). The tarball build with vignettes took 25.44 seconds. The site built locally and the scan of rendered links and image paths found zero missing local targets. No public site URL was configured. The earlier CI duration of approximately 57 seconds was reported for a different environment and revision and does not measure a runtime change on this host.

An unrestricted incoming-feasibility attempt on the preceding build stopped when the CRAN and Bioconductor index hosts could not be resolved, including after permission to use the network. A local run with incoming checks disabled cannot certify that stage. CRAN currently lists antitrust 0.99.33; coordination requires at least 0.99.43. A published compatible version, a connected incoming check and remote platform results are outstanding. [CRAN dependency record](https://cran.r-project.org/package=antitrust).

The final ordinary tarball check completed with status **OK** in 64.16 seconds. Examples, tests, rebuilt vignettes, Rd checks, and the PDF reference manual all passed. The final unmodified CRAN-style attempt stopped at the incoming index in 0.84 seconds. The final CRAN-style run with incoming disabled completed in 68.86 seconds with zero errors, zero warnings and two notes: unavailable network time verification and a missing HTML Tidy executable. The tarball contains the three rendered articles and omits the repository-only review material and CI configuration.

On a final independent retest at 3dc83d5 the reviewer reproduced the corrected 0.027057 post-merger result, rejection of the dominated BLP price, S4 validity of the margin-free BLP fit and the weak Grim Trigger decision at equality. The reviewer confirmed the scope of the heterogeneous-demand limitation and requested that the final ordinary and offline check results be included above.
