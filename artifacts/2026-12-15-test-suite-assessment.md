# Coordination test suite assessment

The suite now catches two additional verification faults and runs cleanly in shuffled order. This report records the changes and the original assessment of revision `d9c3268` on 2026-12-15.

## Implementation follow-up

The revised suite passed in both normal and shuffled order on Linux. The two new [verification tests](../tests/testthat/test-full-role-checks.R) caught the disabled default and the response self-comparison when each was reintroduced separately. The promoted-retention test still caught the deliberate exit regression.

| Metric | Reviewed revision | Revised tests |
|---|---:|---:|
| Test blocks | 113 | 111 |
| Passing expectations in normal order | 1,092 | 1,109 |
| Warnings in normal order | 32 | 0 |
| Errors after shuffling with seed 324 | 7 | 0 |
| Lines in tests/testthat including helpers | 2,315 | 2,177 |

The [role helpers](../tests/testthat/helper-role-fixtures.R) load before any tests. The [market fixtures](../tests/testthat/helper-fixtures.R) filter only the unchanged-ownership warning for matching owners. A separate warning probe confirmed that unrelated warnings still surface. The one-demographic quadrature test uses a smaller demographic coefficient to keep the price coefficients negative. The solver cap applies only to the positive-domain obstruction test. The package implementation and its verification defaults are unchanged.

The test step in two local package checks took 44.4 seconds before and 24.7 seconds after the changes. These are individual elapsed times and vary with machine load. The revised package passed `R CMD check --as-cran` with incoming checks disabled, zero errors, zero warnings and two notes. The environment could not verify the system clock remotely and lacked HTML Tidy.

## Original assessment of d9c3268

### What the suite detects

The usual order passed all 1,092 expectations across 113 tests in 18 files, with no skips. I changed one function at a time in isolated R sessions to check whether deliberately wrong behavior would fail the tests.

| Deliberate fault | Existing tests | Recommendation |
|---|---|---|
| Change the [implicit verification default](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/R/StackelbergDiagnostics.R#L218) to off | Full suite passed | Fit both demands and both conducts without supplying the switch. Use a cost shock. Require converged pre and post statuses and compare the two stored solutions with their respective equilibrium prices. |
| Compare the [analytic follower response](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/R/Diagnostics.R#L114) with itself | Full suite passed | Mock a 0.01 difference in the implicit postmerger response only. Require a postmerger response failure, a premerger pass and two passing price checks. |
| Inject a 0.01 discrepancy into the reported response comparison | 10 failures across three tests in the full suite | Keep the existing agreement checks. They already detect spurious disagreement. |
| Include exited products when classifying premerger retention | Two failures in the [promoted retention test](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-promoted-retention.R#L34) across four focused files | Keep this case alongside the general path tests. It caught a regression the other three files missed. |

The first two faults expose distinct gaps. [Explicit on and off tests](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-stackelberg-logit.R#L323) bypass the default. [Full checks](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-full-role-checks.R#L1) already detect bad prices, but a response comparison that always returns zero satisfies the agreement assertions. Two proposed tests passed all 14 expectations on the original code and failed on their respective faults. The experiments cover only these four faults.

### Order and warnings

- With seed 324, shuffling the existing suite produced seven errors across three files. A focused shuffle also exposed the same problem in promoted retention. Testthat can run a test before a top-level fixture definition in its file. Move the six functions at the start of [CES](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-stackelberg-ces.R#L1), [retention](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-revenue-retention.R#L1), [role paths](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-role-paths.R#L1) and [promoted retention](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-promoted-retention.R#L1) to helper files. With the same solver cap, shuffling before this move produced seven errors and after it passed all 1,092 expectations.
- All 32 visible warnings were about unchanged ownership. Fourteen blanket warning suppressions also hid other information. Removing them in three files produced 21 ownership warnings in total and one [BLP clipping warning](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-price-leadership-blp.R#L64). Four of 31 coefficients were clipped, with weighted mass around 1.05e-12. Handle the expected ownership warning narrowly. Assert clipping explicitly if intentional, or choose parameters that avoid it for the node test.
- [S4 dispatch](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-s4-dispatch.R#L12) checks the owner of `calcPrices` only when a method exists. Check `calcMargins` as well and spell out the expected signatures. With antitrust 1.0.1, `calcPrices` has no Bertrand method. The [namespace audit](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-antitrust-boundary.R#L1) skips method tables held in environments and checks a fixed list of generics. Inspect registered method bodies and derive the public dependency list from NAMESPACE, including simulation and diagnostic imports.

### Runtime

Three fresh R sessions per configuration, with seed 324. Times are sums of testthat elapsed seconds per test, excluding package startup. Local results depend on machine load.

| Configuration | Run 1 | Run 2 | Run 3 | Median |
|---|---:|---:|---:|---:|
| Existing suite | 27.603 | 26.561 | 28.003 | 27.603 |
| Only the obstruction test capped | 16.902 | 14.088 | 13.992 | 14.088 |
| Obstruction case alone, existing | 12.890 | 12.819 | 13.392 | 12.890 |
| Obstruction case alone, capped | 0.532 | 0.510 | 0.524 | 0.524 |

At [test-real-rate-bertrand.R line 47](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-real-rate-bertrand.R#L47), set `control.equ = list(implicitCheck = FALSE, maxit = 20L)` only for the positive-domain obstruction. All six assertions still checked the error class, category and negative minimum rate across both games. The adjacent real-domain success case retained its original budget. A separate Rprof run attributed 49% of sampled time to BBsolve and 5% to constructor implicit diagnostics. Keep verification enabled by default.

The measured suite reduction was **49%**. A capped run exercises the failure path with fewer solver iterations. Retain the uncapped case in extended validation if default-budget behavior is important. Verify the cap on the CI platforms before adopting it.

### Duplication

There were no identical parsed test bodies. The clearest duplication is repeated fitting. Consolidate these cases locally and keep mutable objects isolated between tests.

| Location | Recommended change |
|---|---|
| [Grim Trigger](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-grim-trigger.R#L70) | Compute the same fit and payoffs once for both profit inequalities. |
| [Price leadership parity](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-price-leadership-parity.R#L1) | Use one fit for the three groups of assertions that call `fixture_ple()`. Keep export checks independent of fitting. |
| [Core-fringe nesting](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-core-fringe-nesting.R#L66) | Six fits recur across the formula and antitrust comparisons. Fit each case once, preserving both independent comparisons and the extra Cournot endpoints. |
| [Core-fringe roles](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-core-fringe.R#L11) | Evaluate the same residual object once per Logit case and reuse it for all summaries. |

The two Grim Trigger tests and three parity tests together took a median 0.29 seconds, including their useful assertions. Combining them mainly improves readability. Preserve the [independent retained-profit gradients](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-revenue-retention.R#L37), [finite-difference reactions](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-stackelberg-logit.R#L138), [optimized deviations](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-price-leadership-invariants.R#L1) and [resumed versus uninterrupted paths](https://github.com/luciu5/coordination/blob/d9c326898a262a0e422966a3fd2b6866709c6a52/tests/testthat/test-role-paths.R#L13). They check distinct economic behavior even where the starting data overlap.

### Reproduction

Used R 4.6.2, testthat 3.3.2, coordination 0.1.1 and antitrust 1.0.1. Run from the repository root with the matching package installed. Change `shuffle` to `TRUE` in a fresh session to exercise fixture order.

```r
library(testthat)
library(coordination)
set.seed(324)
results <- test_dir("tests/testthat", package = "coordination",
                    load_package = "installed", shuffle = FALSE,
                    reporter = "summary", stop_on_failure = FALSE)
d <- as.data.frame(results)
colSums(d[c("passed", "failed", "error", "warning", "skipped", "real")])
head(d[order(-d$real), c("file", "test", "real")])
```

This assessment covers local package tests, profiling, controlled faults and temporary test changes. Release certification, cross-platform checks and extended statistical validation were outside this run.
