test_that("retained-profit equations use the surviving baseline after an exit", {
  for (game in c("stackelberg", "core_fringe")) for (d in c("logit", "ces")) {
    for (k in c("bertrand", "cournot")) {
      path <- .promoted_fixture(game, d, k, "Prod3")
      before <- path@results[[1]]
      after <- antitrust::final_result(path)
      expect_equal(calcMargins(after, TRUE), calcMargins(before, FALSE))
      expect_equal(calcPrices(after, TRUE), before@pricePost, tolerance = 1e-7)
      expect_identical(after@diagnostics$residualsPre, before@diagnostics$residualsPost)
      expect_true(all(checkEquilibrium(after)$status == "pass"))
      expect_true(all(checkEquilibrium(path)$status == "pass"))
      # Neither exited sales nor the buyer's gross receipts are seller profit.
      reported <- compare(path, outcomes = c("quantity", "profit"), reference = "previous")
      for (i in seq_along(path@results)) {
        step <- path@results[[i]]
        active <- step@subset
        q <- calcQuantities(step, FALSE)[active]
        retained <- antitrust::getRetention(step, FALSE)[active]
        profit <- sum(retained * (step@pricePost[active] - step@mcPost[active]) * q)
        level <- reported[reported$step == i, ]
        expect_equal(level$post[level$outcome == "quantity"], sum(q))
        expect_equal(level$post[level$outcome == "profit"], profit, tolerance = 1e-6)
      }
      resumed <- antitrust::simulate(path, antitrust::counterfactual(costs = c(Prod4 = -.02)))
      last <- antitrust::final_result(resumed)
      expect_equal(calcMargins(last, TRUE), calcMargins(after, FALSE))
      expect_equal(calcPrices(last, TRUE), after@pricePost, tolerance = 1e-7)
      expect_true(is.na(last@pricePost[3]))
    }
  }
})

test_that("exiting the only mixed product restores independent verification", {
  for (d in c("logit", "ces")) {
    path <- .promoted_fixture("stackelberg", d, "bertrand", "Prod2", TRUE)
    before <- path@results[[1]]
    after <- antitrust::final_result(path)
    expect_false(.coord_mixed_retention(after, TRUE))
    expect_identical(after@diagnostics$implicit$pre, before@diagnostics$implicit$post)
    expect_identical(after@diagnostics$implicit$statusPre, "converged")
    expect_true(is.na(after@diagnostics$implicit$pre[2]))
    expect_equal(calcMargins(after), calcMargins(before, FALSE))
    expect_equal(calcPrices(after, method = "implicit"), before@pricePost, tolerance = 1e-6)
  }
})

test_that("a path starts with the fitted baseline diagnostics on both sides", {
  x <- stackelberg(c(10, 11, 12, 13), c(.2, .18, .16, .14),
    ownerPre = LETTERS[1:4], leadersPre = "A", ownerPost = c("A", "A", "C", "D"),
    leadersPost = "A", subset = c(TRUE, FALSE, TRUE, TRUE), alpha = 1.7)
  steps <- antitrust::add_step(antitrust::counterfactual(costs = c(Prod2 = -.02)),
                                ownership = c(Prod3 = "A"))
  initial <- antitrust::simulate(x, steps)@initial
  expect_identical(initial@diagnostics$implicit$post, x@diagnostics$implicit$pre)
  expect_identical(initial@diagnostics$residualsPost, x@diagnostics$residualsPre)
  expect_identical(initial@diagnostics$ownerPost, initial@firmOwnerPre)
})
