test_that("eligible Stackelberg constructors verify both equilibria by default", {
  for (d in c("logit", "ces")) for (k in c("bertrand", "cournot")) {
    args <- list(prices = c(10, 11, 12, 13), shares = c(.2, .18, .16, .14),
                 ownerPre = c("A", "A", "B", "C"), demand = d, conduct = k,
                 leadersPre = "A", mcDelta = c(0, 0, -.05, 0))
    if (d == "logit") args$alpha <- 1.7 else args$gamma <- 2.5
    fit <- do.call(stackelberg, args)
    implicit <- fit@diagnostics$implicit
    expect_identical(c(implicit$statusPre, implicit$statusPost), rep("converged", 2),
                     info = paste(d, k))
    expect_equal(unname(implicit$pre), unname(fit@pricePre), tolerance = 1e-6)
    expect_equal(unname(implicit$post), unname(fit@pricePost), tolerance = 1e-6)
  }
})

test_that("full verification isolates a postmerger follower response discrepancy", {
  fit <- stackelberg(c(10, 11, 12), c(.2, .18, .16), ownerPre = LETTERS[1:3],
                     leadersPre = "A", alpha = 1.7, control.equ = list(implicitCheck = FALSE))
  original <- stackelberg_response
  local_mocked_bindings(stackelberg_response = function(object, preMerger, method) {
    delta <- if (!preMerger && method == "implicit") .01 else 0
    original(object, preMerger, method) + delta
  }, .package = "coordination")

  checks <- checkEquilibrium(fit, "full")
  expect_identical(checks$status[checks$check == "follower_response"], c("pass", "fail"))
  expect_identical(checks$status[checks$check == "implicit_prices"], c("pass", "pass"))
})

test_that("full verification re-solves prices even when construction skipped the check", {
  for (d in c("logit", "ces")) for (k in c("bertrand", "cournot")) {
    args <- list(prices = c(10, 11, 12, 13), shares = c(.20, .18, .16, .14),
                 ownerPre = c("A", "A", "B", "C"), demand = d, conduct = k,
                 leadersPre = "A", insideSize = 100, subset = c(TRUE, FALSE, TRUE, TRUE),
                 control.equ = list(implicitCheck = FALSE))
    if (d == "logit") args$alpha <- 1.7 else args$gamma <- 2.5
    x <- do.call(stackelberg, args)
    basic <- checkEquilibrium(x)
    checks <- antitrust::checkEquilibrium(x, "full")
    expect_true(all(checks$status == "pass"), info = paste(d, k))
    expect_equal(nrow(basic), 7L)
    expect_equal(nrow(checks), 11L)
    for (name in c("implicit_prices", "follower_response")) {
      expect_identical(checks$stage[checks$check == name], c("pre", "post"))
    }
    expect_identical(x@diagnostics$implicit$statusPre, "not-run")
    x@pricePost[3] <- x@pricePost[3] + .05
    x@diagnostics$implicit$post <- x@pricePost
    broken <- checkEquilibrium(x, "full")
    expect_true(any(broken$stage == "post" & broken$check == "implicit_prices" &
                      broken$status == "fail"))
    expect_true(all(broken$status[broken$stage == "pre"] == "pass"))
  }
})

test_that("full path checks handle single roles and changes in retention eligibility", {
  x <- stackelberg(c(10, 11, 12, 13), c(.2, .18, .16, .14),
    ownerPre = c("A", "A", "B", "C"), leadersPre = "A", alpha = 1.7,
    control.equ = list(implicitCheck = FALSE))
  proposal <- antitrust::add_step(antitrust::counterfactual(costs = c(Prod3 = -.05)),
                                   exit = "Prod2")
  path <- antitrust::simulate(x, proposal, revenueRetentionPost = c(.8, 1, 1, 1))
  resumed <- antitrust::simulate(path, antitrust::counterfactual(leader = character()))
  checks <- checkEquilibrium(resumed, "full")
  expect_identical(checks$stage[checks$check == "implicit_prices"], c("pre", "step_2"))
  skipped <- checks[checks$status == "unavailable", ]
  expect_identical(skipped$stage, c("step_1", "step_3"))
  expect_match(skipped$message[1], "Retention")
  expect_match(skipped$message[2], "leaders and followers")
  expect_true(all(checks$status[grepl("stationarity", checks$check)] == "pass"))
  expect_false(any(checks$product[checks$stage == "step_2"] == "Prod2", na.rm = TRUE))
  all_leaders <- stackelberg_simulate(x, leadersPost = c("A", "B", "C"))
  expect_equal(sum(checkEquilibrium(all_leaders, "full")$status == "unavailable"), 1L)
})

test_that("an independent solver error preserves the other checks", {
  x <- stackelberg(c(10, 11, 12), c(.2, .18, .16), ownerPre = LETTERS[1:3],
                   leadersPre = "A", alpha = 1.7, control.equ = list(implicitCheck = FALSE))
  local_mocked_bindings(.sk_implicit_price_root = function(...) stop("nested failure"),
                        .package = "coordination")
  result <- checkEquilibrium(x, "full")
  expect_true(all(result$status[result$check == "implicit_prices"] == "error"))
  expect_equal(sum(result$message == "nested failure"), 2L)
  expect_equal(sum(result$status == "pass"), 8L)
})

test_that("verification remains in the domain for very small Cournot quantities", {
  x <- stackelberg(c(10, 11, 12, 13), c(.2, .18, .16, .14),
    ownerPre = c("B", "A", "B", "C"), leadersPre = "A", alpha = 1.7,
    priceOutside = 1, output = FALSE, conduct = "cournot",
    control.equ = list(implicitCheck = FALSE))
  y <- stackelberg_simulate(x, mcDelta = rep(-.999, 4), subset = c(TRUE, TRUE, FALSE, TRUE))
  expect_lt(max(calcQuantities(y, FALSE)), 1e-7)
  expect_true(all(checkEquilibrium(y, "full")$status == "pass"))
})

test_that("high input rates give a nonzero stationarity discrepancy", {
  x <- stackelberg(c(1, 1.2, .9, 1.1), c(.2, .15, .1, .08),
    ownerPre = c("A", "A", "B", "C"), leadersPre = "A", alpha = 1,
    output = FALSE, control.equ = list(implicitCheck = FALSE))
  r <- stackelberg_residuals(x, prices = c(1000, 1100, 1000, 1100))
  expect_true(all(is.finite(r$all)))
  expect_gt(r$max, 1)
  response <- stackelberg_followers(x, c(1, 1.2))
  expect_identical(dimnames(response$normalizedResiduals), list(c("B", "C")))
})

test_that("inverse demand can diagnose a root outside the positive rate domain", {
  x <- stackelberg(c(1, 1.2, .9), c(.2, .15, .1), ownerPre = c("A", "A", "B"),
    leadersPre = "A", alpha = 1, output = FALSE, conduct = "cournot",
    price_domain = "positive", control.equ = list(implicitCheck = FALSE, maxit = 20))
  r <- stackelberg_residuals(x, quantities = c(.001, .002, .003))
  expect_equal(r$max, 7.229068, tolerance = 1e-6)
  expect_error(stackelberg_simulate(x, mcDelta = rep(-.999, 3)),
               class = "coordination_domain_obstruction")
})

test_that("role paths and repeated-game incentive checks are distinct capabilities", {
  m <- coordination::supportedModels()
  expect_identical(m$path, m$validation == "role_stationarity")
  expect_identical(m$full_check == "follower_response", m$interface == "stackelberg")
  expect_true(all(m$validation[m$conduct == "grim_trigger"] == "incentive_slack"))
  expect_false(any(m$entry | m$tariff | m$quota))
})
