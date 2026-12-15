test_that("role diagnostics locate a damaged path step without treating an exit as failure", {
  fit <- coordination::stackelberg(prices = c(2, 2.25, 2.5), shares = c(.34, .25, .18),
    ownerPre = LETTERS[1:3], leadersPre = "A", alpha = 1.4)
  deal <- antitrust::counterfactual(ownership = c(Prod2 = "A"))
  path <- antitrust::simulate(fit, antitrust::add_step(deal, exit = 3L))
  d <- antitrust::checkEquilibrium(path)
  expect_true(all(d$status == "pass"))
  expect_equal(sum(d$stage == "step_2"), 2)
  path@results[[1]]@pricePost[3] <- path@results[[1]]@pricePost[3] + .1
  d <- checkEquilibrium(path)
  expect_identical(unique(d$stage[d$status == "fail"]), "step_1")
  expect_true(any(d$status == "fail" & d$check == "follower_stationarity"))
  expect_error(checkEquilibrium(fit, tolerance = -1), "tolerance")
})

test_that("core-fringe diagnostics check Cournot and Bertrand under each demand", {
  for (d in c("logit", "ces")) for (k in c("bertrand", "cournot")) {
    args <- list(prices = c(2, 2.25, 2.5), shares = c(.24, .20, .16),
      ownerPre = LETTERS[1:3], corePre = "A", conduct = k, demand = d)
    if (d == "logit") args$alpha <- 1.4 else args$gamma <- 4
    x <- do.call(core_fringe, args)
    checks <- checkEquilibrium(x)
    expect_true(all(checks$status == "pass"), info = paste(d, k))
    x@mcPost[3] <- x@mcPost[3] + .2
    checks <- checkEquilibrium(x)
    expect_true(any(checks$check == "fringe_stationarity" & checks$status == "fail"))
  }
})

test_that("coordination leaves ordinary antitrust paths on the parent diagnostic method", {
  fit <- antitrust::calibrate("logit", "bertrand", prices = c(2, 2.2, 2.5),
    shares = c(.35, .25, .2), margins = c(.4, .35, .3), ownerPre = LETTERS[1:3])
  proposal <- antitrust::add_step(antitrust::counterfactual(ownership = c(Prod2 = "A")),
                                 costs = c(Prod1 = -.05))
  d <- checkEquilibrium(antitrust::simulate(fit, proposal), "full")
  expect_equal(sum(d$stage == "step_2" & d$check == "curvature" & d$status == "pass"), 2)
})

test_that("unsustainable historical conduct differs from a pricing error and missing patience", {
  x <- fixture_ple(timingParam = .05, ownerPost = c("A","A","B","B"), coalitionPost = 1:4)
  d <- checkEquilibrium(x, "full")
  expect_true(any(d$status == "unsustainable" & d$stage == "pre"))
  expect_false(any(d$status %in% c("fail", "error")))
  x@pricePost[1] <- x@pricePost[1] + .1
  d <- checkEquilibrium(x)
  expect_true(any(d$check == "common_markup" & d$status == "fail"))
  y <- suppressWarnings(fixture_ple_blp())
  d <- checkEquilibrium(y)
  expect_true(any(d$check == "timing" & d$status == "unavailable"))
  expect_false(any(d$status %in% c("fail", "error")))
})

test_that("a known-cost leadership solution is checked against actual portfolio deviations", {
  x <- ple_equilibrium(c(3,3,1), -1.5, c(0,0,1.25), LETTERS[1:3], 1:3, "A", .4)
  expect_true(all(checkEquilibrium(x, "full")$status == "pass"))
  x$payoffs[1, "Defect"] <- 0
  d <- checkEquilibrium(x, "full")
  expect_true(any(d$check == "portfolio_payoffs" & d$status == "fail"))
})

test_that("coalition coverage changes the portfolio incentive at the same discount factor", {
  x <- fixture_bertrand(ownerPre = c("A","A","B","C"), ownerPost = c("A","A","B","B"))
  narrow <- calcProducerSurplusGrimTrigger(x, c(1,3), rep(.8,4), FALSE)
  wide <- calcProducerSurplusGrimTrigger(x, 1:4, rep(.8,4), FALSE)
  expect_true(all(checkEquilibrium(narrow)$status == "pass"))
  expect_equal(checkEquilibrium(wide)$status, c("pass", "unsustainable"))
  expect_equal(checkEquilibrium(wide[4:1, ]), checkEquilibrium(wide))
  expect_false(inherits(wide[1:2, ], "GrimPayoffs"))
})

test_that("registry distinguishes roles, supplied primitives and unsupported BLP deviations", {
  x <- coordination::supportedModels()
  expect_false(any(x$demand == "blp" & x$conduct == "grim_trigger"))
  expect_setequal(unique(x$interface[x$path]), c("core_fringe", "stackelberg"))
  expect_equal(x$interface[x$specify], "ple_equilibrium")
})
