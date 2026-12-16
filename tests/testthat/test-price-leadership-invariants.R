test_that("published Section 2.2 has firm 3 binding and firm 1 choosing the markup", {
  v <- c(3, 3, 1)
  c <- c(0, 0, 1.25)
  r <- ple_equilibrium(v, -1.5, c, 1:3, 1:3, 1, .4)
  profits <- function(p) {
    w <- exp(v - 1.5 * p)
    (p - c) * w / (1 + sum(w))
  }
  expect_equal(r$bertrand, c(1.167844, 1.167844, 1.929257), tolerance = 5e-7)
  expect_equal(r$supermarkup, .5572117, tolerance = 1e-6)
  optimum <- optimize(function(m) profits(r$bertrand + m)[1], c(0, 2),
                      maximum = TRUE, tol = 1e-10)
  expect_equal(r$unconstrained, optimum$maximum, tolerance = 1e-7)
  dev <- vapply(1:3, function(i) optimize(function(x)
    profits(replace(r$prices, i, x))[i], c(c[i], 8), maximum = TRUE)$objective, numeric(1))
  expect_equal(unname(r$payoffs[, "Defect"]), dev, tolerance = 1e-7)
  expect_equal(unname(r$critical[3]), .4, tolerance = 1e-8)
  expect_true(all(r$slackValues[1:2] > .04))
})

test_that("fringe margins and a coalition anchor recover structural primitives", {
  owner <- c("A", "B", "C", "F", "F")
  v <- c(3, 3, 1, 0, .1)
  costs <- c(0, 0, 1.25, .7, .9)
  game <- ple_equilibrium(v, -1.5, costs, owner, 1:3, "A", .4)
  p <- game$prices
  w <- exp(v - 1.5 * p)
  margins <- (p - costs) / p
  f <- ple(p, w / (1 + sum(w)), margins, ownerPre = owner, coalitionPre = 1:3,
           ownerPost = c("A", "BC", "BC", "F", "F"),
           timingParam = c(A = .4, B = .5, C = .4, BC = .35), leader = "A")
  expect_equal(f@slopes$alpha, -1.5, tolerance = 1e-9)
  expect_equal(unname(f@mcPre), costs, tolerance = 1e-7)
  expect_equal(f@supermarkupPre, game$supermarkup, tolerance = 1e-7)
  post <- calcPriceLeadershipParams(f, FALSE)
  expect_identical(names(post$timingParam), c("A", "BC"))
  expect_equal(unname(post$timingParam), c(.4, .35))
  expect_equal(unname(post$prices[1:3] - post$bertrand[1:3]), rep(post$supermarkup, 3))
})

test_that("cost recovery and ICs are invariant to currency and BLP tends to Logit", {
  owner <- c("A", "B", "C", "F")
  v <- c(3, 3, 1, 0)
  cost <- c(0, 0, 1.25, .7)
  g <- ple_equilibrium(v, -1.5, cost, owner, 1:3, "A", .4)
  p <- g$prices
  w <- exp(v - 1.5 * p)
  run <- function(k, sigma) with_same_owners(ple.blp(k*p, w / (1 + sum(w)), (p-cost)/p,
    ownerPre = owner, coalitionPre = 1:3, leader = "A", timingParam = .4,
    insideSize = 200, slopes = list(alpha = -1.5/k, sigma = sigma/k),
    integration = "gauss-hermite", nNodes = 5))
  z <- run(1, 0)
  expect_equal(z@supermarkupPre, g$supermarkup, tolerance = 1e-7)
  d <- run(1, .08)
  cents <- run(100, .08)
  expect_equal(cents@supermarkupPre / 100, d@supermarkupPre, tolerance = 1e-6)
  expect_equal(cents@supermarkupPost / 100, d@supermarkupPost, tolerance = 1e-6)
  expect_equal(calcPriceLeadershipParams(cents)$critical, calcPriceLeadershipParams(d)$critical,
               tolerance = 1e-6)
})

test_that("specified timing is enforced even with unchanged ownership", {
  fit <- fixture_ple(timingParam = .01)
  expect_lt(min(calcSlack(fit)), 0)
  expect_lt(fit@supermarkupPost, fit@supermarkupPre)
  expect_gte(min(calcSlack(fit, FALSE)), -1e-9)
})

test_that("ordinary portfolio margins yield a zero wedge and unidentified timing", {
  p <- c(10, 12, 11, 9)
  s <- c(.25, .20, .18, .17)
  owner <- c("A", "A", "B", "F")
  margins <- 1 / (.5*p*(1 - ave(s, owner, FUN = sum)))
  fit <- with_same_owners(ple(p, s, margins, ownerPre = owner, coalitionPre = 1:3))
  state <- calcPriceLeadershipParams(fit)
  expect_equal(state$supermarkup, 0)
  expect_true(all(is.na(state$timingParam)))
  expect_equal(state$prices, state$bertrand)
  expect_warning(calcSlack(fit), "one-period")
  expect_error(ple(p, s, margins, ownerPre = owner, ownerPost = c("A","A","AC","F"),
                   coalitionPre = 1:3), "requires discount factors")
})

test_that("leadership reproduces observed shares and total inside units before pricing", {
  s <- c(.25, .2, .18, .17)
  p <- c(10, 12, 11, 9)
  run <- function(slopes, ...) with_same_owners(ple.blp(p, s, ownerPre = LETTERS[1:4],
    coalitionPre = 1:2, insideSize = 1000, slopes = slopes, ...))
  expect_error(run(list(alpha = -.5, sigma = 0, meanval = rep(0, 4))), "reproduce observed shares")
  expect_error(run(list(alpha = -.5, sigma = 0, contractionMaxIter = 1)), "did not converge")
  expect_error(run(list(alpha = -.5, sigma = 0), normIndex = 2), "summing to one")
  expect_error(fixture_ple(normIndex = 2), "summing to one")
  expect_error(fixture_ple(shares = s / sum(s), normIndex = NA_real_), "less than one")
  inside <- fixture_ple_blp(normIndex = 2L)
  expect_equal(unname(inside@slopes$meanval[2]), 0)
  expect_equal(unname(calcShares(inside)), inside@shares, tolerance = 1e-8)
  for (f in list(run(list(alpha = -.5, sigma = .02)), fixture_ple())) {
    diag <- calcPriceLeadershipParams(f)
    expect_equal(unname(diag$impliedSharesPre), s, tolerance = 1e-8)
    expect_equal(diag$shareResidualPre, diag$impliedSharesPre - diag$observedSharesPre)
    expect_equal(sum(calcQuantities(f)), 1000, tolerance = 1e-8)
  }
})

test_that("both leadership reference prices mark exited products", {
  active <- c(TRUE, FALSE, TRUE, TRUE)
  for (f in list(fixture_ple(subset = active, timingParam = .4),
                 fixture_ple_blp(subset = active, timingParam = .4))) {
    state <- calcPriceLeadershipParams(f, FALSE)
    expect_identical(state$prices, calcPrices(f, FALSE))
    expect_identical(state$bertrand, calcPrices(f, FALSE, regime = "bertrand"))
    expect_identical(names(state$prices), f@labels)
    expect_identical(unname(is.na(state$bertrand)), !active)
  }
})
