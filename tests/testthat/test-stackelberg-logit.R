test_that("Stackelberg Logit calibrates audited Bertrand equations", {
  fit <- stackelberg(
    prices = c(10, 12, 11, 9),
    shares = c(.25, .20, .18, .17),
    margins = c(.40, .38, .35, .25),
    ownerPre = c("A", "B", "C", "D"),
    leadersPre = "A", insideSize = 1000
  )
  expect_s4_class(fit, "StackelbergLogit")
  expect_equal(compare(fit, outcomes = "quantity")$post, sum(calcQuantities(fit, FALSE)))
  expect_true(isTRUE(methods::is(fit, "Logit")))
  expect_equal(unname(fit@pricePre), unname(fit@prices), tolerance = 1e-7)
  expect_lt(stackelberg_residuals(fit)$max, 1e-6)
  expect_equal(unname(calcMC(fit, TRUE)), unname(fit@mcPre))
  expect_equal(unname(calcMC(fit, FALSE)), unname(fit@mcPost))
  expect_equal(unname(calcShares(fit, TRUE)), unname(fit@shares), tolerance = 1e-10)
  expect_equal(unname(calcQuantities(fit, TRUE)), unname(fit@mktSize * fit@shares), tolerance = 1e-10)
  fast <- stackelberg(
    prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
    margins = c(.40, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
    leadersPre = "A", insideSize = 1000,
    control.equ = list(implicitCheck = FALSE)
  )
  expect_equal(fast@diagnostics$implicit$statusPre, "not-run")
  expect_true(all(is.na(fast@diagnostics$implicit$pre)))
})

test_that("negative Logit costs do not invalidate intermediate price FOCs", {
  prices <- c(.252099171767981, .362680180329188, .612603979014707,
              .889185124330740, 1.55926583951203, 13.6268863289245)
  shares <- c(.297826644979752, .241984149046049, .00915200936544982,
              .0597560160387375, .314270202149475, .0470109784205375)
  fit <- stackelberg(prices, shares, ownerPre = c("f2", "f3", "f3", "f1", "f1", "f3"),
    leadersPre = "f3", conduct = "cournot", alpha = 2.41925764285261,
    insideSize = 464.014635579661, priceOutside = .31818110961467,
    control.equ = list(implicitCheck = FALSE))
  expect_true(any(fit@mcPre < 0))
  expect_lt(fit@diagnostics$baselineReproductionRelative, 2e-7)
  expect_equal(unname(fit@pricePre), prices, tolerance = 1e-10)
  expect_lt(stackelberg_residuals(fit)$maxNormalized, 2e-10)
})

test_that("market orientation cannot be silently changed by numeric output", {
  for (demand in c("logit", "ces")) {
    expect_error(stackelberg(c(1, 2), c(.2, .3), ownerPre = c("A", "B"),
      leadersPre = "A", output = 1, demand = demand,
      control.equ = list(implicitCheck = FALSE)), "output.*logical")
  }
})

test_that("tiny Bertrand product shares cannot mask a follower FOC", {
  fit <- stackelberg(c(10, 12, 11, 9), c(.2, .15, .15, 1e-12),
    ownerPre = c("A", "B", "C", "B"), leadersPre = "A", alpha = 2,
    insideSize = 1000, control.equ = list(implicitCheck = FALSE))
  ff <- stackelberg_followers(fit, 10, start = c(70, 80, 90))
  expect_equal(ff$prices, unname(fit@pricePre), tolerance = 1e-8)
  expect_lt(max(abs(ff$normalizedResiduals)), 2e-10)
  # Each individual product's normalized raw profit derivative must vanish,
  # even when its raw derivative is small because its quantity is tiny.
  normalized <- .sk_raw_foc(fit, ff$prices, TRUE) / ff$quantities
  expect_lt(max(abs(normalized[ff$followerProducts])), 2e-10)
})

test_that("Cournot and input sign cases retain positive actions", {
  for (conduct in c("bertrand", "cournot")) {
    fit <- stackelberg(
      prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
      margins = c(.4, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
      leadersPre = "A", conduct = conduct, output = FALSE,
      alpha = 2, insideSize = 1000
    )
    expect_true(all(fit@pricePre > 0))
    expect_true(all(calcMargins(fit, TRUE) > 0))
    expect_lt(stackelberg_residuals(fit)$max, 1e-6)
    expect_equal(calcPrices(fit, TRUE, method = "implicit"), fit@pricePre,
                 tolerance = 1e-4)
  }
})

test_that("public Logit multipliers preserve audited WLS and partial-margin equations", {
  prices <- c(10, 12, 11, 9)
  shares <- c(.25, .20, .18, .17)
  owner <- c("A", "B", "C", "D")
  ## Migration parity A (permanent): a private-helper-only or incorrectly
  ## forwarded public API would change the leader's multiproduct FOC and the
  ## demand coefficient recovered from partial margins.
  fs <- shares
  B <- sum(fs[-1]^2 / (1 - fs[-1] + fs[-1]^2))
  h_audited <- c(1 / (1 - (1 / (1 - B)) * fs[1]), 1 / (1 - fs[-1]))
  h <- coordination::stackelberg_logit_h(
    shares, owner, leaders = "A", conduct = "bertrand"
  )
  expect_equal(unname(h), unname(h_audited), tolerance = 1e-14)

  active <- c(TRUE, TRUE, TRUE, FALSE)
  active_shares <- shares[active]
  active_B <- sum(active_shares[-1]^2 /
                    (1 - active_shares[-1] + active_shares[-1]^2))
  subset_audited <- c(
    1 / (1 - (1 / (1 - active_B)) * active_shares[1]),
    1 / (1 - active_shares[-1]), NA_real_
  )
  expect_equal(
    coordination::stackelberg_logit_h(
      shares, owner, leaders = "A", conduct = "bertrand", subset = active
    ),
    subset_audited,
    tolerance = 1e-14
  )
  obs <- c(.4, .38, NA, .25)
  w <- c(1, 2, 3, 4)
  lambda <- sum(w[is.finite(obs)] * (h / prices)[is.finite(obs)] * obs[is.finite(obs)]) /
    sum(w[is.finite(obs)] * (h / prices)[is.finite(obs)]^2)
  noisy <- stackelberg(prices, shares, obs, ownerPre = owner,
                       leadersPre = "A", weights = w, insideSize = 100)
  expect_equal(noisy@diagnostics$demandparam, 1 / lambda, tolerance = 1e-10)

  fit <- stackelberg(
    prices = c(10, 12, 11), shares = c(.20, .18, .17),
    margins = c(.2, NA, .1), ownerPre = c("A", "B", "C"),
    leadersPre = "A", alpha = 2, insideSize = 100
  )
  expect_equal(fit@diagnostics$demandparam, 2)
  expect_equal(fit@diagnostics$observedMargins, c(.2, NA, .1))
  expect_true(all(is.finite(fit@mcPre)))
  expect_warning(validObject(fit), "ownerPost.*ownerPre")

  expect_error(
    stackelberg(c(10, 12), c(.2, .18), c(NA, NA),
                ownerPre = c("A", "B"), leadersPre = "A"),
    "all margins are missing"
  )
  fixed <- stackelberg(c(10, 12), c(.2, .18), c(NA, NA),
                       ownerPre = c("A", "B"), leadersPre = "A", alpha = 2)
  expect_equal(fixed@diagnostics$demandparam, 2)
  expect_true(all(is.finite(fixed@diagnostics$impliedMargins)))
})

test_that("follower reactions agree with finite differences and generic route", {
  for (conduct in c("bertrand", "cournot")) {
    fit <- stackelberg(c(10, 12, 11, 9), c(.25, .20, .18, .17),
                       c(.4, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
                       leadersPre = "A", conduct = conduct, insideSize = 1000)
    e <- 1e-3
    if (conduct == "bertrand") {
      yp <- stackelberg_followers(fit, 10 + e)$prices[-1]
      ym <- stackelberg_followers(fit, 10 - e)$prices[-1]
    } else {
      yp <- stackelberg_followers(fit, 250 + e)$quantities[-1]
      ym <- stackelberg_followers(fit, 250 - e)$quantities[-1]
    }
    expect_equal(as.numeric((yp - ym) / (2 * e)),
                 as.numeric(stackelberg_response(fit)), tolerance = 1e-5)
    expect_equal(as.numeric(stackelberg_response(fit, method = "implicit")),
                 as.numeric(stackelberg_response(fit)), tolerance = 1e-5)
  }
})

test_that("off-equilibrium leader reduced gradient has the payoff sign", {
  fit <- stackelberg(c(10, 12, 11, 9), c(.25, .20, .18, .17),
                     c(.4, .38, .35, .25), ownerPre = c("A", "B", "C", "D"),
                     leadersPre = "A", insideSize = 1000)
  e <- 1e-4
  candidate <- 10.3
  fprofit <- function(x) {
    ff <- stackelberg_followers(fit, x)
    ix <- seq_along(ff$prices) == 1
    sum((ff$prices[ix] - fit@mcPre[ix]) * ff$quantities[ix])
  }
  ff <- stackelberg_followers(fit, candidate)
  numericGradient <- (fprofit(candidate + e) - fprofit(candidate - e)) / (2 * e)
  reported <- stackelberg_residuals(fit, prices = ff$prices)$leader
  expect_equal(as.numeric(reported), numericGradient, tolerance = 1e-5)
})

test_that("empty leader and follower sectors have stable dimensions", {
  noLeaders <- stackelberg(c(10, 12), c(.2, .18), rep(NA, 2),
                           ownerPre = c("A", "B"), leadersPre = character(),
                           alpha = 2, insideSize = 100)
  expect_equal(dim(stackelberg_response(noLeaders)), c(2L, 0L))
  expect_length(stackelberg_residuals(noLeaders)$leader, 0L)

  allLeaders <- stackelberg(c(10, 12), c(.2, .18), rep(NA, 2),
                            ownerPre = c("A", "B"), leadersPre = c("A", "B"),
                            alpha = 2, insideSize = 100)
  expect_equal(dim(stackelberg_response(allLeaders)), c(0L, 2L))
  expect_length(stackelberg_residuals(allLeaders)$follower, 0L)
})

test_that("subset NA and Cournot no-follower domain are rejected", {
  expect_error(stackelberg(c(10, 12), c(.2, .18), c(.2, .2),
                           ownerPre = c("A", "B"), leadersPre = "A",
                           subset = c(TRUE, NA)), "subset")
  fit <- stackelberg(c(10, 12), c(.2, .18), rep(NA, 2),
                     ownerPre = c("A", "B"), leadersPre = c("A", "B"),
                     conduct = "cournot", alpha = 2, insideSize = 100)
  expect_error(stackelberg_followers(fit, c(263.2, 1)), "positive outside")
})

test_that("firm-level role partitions cover multiproduct and empty sectors", {
  prices <- c(10, 11, 12, 13, 14)
  shares <- c(.12, .11, .10, .09, .08)
  owners <- list(c("A", "A", "B", "C", "D"),
                 c("A", "B", "B", "C", "D"))
  leaders <- list("A", c("A", "B"), c("A", "B", "C", "D"), character())
  for (owner in owners) for (lead in leaders)
    for (conduct in c("bertrand", "cournot")) for (output in c(TRUE, FALSE)) {
      fit <- stackelberg(prices, shares, rep(NA_real_, 5), ownerPre = owner,
                         leadersPre = lead, conduct = conduct, output = output,
                         alpha = 1.4, insideSize = 100)
      expect_lt(stackelberg_residuals(fit)$max, 1e-7)
      expect_equal(calcPrices(fit, TRUE), fit@pricePre, tolerance = 1e-7)
      expect_true(all(is.finite(fit@pricePre)))
    }
})

test_that("one-leader reduced profit agrees with bounded direct optimization", {
  prices <- c(10, 11, 12, 13, 14)
  shares <- c(.12, .11, .10, .09, .08)
  owners <- c("A", "B", "C", "D", "E")
  for (conduct in c("bertrand", "cournot")) for (output in c(TRUE, FALSE)) {
    fit <- stackelberg(prices, shares, rep(NA_real_, 5), ownerPre = owners,
                       leadersPre = "A", conduct = conduct, output = output,
                       alpha = 1.4, insideSize = 100)
    li <- which(fit@firmOwnerPre %in% fit@leadersPre)
    objective <- function(action) {
      ff <- stackelberg_followers(fit, action)
      margin <- if (output) ff$prices[li] - fit@mcPre[li] else fit@mcPre[li] - ff$prices[li]
      -sum(margin * ff$quantities[li])
    }
    if (conduct == "bertrand") {
      interval <- c(7, 15)
      equilibriumAction <- fit@pricePre[li]
    } else {
      interval <- c(1, 50)
      equilibriumAction <- fit@mktSize * fit@shares[li]
    }
    direct <- stats::optimize(objective, interval = interval)
    ## The constructor's root must be the direct reduced-profit optimum;
    ## Brent's scalar stopping tolerance is looser than the FOC gate.
    expect_lt(abs(direct$objective - objective(equilibriumAction)), 1e-5)
    expect_equal(direct$objective, objective(equilibriumAction), tolerance = 1e-5)
  }
})

test_that("ownership-only, cost-only, and combined shocks solve both conducts", {
  prices <- c(10, 11, 12, 13, 14)
  shares <- c(.12, .11, .10, .09, .08)
  owners <- c("A", "B", "C", "D", "E")
  merged <- c("AB", "AB", "C", "D", "E")
  delta <- c(.05, 0, 0, 0, 0)
  for (conduct in c("bertrand", "cournot")) for (output in c(TRUE, FALSE)) {
    fit <- stackelberg(prices, shares, rep(NA_real_, 5), ownerPre = owners,
                       leadersPre = "A", conduct = conduct, output = output,
                       alpha = 1.4, insideSize = 100)
    ownOnly <- stackelberg_simulate(fit, ownerPost = merged, leadersPost = "AB")
    costOnly <- stackelberg_simulate(fit, mcDelta = delta)
    combined <- stackelberg_simulate(fit, ownerPost = merged, leadersPost = "AB",
                                      mcDelta = delta)
    expect_lt(stackelberg_residuals(ownOnly, FALSE)$max, 1e-7)
    expect_lt(stackelberg_residuals(costOnly, FALSE)$max, 1e-7)
    expect_lt(stackelberg_residuals(combined, FALSE)$max, 1e-7)
    expect_equal(costOnly@mcPre, fit@mcPre)
    expect_equal(costOnly@mcPost, fit@mcPre * (1 + delta))
  }
})

test_that("merger and cost shocks require explicit post roles", {
  fit <- stackelberg(c(10, 12, 11, 9), c(.25, .20, .18, .17), rep(NA, 4),
                     ownerPre = c("A", "B", "C", "D"), leadersPre = "A",
                     alpha = 2, insideSize = 1000)
  expect_error(stackelberg_simulate(fit, ownerPost = c("AB", "AB", "C", "D")),
               "leadersPost must be supplied")
  out <- stackelberg_simulate(
    fit, ownerPost = c("AB", "AB", "C", "D"), leadersPost = "AB",
    mcDelta = c(.1, 0, 0, 0)
  )
  expect_equal(out@leadersPost, "AB")
  expect_equal(out@mcPost, fit@mcPre * c(1.1, 1, 1, 1))
  expect_true(all(is.finite(out@pricePost)))
  expect_lt(stackelberg_residuals(out, FALSE)$max, 1e-6)
  exit <- stackelberg_simulate(fit, subset = c(TRUE, TRUE, FALSE, TRUE))
  expect_equal(unname(calcPrices(exit, FALSE, subset = rep(TRUE, 4))),
               unname(fit@pricePre), tolerance = 1e-7)
  expect_equal(unname(calcPrices(exit, FALSE, subset = rep(TRUE, 4), method = "implicit")),
               unname(fit@pricePre), tolerance = 1e-6)
})

test_that("unsupported normalizations and control matrices are explicit", {
  expect_error(stackelberg(c(10, 12), c(.2, .18), c(.2, .2),
                           ownerPre = c("A", "B"), leadersPre = "A",
                           normIndex = 1), "normIndex=NA")
  expect_error(stackelberg(c(10, 12), c(.2, .18), c(.2, .2),
                           ownerPre = diag(2), leadersPre = "A"),
               "partial-control matrices")
  ces <- stackelberg(c(10, 12), c(.2, .18), c(.4, .4),
                     ownerPre = c("A", "B"), leadersPre = "A",
                     demand = "ces", gamma = 2, priceOutside = 2,
                     insideSize = 100)
  expect_s4_class(ces, "StackelbergCES")
  expect_error(stackelberg(c(10, 12), c(.2, .18), c(.2, .2),
                           ownerPre = c("A", "B"), leadersPre = "A",
                           demand = "ces", gamma = 2, output = FALSE,
                           priceOutside = 2), "output markets only")
})

test_that("firm-level Cournot pricing preserves leader and follower FOCs after a portfolio merger", {
  for (output in c(TRUE, FALSE)) {
    fit <- stackelberg(prices = c(10,12,11,9), shares = c(.25,.20,.18,.17),
      ownerPre = c("A","A","B","C"), leadersPre = "A", conduct = "cournot",
      output = output, alpha = 1.5,
      price_domain = "positive", insideSize = 100, control.equ = list(implicitCheck = FALSE))
    result <- stackelberg_simulate(fit, ownerPost = c("AC","AC","B","AC"),
      leadersPost = "AC", subset = c(TRUE,FALSE,TRUE,TRUE), mcDelta = c(-.05,0,-.02,0))
    active <- result@subset
    p <- .sk_cournot_firm_root(result, FALSE, active)
    expect_equal(unname(p), unname(result@pricePost[active]), tolerance = 1e-8)
    expect_equal(unname(p), unname(calcPrices(result, FALSE, method = "implicit")[active]),
                 tolerance = 1e-6)
    expect_lt(stackelberg_residuals(result, FALSE)$max, 2e-7)
  }
})

test_that("Stackelberg comparisons describe the simulated market and catch ignored shocks", {
  for (demand in c("logit", "ces")) {
    args <- list(prices = c(10, 12, 11, 9), shares = c(.25, .2, .18, .17),
      ownerPre = c("A", "B", "C", "C"), leadersPre = "A", demand = demand)
    args[[if (demand == "ces") "gamma" else "alpha"]] <- if (demand == "ces") 3.4 else .55
    expect_error(do.call(stackelberg, c(args, list(costDelta = -.1))), "costDelta")
    for (enabled in c(TRUE, FALSE)) {
      f <- do.call(stackelberg, c(args, list(control.equ = list(implicitCheck = enabled))))
      expect_error(stackelberg_simulate(f, costDelta = -.1), "costDelta")
      g <- stackelberg_simulate(f, ownerPost = c("A", "A", "C", "C"), leadersPost = "A",
        mcDelta = c(-.1, 0, 0, 0))
      d <- g@diagnostics$implicit
      expect_identical(d$pre, f@diagnostics$implicit$pre)
      expect_equal(g@diagnostics$residualsPost, stackelberg_residuals(g, FALSE))
      if (enabled) {
        expect_equal(d$post, calcPrices(g, FALSE, method = "implicit"))
        expect_gt(max(abs(d$post - f@pricePost)), .1)
        expect_equal(d$maxDifferencePost, max(abs(d$post - g@pricePost)))
      } else {
        expect_identical(d$statusPost, "not-run")
        expect_true(all(is.na(d$post)) && is.na(d$maxDifferencePost))
      }
    }
  }
})

test_that("all-follower Stackelberg endpoints do not count a shared solver as independent", {
  f <- stackelberg(c(10, 12, 11), c(.3, .2, .1), ownerPre = LETTERS[1:3],
                   leadersPre = "A", gamma = 3.4, demand = "ces")
  g <- stackelberg_simulate(f, subset = c(FALSE, TRUE, TRUE))
  expect_identical(g@diagnostics$implicit$statusPost, "not-run")
  expect_true(all(is.na(g@diagnostics$implicit$post)))
})
