test_that("Grim Trigger accepts a fitted market and a solved proposal without changing payoffs", {
  owners <- c("A", "A", "B", "C")
  legacy <- fixture_bertrand(ownerPre = owners, ownerPost = c("A", "A", "B", "B"))
  fit <- antitrust::calibrate(
    "logit", "bertrand", prices = c(10, 12, 11, 9), shares = c(.25, .20, .18, .17),
    margins = c(.40, .38, .35, .25), ownerPre = owners, insideSize = 1000
  )
  proposal <- antitrust::counterfactual(ownership = c(Prod4 = "B"))
  merged <- antitrust::simulate(fit, proposal)
  coalition <- c(1, 3)
  for (delta in c(.05, .8)) {
    discount <- rep(delta, 4)
    expect_equal(calcProducerSurplusGrimTrigger(fit, coalition, discount),
                 calcProducerSurplusGrimTrigger(legacy, coalition, discount),
                 tolerance = 1e-7)
    expect_equal(calcProducerSurplusGrimTrigger(merged, coalition, discount, FALSE),
                 calcProducerSurplusGrimTrigger(legacy, coalition, discount, FALSE),
                 tolerance = 1e-7)
  }
  discount <- rep(.8, 4)
  expect_equal(calcProducerSurplusGrimTrigger(fit, coalition, discount, isCollusion = TRUE),
               calcProducerSurplusGrimTrigger(legacy, coalition, discount, isCollusion = TRUE),
               tolerance = 1e-7)
  expect_error(calcProducerSurplusGrimTrigger(fit, coalition, discount, FALSE),
               "simulate()",
               fixed = TRUE)
})

test_that("firm-level Grim Trigger IC matches the deviation threshold in both ownership states", {
  fit <- fixture_bertrand(
    ownerPre = c("A", "A", "B", "C"),
    ownerPost = c("A", "A", "B", "B")
  )
  for (pre in c(TRUE, FALSE)) {
    owner <- if (pre) c("A", "A", "B", "C") else c("A", "A", "B", "B")
    names(owner) <- fit@labels
    prices <- if (pre) fit@pricePre else fit@pricePost
    costs <- if (pre) fit@mcPre else fit@mcPost
    utility <- fit@slopes$meanval +
      fit@slopes$alpha * (prices - fit@priceOutside)
    quantity <- fit@mktSize * exp(utility) / (1 + sum(exp(utility)))
    manual_punish <- (prices - costs) * quantity
    for (discount in c(.05, .8)) {
      gt <- calcProducerSurplusGrimTrigger(
        fit, coalition = c(1, 3), discount = rep(discount, 4), preMerger = pre
      )
      involved <- owner[rownames(gt)]
      expect_equal(nrow(gt), if (pre) 3L else 4L)
      # Independently price the punishment payoff from Logit quantities.
      expect_equal(unname(gt$Punish),
        unname(manual_punish[rownames(gt)]), tolerance = 1e-8)
      for (firm in unique(involved)) {
        rows <- which(involved == firm)
        coord <- sum(gt$Coord[rows])
        defect <- sum(gt$Defect[rows])
        punish <- sum(gt$Punish[rows])
        expect_gt(defect - punish, 0)
        # From C/(1-d) >= D + d P/(1-d): d >= (D-C)/(D-P).
        threshold <- (defect - coord) / (defect - punish)
        expected <- discount >= threshold
        expect_identical(unique(gt$IC[rows]), expected)
      }
      if (discount == .8) expect_identical(unname(gt$IC),
        if (pre) c(TRUE, TRUE, FALSE) else rep(TRUE, 4))
      if (discount == .05) expect_true(any(!gt$IC))
    }
  }
})

test_that("one-period profits increase from punishment to coordination to optimal deviation", {
  fit <- fixture_bertrand()
  gt <- calcProducerSurplusGrimTrigger(
    fit, coalition = 1:2, discount = c(0.9, 0.9, 0.5, 0.5), preMerger = TRUE
  )
  expect_true(all(gt$Coord >= gt$Punish - 1e-8))
  expect_true(all(gt$Defect >= gt$Coord - 1e-8))
})

test_that("isCollusion = TRUE recalibrates demand under the collusive ownership assumption", {
  fit <- fixture_bertrand()
  gt_default <- calcProducerSurplusGrimTrigger(
    fit, coalition = 1:2, discount = c(0.9, 0.9, 0.5, 0.5), preMerger = TRUE,
    isCollusion = FALSE
  )
  gt_collusion <- calcProducerSurplusGrimTrigger(
    fit, coalition = 1:2, discount = c(0.9, 0.9, 0.5, 0.5), preMerger = TRUE,
    isCollusion = TRUE
  )
  expect_s3_class(gt_collusion, "data.frame")
  ## isCollusion changes the calibration basis, so results generally differ.
  expect_false(isTRUE(all.equal(gt_default$Coord, gt_collusion$Coord)))
})

test_that("calcProducerSurplusGrimTrigger validates coalition and discount inputs", {
  fit <- fixture_bertrand()
  expect_error(
    calcProducerSurplusGrimTrigger(fit, coalition = 99, discount = 0.9, preMerger = TRUE),
    "coalition"
  )
  expect_error(
    calcProducerSurplusGrimTrigger(fit, coalition = 1:2, discount = c(1.5, 0.9, NA, NA), preMerger = TRUE),
    "discount"
  )
})

test_that("fixed-rival deviations reverse firm 2's decision at one-half patience", {
  fit <- fixture_bertrand()
  g <- calcProducerSurplusGrimTrigger(fit, 1:2, c(.5, .5, NA, NA))
  expect_identical(g$IC, c(TRUE, FALSE))
  # Independently maximize each single-product firm's one-period profit.
  # Repricing rivals in response to a deviation changes the IC decision.
  pooled <- fit
  pooled@ownerPre[1:2, 1:2] <- 1
  prices <- antitrust::calcPrices(pooled, preMerger = TRUE)
  best <- vapply(1:2, function(j) {
    profit <- function(x) {
      p <- replace(prices, j, x)
      w <- exp(fit@slopes$meanval + fit@slopes$alpha * (p - fit@priceOutside))
      (x - fit@mcPre[j]) * fit@mktSize * w[j] / (1 + sum(w))
    }
    stats::optimize(profit, c(fit@mcPre[j], prices[j]), maximum = TRUE,
                    tol = 1e-10)$objective
  }, numeric(1))
  expect_equal(g$Defect, best, tolerance = 1e-7)
  threshold <- (g$Defect - g$Coord) / (g$Defect - g$Punish)
  expect_equal(threshold[2], .5477766, tolerance = 1e-6)
  three <- calcProducerSurplusGrimTrigger(fit, 1:3, c(.5, .5, .5, NA))
  expect_identical(three$Coalition, rep(TRUE, 3))
  expect_false(anyNA(three$IC))
})

test_that("a single-firm coalition sustains the ordinary price at equality", {
  f <- fixture_bertrand()
  s <- calcProducerSurplusGrimTrigger(f, 2, c(NA, .5, NA, NA))
  expect_true(s$IC)
  expect_equal(s$Coord, s$Defect)
  expect_equal(s$Coord, s$Punish)
})

test_that("market size rescales each Grim payoff while exits change participation", {
  factors <- c(.52, .52, .52, NA)
  evaluate <- function(size) {
    f <- fixture_bertrand(insideSize = size, ownerPost = c("AB","AB","C","D"),
                          subset = c(TRUE, FALSE, TRUE, TRUE))
    calcProducerSurplusGrimTrigger(f, 1:3, factors, preMerger = FALSE)
  }
  base <- evaluate(100)
  larger <- evaluate(500)
  expect_identical(rownames(base), c("Prod1", "Prod3"))
  expect_identical(base$IC, larger$IC)
  expect_equal(larger[c("Coord","Defect","Punish")],
               5 * base[c("Coord","Defect","Punish")], tolerance = 1e-6)
})

test_that("historical coalition recalibration gives both workflows the pooled portfolio payoffs", {
  p <- c(10, 12, 11, 9)
  s <- c(.25, .20, .18, .17)
  m <- c(.40, .38, .35, .25)
  own <- LETTERS[1:4]
  raw <- fixture_bertrand()
  unified <- antitrust::calibrate("logit", "bertrand", prices = p, shares = s,
    margins = m, ownerPre = own, insideSize = 1000)@model
  # In Logit with common retention, the pooled FOC gives a level margin
  # of -1 / (alpha * (1 - total portfolio share)) for each owned product.
  pool <- raw
  pool@ownerPre[1:2, 1:2] <- 1
  pool <- calcSlopes(pool)
  pooledShare <- c(rep(sum(s[1:2]), 2), s[3:4])
  cost <- p + 1 / (pool@slopes$alpha * (1 - pooledShare))
  delta <- c(-.1, .02, 0, 0)
  retained <- c(.8, .95, .85, .9)
  pool@ownerPre <- raw@ownerPre
  pool <- antitrust::setRetention(pool, retentionPost = retained)
  pool@mcPre <- cost
  pool@mcPost <- cost * (1 + delta) / retained
  for (fit in list(raw, unified)) {
    fit <- antitrust::setRetention(fit, retentionPost = retained)
    fit@mcDelta <- delta
    original <- fit
    for (pre in c(TRUE, FALSE)) {
      expected <- calcProducerSurplusGrimTrigger(pool, 1:2, rep(.53, 4), pre)
      actual <- calcProducerSurplusGrimTrigger(fit, 1:2, rep(.53, 4), pre, isCollusion = TRUE)
      expect_equal(actual, expected, tolerance = 1e-8)
      if (pre) {
        threshold <- with(actual, (Defect - Coord) / (Defect - Punish))
        expect_equal(threshold[2], .5139374, tolerance = 1e-6)
        expect_true(all(actual$IC))
      }
    }
    expect_identical(fit, original)
  }
})

test_that("BLP Grim Trigger cannot certify the known dominated portfolio response", {
  f <- with_same_owners(antitrust::specify("blp", "bertrand", prices = c(.125, .18, .18),
    ownerPre = LETTERS[1:3], parameters = list(alphaMean = -10.5, sigma = 9.5,
    meanval = c(2, -2, -2)), insideSize = 1, integration = "provided",
    consDraws = c(-1, 1), integrationWeights = c(.8, .2))@model)
  expect_error(calcProducerSurplusGrimTrigger(f, 1:2, rep(.5, 3)), "does not support BLP")
})

test_that("unsupported historical margin moments and unbounded pooled prices cannot certify ICs", {
  f <- fixture_bertrand()
  mixed <- antitrust::setRetention(f, retentionPre = c(.6, 1, .85, .9))
  expect_error(calcProducerSurplusGrimTrigger(mixed, 1:2, rep(.53, 4), isCollusion = TRUE),
               "equal retention")
  closed <- fixture_bertrand(shares = c(.3, .3, .2, .2))
  expect_error(calcProducerSurplusGrimTrigger(closed, 1:4, rep(.95, 4)), "no finite interior")
})

test_that("an advanced market preserves exits and cannot recalibrate from obsolete observations", {
  f <- fixture_bertrand(subset = c(TRUE, FALSE, TRUE, TRUE), mcDelta = c(-.25, 0, 0, 0))
  g <- antitrust::advance_market(f)
  patience <- c(.53, NA, .53, NA)
  expected <- calcProducerSurplusGrimTrigger(f, 1:3, patience, preMerger = FALSE)
  expect_equal(calcProducerSurplusGrimTrigger(g, 1:3, patience), expected)
  expect_error(calcProducerSurplusGrimTrigger(g, 1:3, patience, isCollusion = TRUE),
               "original observed market")
})

test_that("post-integration punishment reflects only the active offerings", {
  f <- antitrust::specify("logit", "bertrand", c(2, 2.2, 2.4, 2.6),
    list(alpha = -1.5, meanval = c(3, 2.5, 2, 1.5)), LETTERS[1:4], insideSize = 100)
  merged <- antitrust::simulate(f, antitrust::counterfactual(ownership = c(Prod2 = "A"),
    combine = list(label = "Combined")))
  pay <- calcProducerSurplusGrimTrigger(merged, coalition = c(3, 5),
    discount = rep(.8, 5), preMerger = FALSE)
  profits <- (merged@pricePost - merged@mcPost) * antitrust::calcQuantities(merged, FALSE)
  expect_equal(rownames(pay), c("Prod3", "Combined"))
  expect_equal(pay$Punish, unname(profits[c(3, 5)]), tolerance = 1e-6)
})
