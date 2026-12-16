test_that("PriceLeadershipBLP uses the shared integration rules", {
  common <- blp_market()
  default_rule <- fixture_fit(ple.blp, common)
  expect_identical(default_rule@slopes$integration, "gauss-hermite")
  expect_length(default_rule@slopes$consDraws, 31L)

  quadrature <- fixture_fit(ple.blp, c(common, list(
    integration = "gauss-hermite", nNodes = 15L
  )))
  expect_identical(quadrature@slopes$integration, "gauss-hermite")
  expect_length(quadrature@slopes$consDraws, 15L)
  expect_equal(sum(quadrature@slopes$drawWeights), 1, tolerance = 1e-14)

  set.seed(20260909)
  monte_carlo <- fixture_fit(ple.blp, c(common, list(
    integration = "monte-carlo", nDraws = 15L
  )))
  expect_identical(monte_carlo@slopes$integration, "monte-carlo")
  expect_length(monte_carlo@slopes$consDraws, 15L)
  expect_equal(monte_carlo@slopes$drawWeights, rep(1 / 15, 15),
               tolerance = 0)
})


test_that("PriceLeadershipBLP uses shared Gauss-Hermite nodes for one demographic", {
  common <- blp_market()
  # Keep every price coefficient negative at the extreme quadrature nodes.
  common$slopes <- c(common$slopes, list(piDemog = .2, demogMean = .2,
                                        demogCov = matrix(4, 1L, 1L)))
  common$slopes$sigma <- 0
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(20260907)
  before <- .Random.seed
  fit <- fixture_fit(ple.blp, common)
  after <- .Random.seed

  ## Deterministic Gauss-Hermite path consumes no RNG.
  expect_identical(before, after)
  expect_identical(fit@slopes$nDemog, 1L)
  expect_identical(fit@slopes$integration, "gauss-hermite")

  # The demographic draw uses the same quadrature node as the consumer draw.
  expect_equal(fit@slopes$demogDraws,
               matrix(.2 + 2 * fit@slopes$consDraws, ncol = 1L),
               tolerance = 0)
})


test_that("PriceLeadershipBLP preserves canonical two-dimensional integration state", {
  common <- blp_market(demographic = TRUE)
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(20260910)
  before <- .Random.seed
  fit <- suppressMessages(fixture_fit(ple.blp, c(common, list(
    integration = "gauss-hermite", nNodes = c(3L, 4L)
  ))))
  after <- .Random.seed

  expect_identical(before, after)
  expect_identical(fit@slopes$integration, "gauss-hermite")
  expect_identical(fit@slopes$factorOrder, c("price", "demog1"))
  expect_identical(fit@slopes$nodesPerAxis, c(3L, 4L))
  expect_identical(fit@slopes$nNodes, c(3L, 4L))
  expect_identical(fit@slopes$nDraws, 12L)
  expect_identical(fit@nDraws, 12)
  expect_true(is.matrix(fit@slopes$integrationPoints))
  expect_equal(dim(fit@slopes$integrationPoints), c(12L, 2L))
  expect_true(is.numeric(fit@slopes$consDraws))
  expect_false(is.matrix(fit@slopes$consDraws))
  expect_equal(sum(fit@slopes$drawWeights), 1, tolerance = 1e-14)
  observed_state <- fit
  observed_state@pricePre <- common$prices
  expect_equal(unname(calcShares(observed_state, TRUE)), common$shares, tolerance = 1e-10)
  expect_true(all(is.finite(fit@pricePre)))
  expect_true(all(is.finite(fit@pricePost)))
  expect_true(all(is.finite(calcShares(fit, TRUE))))

  coalition <- which(rowSums(fit@coalitionPre) > 1)
  fringe <- setdiff(seq_along(fit@prices), coalition)
  expect_length(fringe, 1L)
  fringe_price <- fit@pricePre[fringe]
  fringe_mc <- fit@mcPre[fringe]
  profit_at_price <- function(price) {
    perturbed <- fit
    perturbed@pricePre[fringe] <- price
    fringe_share <- calcShares(perturbed, preMerger = TRUE)[fringe]
    fringe_quantity <- perturbed@mktSize * fringe_share
    (price - fringe_mc) * fringe_quantity
  }
  step <- 1e-5 * max(1, abs(fringe_price))
  fringe_profit_derivative <- (
    profit_at_price(fringe_price + step) -
      profit_at_price(fringe_price - step)
  ) / (2 * step)

  ## The fitted fringe price is a Bertrand optimum.  A 1e-5 price step keeps
  ## central-difference truncation below the 1e-3 profit-per-price tolerance
  ## while allowing ordinary floating-point evaluation error.
  expect_lt(abs(fringe_profit_derivative), 1e-3)

  reused_args <- common
  reused_args$slopes <- fit@slopes
  set.seed(20260911)
  reuse_before <- .Random.seed
  reused <- suppressMessages(fixture_fit(ple.blp, reused_args))
  reuse_after <- .Random.seed
  expect_identical(reuse_before, reuse_after)
  expect_identical(reused@slopes$integration, fit@slopes$integration)
  expect_identical(reused@slopes$integrationPoints,
                   fit@slopes$integrationPoints)
  expect_equal(reused@slopes$drawWeights, fit@slopes$drawWeights,
               tolerance = 1e-14)
  expect_identical(reused@slopes$factorOrder, fit@slopes$factorOrder)
  expect_identical(reused@slopes$nodesPerAxis, fit@slopes$nodesPerAxis)
  expect_identical(reused@slopes$nNodes, fit@slopes$nNodes)
  expect_equal(reused@pricePre, fit@pricePre, tolerance = 1e-10)
  expect_equal(reused@pricePost, fit@pricePost, tolerance = 1e-10)
  expect_equal(calcShares(reused, TRUE), calcShares(fit, TRUE), tolerance = 1e-12)
  expect_equal(calcShares(reused, FALSE), calcShares(fit, FALSE), tolerance = 1e-12)
})


test_that("PriceLeadershipBLP accepts two-dimensional supplied points and seeded Monte Carlo", {
  common <- blp_market(demographic = TRUE)
  points <- matrix(c(-1, -1, -1, 1, 1, -1, 1, 1), ncol = 2L, byrow = TRUE)
  weights <- c(1, 2, 3, 4)
  supplied <- suppressMessages(fixture_fit(ple.blp, c(common, list(
    integration = "provided", integrationPoints = points, integrationWeights = weights
  ))))

  expect_identical(supplied@slopes$integration, "provided")
  expect_equal(supplied@slopes$integrationPoints, points, tolerance = 0)
  expect_equal(supplied@slopes$drawWeights, weights / sum(weights), tolerance = 0)
  expect_equal(supplied@slopes$integrationWeights,
               weights / sum(weights), tolerance = 0)
  expect_null(supplied@slopes$nNodes)
  expect_identical(supplied@nDraws, 4)

  mc_args <- c(common, list(integration = "monte-carlo", nDraws = 7L))
  set.seed(20260910)
  mc1 <- suppressMessages(fixture_fit(ple.blp, mc_args))
  set.seed(20260910)
  mc2 <- suppressMessages(fixture_fit(ple.blp, mc_args))
  expect_identical(mc1@slopes$integration, "monte-carlo")
  expect_identical(mc1@slopes$nDraws, 7L)
  expect_true(is.matrix(mc1@slopes$integrationPoints))
  expect_identical(dim(mc1@slopes$integrationPoints), c(7L, 2L))
  expect_equal(mc1@slopes$drawWeights, rep(1 / 7, 7), tolerance = 0)
  expect_identical(mc1@slopes$integrationPoints, mc2@slopes$integrationPoints)
  expect_identical(mc1@pricePre, mc2@pricePre)
  expect_identical(mc1@pricePost, mc2@pricePost)
})

test_that("a dominated stationary BLP punishment cannot certify coordination", {
  p <- c(.125, .18, .25)
  quality <- c(2, -2, -2)
  alphas <- c(-20, -1)
  weights <- c(.8, .2)
  share <- function(prices) drop(vapply(alphas, function(a) {
    w <- exp(quality + a * prices)
    w / (1 + sum(w))
  }, numeric(3)) %*% weights)
  expect_error(with_same_owners(ple.blp(p, share(p), ownerPre = LETTERS[1:3],
    coalitionPre = 1:2, timingParam = .4,
    slopes = list(alpha = -10.5, sigma = 9.5, meanval = quality),
    integration = "provided", consDraws = c(-1, 1), integrationWeights = weights)),
    "dominated by a feasible portfolio deviation")
})

test_that("a valid margin-free BLP fit retains its zero assumption on recalibration", {
  f <- fixture_ple_blp()
  expect_true(with_same_owners(methods::validObject(f)))
  refit <- calcSlopes(f)
  expect_match(calcPriceLeadershipParams(refit)$markupSourcePre, "assumed zero")
  expect_equal(refit@supermarkupPre, 0)
})
