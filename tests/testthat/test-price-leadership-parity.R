test_that("ple() reproduces the reference equilibrium and leadership measures", {
  fit <- fixture_ple()
  expect_s4_class(fit, "PriceLeadership")
  expect_true(all(is.finite(fit@pricePre)))
  expect_true(all(is.finite(fit@pricePost)))
  expect_true(all(is.finite(calcMargins(fit, TRUE))))
  expect_true(all(is.finite(calcShares(fit, TRUE))))
  expect_equal(unname(fit@slopes$alpha), -0.5354752, tolerance = 1e-6)
  expect_equal(unname(fit@pricePre - calcPrices(fit, regime = "bertrand"))[1:3],
               rep(fit@supermarkupPre, 3), tolerance = 1e-7)
  slack <- calcSlack(fit, TRUE)
  expect_true(all(is.finite(slack)))
  sm <- calcSupermarkup(fit, FALSE, constrained = FALSE)
  expect_true(is.finite(sm))
})

test_that("price leadership functions and the BLP class are public", {
  for (name in c("ple", "ple.blp", "calcSlack", "calcSupermarkup", "calcPriceLeadershipParams")) {
    expect_true(is.function(getExportedValue("coordination", name)), info = name)
  }
  expect_true(methods::classMetaName("PriceLeadershipBLP") %in% getNamespaceExports("coordination"))
  expect_false(methods::isVirtualClass("PriceLeadershipBLP"))
  expect_true(methods::existsMethod("calcSlopes", "PriceLeadershipBLP"))
})

test_that("ple.blp() constructs a PriceLeadershipBLP with finite equilibria", {
  fit <- fixture_ple_blp()
  expect_s4_class(fit, "PriceLeadershipBLP")
  expect_identical(fit@slopes$integration, "gauss-hermite")
  expect_true(all(is.finite(fit@pricePre)))
  expect_true(all(is.finite(fit@pricePost)))
  expect_true(all(is.finite(calcShares(fit, TRUE))))
})
