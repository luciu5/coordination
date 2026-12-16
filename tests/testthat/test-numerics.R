test_that("root policies distinguish fallback, refinement and acceptance", {
  fn <- function(x) x^2 - 1
  expect_equal(.coord_solve_root(2, fn, list(), "failed", function() -1,
                                 accept = function(fit) FALSE), -1)
  expect_error(.coord_solve_root(2, fn, list(), "failed", accept = function(fit) FALSE),
               "failed")
  expect_equal(.coord_bb(1, fn, list(implicitCheck = FALSE, price_domain = "real")), 1)
  expect_equal(.coord_refine_root(.1, fn, 8), 1, tolerance = 1e-10)
  expect_equal(.coord_refine_root(2, function(x) 3, 8), 2)
  expect_error(.coord_check_root(1, c(NA, 0), 1e-8, "invalid"), "invalid")
  expect_error(.coord_check_root(Inf, 0, 1e-8, "invalid"), "invalid")
  expect_error(.coord_check_root(1, 1e-5, 1e-8, "invalid"), "invalid")
})

test_that("numeric demand and grouping preserve active order and outside shares", {
  groups <- .coord_firms(c("99", "0", "z", "99", "0"), c(TRUE, TRUE, FALSE, TRUE, TRUE))
  expect_equal(.coord_totals(c(.1, .2, NA, .3, .1), groups), c("99" = .4, "0" = .3))
  expect_equal(.coord_logit(c(1, 2), c(1001, 1002), -1, 0), c(.5, .5))
  for (d in c("ces", "logit")) {
    args <- list(prices = c(10, 11, 12, 13), shares = c(.2, .18, .16, .14),
                 ownerPre = c("B", "C", "B", "A"), demand = d, corePre = "B",
                 subset = c(TRUE, FALSE, TRUE, TRUE), priceOutside = 2)
    if (d == "logit") args$alpha <- 1.7 else args$gamma <- 2.5
    x <- do.call(core_fringe, args)
    active <- x@subset
    if (d == "logit") {
      expect_equal(.coord_logit_shares(x, x@pricePost, active), calcShares(x, FALSE))
    } else {
      z <- .ces_demand_from_prices(x, x@pricePost, active)
      expect_equal(sum(z$revenue) + z$r0, 1)
      expect_equal(sum(z$quantityShare) + z$quantityOutside, 1)
      expect_equal(z$revenue[active], unname(calcShares(x, FALSE, revenue = TRUE)[active]))
    }
  }
})
