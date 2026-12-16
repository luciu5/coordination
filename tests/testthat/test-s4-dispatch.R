test_that("PriceLeadership inherits the antitrust Logit class", {
  cls <- methods::getClass("PriceLeadership")
  expect_true("Logit" %in% names(cls@contains))
  expect_identical(attr(cls@contains$Logit@superClass, "package"), "antitrust")
  expect_identical(attr(cls@className, "package"), "coordination")
})

test_that("coordination owns a single Bertrand method for Grim Trigger", {
  name <- "calcProducerSurplusGrimTrigger"
  registered <- methods::findMethods(name, where = asNamespace("coordination"))
  expect_equal(sum(names(registered) == "Bertrand"), 1L)
  m <- methods::selectMethod(name, "Bertrand")
  expect_identical(environmentName(topenv(environment(m))), "coordination")
})

test_that("ordinary price and margin dispatch stays with antitrust", {
  for (generic in c("calcPrices", "calcMargins")) {
    for (sig in c("Logit", "Bertrand", "Cournot")) {
      m <- methods::selectMethod(generic, sig, optional = TRUE)
      # Only the general Bertrand price solver is optional in antitrust.
      if (is.null(m)) {
        expect_identical(c(generic, sig), c("calcPrices", "Bertrand"))
      } else {
        expect_identical(environmentName(topenv(environment(m))), "antitrust",
                         info = paste(generic, sig))
      }
    }
  }
})

test_that("ordinary Logit dispatch recovers baseline prices and margins", {
  fit <- with_same_owners(antitrust::logit(
    prices = c(10, 12, 11, 9),
    shares = c(.25, .20, .18, .17),
    margins = c(.40, NA, .35, .25),
    ownerPre = c("A", "A", "B", "C"),
    ownerPost = c("A", "A", "B", "C"),
    insideSize = 1000
  ))
  expect_s4_class(fit, "Logit")
  expect_equal(unname(calcPrices(fit, TRUE)), fit@prices, tolerance = 1e-7)
  expect_equal(calcMargins(fit, TRUE), (fit@prices - fit@mcPre) / fit@prices, tolerance = 1e-7)
})
