test_that("role games reject signed output slopes and set the correct market direction", {
  for (role in c("leadersPre","corePre")) {
    fn <- if (role == "leadersPre") stackelberg else core_fringe
    args <- list(prices = c(2,2.2,2.4), shares = c(.2,.15,.1), ownerPre = LETTERS[1:3])
    args[[role]] <- "A"
    expect_error(do.call(fn, c(args, list(alpha = -1.5))), "positive Logit magnitude")
    for (output in c(TRUE,FALSE)) {
      fit <- do.call(fn, c(args, list(alpha = 1.5, output = output)))
      expect_equal(fit@slopes$alpha, if (output) -1.5 else 1.5)
      expect_equal(as.numeric(antitrust::calcShares(fit, TRUE)), args$shares, tolerance = 1e-6)
    }
  }
})
