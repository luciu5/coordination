test_that("role specifications preserve the original baseline across games", {
  for (game in c("stackelberg", "core_fringe")) {
    args <- list(prices = c(2, 2.2, 2.4, 2.6), shares = c(.15, .1, .1, .08),
                 ownerPre = c("A", "A", "B", "C"))
    if (game == "stackelberg") args$leadersPre <- "A" else args$corePre <- c("A", "B")
    for (d in c("logit", "ces")) for (k in c("bertrand", "cournot")) {
      spec <- role_spec(game, d, k)
      inputs <- c(args, if (d == "logit") list(alpha = 1.5) else list(gamma = 5))
      fit <- do.call(calibrate_model, c(list(spec), inputs))
      direct <- do.call(get(game, envir = asNamespace("coordination")),
                        c(list(demand = d, conduct = k), inputs))
      expect_equal(fit, direct)
    }
    expect_error(calibrate_model(spec, ownerPost = "B"), "baseline")
    expect_error(calibrate_model(spec, conduct = "cournot"), "specification")
    expect_error(specify_model(spec), "observations")
  }
  expect_error(role_spec("ple"), "game")
  expect_error(role_spec("stackelberg", "linear"), "demand")
  expect_error(role_spec("core_fringe", conduct = "b"), "conduct")
})
