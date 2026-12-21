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

test_that("role games reject partial ownership and malformed IDs before calibration", {
  for (game in c("stackelberg", "core_fringe")) {
    args <- list(prices = c(10, 11), shares = c(.2, .18), alpha = 1.5)
    args[[if (game == "stackelberg") "leadersPre" else "corePre"]] <- "A"
    fit <- function(owner, ...) do.call(game, c(args, list(ownerPre = owner, ...)))
    expect_error(fit(diag(2)), "partial-control matrices")
    expect_error(fit(c("A", NA_character_)), "non-missing")
    expect_error(fit("A"), "length 2")
    expect_error(fit(c("A", "B"), control.equ = diag(2)), "matrix controls")
  }
})
