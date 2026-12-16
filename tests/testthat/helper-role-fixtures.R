ces_fixture <- function(gamma = 2, conduct = "bertrand", shares = c(.25, .20, .18, .17),
                        owner = c("A", "B", "C", "D"), leaders = "A", ...) {
  stackelberg(
    prices = c(10, 12, 11, 9, 10)[seq_along(shares)], shares = shares,
    margins = rep(NA_real_, length(shares)), ownerPre = owner,
    leadersPre = leaders, demand = "ces", gamma = gamma, conduct = conduct,
    insideSize = 1000, priceOutside = 2, ...
  )
}

.role_path_fixture <- function(game, demand = "logit") {
  common <- list(prices = c(10, 11, 12, 13), shares = c(.20, .18, .16, .14),
                 ownerPre = c("A", "B", "C", "D"), demand = demand,
                 insideSize = 100)
  if (demand == "logit") common$alpha <- 1.7 else common$gamma <- 2.5
  if (game == "stackelberg") {
    do.call(stackelberg, c(common, list(leadersPre = "A")))
  } else {
    do.call(core_fringe, c(common, list(corePre = "A")))
  }
}

.promoted_fixture <- function(game, demand, conduct, exit, verify = FALSE) {
  args <- list(prices = c(10, 12, 11, 9), shares = c(.20, .15, .18, .12),
               ownerPre = c("A", "A", "B", "C"), demand = demand,
               conduct = conduct, insideSize = 100,
               control.equ = list(implicitCheck = verify))
  if (demand == "logit") args$alpha <- 2 else args$gamma <- 3
  if (game == "stackelberg") args$leadersPre <- "A" else args$corePre <- "A"
  fit <- do.call(game, args)
  proposal <- antitrust::add_step(antitrust::counterfactual(exit = exit),
                                  ownership = c(Prod4 = "A"))
  antitrust::simulate(fit, proposal, revenueRetentionPost = c(1, .6, .8, 1))
}

retention_test_quantities <- function(object, prices) {
  if (methods::is(object, "CES")) {
    g <- object@slopes$gamma
    z <- object@slopes$meanval * prices^(1 - g)
    object@mktSize * z / (object@priceOutside^(1 - g) + sum(z)) / prices
  } else {
    u <- object@slopes$meanval + object@slopes$alpha * (prices - object@priceOutside)
    object@mktSize * exp(u) / (1 + sum(exp(u)))
  }
}

retention_test_prices <- function(object, quantities) {
  if (methods::is(object, "CES")) {
    g <- object@slopes$gamma; A <- object@slopes$meanval
    v <- (object@mktSize * A / quantities)^(1 / g)
    H <- sum(A * v^(1 - g)); outside <- object@priceOutside^(1 - g)
    f <- function(z) z^(g - 1) * (z - H) - outside
    hi <- max(2 * H, 1)
    while (f(hi) < 0) hi <- 2 * hi
    v / stats::uniroot(f, c(H, hi), tol = 1e-12)$root
  } else {
    object@priceOutside +
      (log(quantities / (object@mktSize - sum(quantities))) - object@slopes$meanval) / object@slopes$alpha
  }
}

retention_test_fixture <- function(game, demand, conduct, retention = rep(1, 4), ...) {
  args <- list(prices = c(10, 12, 11, 9), shares = c(.20, .15, .18, .12),
    ownerPre = c("A", "A", "B", "B"), demand = demand, conduct = conduct,
    insideSize = 1, revenueRetentionPre = retention,
    control.equ = list(implicitCheck = FALSE))
  args[[if (demand == "logit") "alpha" else "gamma"]] <- if (demand == "logit") 2 else 3
  args[[if (game == "stackelberg") "leadersPre" else "corePre"]] <- "A"
  do.call(if (game == "stackelberg") stackelberg else core_fringe, c(args, list(...)))
}
