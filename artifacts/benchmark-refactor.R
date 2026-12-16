# Run in a fresh R process with each installed package on R_LIBS.
# Rscript --vanilla artifacts/benchmark-refactor.R baseline.rds
# Rscript --vanilla artifacts/benchmark-refactor.R candidate.rds baseline.rds
library(coordination)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 1:2)
reps <- as.integer(Sys.getenv("COORD_REPS", "5"))
run <- function(f) {
  value <- f()
  times <- replicate(reps, {
    start <- proc.time()[["elapsed"]]
    f()
    proc.time()[["elapsed"]] - start
  })
  list(seconds = median(times), value = value)
}
cases <- list()
for (n in c(4L, 12L)) for (d in c("logit", "ces")) for (k in c("bertrand", "cournot")) {
  owner <- rep(LETTERS[seq_len(if (n == 4) 4 else n / 2)], length.out = n)
  a <- list(prices = rep(c(10, 12, 11, 9), length.out = n),
            shares = rep(c(.20, .15, .18, .12), length.out = n) * 4 / n,
            ownerPre = owner, ownerPost = replace(owner, owner == "B", "A"),
            demand = d, conduct = k, insideSize = 100)
  if (d == "logit") a$alpha <- 2 else a$gamma <- 3
  for (game in c("stackelberg", "core_fringe")) {
    sk <- game == "stackelberg"
    roles <- if (sk) list(leadersPre = "A", leadersPost = "A") else list(corePre = "A", corePost = "A")
    for (verify in if (sk) c(FALSE, TRUE) else FALSE) {
      inputs <- c(a, roles, list(control.equ = list(implicitCheck = verify)))
      key <- paste(game, n, d, k, if (verify) "verified" else "routine")
      result <- run(function() do.call(game, inputs))
      x <- result$value
      if (verify) stopifnot(x@diagnostics$implicit$statusPre == "converged",
                            x@diagnostics$implicit$statusPost == "converged")
      result$value <- list(pre = x@pricePre, post = x@pricePost,
        costs = x@mcPost, shares = antitrust::calcShares(x, FALSE),
        margins = antitrust::calcMargins(x, FALSE), diagnostics = x@diagnostics,
        response = if (sk) stackelberg_response(x, FALSE))
      if (sk) {
        leaders <- x@firmOwnerPost %in% x@leadersPost
        actions <- if (k == "bertrand") x@pricePost else antitrust::calcQuantities(x, FALSE)
        result$value$followers <- stackelberg_followers(x, actions[leaders], FALSE)
      }
      cases[[key]] <- result
      if (!verify && n == 12) {
        simulate <- if (sk) stackelberg_simulate else core_fringe_simulate
        cases[[paste(key, "shocks")]] <- run(function()
          lapply(c(-.04, -.02, .02, .04), function(shock)
            simulate(x, mcDelta = rep(shock, n))@pricePost))
      }
    }
  }
}
cases$leadership <- run(function() ple_equilibrium(c(3, 3, 1), -1.5, c(0, 0, 1.25),
                                                   LETTERS[1:3], 1:3, "A", .4))
stopifnot(cases$leadership$value$supermarkup < cases$leadership$value$unconstrained)
saveRDS(cases, args[1])
times <- function(x) vapply(x, function(z) z$seconds, numeric(1))
print(sessionInfo())
if (length(args) == 2) {
  old <- readRDS(args[2])
  stopifnot(identical(names(cases), names(old)))
  delta <- vapply(names(cases), function(name) {
    x <- cases[[name]]$value
    y <- old[[name]]$value
    comparison <- all.equal(x, y, tolerance = 1e-7, scale = 1)
    if (!isTRUE(comparison)) stop(name, " ", paste(comparison, collapse = ", "))
    # Include nested diagnostics when measuring maximum absolute differences.
    flatten <- function(z) rapply(z, as.numeric, classes = c("numeric", "integer"))
    max(c(0, abs(flatten(x) - flatten(y))), na.rm = TRUE)
  }, numeric(1))
  print(data.frame(before = times(old), after = times(cases), maxDiff = delta))
} else print(times(cases))
