# These fixtures intentionally reuse the same owners at both stages.
# Leave all other warnings visible, including solver and integration warnings.
with_same_owners <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (identical(conditionMessage(w), "'ownerPost' and 'ownerPre' are the same")) {
      invokeRestart("muffleWarning")
    }
  })
}

fixture_fit <- function(constructor, args) {
  if (identical(args$ownerPre, args$ownerPost)) {
    with_same_owners(do.call(constructor, args))
  } else {
    do.call(constructor, args)
  }
}

fixture_ple <- function(...) {
  args <- list(
    prices = c(10, 12, 11, 9),
    shares = c(.25, .20, .18, .17),
    margins = c(.40, NA, .35, .25),
    ownerPre = c("A", "A", "B", "C"),
    ownerPost = c("A", "A", "B", "C"),
    coalitionPre = 1:3,
    insideSize = 1000
  )
  args[names(list(...))] <- list(...)
  fixture_fit(ple, args)
}

fixture_bertrand <- function(...) {
  ## Distinct single-product firms so that a coalition of products 1:2 is a
  ## genuine multi-firm coordination, not already-common ownership.
  args <- list(
    prices = c(10, 12, 11, 9),
    shares = c(.25, .20, .18, .17),
    margins = c(.40, .38, .35, .25),
    ownerPre = c("A", "B", "C", "D"),
    ownerPost = c("A", "B", "C", "D"),
    insideSize = 1000
  )
  args[names(list(...))] <- list(...)
  fixture_fit(antitrust::logit, args)
}

blp_market <- function(demographic = FALSE) {
  owners <- c("Bank1", "Bank2", "Bank3", "Fringe")
  slopes <- list(alphaMean = -5.767013, alpha = -5.767013, sigma = .5, sigmaNest = 1)
  if (demographic) {
    slopes <- c(slopes, list(nDemog = 1L, piDemog = .4, demogMean = .2,
                             demogCov = matrix(4, 1L, 1L)))
  }
  list(prices = c(.93, .88, 1.10, 1.02), shares = c(.35, .25, .25, .15),
       ownerPre = owners, ownerPost = owners, coalitionPre = 1:3, coalitionPost = 1:3,
       insideSize = 1000, slopes = slopes)
}

fixture_ple_blp <- function(...) {
  args <- blp_market()
  args$integration <- "gauss-hermite"
  args[names(list(...))] <- list(...)
  fixture_fit(ple.blp, args)
}
