test_that("core-fringe endpoints match firm equations and antitrust games", {
  p <- c(2, 2.2, 2.4, 2.6)
  s <- c(.20, .15, .10, .08)
  owner <- c("A", "A", "B", "C")
  firm_share <- c(A = .35, B = .10, C = .08)
  product_firm_share <- unname(firm_share[owner])
  s0 <- 1 - sum(s)
  alpha <- 2.5
  gamma <- 2.3
  h <- gamma - 1
  H <- 1 + h * s0

  check_endpoint <- function(conduct, demand, core, expected, reference, cost_tol) {
    args <- list(prices = p, shares = s, ownerPre = owner, insideSize = 100)
    if (demand == "ces") args$priceOutside <- 2
    params <- if (demand == "ces") list(gamma = gamma) else list(alpha = alpha)
    fit <- do.call(core_fringe, c(args, params, list(
      margins = rep(NA_real_, 4), corePre = core, conduct = conduct, demand = demand
    )))
    label <- paste(demand, conduct, if (length(core)) "all core" else "all fringe")
    expect_equal(unname(calcMargins(fit)), expected, tolerance = 1e-10, info = label)

    # Calibrate the corresponding antitrust game from the implied margins.
    args$margins <- fit@diagnostics$impliedMargins
    args$ownerPost <- owner
    ordinary <- with_same_owners(do.call(reference, args))
    expect_equal(unname(fit@mcPre), unname(ordinary@mcPre), tolerance = cost_tol, info = label)
    expect_equal(unname(fit@pricePre), unname(ordinary@pricePre), tolerance = 1e-8, info = label)
  }

  for (conduct in c("bertrand", "cournot")) {
    check_endpoint(conduct, "logit", character(), 1 / (alpha * p),
                   antitrust::moncom.logit, 1e-10)
    check_endpoint(conduct, "ces", character(), rep(1 / gamma, 4),
                   antitrust::moncom.ces, 1e-10)
  }

  check_endpoint("bertrand", "logit", unique(owner),
                 1 / ((1 - product_firm_share) * alpha * p), antitrust::logit, 1e-5)
  check_endpoint("cournot", "logit", unique(owner),
                 (1 + product_firm_share / s0) / (alpha * p), antitrust::logit.cournot, 1e-5)
  check_endpoint("bertrand", "ces", unique(owner),
                 1 / (gamma - h * product_firm_share), antitrust::ces, 2e-5)
  check_endpoint("cournot", "ces", unique(owner),
                 1 / gamma + h * product_firm_share / (gamma * H), antitrust::ces.cournot, 2e-5)
})
