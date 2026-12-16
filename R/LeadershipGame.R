# All calculations use payoffs per potential customer. Each response changes
# only the responding products. Inactive products have zero probability.
ple_owners <- function(x) {
  if (!is.matrix(x)) {
    if (anyNA(x)) stop("Missing owner identifier")
    return(as.character(x))
  }
  id <- apply(x, 1, which.max)
  if (!all(x == outer(id, id, "=="))) stop("Price leadership requires exclusive firm ownership")
  as.character(id)
}

ple_indices <- function(coalition, n) {
  if (!is.numeric(coalition) || !length(coalition) || anyDuplicated(coalition) ||
      !all(coalition %in% seq_len(n))) stop("Invalid coalition product indices")
  as.integer(coalition)
}

ple_logit <- function(quality, alpha, outside) {
  function(p, active) {
    u <- quality[active] + alpha * p[active]
    shift <- max(if (outside) 0 else -Inf, u)
    w <- exp(u - shift)
    s <- w / (sum(w) + if (outside) exp(-shift) else 0)
    list(share = s, J = alpha * (diag(s, length(s)) - tcrossprod(s)))
  }
}

ple_market <- function(demand, costs, owner, coalition, leader, active, direction, start) {
  coalition <- intersect(ple_indices(coalition, length(start)), which(active))
  firms <- unique(owner[coalition])
  if (!length(firms) || !all(which(active & owner %in% firms) %in% coalition))
    stop("The PLE coalition must include all active products of its member firms")
  if (length(leader) != 1L || !leader %in% firms) stop("leader must identify an active coalition firm")
  active_products <- which(active)
  portfolios <- lapply(firms, function(f) which(active & owner == f))
  names(portfolios) <- firms
  list(demand = demand, costs = costs, owner = owner, coalition = coalition,
       products = active_products, fringe = setdiff(active_products, coalition),
       portfolios = portfolios, leaderProducts = portfolios[[match(leader, firms)]],
       firms = firms, leader = as.character(leader), active = active,
       direction = direction, start = start)
}

ple_portfolio <- function(g, indices) {
  list(positions = match(indices, g$products),
       owned = outer(g$owner[indices], g$owner[indices], "=="))
}

ple_markup <- function(g, p, indices, portfolio = ple_portfolio(g, indices)) {
  d <- g$demand(p, g$active)
  j <- portfolio$positions
  drop(solve(portfolio$owned * t(d$J[j, j, drop = FALSE]), -d$share[j]))
}

ple_response <- function(g, prices, indices) {
  if (!length(indices)) return(prices)
  portfolio <- ple_portfolio(g, indices)
  residual <- function(x) {
    prices[indices] <- x
    x - g$costs[indices] - ple_markup(g, prices, indices, portfolio)
  }
  start <- prices[indices]
  scale <- pmax(abs(start), abs(ple_markup(g, prices, indices, portfolio)), .Machine$double.eps)
  residual_scaled <- function(z) residual(z * scale) / scale
  control <- list(ftol = 1e-11)
  if (length(g$control)) control <- utils::modifyList(control, g$control)
  fit <- nleqslv::nleqslv(start / scale, residual_scaled, control = control)
  if (any(!is.finite(fit$fvec)) || max(abs(fit$fvec)) > 1e-8)
    stop("Price response failed to satisfy the portfolio first-order conditions")
  prices[indices] <- fit$x * scale
  # In a mixed Logit a stationary price can be dominated by selling only
  # to less price-sensitive customers. Probe utility-based markup scales
  # for both an individual price and a joint portfolio move.
  if (!is.null(g$probeScales)) {
    for (j in split(indices, g$owner[indices])) {
      profit <- function(p) sum(ple_profits(g, p)[j])
      atRoot <- profit(prices)
      for (k in c(list(j), if (length(j) > 1) as.list(j))) {
        for (step in g$probeScales) {
          trial <- prices
          trial[k] <- g$costs[k] + g$direction * step
          if (profit(trial) > atRoot + 1e-8 * max(abs(atRoot), .Machine$double.eps))
            stop("BLP price response is dominated by a feasible portfolio deviation")
        }
      }
    }
  }
  if (isTRUE(g$checkMax)) {
    for (j in split(indices, g$owner[indices])) {
      fn <- function(x) sum(ple_profits(g, replace(prices, j, x))[j])
      H <- stats::optimHess(prices[j], fn)
      if (max(eigen(H, symmetric = TRUE, only.values = TRUE)$values) > 1e-8)
        stop("Response is not a local portfolio profit maximum")
    }
  }
  prices
}

ple_profits <- function(g, prices) {
  q <- numeric(length(prices))
  q[g$active] <- if (is.null(g$shares)) g$demand(prices, g$active)$share else g$shares(prices, g$active)
  q[g$active] <- q[g$active] * g$direction * (prices[g$active] - g$costs[g$active])
  q
}

ple_timing <- function(delta, firms) {
  if (length(delta) == 1L && is.null(names(delta))) return(setNames(rep(delta, length(firms)), firms))
  if (is.null(names(delta)) || anyDuplicated(names(delta)) || !all(firms %in% names(delta)))
    stop("Supply a common timingParam or named discount factors covering the coalition firms in each state")
  delta[firms]
}

# Only punishment and timing are fixed throughout a supermarkup search.
# The evaluator is local to this market and is rebuilt for full diagnostics.
ple_evaluator <- function(g, b, delta) {
  delta <- ple_timing(delta, g$firms)
  discount <- delta / (1 - delta)
  punish <- ple_profits(g, b)
  punishment <- vapply(g$portfolios, function(j) sum(punish[j]), numeric(1))
  function(m) {
    p <- b
    p[g$coalition] <- b[g$coalition] + g$direction * m
    p <- ple_response(g, p, g$fringe)
    profit <- ple_profits(g, p)
    pay <- t(vapply(g$portfolios, function(j) {
      deviation <- ple_response(g, p, j)
      c(Coord = sum(profit[j]), Defect = sum(ple_profits(g, deviation)[j]))
    }, numeric(2)))
    pay <- cbind(pay, Punish = punishment)
    gain <- pay[, "Defect"] - pay[, "Coord"]
    future <- pay[, "Coord"] - pay[, "Punish"]
    slack <- -gain + discount * future
    denom <- gain + future
    threshold <- ifelse(denom > 0 & m > 0, gain / denom, NA_real_)
    list(prices = p, bertrand = b, supermarkup = m, timingParam = delta,
         payoffs = pay, critical = setNames(threshold, g$firms),
         slackValues = setNames(slack, g$firms))
  }
}

ple_solution <- function(g, delta, observed = NULL) {
  b <- ple_response(g, g$start, g$products)
  evaluate <- ple_evaluator(g, b, delta)
  if (!is.null(observed)) return(evaluate(observed))
  if (anyNA(ple_timing(delta, g$firms))) stop("A counterfactual PLE requires discount factors")
  if (any(delta < 0 | delta >= 1)) stop("Discount factors must lie in [0, 1)")
  # Work in units of the ordinary markup. Bracket the leader's interior
  # optimum; fail explicitly if the market supplies no finite maximizer.
  scale <- max(abs(b[g$coalition] - g$costs[g$coalition]))
  leaderProfit <- function(x) {
    p <- b
    p[g$coalition] <- p[g$coalition] + g$direction * x * scale
    p <- ple_response(g, p, g$fringe)
    sum(ple_profits(g, p)[g$leaderProducts])
  }
  upper <- 1
  while (leaderProfit(upper * 2) >= leaderProfit(upper)) {
    upper <- upper * 2
    if (upper > 1024) stop("Could not bracket a finite leader optimum")
  }
  best <- stats::optimize(leaderProfit, c(0, 2 * upper), maximum = TRUE, tol = 1e-9)$maximum
  if (leaderProfit(0) >= leaderProfit(best)) best <- 0
  optimum <- evaluate(best * scale)
  optimum$unconstrained <- best * scale
  if (best == 0 || all(optimum$slackValues >= 0)) return(optimum)
  # Under the single-peaked leader objective and connected sustainable
  # interval from zero, its right endpoint maximizes leader profit.
  gap <- function(x) min(evaluate(x * scale)$slackValues)
  lower <- best / 2
  while (lower > 1e-7 && gap(lower) <= 0) lower <- lower / 2
  root <- if (gap(lower) > 0) stats::uniroot(gap, c(lower, best), tol = 1e-10)$root else 0
  ans <- evaluate(root * scale)
  ans$unconstrained <- best * scale
  ans
}

#' Solve a Logit price leadership game from known demand and costs
#'
#' @param quality Product utilities at zero price. The outside utility is zero.
#' @param alpha Negative marginal utility of price.
#' @param costs Constant marginal costs in currency per unit.
#' @param owner One firm identifier per product.
#' @param coalition Product indices covering all products of each participating firm.
#' @param leader Identifier of the firm choosing the common supermarkup.
#' @param timingParam Common discount factor or vector named by firm.
#' @return A \code{LeadershipSolution} list with leadership and Bertrand prices, the constrained and
#' unconstrained level supermarkups, and firm-level one-period payoffs,
#' critical discount factors and discounted slack per potential customer.
#' @details Firms have exclusive ownership. The scalar search assumes a
#' single-peaked leader profit and a connected feasible interval containing zero.
#' @references Mansley et al. (2023), A Price Leadership Model for Merger
#' Analysis. \doi{10.1016/j.ijindorg.2023.102975}.
#' @examples
#' ple_equilibrium(c(3, 3, 1), -1.5, c(0, 0, 1.25),
#'                 1:3, 1:3, leader = 1, timingParam = .4)$supermarkup
#' @export
ple_equilibrium <- function(quality, alpha, costs, owner, coalition, leader, timingParam) {
  if (length(alpha) != 1L || !is.finite(alpha) || alpha >= 0 ||
      !length(costs) || length(quality) != length(costs) ||
      any(!is.finite(c(costs, quality))) || length(owner) != length(costs))
    stop("Supply finite Logit primitives, a negative price coefficient and one owner per product")
  g <- ple_market(ple_logit(quality, alpha, TRUE), costs, ple_owners(owner),
                  coalition, leader, rep(TRUE, length(costs)), 1, costs - 1 / alpha)
  structure(ple_solution(g, timingParam), class = c("LeadershipSolution", "list"),
            primitives = list(quality = quality, alpha = alpha, costs = costs,
                              owner = owner, coalition = coalition, leader = leader))
}

ple_object_market <- function(object, pre) {
  spec <- object@leadership
  demand <- if (methods::is(object, "PriceLeadershipBLP")) {
    function(p, active) {
      object@pricePost <- p
      object@subset <- active
      list(share = unname(calcShares(object, FALSE)[active]),
           J = antitrust::elast(object, FALSE, partial = TRUE)[active, active, drop = FALSE])
    }
  } else {
    alpha <- object@slopes$alpha
    ple_logit(object@slopes$meanval - alpha * object@priceOutside, alpha, is.na(object@normIndex))
  }
  g <- if (pre) {
    ple_market(demand, object@mcPre, spec$ownerPre, spec$coalitionPre, spec$leader,
               rep(TRUE, length(object@prices)), if (object@output) 1 else -1, object@priceStart)
  } else {
    ple_market(demand, object@mcPost, spec$ownerPost, spec$coalitionPost, spec$leaderPost,
               object@subset, if (object@output) 1 else -1, object@priceStart)
  }
  if (methods::is(object, "PriceLeadershipBLP")) {
    g$shares <- function(p, active) {
      object@pricePost <- p
      object@subset <- active
      unname(calcShares(object, FALSE)[active])
    }
    a <- object@slopes$alphas[object@slopes$drawWeights > 0] * g$direction
    if (any(a >= 0)) stop("All positive-weight BLP draws must have correctly signed price sensitivity")
    if (diff(range(a)) > 0)
      g$probeScales <- as.numeric(outer(range(1 / abs(a)), c(.5, 1, 2, 4)))
  }
  g$control <- spec$control
  g$checkMax <- spec$checkMax
  g
}

ple_inside_share <- function(shares, normIndex) {
  if (!is.numeric(shares) || !length(shares) || any(!is.finite(shares) | shares <= 0))
    stop("Supply positive finite product shares")
  total <- sum(shares)
  if (length(normIndex) != 1L || (!is.na(normIndex) && !normIndex %in% seq_along(shares)))
    stop("normIndex must be NA or an inside product index")
  if (is.na(normIndex)) {
    if (total >= 1) stop("Outside-good normalization requires shares summing to less than one")
    return(total)
  }
  if (abs(total - 1) > 8 * .Machine$double.eps)
    stop("Inside-product normalization requires shares summing to one")
  1
}

ple_calibrate <- function(object) {
  spec <- object@leadership
  object@margins <- spec$observedMargins
  p <- object@prices
  s <- object@shares
  j <- spec$coalitionPre
  fringe <- setdiff(seq_along(p), j)
  sign <- if (object@output) 1 else -1
  if (methods::is(object, "PriceLeadershipBLP")) {
    supplied <- object@slopes$meanval
    if (!is.null(supplied) && (!is.numeric(supplied) || length(supplied) != length(s) ||
                              any(!is.finite(supplied))))
      stop("Supply one finite meanval per product or omit meanval for share inversion")
    if (!is.na(object@normIndex) && !is.null(object@slopes$sigmaNest) && object@slopes$sigmaNest != 1)
      stop("Nested BLP leadership requires a positive outside share")
    object <- withCallingHandlers(calcMeanval(object), warning = function(w) {
      if (startsWith(conditionMessage(w), "BLP contraction mapping did not converge"))
        stop(conditionMessage(w), call. = FALSE)
    })
    if (!is.na(object@normIndex))
      object@slopes$meanval <- object@slopes$meanval - object@slopes$meanval[object@normIndex]
  } else {
    # A multi-product fringe firm's total share enters each own-price FOC.
    i <- intersect(fringe, which(is.finite(object@margins)))
    total <- drop(object@ownerPre %*% s)
    x <- 1 / (p[i] * (1 - total[i]))
    alpha <- -sign * sum(x^2) / sum(x * object@margins[i])
    if (!is.finite(alpha) || alpha * sign >= 0) stop("Fringe margins do not identify a correctly signed price coefficient")
    k <- object@normIndex
    base <- if (is.na(k)) log1p(-sum(s)) - alpha * object@priceOutside else log(s[k]) - alpha * p[k]
    object@slopes <- list(alpha = alpha, meanval = log(s) - alpha * p - base)
  }
  object@mktSize <- object@insideSize / sum(s)
  g <- ple_object_market(object, TRUE)
  implied <- if (is.null(g$shares)) g$demand(p, g$active)$share else g$shares(p, g$active)
  if (any(!is.finite(implied) | implied <= 0) || max(abs(log(implied) - log(s))) > 1e-8)
    stop("Demand parameters must reproduce observed shares at observed prices; check meanval and integration inputs")
  spec$impliedShares <- setNames(implied, object@labels)
  g$costs <- p - ple_markup(g, p, seq_along(p))
  inverse <- function(m) {
    b <- p
    b[j] <- p[j] - sign * m
    b <- ple_response(g, b, fringe)
    b - ple_markup(g, b, seq_along(p))
  }
  i <- intersect(j, which(is.finite(object@margins)))
  m <- 0
  if (length(i)) {
    target <- p[i] * (1 - sign * object@margins[i])
    loss <- function(m) sum(((inverse(m)[i] - target) / p[i])^2)
    scale <- max(abs(p[i] - g$costs[i]))
    upper <- scale
    while (loss(upper) < loss(upper / 2)) {
      upper <- upper * 2
      if (upper > scale * 1024) stop("Could not bracket the calibrated supermarkup")
    }
    opt <- stats::optimize(loss, c(0, upper), tol = scale * 1e-10)
    if (opt$objective < loss(0) && opt$minimum > scale * 1e-9) m <- opt$minimum
  }
  g$costs <- object@mcPre <- inverse(m)
  object@mcPost <- object@mcPre * (1 + object@mcDelta)
  spec$marginResidual <- sign * (p - object@mcPre) / p - object@margins
  spec$markupSource <- if (length(i)) "coalition margins" else "assumed zero (no coalition margin)"
  delta <- spec$inputTiming
  pre <- ple_solution(g, delta, observed = m)
  # A common factor can be inferred at an observed, strictly constrained
  # interior markup. At the leader optimum the thresholds give bounds only.
  spec$timingSource <- if (all(is.na(delta))) "unidentified" else "supplied"
  spec$status <- if (m == 0) "zero-markup boundary" else "observed markup with supplied timing"
  if (all(is.na(delta)) && m > 0) {
    free <- ple_solution(g, 0.999999)
    spec$status <- if (m > free$unconstrained * (1 + 1e-6)) "observed markup exceeds leader optimum" else "timing bounds"
    bound <- max(pre$critical)
    if (is.finite(bound) && bound >= 0 && bound < 1 &&
        m < free$unconstrained * (1 - 1e-6)) {
      spec$status <- "binding common timing"
      delta <- bound
      pre <- ple_solution(g, delta, observed = m)
      spec$timingSource <- "calibrated assuming a common binding discount factor"
    }
  }
  postgame <- ple_object_market(object, FALSE)
  same <- identical(g$owner, postgame$owner) && identical(g$coalition, postgame$coalition) &&
    identical(g$leader, postgame$leader) && all(object@subset) && all(object@mcDelta == 0)
  post <- if (same && all(is.na(delta))) pre else ple_solution(postgame, delta)
  spec$pre <- pre
  spec$post <- post
  if (all(is.na(object@margins))) object@margins <- sign * (p - object@mcPre) / p
  object@leadership <- spec
  object@timingParam <- delta
  object@slackValues <- pre$slackValues
  binding <- names(pre$critical)[is.finite(pre$critical) & is.finite(pre$timingParam) &
                                   abs(pre$critical - pre$timingParam) < 1e-7]
  object@bindingFirm <- if (length(binding)) match(binding[1], spec$ownerPre) else NA_integer_
  object@supermarkupPre <- m
  object@supermarkupPost <- post$supermarkup
  object@pricePre <- setNames(pre$prices, object@labels)
  object@pricePost <- setNames(replace(post$prices, !object@subset, NA_real_), object@labels)
  object
}

ple_init <- function(object, leader, leaderPost, control, checkMax) {
  pre <- ple_owners(object@ownerPre)
  post <- ple_owners(object@ownerPost)
  if (is.null(leader)) leader <- pre[object@coalitionPre[1]]
  if (is.null(leaderPost)) {
    heirs <- unique(post[pre == leader & object@subset])
    if (length(heirs) != 1L) stop("Specify leaderPost for a changed leader portfolio")
    leaderPost <- heirs
  }
  object@leadership <- list(control = control, checkMax = checkMax, observedMargins = object@margins,
                            inputTiming = object@timingParam, ownerPre = pre, ownerPost = post, coalitionPre = object@coalitionPre,
                            coalitionPost = object@coalitionPost, leader = leader, leaderPost = leaderPost)
  object@ownerPre <- outer(pre, pre, "==") * 1
  object@ownerPost <- outer(post, post, "==") * 1
  object@coalitionPre <- ple_control(object, TRUE, TRUE)
  object@coalitionPost <- ple_control(object, FALSE, TRUE)
  calcSlopes(object)
}

ple_control <- function(object, preMerger = TRUE, control = FALSE, exclude = NULL) {
  spec <- object@leadership
  owner <- if (preMerger) object@ownerPre else object@ownerPost
  if (control) {
    j <- if (preMerger) spec$coalitionPre else spec$coalitionPost
    if (!is.null(exclude)) {
      if (!is.logical(exclude) || length(exclude) != nrow(owner) || anyNA(exclude))
        stop("exclude must be a logical vector with one entry per product")
      j <- setdiff(j, which(exclude))
    }
    owner[j, j] <- 1
  }
  owner
}
