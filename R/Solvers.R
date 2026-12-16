# Numerical routines work in the coordinates chosen by each model. Check
# residuals separately because a small solver step can mask a large FOC.
.coord_small <- function(r, tol) {
  length(r) > 0L && all(is.finite(r)) && max(abs(r)) <= tol
}

.coord_check_root <- function(x, residual, tol, message) {
  if (!length(x) || any(!is.finite(x)) || !.coord_small(residual, tol)) stop(message)
  x
}

.coord_broyden <- function(start, fn, control) {
  tryCatch(nleqslv::nleqslv(start, fn, method = "Broyden", control = control),
           error = function(e) NULL)
}

.coord_bb <- function(start, fn, control, require_convergence = TRUE) {
  control <- control[setdiff(names(control), c("price_domain", "implicitCheck"))]
  fit <- tryCatch(BB::BBsolve(start, fn, quiet = TRUE, control = control),
                  error = function(e) NULL)
  if (!require_convergence || isTRUE(fit$convergence == 0)) fit$par
}

.coord_solve_root <- function(start, fn, control, message, fallback = NULL,
                              accept = function(fit) fit$termcd <= 2) {
  fit <- .coord_broyden(start, fn, control)
  if (!is.null(fit) && all(is.finite(fit$x)) && isTRUE(accept(fit))) return(fit$x)
  if (!is.null(fallback)) {
    x <- fallback()
    if (length(x) == length(start) && all(is.finite(x))) return(x)
  }
  stop(message)
}

.coord_refine_root <- function(x, fn, iterations, tol = 1e-12) {
  for (i in seq_len(iterations)) {
    r <- fn(x)
    if (any(!is.finite(r)) || .coord_small(r, tol)) break
    step <- tryCatch(solve(numDeriv::jacobian(fn, x), -r), error = function(e) NULL)
    if (is.null(step) || any(!is.finite(step))) break
    loss <- sum(r^2)
    # A candidate outside the demand domain may become valid after halving.
    for (scale in 2^-(0:7)) {
      trial <- x + scale * step
      next_r <- tryCatch(fn(trial), error = function(e) NULL)
      if (length(next_r) == length(r) && all(is.finite(next_r)) && sum(next_r^2) <= loss) {
        x <- trial
        break
      }
      if (scale == 1 / 128) return(x)
    }
  }
  x
}

.coord_price_root <- function(initial, foc, control, bb_control, model,
                              transform, iterations = 8L, tolerance = 2e-9) {
  z <- .coord_solve_root(initial, foc, control, paste(model, "price equilibrium solver failed"),
                         fallback = function() .coord_bb(initial, foc, bb_control))
  z <- .coord_refine_root(z, foc, iterations)
  .coord_check_root(transform(z), foc(z), tolerance,
                    paste(model, "price equilibrium residual exceeds tolerance"))
}
