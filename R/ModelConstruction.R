role_spec <- function(game, demand = "logit", conduct = "bertrand") {
  check <- function(x, choices, field) {
    if (!is.character(x) || length(x) != 1L || !x %in% choices)
      stop(field, " must be one of ", paste(choices, collapse = ", "))
  }
  check(game, c("stackelberg", "core_fringe"), "game")
  check(demand, c("logit", "ces"), "demand")
  check(conduct, c("bertrand", "cournot"), "conduct")
  structure(list(game = game, demand = demand, conduct = conduct),
            class = "coordination_role_spec")
}

calibrate_model.coordination_role_spec <- function(spec, ...) {
  spec <- role_spec(spec$game, spec$demand, spec$conduct)
  construct <- switch(spec$game, stackelberg = stackelberg, core_fringe = core_fringe)
  scenario <- c("ownerPost", "leadersPost", "corePost", "mcDelta", "subset",
                "revenueRetentionPost")
  allowed <- setdiff(names(formals(construct)), c(scenario, "...", "demand", "conduct"))
  bad <- setdiff(...names(), allowed)
  if (length(bad))
    stop("Unsupported baseline inputs: ", paste(bad, collapse = ", "),
         ". Simulate scenario changes after calibration.")
  construct(demand = spec$demand, conduct = spec$conduct, ...)
}

specify_model.coordination_role_spec <- function(spec, ...) {
  stop("Role games require baseline observations. Use calibrate_model() with optional alpha or gamma.")
}

# Both role games require full firm ownership. Partial-control matrices
# cannot identify the set of decision makers in either game.
.coord_stop_matrix <- function(x, name) {
  if (is.matrix(x) || is.array(x)) {
    stop("'", name, "' matrix controls are unsupported; supply a named list of scalar controls")
  }
}

.coord_ids <- function(x, name, n = NULL) {
  if (is.null(x)) return(character())
  if (is.matrix(x) || is.array(x)) {
    stop("'", name, "' must be a firm-ID vector; partial-control matrices are unsupported")
  }
  if (!is.atomic(x) || is.list(x) || (length(x) && anyNA(x))) {
    stop("'", name, "' must be a non-missing firm-ID vector")
  }
  if (!is.null(n) && length(x) != n) stop("'", name, "' must have length ", n)
  as.character(x)
}

.coord_owner_matrix <- function(ids) {
  out <- outer(ids, ids, FUN = "==") * 1
  dimnames(out) <- list(ids, ids)
  out
}

.coord_role_validity <- function(object, pre, post, role) {
  n <- length(object@shares)
  if (length(object@conduct) != 1L || !object@conduct %in% c("bertrand", "cournot"))
    return("'conduct' must be 'bertrand' or 'cournot'")
  if (length(object@firmOwnerPre) != n || length(object@firmOwnerPost) != n)
    return("'firmOwnerPre' and 'firmOwnerPost' must have one ID per product")
  if (anyNA(object@firmOwnerPre) || anyNA(object@firmOwnerPost) ||
      any(!nzchar(object@firmOwnerPre)) || any(!nzchar(object@firmOwnerPost)))
    return("firm ownership IDs must be non-missing and non-empty")
  if (any(!pre %in% object@firmOwnerPre) || any(!post %in% object@firmOwnerPost))
    return(paste(role, "IDs must occur in the corresponding ownership vector"))
  TRUE
}
