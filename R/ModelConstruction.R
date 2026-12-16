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
