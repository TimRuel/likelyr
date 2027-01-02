# experiment.R
#
# The experiment object: the complete record of the researcher's choices (model, estimand, ω distribution,
# numerical settings), plus what is derived from them once at construction (θ̂, ψ̂, the ψ lattice) and any results
# filed into it with record(). Also update(), which changes a choice and clears stale results.
#
# Layer:  definition
# Design: DESIGN-DECISIONS.md §5 (and §2 for π)
#
# Rules this file keeps:
#   - Defaults are resolved here, at construction, never inside an operation. The printed experiment shows every
#     choice in force, with defaults marked.
#   - The experiment is immutable: functions return a modified copy, never change it in place.
#   - A recorded result always matches the experiment that holds it: record() checks that it belongs, and update()
#     clears every result a change makes stale.
#   - Every check fails loudly, naming the check and the value that failed it.

# Constructor --------------------------------------------------------------

#' Set up an experiment
#'
#' Collects every choice that defines an integrated-likelihood analysis (the model with its data, the parameter of
#' interest, the distribution of \eqn{\omega}, and the numerical settings), checks them, and computes what follows
#' from them once: the MLE \eqn{\hat\theta}, \eqn{\hat\psi = \psi(\hat\theta)}, and the spacing of the \eqn{\psi}
#' grid (a lattice \eqn{\hat\psi \pm k \cdot} step; how far it reaches is decided when the likelihoods are
#' computed).
#' Profile and integrated likelihoods are then computed from it with `profile(L(ex))` and `integrate(L(ex))`.
#'
#' @param model A model object with data, e.g. `multinomial(counts = y)`. **Defines the estimand.**
#' @param estimand The parameter of interest, from [estimand()]. **Defines the estimand.**
#' @param omega_dist The distribution of \eqn{\omega} on the level set, e.g.
#'   `level_set_conditioned(dirichlet(1))`. If `NULL`, the model's default is used and marked as the default;
#'   a model without a default is an error. **Defines the estimand.**
#' @param control Numerical settings from [likelyr_control()]. If `NULL`, the package defaults. *Numerics only.*
#'
#' @return An object of class `likelyr_experiment`: the four choices (with defaults resolved), `theta_hat`,
#'   `psi_hat`, the range of psi, the grid `lattice` (anchor and step), empty result slots for the profile and
#'   integrated likelihoods, and the call.
#'
#' @seealso [L()], [record()], [update.likelyr_experiment()]
#' @export
experiment <- function(model, estimand, omega_dist = NULL, control = NULL) {
  # 1. Check the pieces are the right kind of object, and still valid.
  # Each constructor already validated its piece, but a list can be edited after construction (e.g.
  # model$data <- ...), so the validators run again here. They're cheap, and the experiment is the record: it
  # should never hold an invalid piece.

  # 1a. The model.
  if (missing(model)) {
    stop("`model` is required, e.g. experiment(model = multinomial(counts = y), ...).", call. = FALSE)
  }
  validate_model(model)

  # 1b. The estimand.
  if (missing(estimand)) {
    stop(
      "`estimand` is required, e.g. experiment(model, estimand = estimand(psi, name = \"entropy\")).",
      call. = FALSE
    )
  }
  validate_estimand(estimand)

  # 2. Resolve the ω distribution.
  # ESTIMAND: this choice defines π.
  # The default comes from the model's default_omega_dist() METHOD (not a field), and is recorded as a default so
  # the printout can say so. A model without one (e.g. model_def(), later) returns NULL.
  omega_dist_is_default <- is.null(omega_dist)
  if (omega_dist_is_default) {
    omega_dist <- default_omega_dist(model)
    if (is.null(omega_dist)) {
      stop(
        "this model (", class(model)[1], ") has no default distribution of omega: supply `omega_dist`, e.g. ",
        "omega_dist = level_set_conditioned(dirichlet(1)).",
        call. = FALSE
      )
    }
  }
  validate_omega_dist(omega_dist)
  # check_omega_dist() RETURNS the distribution with its parameters resolved to this model (e.g. alpha recycled to
  # length J); keep that version, not the unresolved one.
  omega_dist <- check_omega_dist(omega_dist, model)

  # 3. Resolve control. A supplied control is validated too (it may have been edited).
  if (is.null(control)) {
    control <- likelyr_control()
  }
  validate_control(control)

  # 4. Point estimates.
  theta_hat <- theta_hat(model)
  psi_hat <- psi_value(estimand, theta_hat)

  # 5. Check the estimand against this model, with the tolerances from control: finite, deterministic, edges,
  # gradient agreement, ψ̂ not a critical value, its stated range holds, and a declared shape spot-checked.
  # The range is resolved against the model first (it may be a function of the model, e.g. of J).
  psi_bounds <- resolve_psi_range(estimand[["range"]], model)
  check_estimand(
    estimand, model, theta_hat,
    bounds = psi_bounds,
    critical_tol = control[["critical_tol"]],
    grad_tol = control[["grad_tol"]],
    shape_pairs = control[["shape_pairs"]]
  )

  # 6. The grid lattice, psi_hat ± k·step (DESIGN-DECISIONS.md §4).
  # psi_hat must lie strictly inside the range of psi: the lattice is anchored there, and at an endpoint (e.g. entropy
  # 0, all counts in one category) the level set is on the edge of the parameter space, which the solver can't reach.
  if (!in_psi_range(psi_hat, list(bounds = psi_bounds[["bounds"]], closed = c(FALSE, FALSE)))) {
    stop(
      "the estimate of estimand \"", estimand[["name"]], "\", psi_hat = ", format(psi_hat, digits = 6), ", is at an ",
      "endpoint of its range ", format_psi_range(psi_bounds), ". The likelihoods can't be computed there (the ",
      "level set lies on the edge of the parameter space).",
      call. = FALSE
    )
  }
  # The step: from control, or derived from the profile's curvature at psi_hat (two to four branch solves).
  lattice <- if (is.null(control[["grid_step"]])) {
    derived <- derive_grid_step(model, estimand, theta_hat, psi_hat, psi_bounds, control)
    list(anchor = psi_hat, step = derived$step, se = derived$se, step_source = "derived")
  } else {
    list(anchor = psi_hat, step = control[["grid_step"]], se = NA_real_, step_source = "user")
  }

  # 7. Build and return, with empty result slots and the call (for the record).
  new_experiment(
    model = model,
    estimand = estimand,
    omega_dist = omega_dist,
    omega_dist_is_default = omega_dist_is_default,
    control = control,
    theta_hat = theta_hat,
    psi_hat = psi_hat,
    psi_bounds = psi_bounds,
    lattice = lattice,
    call = match.call()
  )
}

# Builder ------------------------------------------------------------------

#' Low-level experiment builder
#'
#' Assembles the object from already-checked parts. No checking happens here; experiment() does it.
#'
#' @param model,estimand,omega_dist,control The resolved choices.
#' @param omega_dist_is_default `TRUE` if `omega_dist` was filled in from the model's default.
#' @param theta_hat,psi_hat The point estimates.
#' @param psi_bounds The range of psi resolved against the model (bounds and endpoint flags).
#' @param lattice The ψ grid lattice: `anchor` (psi_hat), `step`, `se` (when derived), `step_source`.
#' @param call The call that created the experiment.
#' @return An object of class `likelyr_experiment`, with `results = list(profile = NULL, integrated = NULL)`.
#' @noRd
new_experiment <- function(model, estimand, omega_dist, omega_dist_is_default, control,
                           theta_hat, psi_hat, psi_bounds, lattice, call) {
  structure(
    list(
      model = model,
      estimand = estimand,
      omega_dist = omega_dist,
      omega_dist_is_default = omega_dist_is_default,
      control = control,
      theta_hat = theta_hat,
      psi_hat = psi_hat,
      psi_bounds = psi_bounds,
      lattice = lattice,
      results = list(profile = NULL, integrated = NULL),
      call = call
    ),
    class = "likelyr_experiment"
  )
}

# Validation ---------------------------------------------------------------

#' Check an experiment by itself
#'
#' For functions that receive an experiment built earlier (L(), and through it profile() and integrate()): the
#' object may have been edited after experiment() built it, loaded from an older saved version, or assembled by hand.
#' Re-runs every piece's validator, and checks the experiment's own fields are present and consistent. Cheap, and
#' run once per call at the boundary, never in an inner loop.
#'
#' The checks that need the model and estimand together (check_estimand(), the range checks, the step derivation)
#' aren't re-run: they evaluate psi many times, and experiment() already ran them on these exact pieces. If a piece was
#' edited, its own validator, or the consistency checks below, catch the common cases.
#'
#' Fails loudly: each failed check names the field.
#' @param ex A `likelyr_experiment`.
#' @return `ex`, invisibly.
#' @noRd
validate_experiment <- function(ex) {
  # 1. It's an experiment with every field new_experiment() sets.
  if (!is.list(ex) || !inherits(ex, "likelyr_experiment")) {
    stop("`ex` must be an experiment (from experiment()), not ", describe_value(ex), ".", call. = FALSE)
  }
  fields <- c(
    "model", "estimand", "omega_dist", "omega_dist_is_default", "control", "theta_hat", "psi_hat", "psi_bounds",
    "lattice", "results", "call"
  )
  missing_fields <- setdiff(fields, names(ex))
  if (length(missing_fields) > 0) {
    stop(
      "experiment is missing field(s): ", paste0("`", missing_fields, "`", collapse = ", "),
      ". It may come from an older version of likelyr; rebuild it with experiment().",
      call. = FALSE
    )
  }

  # 2. Each piece, by its own validator.
  validate_model(ex[["model"]])
  validate_estimand(ex[["estimand"]])
  validate_omega_dist(ex[["omega_dist"]])
  validate_control(ex[["control"]])

  # 3. The derived fields are consistent with the pieces. An edit to one without the other would make the experiment
  #    disagree with itself.
  check_flag(ex[["omega_dist_is_default"]], arg = "omega_dist_is_default")
  check_number(ex[["psi_hat"]], arg = "psi_hat")
  lattice <- ex[["lattice"]]
  if (!is.list(lattice) || !identical(lattice[["anchor"]], ex[["psi_hat"]])) {
    stop(
      "the experiment's grid lattice isn't anchored at its psi_hat (it was edited after construction). ",
      "Change choices with update(), which rebuilds the experiment.",
      call. = FALSE
    )
  }
  check_number(lattice[["step"]], arg = "lattice step", lower = 0, inclusive = FALSE)
  user_step <- ex[["control"]][["grid_step"]]
  if (!is.null(user_step) && !identical(lattice[["step"]], user_step)) {
    stop(
      "the experiment's grid step differs from its control settings' grid_step (it was edited after construction). ",
      "Change choices with update(ex, control = ...), which rebuilds the experiment.",
      call. = FALSE
    )
  }
  if (!identical(ex[["theta_hat"]], theta_hat(ex[["model"]]))) {
    stop(
      "the experiment's `theta_hat` doesn't match its model's data (it was edited after construction). ",
      "Change choices with update(ex, model = ...), which rebuilds the experiment.",
      call. = FALSE
    )
  }
  invisible(ex)
}

# Recording results ----------------------------------------------------------
#
# The result contract (profile.R and integrate.R must follow it): a result is a callable function of psi with
#   class   c("likelyr_profile_likelihood", "likelyr_result", "function")      for profile(L(ex))
#           c("likelyr_integrated_likelihood", "likelyr_result", "function")   for integrate(L(ex))
#   attr(result, "experiment")   the experiment it was computed from.

#' Which kind of result an object is, and which experiment fields it depends on
#'
#' A profile doesn't depend on the distribution of omega (it's the branch at omega = theta_hat), so it is compared
#' with an experiment, and kept by update(), regardless of omega_dist. An integrated likelihood depends on all of it.
#'
#' @param result A `likelyr_result`.
#' @return A list: `slot` ("profile" or "integrated") and `depends_on` (experiment field names).
#' @noRd
result_kind <- function(result) {
  common <- c("model", "estimand", "control", "lattice")
  if (inherits(result, "likelyr_profile_likelihood")) {
    list(slot = "profile", depends_on = common)
  } else if (inherits(result, "likelyr_integrated_likelihood")) {
    list(slot = "integrated", depends_on = c(common, "omega_dist"))
  } else {
    stop(
      "can only record results of profile(L(ex)) or integrate(L(ex)), not ", describe_value(result), ".",
      call. = FALSE
    )
  }
}

#' File results in an experiment
#'
#' Stores profile and/or integrated likelihoods in the experiment they were computed from, so the experiment
#' holds the full record. Optional: results can also be kept as separate objects.
#'
#' @param ex A `likelyr_experiment`.
#' @param ... Results from `profile(L(ex))` and/or `integrate(L(ex))`, in any combination.
#' @param replace If `FALSE` (default), recording a result of a kind the experiment already holds is an error.
#'
#' @return The experiment, with the results filed.
#'
#' @seealso [experiment()]
#' @export
record <- function(ex, ..., replace = FALSE) {
  # 1. Check ex is an experiment, and every result is a profile or integrated likelihood.
  if (!inherits(ex, "likelyr_experiment")) {
    stop("`ex` must be an experiment (from experiment()), not ", describe_value(ex), ".", call. = FALSE)
  }
  check_flag(replace, arg = "replace")
  results <- list(...)
  if (length(results) == 0) {
    stop("record() needs at least one result, e.g. record(ex, profile(L(ex))).", call. = FALSE)
  }
  kinds <- lapply(results, result_kind)
  slots <- vapply(kinds, `[[`, character(1), "slot")
  if (anyDuplicated(slots) > 0) {
    stop("record() got two results of the same kind (", slots[anyDuplicated(slots)], "); pass one of each.",
      call. = FALSE
    )
  }

  for (i in seq_along(results)) {
    result <- results[[i]]
    kind <- kinds[[i]]

    # 2. The result came from this experiment: every field it depends on is identical. A mismatch is an error naming
    #    the part that differs. This is what keeps results from being filed under the wrong experiment.
    source <- attr(result, "experiment")
    if (!inherits(source, "likelyr_experiment")) {
      stop("the ", kind$slot, " result has no experiment attached, so it can't be checked or recorded.",
        call. = FALSE
      )
    }
    differs <- kind$depends_on[!vapply(kind$depends_on, function(f) identical(source[[f]], ex[[f]]), logical(1))]
    if (length(differs) > 0) {
      stop(
        "this ", kind$slot, " result was computed from a different experiment: its ",
        paste0("`", differs, "`", collapse = ", "), " differ", if (length(differs) == 1) "s", " from `ex`'s. ",
        "Compute it from this experiment: ", if (kind$slot == "profile") "profile(L(ex))" else "integrate(L(ex))", ".",
        call. = FALSE
      )
    }

    # 3. Refuse to overwrite unless replace = TRUE.
    if (!is.null(ex$results[[kind$slot]]) && !replace) {
      stop(
        "`ex` already holds a ", kind$slot, " result. Use record(..., replace = TRUE) to replace it.",
        call. = FALSE
      )
    }

    # 4. File it (in the copy of ex this function works on; the caller's ex is untouched).
    ex$results[kind$slot] <- list(result)
  }
  ex
}

# Methods ------------------------------------------------------------------

#' Change a choice in an experiment
#'
#' Returns a copy of the experiment with some choices changed, re-running every check and clearing every recorded
#' result the change makes stale.
#'
#' @param object A `likelyr_experiment`.
#' @param ... Choices to change: `model`, `estimand`, `omega_dist`, `control`.
#'
#' @return A new `likelyr_experiment`.
#' @export
update.likelyr_experiment <- function(object, ...) {
  changes <- list(...)
  allowed <- c("model", "estimand", "omega_dist", "control")
  if (length(changes) == 0) {
    return(object)
  }
  if (is.null(names(changes)) || any(!nzchar(names(changes))) || any(!names(changes) %in% allowed)) {
    stop(
      "update() takes named choices to change: ", paste0("`", allowed, "`", collapse = ", "), ". Got: ",
      paste0("`", names(changes), "`", collapse = ", "), ".",
      call. = FALSE
    )
  }

  # 1. Rebuild through experiment(), so every check runs again. An omega_dist that was the model's default (and
  #    isn't being changed) is passed as NULL, so the new experiment uses the default again and records it as such.
  choices <- list(
    model = object$model,
    estimand = object$estimand,
    omega_dist = if (object$omega_dist_is_default) NULL else object$omega_dist,
    control = object$control
  )
  choices[names(changes)] <- changes
  new_ex <- do.call(experiment, choices)

  # 2. Carry over only results the change leaves valid (DESIGN-DECISIONS.md §5). Any named choice counts as changed,
  #    even if it happens to equal the old one (conservative: a result is never kept by mistake).
  #    - The profile doesn't depend on π: it survives a change to omega_dist alone.
  #    - The integrated likelihood depends on everything, so any change clears it.
  #    - Control changes clear both: they can't change the estimand, but a result must match the settings recorded
  #      next to it.
  if (identical(names(changes), "omega_dist")) {
    new_ex$results["profile"] <- list(object$results$profile)
  }
  new_ex
}

#' @export
print.likelyr_experiment <- function(x, ...) {
  # One fact per line, in plain words, in two groups: what is estimated (the choices that define the estimand) and
  # how it is computed (numerics only). Values are rounded for display; the full values stay in the object.
  # ASCII only ("Omega", not the Greek letter): non-ASCII strings in R code draw an R CMD check warning and can display
  # badly in some consoles.
  est <- x$estimand
  ctl <- x$control
  show <- function(v) format(v, digits = 4)
  bounds <- x$psi_bounds
  range <- paste0(
    if (bounds$closed[1]) "[" else "(", show(bounds$bounds[1]), ", ", show(bounds$bounds[2]),
    if (bounds$closed[2]) "]" else ")"
  )
  lattice <- x$lattice
  grid <- paste0(
    "psi_hat +/- k * ", show(lattice$step),
    if (identical(lattice$step_source, "derived")) paste0(" (from the profile's curvature; SE ", show(lattice$se), ")") else ""
  )
  status <- function(result) if (is.null(result)) "not computed" else "recorded"
  cat(
    "Experiment\n",
    "  What is estimated\n",
    "    Model:       ", format(x$model), "\n",
    "    Estimand:    ", est$name, "\n",
    "    Range:       ", range, "\n",
    "    Estimate:    ", show(x$psi_hat), " (maximum likelihood)\n",
    "    Omega:       ", format(x$omega_dist$base), ", conditioned on ", est$name, " = ", show(x$psi_hat),
    if (x$omega_dist_is_default) "  (model default)" else "", "\n",
    "  How it is computed\n",
    "    Grid:        ", grid, "\n",
    "    Draws:       ", ctl$draws, " (seed ", ctl$seed, if (ctl$seed_chosen) ", chosen automatically" else "", ")\n",
    "    Solver:      tolerance ", format(ctl$tol), ", at most ", ctl$max_eval, " evaluations\n",
    "  Results\n",
    "    Profile:     ", status(x$results$profile), "\n",
    "    Integrated:  ", status(x$results$integrated), "\n",
    sep = ""
  )
  invisible(x)
}
