# control.R
#
# Numerical settings: how the ψ grid is laid out, the number of ω draws, the seed, solver settings, check tolerances, and warning
# thresholds. Everything here affects accuracy, run time or what gets reported, never what is being estimated.
#
# Layer:  numerics
# Design: DESIGN-DECISIONS.md §5 (likelyr_control()), §2 (concentration warning)
#
# Rules this file keeps:
#   - Nothing in control can change the estimand. A setting that would is a design error: it belongs in the model,
#     the estimand or the ω distribution instead.
#   - Every default is resolved here, so the printed experiment shows the values actually used, and which of them
#     were defaults.
#   - Results must be reproducible: if no seed is given, one is chosen and recorded.

# Constructor --------------------------------------------------------------

#' Numerical settings
#'
#' Settings that control how the profile and integrated likelihoods are computed. None of them changes what is
#' being estimated; they affect accuracy, run time and reporting.
#'
#' @param grid_step Spacing of the \eqn{\psi} grid, a lattice \eqn{\hat\psi \pm k \cdot} `grid_step`. `NULL`
#'   (default): derived from the profile likelihood's curvature at \eqn{\hat\psi}, so the `ci_level` interval gets
#'   about `grid_points` points on each side. Or one positive number. How far the grid reaches is decided by the
#'   curves themselves, not set here. *Numerics only.*
#' @param grid_points Target number of grid points on each side of \eqn{\hat\psi} inside the `ci_level` interval,
#'   when the step is derived. A side that ends up with fewer than 10 is refined (its step halved). *Numerics only.*
#' @param ci_level The confidence level whose likelihood-ratio interval the grid is guaranteed to cover (lower levels
#'   are covered too). *Numerics only.*
#' @param grid_margin How far beyond the `ci_level` cutoff the grid reaches, as an extra drop in log-likelihood, so
#'   interval endpoints are bracketed by grid points. *Numerics only.*
#' @param draws Number of \eqn{\omega} draws for the integrated likelihood. More draws, smaller Monte Carlo error.
#'   *Numerics only.*
#' @param seed Whole number seeding the draws (any value `set.seed()` accepts, including 0). If `NULL`, one is chosen
#'   and recorded so results can be reproduced.
#'   *Numerics only.*
#' @param tol Relative tolerance on the parameters for the branch solver, `nloptr::auglag()` (its `xtol_rel`).
#'   *Numerics only.*
#' @param max_eval Maximum function evaluations per branch solve (`maxeval`). *Numerics only.*
#' @param local_solver The local solver `nloptr::auglag()` uses: `"SLSQP"` (default), `"LBFGS"`, `"MMA"` or
#'   `"COBYLA"`. *Numerics only.*
#' @param local_tol Tolerance for the local solver (`localtol`). *Numerics only.*
#' @param n_starts Number of starting points per branch solve; the solution with the highest objective is kept, to
#'   find the global maximum. *Numerics only.*
#' @param constraint_tol A branch solution counts as satisfying \eqn{\psi(\theta) = \psi_g} when
#'   \eqn{|\psi(\theta) - \psi_g| \le} `constraint_tol` \eqn{\cdot (1 + |\psi_g|)}. *Numerics only.*
#' @param concentration_threshold Warn when 90% of \eqn{\pi}'s mass lies on less than this fraction of the level
#'   set. Only controls a warning. *Numerics only.*
#' @param critical_tol Relative tolerance for "the gradient of \eqn{\psi} at the estimate is zero" (the estimate is
#'   at a critical point, where the integrated likelihood isn't defined). *Numerics only.*
#' @param grad_tol Relative tolerance for a user-supplied gradient agreeing with the numerical one.
#'   *Numerics only.*
#' @param shape_pairs Number of random pairs used to spot-check a declared estimand shape. *Numerics only.*
#'
#' @return An object of class `likelyr_control`.
#'
#' @seealso [experiment()]
#' @examples
#' likelyr_control(draws = 250, seed = 1)
#' @export
likelyr_control <- function(grid_step = NULL,
                            grid_points = 20,
                            ci_level = 0.99,
                            grid_margin = 0.5,
                            draws = 250,
                            seed = NULL,
                            tol = 1e-8,
                            max_eval = 2000,
                            local_solver = "SLSQP",
                            local_tol = 1e-6,
                            n_starts = 5,
                            constraint_tol = 1e-6,
                            concentration_threshold = 0.25,
                            critical_tol = 1e-6,
                            grad_tol = 1e-5,
                            shape_pairs = 50) {
  # The solver defaults (tol, max_eval) and draws are provisional: to be chosen once the solver exists to time and
  # test them. concentration_threshold is to be calibrated (DESIGN-DECISIONS.md §8).

  # 1. Which settings were left at their defaults, so print() can say so. match.call() lists only the arguments the
  #    user actually passed.
  settings <- names(formals(likelyr_control))
  defaulted <- setdiff(settings, names(as.list(match.call())[-1]))

  # 2. Resolve the seed. Chosen from the clock and process id rather than from R's random number generator, so
  #    choosing it doesn't disturb the user's random number stream. Recorded either way, so results can be
  #    reproduced with likelyr_control(seed = <the recorded value>).
  seed_chosen <- is.null(seed)
  if (seed_chosen) {
    seed <- as.integer((as.numeric(Sys.time()) * 1000 + Sys.getpid()) %% .Machine$integer.max)
  }

  # 3. Build and validate. Returned visibly, so it prints at the console.
  control <- new_control(
    grid_step = grid_step,
    grid_points = grid_points,
    ci_level = ci_level,
    grid_margin = grid_margin,
    draws = draws,
    seed = seed,
    seed_chosen = seed_chosen,
    tol = tol,
    max_eval = max_eval,
    local_solver = local_solver,
    local_tol = local_tol,
    n_starts = n_starts,
    constraint_tol = constraint_tol,
    concentration_threshold = concentration_threshold,
    critical_tol = critical_tol,
    grad_tol = grad_tol,
    shape_pairs = shape_pairs,
    defaulted = defaulted
  )
  validate_control(control)
  control
}

# Builder ------------------------------------------------------------------

#' Low-level control builder
#'
#' @param ... The settings, already resolved, as named arguments.
#' @return An object of class `likelyr_control`.
#' @noRd
new_control <- function(...) {
  structure(list(...), class = "likelyr_control")
}

# Validation ---------------------------------------------------------------

#' Check control settings by themselves
#'
#' Fails loudly: each failed check names the setting and what it got.
#' @param control A `likelyr_control`.
#' @return `control`, invisibly.
#' @noRd
validate_control <- function(control) {
  # 1. It's a control object with every field likelyr_control() sets. experiment() re-runs this check, and a list
  #    can be edited after construction.
  if (!is.list(control) || !inherits(control, "likelyr_control")) {
    stop(
      "`control` must come from likelyr_control(), not ", describe_value(control), ".",
      call. = FALSE
    )
  }
  fields <- c(
    "grid_step", "grid_points", "ci_level", "grid_margin", "draws", "seed", "seed_chosen", "tol", "max_eval", "local_solver", "local_tol", "n_starts",
    "constraint_tol", "concentration_threshold", "critical_tol", "grad_tol", "shape_pairs", "defaulted"
  )
  missing_fields <- setdiff(fields, names(control))
  if (length(missing_fields) > 0) {
    stop(
      "control is missing field(s): ", paste0("`", missing_fields, "`", collapse = ", "),
      ". Build control settings with likelyr_control().",
      call. = FALSE
    )
  }

  # 2. The grid settings (DESIGN-DECISIONS.md §4: a lattice anchored at psi_hat, extent decided by the curves).
  if (!is.null(control[["grid_step"]])) {
    check_number(control[["grid_step"]], arg = "grid_step", lower = 0, inclusive = FALSE)
  }
  check_count(control[["grid_points"]], arg = "grid_points")
  check_number(control[["ci_level"]], arg = "ci_level", lower = 0, upper = 1, inclusive = FALSE)
  check_number(control[["grid_margin"]], arg = "grid_margin", lower = 0)

  # 3. The other settings.
  check_count(control[["draws"]], arg = "draws")
  # Any whole number set.seed() accepts, including 0 and negatives (so not check_count()).
  check_number(control[["seed"]], arg = "seed", lower = -.Machine$integer.max, upper = .Machine$integer.max)
  if (control[["seed"]] != round(control[["seed"]])) {
    stop("`seed` must be a whole number, not ", describe_value(control[["seed"]]), ".", call. = FALSE)
  }
  check_flag(control[["seed_chosen"]], arg = "seed_chosen")
  check_number(control[["tol"]], arg = "tol", lower = 0, inclusive = FALSE)
  check_count(control[["max_eval"]], arg = "max_eval")
  solvers <- c("SLSQP", "LBFGS", "MMA", "COBYLA")
  if (!is.character(control[["local_solver"]]) || length(control[["local_solver"]]) != 1 ||
    !(control[["local_solver"]] %in% solvers)) {
    stop(
      "`local_solver` must be one of ", paste0("\"", solvers, "\"", collapse = ", "), ", not ",
      describe_value(control[["local_solver"]]), ".",
      call. = FALSE
    )
  }
  check_number(control[["local_tol"]], arg = "local_tol", lower = 0, inclusive = FALSE)
  check_count(control[["n_starts"]], arg = "n_starts")
  check_number(control[["constraint_tol"]], arg = "constraint_tol", lower = 0, inclusive = FALSE)
  check_number(control[["concentration_threshold"]], arg = "concentration_threshold", lower = 0, upper = 1,
    inclusive = FALSE
  )
  check_number(control[["critical_tol"]], arg = "critical_tol", lower = 0, inclusive = FALSE)
  check_number(control[["grad_tol"]], arg = "grad_tol", lower = 0, inclusive = FALSE)
  check_count(control[["shape_pairs"]], arg = "shape_pairs")

  invisible(control)
}

# Methods ------------------------------------------------------------------

#' @export
print.likelyr_control <- function(x, ...) {
  # One line per setting, marking defaults and a chosen seed.
  mark <- function(setting) if (setting %in% x[["defaulted"]]) "  (default)" else ""
  lines <- c(
    paste0("  grid_step:               ",
           if (is.null(x[["grid_step"]])) "derived from the profile's curvature" else format(x[["grid_step"]]),
           mark("grid_step")),
    paste0("  grid_points:             ", x[["grid_points"]], " per side", mark("grid_points")),
    paste0("  ci_level:                ", x[["ci_level"]], mark("ci_level")),
    paste0("  grid_margin:             ", x[["grid_margin"]], mark("grid_margin")),
    paste0("  draws:                   ", x[["draws"]], mark("draws")),
    paste0("  seed:                    ", x[["seed"]],
           if (x[["seed_chosen"]]) "  (chosen automatically; pass it as `seed` to reproduce)" else ""),
    paste0("  solver tol:              ", format(x[["tol"]]), mark("tol")),
    paste0("  solver max_eval:         ", x[["max_eval"]], mark("max_eval")),
    paste0("  local_solver:            ", x[["local_solver"]], mark("local_solver")),
    paste0("  local_tol:               ", format(x[["local_tol"]]), mark("local_tol")),
    paste0("  n_starts:                ", x[["n_starts"]], mark("n_starts")),
    paste0("  constraint_tol:          ", format(x[["constraint_tol"]]), mark("constraint_tol")),
    paste0("  concentration_threshold: ", x[["concentration_threshold"]], mark("concentration_threshold")),
    paste0("  critical_tol:            ", format(x[["critical_tol"]]), mark("critical_tol")),
    paste0("  grad_tol:                ", format(x[["grad_tol"]]), mark("grad_tol")),
    paste0("  shape_pairs:             ", x[["shape_pairs"]], mark("shape_pairs"))
  )
  cat("Numerical settings\n", paste0(lines, "\n"), sep = "")
  invisible(x)
}
