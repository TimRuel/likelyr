# profile.R
#
# profile(L(ex)): the profile likelihood of the parameter of interest, L_P(ψ) = max L(θ; y) over {θ : ψ(θ) = ψ}. It
# is the branch at ω = θ̂ (DESIGN-DECISIONS.md §2), walked outward from ψ̂ on the experiment's lattice until it has
# dropped past the ci_level cutoff plus a margin, or reached the edge of ψ's range (§4).
#
# Layer:  definition (what the profile is) and numerics (the walk)
# Design: DESIGN-DECISIONS.md §2, §4 (the lattice), §5 (profile(L(ex)), the result contract)
#
# Rules this file keeps:
#   - profile() operates on a likelihood, L(ex), never on an experiment directly (profile(ex) is an error pointing to
#     profile(L(ex))), so the code says what is being profiled.
#   - The result follows the contract in experiment.R: a callable function of ψ with the experiment attached, class
#     c("likelyr_profile_likelihood", "likelyr_result", "function").
#   - The profile doesn't depend on the distribution of ω.

#' @importFrom stats profile
NULL

# The method ------------------------------------------------------------------

#' Profile likelihood of the parameter of interest
#'
#' Computes the profile likelihood \eqn{L_P(\psi) = \max L(\theta; y)} over \eqn{\{\theta : \psi(\theta) = \psi\}},
#' on the experiment's grid: a lattice around \eqn{\hat\psi}, walked outward on each side until the likelihood has
#' dropped past the cutoff for the `ci_level` interval (plus a margin), or the range of \eqn{\psi} ends.
#'
#' @param fitted The experiment's likelihood, from [L()]: `profile(L(ex))`.
#' @param ... Unused.
#'
#' @return A function `function(psi, log = FALSE)` of class `likelyr_profile_likelihood`, giving the profile
#'   likelihood at `psi` (interpolated between grid points; within the computed range only), with the computed
#'   points and the experiment attached. File it in the experiment with [record()].
#'
#' @seealso [L()], [record()], [experiment()]
#' @export
profile.likelyr_likelihood <- function(fitted, ...) {
  ex <- likelihood_experiment(fitted)
  walk <- walk_profile(ex)
  new_profile_likelihood(walk, ex)
}

#' @export
profile.likelyr_experiment <- function(fitted, ...) {
  stop(
    "profile() operates on the experiment's likelihood, not the experiment itself: use profile(L(ex)).",
    call. = FALSE
  )
}

# The profile walk --------------------------------------------------------------

#' Walk the profile likelihood outward on the lattice
#'
#' The profile is the branch at omega = theta_hat. Each side walks outward from psi_hat on the lattice until the
#' profile has dropped below its maximum by more than the ci_level cutoff plus grid_margin, or the next point would be
#' within 10% of a step of the range's edge (then the side is marked truncated: an interval there may end at the
#' range's endpoint). Then, while fewer than 10 of the side's points lie inside the ci_level interval, the side's step
#' is halved and the midpoints solved (existing points reused). DESIGN-DECISIONS.md §4.
#'
#' @param ex A `likelyr_experiment`.
#' @return A list: `psi`, `value` (profile log-likelihood), `objective`, `theta` (all in increasing psi), and per side
#'   (`down`, `up`): `step` (after any halving), `truncated`, `n_inside`, plus `repairs`.
#' @noRd
walk_profile <- function(ex) {
  model <- ex$model
  estimand <- ex$estimand
  control <- ex$control
  theta_hat <- ex$theta_hat
  psi_hat <- ex$psi_hat
  bounds <- ex$psi_bounds$bounds
  anchor <- branch_at_anchor(model, theta_hat)
  ll_hat <- anchor$value
  cutoff <- lr_cutoff(control[["ci_level"]])
  depth <- cutoff + control[["grid_margin"]]

  walk_side <- function(direction) {
    step <- ex$lattice$step
    edge <- if (direction > 0) bounds[2] else bounds[1]
    too_close <- function(c) direction * (edge - c) <= 0.1 * step
    # 1. Walk outward with the starting step.
    points <- numeric(0)
    side <- NULL
    truncated <- FALSE
    repeat {
      c <- psi_hat + direction * (length(points) + 1) * step
      if (too_close(c)) {
        truncated <- TRUE
        break
      }
      points <- c(points, c)
      side <- solve_side(model, estimand, theta_hat, anchor, psi_hat, points, control, known = side)
      last <- side$results[[length(side$results)]]
      if (ll_hat - last$value > depth) break
    }
    # 2. Halve while too few points lie inside the interval (at most 6 times: 64 times finer).
    n_inside <- function(s) sum(vapply(s$results, function(r) ll_hat - r$value <= cutoff, logical(1)))
    halvings <- 0
    while (n_inside(side) < 10 && halvings < 6) {
      step <- step / 2
      halvings <- halvings + 1
      extent <- length(points) * 2
      points <- psi_hat + direction * seq_len(extent) * step
      side <- solve_side(model, estimand, theta_hat, anchor, psi_hat, points, control, known = side)
    }
    c(side, list(step = step, truncated = truncated, n_inside = n_inside(side)))
  }

  up <- walk_side(+1)
  down <- walk_side(-1)
  results <- c(rev(down$results), list(anchor), up$results)
  list(
    psi = c(rev(down$psi), psi_hat, up$psi),
    value = vapply(results, function(r) r$value, numeric(1)),
    objective = vapply(results, function(r) r$objective, numeric(1)),
    theta = lapply(results, function(r) r$theta),
    down = down[c("step", "truncated", "n_inside")],
    up = up[c("step", "truncated", "n_inside")],
    repairs = down$repairs + up$repairs
  )
}

# The result --------------------------------------------------------------------

#' Build the profile-likelihood result
#'
#' A callable function of psi (log = FALSE by default, as L()), interpolating the computed log profile with an
#' interpolating spline through the grid points. The profile has no Monte Carlo noise, so it is interpolated exactly,
#' not smoothed (smoothing is only for the averaged integrated likelihood, DESIGN-DECISIONS.md §4). Outside the
#' computed range it's an error, never an extrapolation.
#'
#' @param walk From walk_profile().
#' @param ex The experiment.
#' @return A `likelyr_profile_likelihood`.
#' @noRd
new_profile_likelihood <- function(walk, ex) {
  # "fmm" (a cubic interpolating spline): exact at every grid point and very accurate between them on a smooth,
  # densely sampled curve (tested: max error ~1e-5, ~4e-6 near the 99% endpoints). The monotone alternative
  # "monoH.FC" was considered, since the profile is monotone on each side of psi_hat for concave models, but it was
  # hundreds of times less accurate (~7e-3; it flattens between points to guarantee monotonicity), and fmm showed no
  # overshoot at this grid density.
  interpolate <- stats::splinefun(walk$psi, walk$value, method = "fmm")
  lo <- min(walk$psi)
  hi <- max(walk$psi)
  fn <- function(psi, log = FALSE) {
    check_numeric_vector(psi, arg = "psi")
    check_flag(log, arg = "log")
    outside <- psi < lo | psi > hi
    if (any(outside)) {
      stop(
        "psi = ", format(psi[outside][1], digits = 6), " is outside the computed range of the profile [",
        format(lo, digits = 6), ", ", format(hi, digits = 6), "].",
        call. = FALSE
      )
    }
    value <- interpolate(psi)
    if (log) value else exp(value)
  }
  structure(
    fn,
    class = c("likelyr_profile_likelihood", "likelyr_result", "function"),
    experiment = ex,
    points = data.frame(psi = walk$psi, log_lik = walk$value, objective = walk$objective),
    theta = walk$theta,
    sides = list(down = walk$down, up = walk$up),
    repairs = walk$repairs
  )
}

#' @export
print.likelyr_profile_likelihood <- function(x, ...) {
  ex <- attr(x, "experiment")
  pts <- attr(x, "points")
  sides <- attr(x, "sides")
  show <- function(v) format(v, digits = 4)
  side_line <- function(s, name) {
    paste0(
      "    ", name, ": step ", show(s$step), ", ", s$n_inside, " points inside the ", ex$control$ci_level * 100,
      "% cutoff", if (s$truncated) "; reaches the edge of the range of psi" else ""
    )
  }
  cat(
    "Profile likelihood: ", ex$estimand$name, ", ", format(ex$model), "\n",
    "  Maximum:  ", show(max(pts$log_lik)), " (log) at psi_hat = ", show(ex$psi_hat), "\n",
    "  Computed: ", nrow(pts), " points from ", show(min(pts$psi)), " to ", show(max(pts$psi)), "\n",
    side_line(sides$down, "below"), "\n",
    side_line(sides$up, "above"), "\n",
    if (attr(x, "repairs") > 0) paste0("  Solver repairs (V(c) certificate): ", attr(x, "repairs"), "\n") else "",
    sep = ""
  )
  invisible(x)
}
