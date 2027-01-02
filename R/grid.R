# grid.R
#
# The ψ grid: a lattice ψ̂ ± k·step anchored at ψ̂, shared by the profile and every integration branch. This file
# derives the step (from the profile's curvature at ψ̂) and provides small lattice helpers. How far the grid reaches
# is decided by the curves themselves, in the profile walk and the integrated likelihood's bound (DESIGN-DECISIONS.md
# §4).
#
# Layer:  numerics
# Design: DESIGN-DECISIONS.md §4 (the lattice)
#
# Rules this file keeps:
#   - The grid never changes what is estimated, only where it is evaluated.
#   - One step for both sides; asymmetry is handled later by halving a side that comes out too sparse.

# The step ------------------------------------------------------------------

#' Derive the lattice step from the profile's curvature at psi_hat
#'
#' Near its peak a log-likelihood is close to a parabola: drop ≈ d² / (2·SE²). A second difference of the profile at
#' psi_hat gives the curvature, hence SE; the step is z·SE / grid_points, so the ci_level interval (about psi_hat ±
#' z·SE) gets about grid_points points on each side. h starts at 0.01·(1 + |psi_hat|) and is refined once to SE/2, so
#' the curvature is measured on the curve's own scale. Two-sided where both psi_hat ± h are inside the range; one-sided
#' (on the side with room) otherwise.
#'
#' Fails loudly: a profile that isn't curved downward at psi_hat (curvature >= 0, or not finite) can't give a step;
#' the error suggests setting grid_step by hand.
#'
#' @param model A `likelyr_model`.
#' @param estimand A `likelyr_estimand`.
#' @param theta_hat,psi_hat The point estimates.
#' @param psi_bounds The resolved range of psi.
#' @param control A `likelyr_control`.
#' @return A list: `step`, `se` (the standard error it came from).
#' @noRd
derive_grid_step <- function(model, estimand, theta_hat, psi_hat, psi_bounds, control) {
  ll_hat <- log_lik(model, theta_hat, model[["data"]]) # the profile at psi_hat: the maximized log-likelihood
  profile_at <- function(c) branch_value(model, estimand, theta_hat, c, control)$value
  room <- c(down = psi_hat - psi_bounds$bounds[1], up = psi_bounds$bounds[2] - psi_hat)

  # Curvature of the profile at psi_hat from a second difference with spacing h.
  curvature <- function(h) {
    if (all(room > h)) {
      (profile_at(psi_hat + h) - 2 * ll_hat + profile_at(psi_hat - h)) / h^2
    } else {
      # One-sided, on the side with more room; h shrunk so both points stay inside the range.
      side <- if (room[["up"]] >= room[["down"]]) 1 else -1
      h <- min(h, max(room) / 2.5)
      (ll_hat - 2 * profile_at(psi_hat + side * h) + profile_at(psi_hat + side * 2 * h)) / h^2
    }
  }
  se_from <- function(k) {
    if (!is.finite(k) || k >= 0) {
      stop(
        "can't derive the psi grid's step: the profile likelihood isn't curved downward at psi_hat = ",
        format(psi_hat, digits = 6), " (curvature ", format(k, digits = 3), "). Set the step by hand: ",
        "likelyr_control(grid_step = ).",
        call. = FALSE
      )
    }
    sqrt(-1 / k)
  }

  se <- se_from(curvature(0.01 * (1 + abs(psi_hat))))
  se <- se_from(curvature(se / 2)) # refine on the curve's own scale
  z <- stats::qnorm((1 + control[["ci_level"]]) / 2)
  list(step = z * se / control[["grid_points"]], se = se)
}

# Lattice helpers -------------------------------------------------------------

#' The log-likelihood drop that defines the ci_level likelihood-ratio interval
#'
#' A point psi is in the interval when 2 · (max log L − log L(psi)) <= the chi-squared(1) quantile, i.e. when the drop
#' is at most half of it (3.317 at 99%).
#'
#' @param ci_level The confidence level.
#' @return One positive number.
#' @noRd
lr_cutoff <- function(ci_level) {
  stats::qchisq(ci_level, df = 1) / 2
}
