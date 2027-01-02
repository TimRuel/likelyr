# branch.R
#
# The branch solver. A branch, for a point ω on the level set {ψ = ψ̂} and a target value ψ_g, is the GLOBAL maximum of
# the branch objective E_ω[ℓ](θ) = log_lik(θ; E_ω[data]) subject to ψ(θ) = ψ_g, recorded as the OBSERVED log-likelihood
# ℓ(θ*; y) at that maximizer. The profile likelihood is the branch at ω = θ̂ (E_θ̂[data] = y); the integrated
# likelihood averages exp(branch) over ω ~ π.
#
# Layer:  definition (what a branch is) and numerics (how it's found)
# Design: DESIGN-DECISIONS.md §2 (core method, branch value), §4 (branch solving: nloptr::auglag(), in η, multistart)
#
# Rules this file keeps:
#   - No ω is ever discarded or redrawn because of how its branch looks (no pre-screening; DESIGN-DECISIONS.md §4).
#     Bad behaviour is fixed by better numerics, or reported, never removed.
#   - The maximizer is chosen by the OBJECTIVE E_ω[ℓ], never by the observed ℓ (ranking by observed ℓ was the legacy
#     envelope bug: it pulls branches toward the profile).
#   - A failed branch is an error naming ω and ψ_g. Never NA, -Inf or a skipped value standing in for a failure.
#   - Solved in η: the only constraint is ψ(θ(η)) = ψ_g; every η maps to a valid θ, so there are no bounds.
#   - Hot path: no validation inside the objective, gradient or constraint functions (STYLE.md). Everything they use
#     was validated up front; the θ values come from theta_from_eta(). Exception: the user's ψ is user code, so it is
#     evaluated through psi_value(), which stops on a non-finite value rather than letting it derail the solver.

# The pieces auglag() needs ---------------------------------------------------

#' Stop with a "solver diverged" condition if eta is no longer finite
#'
#' When the target psi can't be reached (e.g. it lies beyond the true range), the solver pushes eta toward infinity.
#' Once eta holds Inf, theta becomes NaN and, without this guard, the user's psi would be blamed for it. So every
#' function auglag() calls checks eta first and raises a condition of its own class, which solve_branch_once() catches
#' (and only it) to record the start as failed. An is.finite() test per call: the one check in this hot path besides
#' psi_value(), and cheap.
#'
#' @param eta The point auglag() is evaluating.
#' @return `eta`, invisibly, if finite.
#' @noRd
check_eta_finite <- function(eta) {
  if (!all(is.finite(eta))) {
    stop(structure(
      class = c("likelyr_solver_diverged", "error", "condition"),
      list(message = "the branch solver diverged (eta became infinite)", call = NULL)
    ))
  }
  invisible(eta)
}

#' The branch objective and its gradient, in eta
#'
#' auglag() minimizes, so these return the NEGATIVE of the objective and of its gradient. The objective is scaled by
#' 1/n (n = n_obs(model), the observed data's size): E_omega[l] / n no longer depends on the sample size, so the
#' solver's tolerances mean the same for any n. Same maximizer.
#'
#' Returns closures: `fn` and `gr` keep `model`, the expected data and n from this call, so the expected data is
#' computed once per branch rather than once per solver step (auglag() calls them hundreds of times per solve).
#'
#' @param model A `likelyr_model`.
#' @param omega A point on the level set (theta form).
#' @return A list of two functions of `eta`: `fn` (the negated, scaled objective, one number) and `gr` (its gradient,
#'   a vector of length eta_dim(model)).
#' @noRd
branch_objective <- function(model, omega) {
  # Computed once per branch, outside the functions auglag() calls repeatedly.
  data_omega <- expected_data(model, omega)
  n <- n_obs(model)

  list(
    fn = function(eta) {
      check_eta_finite(eta)
      -log_lik(model, theta_from_eta(model, eta), data_omega) / n
    },
    gr = function(eta) {
      check_eta_finite(eta)
      theta <- theta_from_eta(model, eta)
      -drop(crossprod(theta_jacobian(model, eta), log_lik_grad(model, theta, data_omega))) / n
    }
  )
}


#' The equality constraint psi(theta(eta)) = psi_target, and its Jacobian
#'
#' The only constraint in a branch solve: solving in eta removes the parameter space's own constraints (e.g. sum to
#' one), so auglag() sees just this equality. Like branch_objective(), it returns closures that keep `estimand`,
#' `model` and `psi_target`.
#'
#' Evaluates the user's psi through psi_value(), the one check allowed in this hot path (STYLE.md): psi is user code,
#' and a non-finite value at some eta must stop the solve loudly, not derail it silently. The gradient comes from
#' psi_gradient(): the user's, converted to eta by the chain rule, or numerical in eta when none was supplied. The
#' numerical one costs 2 * eta_dim(model) evaluations of psi per call, so a user gradient is worth supplying for
#' large models or simulations.
#'
#' @param estimand A `likelyr_estimand`.
#' @param model A `likelyr_model`.
#' @param psi_target The target value psi_g (a grid point).
#' @return A list of two functions of `eta`: `heq` (one number, psi(theta(eta)) - psi_target, zero on the constraint)
#'   and `heqjac` (its gradient as a 1 x eta_dim(model) matrix, the shape auglag() expects for a single equality
#'   constraint).
#' @noRd
branch_constraint <- function(estimand, model, psi_target) {
  list(
    heq = function(eta) {
      check_eta_finite(eta)
      psi_value(estimand, theta_from_eta(model, eta)) - psi_target
    },
    heqjac = function(eta) {
      check_eta_finite(eta)
      matrix(psi_gradient(estimand, model, eta), nrow = 1)
    }
  )
}

#' Starting points for one branch solve, in eta
#'
#' Deterministic, so a branch is reproducible: omega itself (the natural start), the center eta = 0, and random
#' interior points from random_interior_points() (fixed seed, user's RNG untouched). The same random points are used
#' for every branch; they're only starting places, so that's fine.
#'
#' n_starts counts omega, the center and the random points. `previous` comes on top of them, first in the list:
#' continuing from the neighbouring grid point's solution is cheap and usually lands on the right peak, while the other
#' starts still guard the global maximum (the maximum by objective decides, whichever start found it).
#'
#' @param model A `likelyr_model`.
#' @param omega The branch's point on the level set.
#' @param n_starts How many starts besides `previous` (from control): 1 gives omega only, 2 adds the center, more add
#'   random interior points.
#' @param previous Optional eta of the branch's solution at the neighbouring grid point, added as an extra start.
#' @return A list of eta vectors.
#' @noRd
branch_starts <- function(model, omega, n_starts, previous = NULL) {
  # 1. Omega itself. eta only exists in the interior; for the profile, omega = theta_hat, which is on the edge when a
  #    count is zero, so start from a nearby interior point instead (nearby_points() returns interior points).
  start_omega <- if (in_interior(model, omega)) omega else nearby_points(model, omega)[[1]]
  starts <- list(eta_from_theta(model, start_omega))

  # 2. The center, eta = 0 (for the multinomial, the uniform point).
  if (n_starts >= 2) {
    starts <- c(starts, list(rep(0, eta_dim(model))))
  }

  # 3. Random interior points, to fill up to n_starts.
  if (n_starts >= 3) {
    random <- random_interior_points(model, n_starts - 2)
    starts <- c(starts, lapply(random, function(theta) eta_from_theta(model, theta)))
  }

  # 4. The neighbouring grid point's solution, first.
  if (!is.null(previous)) {
    starts <- c(list(previous), starts)
  }
  starts
}

# One solve -----------------------------------------------------------------

#' One auglag() run from one starting point
#'
#' @param start Starting eta.
#' @param objective From branch_objective().
#' @param constraint From branch_constraint().
#' @param control A `likelyr_control` (tol, max_eval, local_solver, local_tol).
#' @return A list: `eta`, `objective` (the scaled objective E_omega[l] / n at the solution, i.e. -value),
#'   `psi_error` (|heq|), and the solver's `status` and `message`. Never stops on a solver failure: branch_value()
#'   judges every start.
#' @noRd
solve_branch_once <- function(start, objective, constraint, control) {
  # The legacy settings that worked (DESIGN-DECISIONS.md §4). No bounds and no inequality constraints: in eta, the
  # constraint psi = psi_target is the only one. deprecatedBehavior = FALSE uses nloptr's current sign convention for
  # equality constraints.
  # An error inside auglag() (e.g. psi_value() stopping on a non-finite psi) is NOT caught: it means the user's psi
  # broke at some eta, and must surface as is. A solver that merely fails to converge is not an error here: the
  # result is returned, and branch_value() judges it.
  # The one exception: divergence (eta became infinite, check_eta_finite()). Only that condition class is caught, and
  # it isn't swallowed: the start is recorded as failed (infinitely far from the target), and if every start fails,
  # branch_value() stops loudly.
  diverged <- function(condition) NULL
  res <- tryCatch(nloptr::auglag(
    x0 = start,
    fn = objective$fn,
    gr = objective$gr,
    heq = constraint$heq,
    heqjac = constraint$heqjac,
    localsolver = control[["local_solver"]],
    localtol = control[["local_tol"]],
    control = list(xtol_rel = control[["tol"]], maxeval = control[["max_eval"]]),
    deprecatedBehavior = FALSE
  ), likelyr_solver_diverged = diverged)
  if (is.null(res)) {
    return(list(
      eta = rep(NA_real_, length(start)),
      objective = -Inf,
      psi_error = Inf,
      status = NA_integer_,
      message = "diverged (eta became infinite)"
    ))
  }
  list(
    eta = res$par,
    objective = -res$value, # auglag() minimized the negated objective
    psi_error = abs(constraint$heq(res$par)),
    status = res$convergence, # nloptr status code: positive = success, negative = failure
    message = res$message
  )
}

# A branch --------------------------------------------------------------------

#' The branch value for one omega and one target psi
#'
#' Runs every start, keeps the feasible solutions (|psi - psi_target| within tolerance, finite objective), and returns
#' the one with the highest OBJECTIVE E_omega[l]. Its value is the OBSERVED log-likelihood there.
#'
#' Fails loudly: if no start gives a feasible solution, an error naming omega and psi_target; if none even came close
#' to psi_target, the message suggests the stated range of psi may be too wide.
#'
#' @param model A `likelyr_model`.
#' @param estimand A `likelyr_estimand`.
#' @param omega The branch's point on the level set.
#' @param psi_target The target value psi_g (a grid point).
#' @param control A `likelyr_control`.
#' @param previous Optional eta of the neighbouring grid point's solution (see branch_starts()).
#' @return A list: `theta` (the maximizer), `eta`, `objective` (the scaled objective there, V(psi_target) / n),
#'   `value` (observed l(theta; y)), `n_feasible` (how many starts reached a feasible solution).
#' @param extra_starts Optional list of further eta starts (used by branch_curve() when re-solving a grid point that
#'   failed the V(c) certificate).
#' @noRd
branch_value <- function(model, estimand, omega, psi_target, control, previous = NULL, extra_starts = NULL) {
  # 1. Build the objective and the constraint once; they're reused by every start.
  objective <- branch_objective(model, omega)
  constraint <- branch_constraint(estimand, model, psi_target)

  # 2. Solve from every start: the usual ones, plus any extra starts (branch_curve() adds the higher neighbour's
  #    solution when re-solving a point that failed the V(c) certificate).
  starts <- c(branch_starts(model, omega, control[["n_starts"]], previous), extra_starts)
  solutions <- lapply(starts, solve_branch_once, objective = objective, constraint = constraint, control = control)

  # 3. Keep the feasible solutions: on the constraint (within constraint_tol, relative to psi_target) and with a
  #    finite objective. vapply() guarantees one TRUE/FALSE per solution.
  tolerance <- control[["constraint_tol"]] * (1 + abs(psi_target))
  feasible <- vapply(
    solutions,
    function(s) s$psi_error <= tolerance && is.finite(s$objective),
    logical(1)
  )

  # 4. None feasible: an error naming omega and psi_target, with the closest any start came. If even that is far off
  #    (well beyond rounding), psi_target may be a value psi can't take: the stated range may be too wide.
  if (!any(feasible)) {
    closest <- min(vapply(solutions, function(s) s$psi_error, numeric(1)))
    stop(
      "branch failed: no start reached psi = ", format(psi_target, digits = 6), " (estimand \"",
      estimand[["name"]], "\") for omega = ", format_theta(omega), "; ",
      if (is.finite(closest)) {
        paste0("the closest was ", format(closest, digits = 3), " away (tolerance ", format(tolerance, digits = 3), ")")
      } else {
        "every start diverged (the solver ran off toward the edge of the parameter space)"
      },
      if (closest > 1000 * tolerance) {
        paste0(
          ". That's far off: psi may not reach ", format(psi_target, digits = 6), " at all, in which case the ",
          "stated range of psi is too wide"
        )
      } else {
        ". Try more starts (likelyr_control(n_starts =)) or a looser constraint_tol"
      },
      ".",
      call. = FALSE
    )
  }

  # 5. The global maximum among the feasible solutions, by the OBJECTIVE.
  # ESTIMAND: this choice IS the branch definition (global max of E_omega[l]); ranking by observed l would change it.
  candidates <- solutions[feasible]
  best <- candidates[[which.max(vapply(candidates, function(s) s$objective, numeric(1)))]]

  # 6. Its value: the OBSERVED log-likelihood at the maximizer.
  # ESTIMAND: the branch value is l(theta*; y), with the model's own data, not E_omega[l].
  theta <- theta_from_eta(model, best$eta)
  list(
    theta = theta,
    eta = best$eta,
    objective = best$objective,
    value = log_lik(model, theta, model[["data"]]),
    n_feasible = sum(feasible)
  )
}

#' Branch values over a grid for one omega
#'
#' Solves the branch at every grid point, starting at the point nearest psi(omega) (= psi_hat) and walking outward on
#' each side, each solve starting from the previous point's solution (continuation). The profile is this with
#' omega = theta_hat.
#'
#' The V(c) certificate (DESIGN-DECISIONS.md §4), checked as the walk goes, for concave models: the optimal objective
#' V(c) can't rise moving away from psi_hat, and a computed V can only fall short of the true one. So if V rises from
#' an inner point to the next one out, the INNER point missed its global maximum. Repair: re-solve the inner point with
#' the outer point's solution as an extra start (it sits on the better peak) and twice the random starts; then check
#' the repaired point against its own inner neighbour, cascading inward as needed. Outer points are never touched.
#' If a repair doesn't remove the violation: an error naming omega, both grid points and both V values. Never a
#' discard. Repairs are counted and returned (for diagnostics): many repairs mean the starts keep missing a peak, the
#' signal that peak-following is needed.
#'
#' A ceiling also applies to every point: V(psi_hat) is the objective at omega itself, computed exactly (no solve), and
#' no computed V can exceed it.
#'
#' @param model,estimand,control As in branch_value().
#' @param omega The branch's point on the level set.
#' @param grid The psi grid (strictly inside the range of psi).
#' @return A list: `value` (observed branch values, one per grid point), `objective` (V at each grid point, scaled by
#'   1/n), `theta` (the maximizers, a list), `repairs` (how many certificate repairs were made). No NAs: a failure
#'   stops.
#' @noRd
branch_curve <- function(model, estimand, omega, grid, control) {
  n_grid <- length(grid)
  results <- vector("list", n_grid)
  repairs <- 0L

  # Rounding allowance for the certificate: a rise smaller than this is solver noise, not a missed peak.
  slack <- function(v) 1e-7 * (1 + abs(v))

  # The ceiling: V(psi_hat) = the scaled objective at omega itself.
  ceiling_v <- log_lik(model, omega, expected_data(model, omega)) / n_obs(model)

  solve_at <- function(i, previous = NULL, extra_starts = NULL, ctl = control) {
    branch_value(model, estimand, omega, grid[i], ctl, previous = previous, extra_starts = extra_starts)
  }
  v_at <- function(i) results[[i]]$objective

  # Repair the point at position k of a side (the inner one of a violating pair), then cascade inward.
  # `side` lists grid indices from the start point outward.
  repair_inward <- function(side, k) {
    while (k >= 1) {
      inner <- side[k]
      outer <- side[k + 1]
      if (!(v_at(outer) > v_at(inner) + slack(v_at(inner)))) {
        return(invisible(NULL)) # consistent: the cascade stops
      }
      more <- control
      more[["n_starts"]] <- 2 * control[["n_starts"]]
      repaired <- solve_at(inner, extra_starts = list(results[[outer]]$eta), ctl = more)
      repairs <<- repairs + 1L
      if (repaired$objective > v_at(inner)) {
        results[[inner]] <<- repaired
      }
      if (v_at(outer) > v_at(inner) + slack(v_at(inner))) {
        stop(
          "branch solver inconsistent for omega = ", format_theta(omega), ": the optimal objective rises from psi = ",
          format(grid[inner], digits = 6), " (", format(v_at(inner), digits = 8), ") to psi = ",
          format(grid[outer], digits = 6), " (", format(v_at(outer), digits = 8), "), moving away from psi_hat, ",
          "which can't happen at the true maximum; a re-solve with more starts didn't fix it. Try more starts ",
          "(likelyr_control(n_starts =)).",
          call. = FALSE
        )
      }
      k <- k - 1 # the repaired point may now rise above its own inner neighbour
    }
  }

  # 1. Start at the grid point nearest psi(omega) = psi_hat; omega itself is (nearly) feasible there.
  psi_omega <- psi_value(estimand, omega)
  i0 <- which.min(abs(grid - psi_omega))
  results[[i0]] <- solve_at(i0)

  # 2. and 3. Walk each side outward, with continuation; check the certificate as you go (concave models only).
  certify <- isTRUE(model[["concave"]])
  sides <- list(
    if (i0 < n_grid) c(i0, (i0 + 1):n_grid) else i0, # upward
    if (i0 > 1) c(i0, (i0 - 1):1) else i0 # downward
  )
  for (side in sides) {
    if (length(side) < 2) next
    for (k in 2:length(side)) {
      i <- side[k]
      results[[i]] <- solve_at(i, previous = results[[side[k - 1]]]$eta)
      if (certify) repair_inward(side, k - 1)
    }
  }

  # The ceiling, for every point (concave models: V(psi_hat) is the overall maximum).
  if (certify) {
    above <- which(vapply(results, function(r) r$objective, numeric(1)) > ceiling_v + slack(ceiling_v))
    if (length(above) > 0) {
      stop(
        "branch solver inconsistent for omega = ", format_theta(omega), ": the optimal objective at psi = ",
        format(grid[above[1]], digits = 6), " exceeds its maximum possible value (at omega itself). This points to a ",
        "constraint not actually satisfied; try a smaller constraint_tol.",
        call. = FALSE
      )
    }
  }

  # 4. Return in grid order.
  list(
    value = vapply(results, function(r) r$value, numeric(1)),
    objective = vapply(results, function(r) r$objective, numeric(1)),
    theta = lapply(results, function(r) r$theta),
    repairs = repairs
  )
}
