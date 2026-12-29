# estimand.R
#
# The parameter of interest. There are no built-in estimands: users define ψ through estimand(), and the package
# checks it, first on its own (validate_estimand()) and then against a model (check_estimand()).
#
# Layer:  definition
# Design: DESIGN-DECISIONS.md §5 (estimand())
#
# Rules this file keeps:
#   - estimand() is the only way to define ψ. Nothing in the package special-cases a particular estimand.
#   - A user-supplied gradient is never trusted unchecked: a mismatch with the numerical gradient is an error.
#   - A declared shape is never trusted unchecked: it is spot-checked, and "unknown" is the safe default.
#   - ψ is called only through psi_value() and psi_gradient(), so every evaluation goes through the same checks.

# Constructor --------------------------------------------------------------

#' Define the parameter of interest
#'
#' Wraps a user-supplied function \eqn{\psi(\theta)} so it can be used in an [experiment()]. Checks that need the
#' model run later, in [experiment()].
#'
#' @param psi Function of one argument, `theta`, returning a single finite number. `theta` is the model's parameter
#'   in the form the model documents (see [multinomial()]). It must be deterministic, depend only on `theta`, and
#'   handle the edges of the parameter space (e.g. \eqn{0 \log 0 = 0}). **Defines the estimand.**
#' @param grad Optional function of `theta` returning the gradient of `psi`. If `NULL`, a numerical gradient is
#'   used. A supplied gradient is checked against the numerical one. *Numerics only.*
#' @param name Non-empty string used in printouts, results and configuration files.
#' @param shape One of `"unknown"`, `"linear"`, `"quasi_concave"`, `"quasi_convex"`: where branches can have
#'   several optima. A wrong declaration could make the solver miss the global optimum, so a declared shape is
#'   spot-checked. *Numerics only.*
#'
#' @return An object of class `likelyr_estimand`.
#'
#' @seealso [experiment()]
#' @examples
#' H <- estimand(
#'   psi = function(theta) {
#'     p <- theta[theta > 0]
#'     -sum(p * log(p))
#'   },
#'   name = "entropy"
#' )
#' @export
estimand <- function(psi, grad = NULL, name, shape = "unknown") {
  # psi and name have no defaults. Without these checks, R would only complain later, inside new_estimand(), with
  # "argument is missing, with no default", which doesn't say what the argument is for.
  if (missing(psi)) {
    stop(
      "`psi` is required: a function of theta, e.g. estimand(psi = function(theta) sum(theta^2), name = \"simpson\").",
      call. = FALSE
    )
  }
  if (missing(name)) {
    stop(
      "`name` is required: a short label for the estimand, used in printouts and results, ",
      "e.g. estimand(psi, name = \"entropy\").",
      call. = FALSE
    )
  }

  # Build the object, check it on its own (validate_estimand(); the checks that need a model run later, in
  # experiment()), and return it. 
  est <- new_estimand(psi, grad, name, shape)
  validate_estimand(est)
  est
}

# Builder ------------------------------------------------------------------

#' Low-level estimand builder
#'
#' @param psi,grad,name,shape As in estimand().
#' @return An object of class `likelyr_estimand`, with a field recording the gradient's source
#'   ("user" or "numerical").
#' @noRd
new_estimand <- function(psi, grad, name, shape) {
  # Unlike new_model(), no `...` and no `class` argument: there is only one kind of estimand, so the class is fixed.
  # grad_source records where the gradient will come from, so printouts and results can say so.
  structure(
    list(
      psi = psi,
      grad = grad,
      grad_source = if (is.null(grad)) "numerical" else "user",
      name = name,
      shape = shape
    ),
    class = "likelyr_estimand"
  )
}

# Validation ---------------------------------------------------------------

#' Check an estimand by itself
#'
#' Only what can be checked without a model.
#'
#' Fails loudly: each failed check names the argument and what it got.
#' @param estimand A `likelyr_estimand`.
#' @return `estimand`, invisibly.
#' @noRd
validate_estimand <- function(estimand) {
  # 1. It's an estimand with every field new_estimand() promises. experiment() re-runs this check, and a list can be
  #    edited after construction, so structure is checked too, not just the values.
  if (!is.list(estimand) || !inherits(estimand, "likelyr_estimand")) {
    stop(
      "`estimand` must be a likelyr estimand (from estimand()), not ", describe_value(estimand), ".",
      call. = FALSE
    )
  }
  missing_fields <- setdiff(c("psi", "grad", "grad_source", "name", "shape"), names(estimand))
  if (length(missing_fields) > 0) {
    stop(
      "estimand is missing field(s): ", paste0("`", missing_fields, "`", collapse = ", "),
      ". Build estimands with estimand().",
      call. = FALSE
    )
  }

  # 2. psi and grad are functions the package can call as f(theta). grad may be NULL (use the numerical gradient).
  check_function(estimand[["psi"]], n_args = 1, arg = "psi")
  if (!is.null(estimand[["grad"]])) {
    check_function(estimand[["grad"]], n_args = 1, arg = "grad")
  }

  # 3. grad_source still matches grad (it wouldn't if grad were edited after construction).
  expected_source <- if (is.null(estimand[["grad"]])) "numerical" else "user"
  if (!identical(estimand[["grad_source"]], expected_source)) {
    stop(
      "estimand field `grad_source` is ", describe_value(estimand[["grad_source"]]), " but `grad` is ",
      if (is.null(estimand[["grad"]])) "NULL" else "a function", ". Build estimands with estimand().",
      call. = FALSE
    )
  }

  # 4. name is a label; shape is one of the declared values.
  check_string(estimand[["name"]], arg = "name")
  shapes <- c("unknown", "linear", "quasi_concave", "quasi_convex")
  shape <- estimand[["shape"]]
  if (!is.character(shape) || length(shape) != 1 || !(shape %in% shapes)) {
    stop(
      "`shape` must be one of ", paste0("\"", shapes, "\"", collapse = ", "), ", not ", describe_value(shape), ".",
      call. = FALSE
    )
  }

  invisible(estimand)
}

#' Check an estimand against a model
#'
#' Runs in experiment(), once the model is known.
#'
#' Fails loudly: each failed check names the check and the theta where it failed.
#' @param estimand A `likelyr_estimand`.
#' @param model A `likelyr_model`.
#' @param theta_hat The model's MLE.
#' @param critical_tol Relative tolerance for "the gradient is zero": psi_hat counts as a critical value when
#'   ‖∇_η ψ(θ̂)‖ < critical_tol · (1 + |ψ̂|). A numerical gradient at a true critical point is ~1e-11, not 0, so an
#'   exact test would never fire. TODO: move to likelyr_control() once experiment() passes control through.
#' @param grad_tol Relative tolerance for a user gradient agreeing with the numerical one.
#' @return `estimand`, invisibly.
#' @noRd
check_estimand <- function(estimand, model, theta_hat, critical_tol = 1e-6, grad_tol = 1e-5) {
  # 1. ψ(θ̂) is a single finite number. (psi_value() stops otherwise, naming θ.)
  psi_hat <- psi_value(estimand, theta_hat)

  # 2. ψ is deterministic: two calls at the same θ agree exactly. A random ψ would make the level set itself random.
  if (!identical(psi_value(estimand, theta_hat), psi_hat)) {
    stop(
      "psi (estimand \"", estimand[["name"]], "\") gave different values in two calls at the same theta = ",
      format_theta(theta_hat), ". psi must be deterministic (no random numbers, no changing outside state).",
      call. = FALSE
    )
  }

  # 3. ψ is finite at points around θ̂ and at the edges of the parameter space, where user formulas typically break
  #    (log(0), 0/0). psi_value() stops at the first failure, naming the point.
  near <- nearby_points(model, theta_hat)
  for (theta in c(near, boundary_points(model))) {
    psi_value(estimand, theta)
  }

  # 4. A user-supplied gradient agrees with the numerical one, compared in η at interior points (η doesn't exist on
  #    the edge). Two θ-gradients that differ only along a constrained direction (e.g. (1, ..., 1) on the simplex)
  #    are equally correct and agree once in η.
  interior <- Filter(function(theta) in_interior(model, theta), c(list(theta_hat), near))
  if (estimand[["grad_source"]] == "user") {
    for (theta in interior) {
      eta <- eta_from_theta(model, theta)
      g_user <- psi_gradient(estimand, model, eta)
      g_num <- psi_gradient(estimand, model, eta, numerical = TRUE)
      rel_diff <- max(abs(g_user - g_num)) / (1 + max(abs(g_num)))
      if (rel_diff > grad_tol) {
        stop(
          "the `grad` supplied for estimand \"", estimand[["name"]], "\" disagrees with the numerical gradient at ",
          "theta = ", format_theta(theta), ": relative difference ", format(rel_diff, digits = 3),
          " (tolerance ", format(grad_tol), "). Check `grad`, or omit it to use the numerical gradient.",
          call. = FALSE
        )
      }
    }
  }

  # 5. ψ̂ is not a critical value: ∇_η ψ(θ̂) ≠ 0 (up to critical_tol).
  # ESTIMAND: at a critical point the level set {ψ = ψ̂} degenerates (e.g. entropy at log J), so the IL is undefined.
  # Checked in η: at the uniform point entropy's θ-gradient is −(log(1/J) + 1)·(1, ..., 1), nonzero, but its
  # η-gradient is zero.
  # Only when θ̂ is interior. On the edge (a zero count) ∇_η ψ(θ̂) doesn't exist; what matters there is whether the
  # level set has critical points, and that is checked where it's evaluated: log π includes −log‖∇_η ψ‖ at every ω
  # draw, so a zero gradient on the level set makes log π non-finite, which is an error (full support, §2).
  if (in_interior(model, theta_hat)) {
    g_norm <- sqrt(sum(psi_gradient(estimand, model, eta_from_theta(model, theta_hat))^2))
    if (g_norm < critical_tol * (1 + abs(psi_hat))) {
      stop(
        "the estimate of estimand \"", estimand[["name"]], "\" is at a critical point of psi (gradient norm ",
        format(g_norm, digits = 3), " at theta_hat = ", format_theta(theta_hat), ", psi_hat = ",
        format(psi_hat, digits = 6), "). The level set {psi = psi_hat} degenerates there, so the integrated ",
        "likelihood isn't defined. (For entropy, this happens when the counts are exactly equal.)",
        call. = FALSE
      )
    }
  }

  # 6. A declared shape survives the spot check.
  if (estimand[["shape"]] != "unknown") {
    check_shape(estimand, model)
  }

  invisible(estimand)
}

#' Spot-check a declared shape
#'
#' Tests the defining property on random pairs of points a, b and mixing weights lambda, with
#' m = lambda a + (1 - lambda) b:
#'   quasi_concave   psi(m) >= min(psi(a), psi(b))           (superlevel sets {psi >= c} are convex)
#'   quasi_convex    psi(m) <= max(psi(a), psi(b))           (sublevel sets {psi <= c} are convex)
#'   linear          psi(m) == lambda psi(a) + (1 - lambda) psi(b)
#' Can only refute a declaration, never prove it.
#'
#' The mixing is in theta, not eta: the shape tells the branch solver where a branch can have several optima, and
#' that argument (a concave objective over a convex region) was derived in theta. A set that is convex in theta
#' needn't be convex in eta. The parameter space must contain every mix of two of its points (true for the simplex
#' and for unconstrained coefficients).
#'
#' Points are drawn in eta (where any value is valid) and mapped to theta, from a fixed internal seed: the check is
#' reproducible, and the user's random number stream is left exactly as it was (see with_preserved_seed()).
#'
#' Fails loudly: a violation is an error giving the pair, the weight and the values.
#' @param estimand A `likelyr_estimand` with a declared shape.
#' @param model A `likelyr_model` (to draw points in its parameter space).
#' @param n_pairs Number of random pairs. TODO: move to likelyr_control() with the other check tolerances.
#' @param tol Relative tolerance for rounding in psi.
#' @return `estimand`, invisibly.
#' @noRd
check_shape <- function(estimand, model, n_pairs = 50, tol = 1e-9) {
  shape <- estimand[["shape"]]
  lambdas <- c(0.25, 0.5, 0.75)
  d <- eta_dim(model)

  # Pairs of interior points. Spread: half the pairs near the centre of eta (sd 1), half far out (sd 3), so both
  # ordinary and extreme parameter values are tried.
  pairs <- with_preserved_seed(20261229, {
    lapply(seq_len(n_pairs), function(i) {
      sd <- if (i %% 2 == 0) 3 else 1
      list(
        a = theta_from_eta(model, stats::rnorm(d, sd = sd)),
        b = theta_from_eta(model, stats::rnorm(d, sd = sd))
      )
    })
  })

  for (pair in pairs) {
    psi_a <- psi_value(estimand, pair$a)
    psi_b <- psi_value(estimand, pair$b)
    for (lambda in lambdas) {
      m <- lambda * pair$a + (1 - lambda) * pair$b
      psi_m <- psi_value(estimand, m)
      slack <- tol * (1 + max(abs(c(psi_a, psi_b, psi_m))))
      violated <- switch(shape,
        quasi_concave = psi_m < min(psi_a, psi_b) - slack,
        quasi_convex = psi_m > max(psi_a, psi_b) + slack,
        linear = abs(psi_m - (lambda * psi_a + (1 - lambda) * psi_b)) > slack
      )
      if (violated) {
        stop(
          "estimand \"", estimand[["name"]], "\" was declared shape = \"", shape, "\", but the spot check found a ",
          "counterexample: with a = ", format_theta(pair$a), ", b = ", format_theta(pair$b), " and the mix ",
          "m = ", lambda, " a + ", 1 - lambda, " b, psi(a) = ", format(psi_a, digits = 6), ", psi(b) = ",
          format(psi_b, digits = 6), ", psi(m) = ", format(psi_m, digits = 6), ". A wrong shape could make the ",
          "solver miss the global optimum; use shape = \"unknown\" unless you're sure.",
          call. = FALSE
        )
      }
    }
  }
  invisible(estimand)
}

# Evaluation ---------------------------------------------------------------

#' Evaluate psi
#'
#' Every evaluation of the user's psi goes through here, so every one is checked.
#'
#' @param estimand A `likelyr_estimand`.
#' @param theta The model's parameter.
#' @return One finite number. Anything else is an error naming theta.
#' @noRd
psi_value <- function(estimand, theta) {
  value <- estimand[["psi"]](theta)
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value)) {
    stop(
      "psi (estimand \"", estimand[["name"]], "\") must return one finite number, but at theta = ",
      format_theta(theta), " it returned ", describe_value(value), ".",
      call. = FALSE
    )
  }
  value
}

#' Gradient of psi in the unconstrained coordinates eta
#'
#' The gradient every part of the package uses (DESIGN-DECISIONS.md §3). The user's gradient is in theta; the chain
#' rule through the model's map converts it: grad_eta psi = t(theta_jacobian(model, eta)) %*% grad_theta psi. That
#' discards the meaningless component of a theta-gradient on a constrained space, so no separate projection exists.
#'
#' @param estimand A `likelyr_estimand`.
#' @param model A `likelyr_model` (it knows the theta <-> eta map).
#' @param eta A point in the unconstrained coordinates.
#' @param numerical If TRUE, use the numerical gradient even when the user supplied one (to check theirs).
#' @return The gradient with respect to eta, a vector of length eta_dim(model).
#' @noRd
psi_gradient <- function(estimand, model, eta, numerical = FALSE) {
  # ESTIMAND: this gradient's norm enters log pi. It must be in the same coordinates as the sampler's log q.
  if (numerical || is.null(estimand[["grad"]])) {
    # Numerical, directly in η: every step stays inside the parameter space, so psi is never evaluated off it.
    return(numerical_gradient(function(e) psi_value(estimand, theta_from_eta(model, e)), eta))
  }
  theta <- theta_from_eta(model, eta)
  g_theta <- estimand[["grad"]](theta)
  if (!is.numeric(g_theta) || length(g_theta) != length(theta) || any(!is.finite(g_theta))) {
    stop(
      "`grad` (estimand \"", estimand[["name"]], "\") must return ", length(theta), " finite numbers (one per ",
      "entry of theta), but at theta = ", format_theta(theta), " it returned ", describe_value(g_theta), ".",
      call. = FALSE
    )
  }
  drop(crossprod(theta_jacobian(model, eta), g_theta))
}

# Methods ------------------------------------------------------------------

#' @export
print.likelyr_estimand <- function(x, ...) {
  # Three lines: what it is, where its gradient comes from, and what its shape means for the solver.
  gradient <- if (x[["grad_source"]] == "user") {
    "user-supplied (checked against the numerical gradient in experiment())"
  } else {
    "numerical (no `grad` supplied)"
  }
  shape <- switch(x[["shape"]],
    unknown = "unknown (the solver uses peak-following on both sides of psi_hat: safe, slower)",
    linear = "linear (declared; spot-checked)",
    quasi_concave = "quasi-concave (declared; spot-checked)",
    quasi_convex = "quasi-convex (declared; spot-checked)"
  )
  cat(
    "Estimand: ", x[["name"]], "\n",
    "  gradient: ", gradient, "\n",
    "  shape:    ", shape, "\n",
    sep = ""
  )
  invisible(x)
}
