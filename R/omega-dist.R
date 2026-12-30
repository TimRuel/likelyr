# omega-dist.R
#
# π, the distribution of ω on the level set {ψ = ψ̂} that the branches are averaged over. Stated as a proper base
# distribution on the parameter space, conditioned on the level set: on the level set, π(ω) ∝ p(ω) / ‖∇ψ(ω)‖.
# Also the base distributions themselves (dirichlet() for now).
#
# Layer:  definition
# Design: DESIGN-DECISIONS.md §2 (π), §3 (sampling)
#
# Rules this file keeps:
#   - π enters the computation only here (its log density) and in weights.R (log w = log π − log q). Mark both with
#     ESTIMAND comments.
#   - π may depend on the data, including ψ̂, but never on the ψ being evaluated.
#   - Bases must have full support on the parameter space, so π has positive density on the whole level set.
#     Truncated, point-mass or partial-support bases are refused.
#   - "Uniform on the surface" is not offered: it depends on the coordinates.
#   - This file defines π. How ω is drawn (q, the sampler) is numerics and lives in sampler-radial.R.
#   - log π is a density with respect to surface measure IN η, the same measure the sampler's log q must use
#     (DESIGN-DECISIONS.md §3, consistency rule). Mixing coordinates silently gives a different π.

# Constructors -------------------------------------------------------------

#' Distribution of omega: a base distribution conditioned on the level set
#'
#' Defines \eqn{\pi}, the distribution of \eqn{\omega} over the level set \eqn{\{\psi = \hat\psi\}}, as a base
#' distribution on the whole parameter space conditioned on that level set. The result doesn't depend on the
#' coordinates; `space` only says in which coordinates the base is written.
#'
#' @param base A base distribution with full support on the parameter space, e.g. [dirichlet()].
#'   **Defines the estimand.**
#' @param space The coordinates the base is written in: `"theta"` (the model's parameter). **Defines the estimand**
#'   (a base written in different coordinates is a different distribution).
#'
#' @return An object of class `likelyr_omega_dist`.
#'
#' @seealso [dirichlet()], [experiment()]
#' @examples
#' level_set_conditioned(dirichlet(1))
#' @export
level_set_conditioned <- function(base, space = "theta") {
  # "eta" as a second space comes later (with a Gaussian base); for now only "theta" (validate_omega_dist()).
  if (missing(base)) {
    stop("`base` is required: a base distribution, e.g. level_set_conditioned(dirichlet(1)).", call. = FALSE)
  }
  omega_dist <- new_omega_dist(base, space)
  validate_omega_dist(omega_dist)
  omega_dist
}

#' Dirichlet base distribution
#'
#' A Dirichlet distribution on the probability simplex. `dirichlet(1)` is flat on the simplex.
#'
#' @param alpha Concentration: one positive number (used for every category) or a positive vector with one entry
#'   per category. Values below 1 favour the edges of the simplex, above 1 its centre. **Defines the estimand.**
#'
#' @return An object of class `c("likelyr_dirichlet", "likelyr_base")`.
#'
#' @examples
#' dirichlet(1)
#' @export
dirichlet <- function(alpha = 1) {
  # A scalar alpha is recycled to length J only once the model is known (check_omega_dist()).
  base <- new_base(alpha = alpha, theta_space = "simplex", class = "likelyr_dirichlet")
  validate_base(base)
  base
}

# Builders -----------------------------------------------------------------

#' Low-level builder for the distribution of omega
#'
#' @param base A `likelyr_base`.
#' @param space The base's coordinates.
#' @return An object of class `likelyr_omega_dist`.
#' @noRd
new_omega_dist <- function(base, space) {
  structure(list(base = base, space = space), class = "likelyr_omega_dist")
}

#' Low-level builder for a base distribution
#'
#' @param ... The base's parameters (plain data only).
#' @param theta_space The parameter space the base lives on, e.g. `"simplex"`.
#' @param class The concrete class, e.g. `"likelyr_dirichlet"`.
#' @return An object of class `c(class, "likelyr_base")`.
#' @noRd
new_base <- function(..., theta_space, class) {
  structure(list(..., theta_space = theta_space), class = c(class, "likelyr_base"))
}

# Validation ---------------------------------------------------------------

#' Check a distribution of omega by itself
#'
#' @param omega_dist A `likelyr_omega_dist`.
#' @return `omega_dist`, invisibly.
#' @noRd
validate_omega_dist <- function(omega_dist) {
  # 1. Structure (experiment() re-runs this, and lists can be edited after construction).
  if (!is.list(omega_dist) || !inherits(omega_dist, "likelyr_omega_dist")) {
    stop(
      "`omega_dist` must be a distribution of omega, e.g. level_set_conditioned(dirichlet(1)), not ",
      describe_value(omega_dist), ".",
      call. = FALSE
    )
  }
  missing_fields <- setdiff(c("base", "space"), names(omega_dist))
  if (length(missing_fields) > 0) {
    stop(
      "omega_dist is missing field(s): ", paste0("`", missing_fields, "`", collapse = ", "),
      ". Build it with level_set_conditioned().",
      call. = FALSE
    )
  }

  # 2. The base (full support among its checks).
  validate_base(omega_dist[["base"]])

  # 3. The space. Only "theta" for now.
  spaces <- "theta"
  space <- omega_dist[["space"]]
  if (!is.character(space) || length(space) != 1 || !(space %in% spaces)) {
    stop(
      "`space` must be ", paste0("\"", spaces, "\"", collapse = " or "), " (more coordinates come later), not ",
      describe_value(space), ".",
      call. = FALSE
    )
  }
  invisible(omega_dist)
}

#' Check a base distribution by itself
#'
#' Common checks here; each kind of base checks its own parameters in validate_base_params().
#'
#' @param base A `likelyr_base`.
#' @return `base`, invisibly.
#' @noRd
validate_base <- function(base) {
  if (!is.list(base) || !inherits(base, "likelyr_base")) {
    stop("`base` must be a base distribution, e.g. dirichlet(1), not ", describe_value(base), ".", call. = FALSE)
  }
  check_string(base[["theta_space"]], arg = "theta_space")
  validate_base_params(base)
  invisible(base)
}

#' Check a base distribution's own parameters
#'
#' @param base A `likelyr_base`.
#' @return `base`, invisibly.
#' @noRd
validate_base_params <- function(base) UseMethod("validate_base_params")

#' @noRd
#' @exportS3Method
validate_base_params.default <- function(base) {
  stop(
    "base class `", class(base)[1], "` doesn't implement validate_base_params(). ",
    "Define validate_base_params.", class(base)[1], "() for this base.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
validate_base_params.likelyr_dirichlet <- function(base) {
  # ESTIMAND: full support. Every alpha must be finite and > 0; anything else leaves parts of the level set with zero
  #           density (or isn't a distribution at all).
  alpha <- base[["alpha"]]
  check_numeric_vector(alpha, arg = "alpha")
  bad <- which(alpha <= 0)
  if (length(bad) > 0) {
    stop(
      "`alpha` must be positive (a Dirichlet needs alpha > 0 to be a proper distribution with full support), but ",
      "element ", bad[1], " is ", describe_value(alpha[bad[1]]), ".",
      call. = FALSE
    )
  }
  invisible(base)
}

#' Check a distribution of omega against a model
#'
#' Runs in experiment(), once the model is known.
#'
#' @param omega_dist A `likelyr_omega_dist`.
#' @param model A `likelyr_model`.
#' @return `omega_dist`, with the base's parameters resolved to the model's dimension (e.g. alpha recycled to J).
#' @noRd
check_omega_dist <- function(omega_dist, model) {
  base <- omega_dist[["base"]]

  # 1. The base lives on the model's parameter space.
  if (!identical(base[["theta_space"]], model[["theta_space"]])) {
    stop(
      "the omega distribution's base (", class(base)[1], ") lives on the \"", base[["theta_space"]], "\" space, but ",
      "the model's parameter space is \"", model[["theta_space"]], "\". Choose a base for this model.",
      call. = FALSE
    )
  }

  # 2. The base's parameters match the model's dimension.
  omega_dist[["base"]] <- resolve_base_params(base, model)
  omega_dist
}

#' Resolve a base's parameters to a model's dimension
#'
#' @param base A `likelyr_base`.
#' @param model A `likelyr_model`.
#' @return `base`, with its parameters at full length.
#' @noRd
resolve_base_params <- function(base, model) UseMethod("resolve_base_params")

#' @noRd
#' @exportS3Method
resolve_base_params.default <- function(base, model) {
  stop(
    "base class `", class(base)[1], "` doesn't implement resolve_base_params(). ",
    "Define resolve_base_params.", class(base)[1], "() for this base.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
resolve_base_params.likelyr_dirichlet <- function(base, model) {
  # One alpha for every category, or exactly one per category.
  J <- n_params(model)
  alpha <- base[["alpha"]]
  if (length(alpha) == 1) {
    base[["alpha"]] <- rep(alpha, J)
  } else if (length(alpha) != J) {
    stop(
      "`alpha` must be one number or one per category (", J, " for this model), not ", describe_value(alpha), ".",
      call. = FALSE
    )
  }
  base
}

# Densities ----------------------------------------------------------------

#' Log density of a base distribution
#'
#' @param base A `likelyr_base` (parameters resolved to the model's dimension).
#' @param theta A point in the parameter space.
#' @return log p(theta), up to a constant (normalizing constants cancel in self-normalized weights).
#' @noRd
base_log_density <- function(base, theta) UseMethod("base_log_density")

#' @noRd
#' @exportS3Method
base_log_density.default <- function(base, theta) {
  stop(
    "base class `", class(base)[1], "` doesn't implement base_log_density(). ",
    "Define base_log_density.", class(base)[1], "() for this base.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
base_log_density.likelyr_dirichlet <- function(base, theta) {
  # ESTIMAND: the base density.
  # Σ_j (α_j − 1) log θ_j; the normalizing constant is left out. Categories with α_j = 1 contribute nothing (and are
  # skipped, so a θ_j = 0 there gives 0 rather than 0 · -Inf = NaN). At an edge point with α_j ≠ 1 the value is ±Inf,
  # which is correct for the density there; pi is only ever evaluated on the level set's interior points.
  alpha <- base[["alpha"]]
  active <- alpha != 1
  sum((alpha[active] - 1) * log(theta[active]))
}

#' Log density of pi at a point on the level set
#'
#' With respect to surface measure on the level set, in eta coordinates (the sampler's q must use the same
#' measure; DESIGN-DECISIONS.md §3):
#'
#'   log pi(omega) = log p(theta) + 1/2 log det(D^T D) − log ‖∇_eta psi‖ + constant,   D = d theta / d eta.
#'
#' 1. Base to eta (area formula): the base is a density on the parameter space; eta -> theta(eta) carries R^d onto
#'    it, so its density in eta is p(theta(eta)) · sqrt(det(D^T D)). Constant factors (e.g. sqrt(J) between
#'    Lebesgue measure on (theta_1, ..., theta_{J-1}) and surface measure on the simplex) cancel in self-normalized
#'    weights.
#' 2. Conditioning on {psi = psi_hat} (coarea formula): the conditional density with respect to surface measure in
#'    eta is proportional to p_eta / ‖∇_eta psi‖.
#'
#' @param omega_dist A `likelyr_omega_dist`, resolved against the model (check_omega_dist()).
#' @param estimand A `likelyr_estimand`.
#' @param model A `likelyr_model`.
#' @param omega A point on the level set, in the interior of the parameter space.
#' @param critical_tol As in check_estimand() (and likelyr_control()): the gradient counts as zero when
#'   ‖∇_eta psi‖ < critical_tol · (1 + |psi(omega)|). A numerical gradient at a true critical point is ~1e-11, not 0,
#'   so without this test log pi would be large but finite there and that draw would dominate the weights.
#' @return One finite number. A non-finite value means pi has a gap there, which breaks full support: an error.
#' @noRd
log_pi <- function(omega_dist, estimand, model, omega, critical_tol = 1e-6) {
  # ESTIMAND: this is π.
  eta <- eta_from_theta(model, omega)

  # The gradient first: at a critical point of psi the level set degenerates, and π isn't defined there.
  grad_norm <- sqrt(sum(psi_gradient(estimand, model, eta)^2))
  if (grad_norm < critical_tol * (1 + abs(psi_value(estimand, omega)))) {
    stop(
      "the gradient of psi (estimand \"", estimand[["name"]], "\") is zero at omega = ", format_theta(omega),
      " (norm ", format(grad_norm, digits = 3), "): the level set has a critical point there, where the ",
      "distribution of omega isn't defined.",
      call. = FALSE
    )
  }

  D <- theta_jacobian(model, eta)
  log_volume <- 0.5 * as.numeric(determinant(crossprod(D), logarithm = TRUE)$modulus)
  value <- base_log_density(omega_dist[["base"]], omega) + log_volume - log(grad_norm)

  if (!is.finite(value)) {
    stop(
      "log pi is not finite at omega = ", format_theta(omega), " (", describe_value(value), "): the base density ",
      "is zero or infinite there, which breaks full support.",
      call. = FALSE
    )
  }
  value
}

# Methods ------------------------------------------------------------------

#' @export
print.likelyr_omega_dist <- function(x, ...) {
  cat("Distribution of omega: ", format(x[["base"]]), " on ", x[["space"]], ", conditioned on psi = psi_hat\n",
    sep = ""
  )
  invisible(x)
}

#' @export
print.likelyr_base <- function(x, ...) {
  cat("Base distribution: ", format(x), "\n", sep = "")
  invisible(x)
}

#' @noRd
#' @export
format.likelyr_dirichlet <- function(x, ...) {
  alpha <- x[["alpha"]]
  shown <- if (length(unique(alpha)) == 1) format(alpha[1]) else paste0("(", paste(format(alpha), collapse = ", "), ")")
  paste0("Dirichlet(", shown, ")")
}
