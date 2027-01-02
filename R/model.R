# model.R
#
# The model contract: what every model must provide, whatever its distribution. A model object holds data and
# parameters only; its math lives in methods of the generics below, found by the object's class. Concrete models
# (model-multinomial.R, later Poisson and model_def()) implement these generics.
#
# Layer:  definition
# Design: DESIGN-DECISIONS.md §2 (E_ω[ℓ]), §5 (the model argument), §5a (data generation)
#
# Rules this file keeps:
#   - A model object stores plain data and parameters, never closures, so experiments stay declarative and can be
#     saved and written to YAML. (Exception: model_def(), which stores user functions referenced from an R file.)
#   - log_lik() must accept non-integer data: E_ω[ℓ](θ) is computed as log_lik(model, θ, expected_data(model, ω))
#     when the model is linear in its data. dbinom()/dpois() silently return 0 for non-integer data; never use them.
#   - Each model documents exactly what `theta` is. User estimands are written in terms of it.
#   - A generic a model doesn't implement is an error naming the model class, never a silent fallback.

# Generics -------------------------------------------------------------------

#' Log-likelihood of a model
#'
#' @param model A `likelyr_model`.
#' @param theta The model's parameter, in the form the model documents.
#' @param data Data in the model's form. Usually the model's own data; for the branch objective, the expected data
#'   under \eqn{\omega} (non-integer).
#' @return One number: log L(theta; data).
#' @noRd
log_lik <- function(model, theta, data) UseMethod("log_lik")

#' Gradient of the log-likelihood with respect to theta
#'
#' Used by the branch solver (with the chain rule into eta): analytic gradients are faster and more accurate than
#' numerical ones over the millions of evaluations in one integrated likelihood. Like log_lik(), it must accept
#' non-integer data. A hot-path function: no checks inside (STYLE.md).
#'
#' @param model A `likelyr_model`.
#' @param theta The model's parameter.
#' @param data Data in the model's form (often expected data, non-integer).
#' @return The gradient, a vector the length of theta.
#' @noRd
log_lik_grad <- function(model, theta, data) UseMethod("log_lik_grad")

#' Expected data under a parameter value
#'
#' E_ω[data], the data the model expects at parameter `omega`. With linear_in_data = TRUE, the branch objective is
#' exactly log_lik(model, theta, expected_data(model, omega)).
#'
#' @param model A `likelyr_model`.
#' @param omega A parameter value (a point on the level set).
#' @return Data in the model's form (non-integer in general).
#' @noRd
expected_data <- function(model, omega) UseMethod("expected_data")

#' The MLE of the full parameter
#'
#' @param model A `likelyr_model`.
#' @return theta_hat, in the model's documented form.
#' @noRd
theta_hat <- function(model) UseMethod("theta_hat")

#' Number of observations in the observed data
#'
#' Used to scale the branch objective (E_omega[l] / n), so the solver's tolerances mean the same for any sample size
#' (DESIGN-DECISIONS.md §4).
#'
#' @param model A `likelyr_model`.
#' @return One positive number (e.g. the total count for the multinomial).
#' @noRd
n_obs <- function(model) UseMethod("n_obs")

#' Number of parameters in a model's theta
#'
#' The length of the model's parameter vector `theta`, e.g. the number of categories \eqn{J} for [multinomial()].
#' Exported so a [psi_range()] can depend on the model, e.g. `function(model) c(0, log(n_params(model)))`.
#'
#' @param model A model, e.g. from [multinomial()].
#' @return One whole number.
#' @examples
#' n_params(multinomial(counts = c(wren = 25, robin = 18, jay = 11, finch = 6))) # 4
#' @export
n_params <- function(model) UseMethod("n_params")

#' Points on the edge of the parameter space
#'
#' Used to check that a user's psi handles the edges (e.g. a zero probability in the multinomial).
#'
#' @param model A `likelyr_model`.
#' @return A list of theta values on the boundary of the parameter space.
#' @noRd
boundary_points <- function(model) UseMethod("boundary_points")

#' Dimension of eta, the unconstrained coordinates
#'
#' @param model A `likelyr_model`.
#' @return The length of `eta` (e.g. J - 1 for the multinomial: the simplex has one constraint).
#' @noRd
eta_dim <- function(model) UseMethod("eta_dim")

#' Map from the unconstrained coordinates eta to theta
#'
#' Everything downstream of the user's psi (gradients in log pi, the sampler, branch solving) works in eta, so the
#' sum-to-one kind of constraint never has to be handled separately. See DESIGN-DECISIONS.md §3.
#'
#' @param model A `likelyr_model`.
#' @param eta A vector of length eta_dim(model).
#' @return theta, in the model's documented form, inside the parameter space.
#' @noRd
theta_from_eta <- function(model, eta) UseMethod("theta_from_eta")

#' Map from theta to the unconstrained coordinates eta
#'
#' The inverse of theta_from_eta() on the interior of the parameter space.
#'
#' @param model A `likelyr_model`.
#' @param theta A point in the interior of the parameter space.
#' @return eta, a vector of length eta_dim(model).
#' @noRd
eta_from_theta <- function(model, theta) UseMethod("eta_from_theta")

#' Jacobian of theta with respect to eta
#'
#' Used for the chain rule: grad_eta psi = t(J) %*% grad_theta psi. This discards the meaningless component of a
#' theta-gradient on a constrained space (e.g. along (1, ..., 1) on the simplex).
#'
#' @param model A `likelyr_model`.
#' @param eta A vector of length eta_dim(model).
#' @return The matrix d theta / d eta, n_params(model) rows by eta_dim(model) columns.
#' @noRd
theta_jacobian <- function(model, eta) UseMethod("theta_jacobian")

#' Is a parameter value in the parameter space at all (interior or edge)?
#'
#' Used where users evaluate the likelihood at a theta they chose (L(ex)(theta)): a theta outside the space (e.g.
#' probabilities not summing to 1) would give a meaningless number. Not used in hot paths: the package's own theta
#' values come from theta_from_eta(), which only produces valid points.
#'
#' @param model A `likelyr_model`.
#' @param theta A numeric vector of length n_params(model).
#' @return TRUE or FALSE.
#' @noRd
in_parameter_space <- function(model, theta) UseMethod("in_parameter_space")

#' Is a parameter value strictly inside the parameter space?
#'
#' The theta <-> eta maps only exist in the interior, so checks that work in eta (gradients) use this to pick their
#' points.
#'
#' @param model A `likelyr_model`.
#' @param theta A point in the parameter space.
#' @return TRUE if theta is in the interior, FALSE if it's on the edge.
#' @noRd
in_interior <- function(model, theta) UseMethod("in_interior")

#' Points near a parameter value
#'
#' A few points close to `theta`, strictly inside the parameter space (only the model knows how to stay inside it),
#' even when `theta` itself is on the edge: gradient checks work in eta, which only exists in the interior.
#' Used only as test inputs, never in any computed result: by check_model() (non-integer data; the MLE is a
#' maximum) and check_estimand() (psi and its gradient behave around theta_hat).
#'
#' Must be deterministic (no random numbers): validation must be reproducible and must not disturb the user's
#' random number stream.
#'
#' @param model A `likelyr_model`.
#' @param theta A point in the parameter space.
#' @return A non-empty list of theta values near `theta`, each different from it.
#' @noRd
nearby_points <- function(model, theta) UseMethod("nearby_points")

#' The model's default distribution of omega
#'
#' @param model A `likelyr_model`.
#' @return A `likelyr_omega_dist`, or `NULL` if the model has no default (e.g. model_def()).
#' @noRd
default_omega_dist <- function(model) UseMethod("default_omega_dist")

#' Generate one dataset
#'
#' For simulation (§5a). Can stay unimplemented for the thin slice, but every model must eventually provide it.
#'
#' @param model A `likelyr_model`.
#' @param theta The true parameter.
#' @param n The sample size.
#' @return Data in the model's form.
#' @noRd
generate_data <- function(model, theta, n) UseMethod("generate_data")

# Default methods ----------------------------------------------------------
#
# Each generic's default is a safety net: it turns "this model class forgot to implement the generic" into a clear
# error, instead of R's "no applicable method". Fail loudly, never fall back.

#' @noRd
#' @exportS3Method
log_lik.default <- function(model, theta, data) {
  stop(
    "model class `", class(model)[1], "` doesn't implement log_lik(). ",
    "Define log_lik.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
log_lik_grad.default <- function(model, theta, data) {
  stop(
    "model class `", class(model)[1], "` doesn't implement log_lik_grad(). ",
    "Define log_lik_grad.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
expected_data.default <- function(model, omega) {
  stop(
    "model class `", class(model)[1], "` doesn't implement expected_data(). ",
    "Define expected_data.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
n_obs.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement n_obs(). ",
    "Define n_obs.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
theta_hat.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement theta_hat(). ",
    "Define theta_hat.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
n_params.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement n_params(). ",
    "Define n_params.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
boundary_points.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement boundary_points(). ",
    "Define boundary_points.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
eta_dim.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement eta_dim(). ",
    "Define eta_dim.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
theta_from_eta.default <- function(model, eta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement theta_from_eta(). ",
    "Define theta_from_eta.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
eta_from_theta.default <- function(model, theta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement eta_from_theta(). ",
    "Define eta_from_theta.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
theta_jacobian.default <- function(model, eta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement theta_jacobian(). ",
    "Define theta_jacobian.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
in_parameter_space.default <- function(model, theta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement in_parameter_space(). ",
    "Define in_parameter_space.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
in_interior.default <- function(model, theta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement in_interior(). ",
    "Define in_interior.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
nearby_points.default <- function(model, theta) {
  stop(
    "model class `", class(model)[1], "` doesn't implement nearby_points(). ",
    "Define nearby_points.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

# A model with no default ω distribution returns NULL from its OWN method. This default is only reached when the
# method is missing altogether, so it must stop, never return NULL: otherwise a forgotten method would masquerade as
# "this model has no default" and the user would get the wrong error.
#' @noRd
#' @exportS3Method
default_omega_dist.default <- function(model) {
  stop(
    "model class `", class(model)[1], "` doesn't implement default_omega_dist(). ",
    "Define default_omega_dist.", class(model)[1], "() for this model ",
    "(returning NULL if the model has no default).",
    call. = FALSE
  )
}

#' @noRd
#' @exportS3Method
generate_data.default <- function(model, theta, n) {
  stop(
    "model class `", class(model)[1], "` doesn't implement generate_data(). ",
    "Define generate_data.", class(model)[1], "() for this model.",
    call. = FALSE
  )
}

# Builder ------------------------------------------------------------------

#' Low-level model builder
#'
#' Assembles a model object from already-checked parts. Called by concrete constructors such as multinomial().
#'
#' @param data The model's data, in its own form (e.g. a count vector).
#' @param linear_in_data `TRUE` if log L is linear in the data, so plugging in expected data is exact.
#' @param concave `TRUE` if log L is concave in the solver's coordinates (tells the branch solver its risk).
#' @param theta_space A label for the parameter space, e.g. `"simplex"`. Used to check that an omega_dist's base
#'   lives in the same space.
#' @param ... Further model-specific fields (plain data only).
#' @param class The concrete class, e.g. `"likelyr_multinomial"`.
#' @return An object of class `c(class, "likelyr_model")`.
#' @noRd
new_model <- function(data, linear_in_data, concave, theta_space, ..., class) {
  structure(
    list(
      data = data,
      linear_in_data = linear_in_data,
      concave = concave,
      theta_space = theta_space,
      ...
    ),
    class = c(class, "likelyr_model")
  )
}

# Validation ---------------------------------------------------------------

#' Check a model's structure
#'
#' Runs in every model constructor (and again in experiment()), so a structurally broken model can't be used.
#' Cheap: it checks fields and types only, never evaluates the model's math. The math is checked by check_model().
#'
#' Fails loudly: each failed check names the check and the value.
#' @param model A `likelyr_model`.
#' @return `model`, invisibly.
#' @noRd
validate_model <- function(model) {
  # 1. It's a model. is.list() too, since the class attribute alone could be attached to anything, and the checks
  #    below need names() and [[ ]] to work.
  if (!is.list(model) || !inherits(model, "likelyr_model")) {
    stop(
      "`model` must be a likelyr model (e.g. from multinomial()), not an object of class `",
      class(model)[1], "`.",
      call. = FALSE
    )
  }

  # 2. Every field new_model() promises is present. Checked by name, not with is.null(model$x): `$` partially
  #    matches names, and all missing fields are reported at once.
  required <- c("data", "linear_in_data", "concave", "theta_space")
  missing <- setdiff(required, names(model))
  if (length(missing) > 0) {
    stop(
      "model of class `", class(model)[1], "` is missing field(s): ",
      paste0("`", missing, "`", collapse = ", "), ". Build models with new_model().",
      call. = FALSE
    )
  }

  # 3. Field types. The form of `data` is model-specific, so only its presence is checked here; each model's own
  #    constructor checks its contents.
  if (is.null(model[["data"]])) {
    stop("model of class `", class(model)[1], "` has no data (`data` is NULL).", call. = FALSE)
  }
  for (flag in c("linear_in_data", "concave")) {
    value <- model[[flag]]
    if (!is.logical(value) || length(value) != 1 || is.na(value)) {
      stop(
        "model field `", flag, "` must be a single TRUE or FALSE, not ",
        paste(format(value), collapse = ", "), " (class `", class(value)[1], "`).",
        call. = FALSE
      )
    }
  }
  theta_space <- model[["theta_space"]]
  if (!is.character(theta_space) || length(theta_space) != 1 || is.na(theta_space) || !nzchar(theta_space)) {
    stop(
      "model field `theta_space` must be a single non-empty string (e.g. \"simplex\"), not ",
      paste(format(theta_space), collapse = ", "), ".",
      call. = FALSE
    )
  }

  invisible(model)
}

#' Check a model's math
#'
#' Evaluates the model's methods to catch bugs before any real computation: the log-likelihood is finite at the
#' MLE, accepts non-integer data, and theta_hat() is a maximum.
#'
#' Who runs it: for built-in models (the multinomial, later Poisson), the test suite, once, since it tests the
#' package's own code; it is NOT run every time a user builds a model. For user-supplied models (model_def(), later),
#' it runs at construction, since the package can't know in advance whether the user's code is right.
#'
#' Fails loudly: each failed check names the check, where it was evaluated, and the value.
#' @param model A `likelyr_model` (already structurally valid).
#' @return `model`, invisibly.
#' @noRd
check_model <- function(model) {
  validate_model(model)

  # 1. The log-likelihood is finite at the MLE.
  theta_mle <- theta_hat(model)
  data <- model[["data"]]
  ll_mle <- probe_log_lik(model, theta_mle, data, "at the MLE, with the model's own data")

  # 2. It accepts non-integer data.
  # ESTIMAND: the branch objective depends on this. Data like n·ω is non-integer; a log_lik that returns 0, -Inf or
  #           NaN for it (dbinom()/dpois() do, with only a warning) would silently break every branch.
  # Expected data at θ̂ itself can be integer-valued (n·θ̂ = y for the multinomial), so it's taken at nearby points,
  # where it is non-integer in general.
  # Evaluated at θ = ω itself, i.e. log L(ω; E_ω[data]), not at θ̂: when θ̂ is on the edge (a zero count gives
  # θ̂_j = 0) and ω_j > 0, log L(θ̂; E_ω[data]) is -Inf, which is mathematically correct, not a bug, so it must not
  # count as a failure. At θ = ω every category with expected data has positive probability, so a correct model
  # gives a finite value. It's also the kind of evaluation the branches do.
  near <- nearby_points(model, theta_mle)
  if (!is.list(near) || length(near) == 0) {
    stop(
      "nearby_points() for model class `", class(model)[1], "` must return a non-empty list of parameter values.",
      call. = FALSE
    )
  }
  for (omega in near) {
    probe_log_lik(
      model, omega, expected_data(model, omega),
      paste0("at omega = ", format_theta(omega), ", with its own non-integer expected data")
    )
  }

  # 3. The MLE is a maximum (spot check). Can only refute: passing doesn't prove θ̂ is the maximum.
  # The tolerance allows for rounding in log_lik, relative to the size of the log-likelihood.
  tolerance <- 1e-8 * (1 + abs(ll_mle))
  for (theta in near) {
    ll <- probe_log_lik(model, theta, data, paste0("near the MLE, at theta = ", format_theta(theta)))
    if (ll > ll_mle + tolerance) {
      stop(
        "theta_hat() for model class `", class(model)[1], "` is not the maximum: log_lik at theta = ",
        format_theta(theta), " is ", format(ll, digits = 10), ", higher than ", format(ll_mle, digits = 10),
        " at theta_hat = ", format_theta(theta_mle), ". Check theta_hat() and log_lik() for this model.",
        call. = FALSE
      )
    }
  }

  invisible(model)
}

# Validation helpers -------------------------------------------------------

#' Evaluate log_lik for a check, failing loudly on anything but one finite number
#'
#' Warnings are turned into errors: dbinom()/dpois() only *warn* on non-integer data and then return a wrong value,
#' so a warning here means the log-likelihood can't be trusted.
#'
#' @param model A `likelyr_model`.
#' @param theta,data Passed to log_lik().
#' @param where Text saying where it was evaluated, for the error message.
#' @return The log-likelihood: one finite number.
#' @noRd
probe_log_lik <- function(model, theta, data, where) {
  value <- withCallingHandlers(
    log_lik(model, theta, data),
    warning = function(w) {
      stop(
        "log_lik() for model class `", class(model)[1], "` gave a warning ", where, ": ",
        conditionMessage(w), ". Warnings here usually mean the log-likelihood is wrong (e.g. a density that ",
        "rejects non-integer data).",
        call. = FALSE
      )
    }
  )
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value)) {
    stop(
      "log_lik() for model class `", class(model)[1], "` must return one finite number ", where, ", but returned ",
      paste(format(value), collapse = ", "), ".",
      call. = FALSE
    )
  }
  value
}

#' Format a parameter value for an error message
#'
#' @param theta A parameter value.
#' @return A string such as "(0.4, 0.3, 0.2, 0.1)".
#' @noRd
format_theta <- function(theta) {
  paste0("(", paste(format(theta, digits = 4), collapse = ", "), ")")
}

# Methods ------------------------------------------------------------------

#' Print a model
#'
#' Prints the one-line description from format(). Each concrete model gives its own format() method (e.g.
#' "multinomial, 4 categories, n = 60"); the fallback below names the class and the model's properties.
#'
#' @param x A `likelyr_model`.
#' @param ... Unused.
#' @return `x`, invisibly.
#' @noRd
#' @export
print.likelyr_model <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @noRd
#' @export
format.likelyr_model <- function(x, ...) {
  paste0(
    sub("^likelyr_", "", class(x)[1]), " model",
    " (parameter space: ", x[["theta_space"]],
    if (isTRUE(x[["linear_in_data"]])) "; linear in the data" else "; not linear in the data",
    ")"
  )
}
