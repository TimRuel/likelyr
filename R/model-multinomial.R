# model-multinomial.R
#
# The multinomial model with no covariates: counts y in J categories, parameter θ = the vector of category
# probabilities. Implements every generic of the model contract (model.R), including the θ ↔ η coordinate maps:
# θ = softmax(V η), with V an orthonormal basis of the sum-zero subspace of R^J, so η has J − 1 free coordinates.
#
# Layer:  definition (the likelihood) and numerics (the coordinate maps)
# Design: DESIGN-DECISIONS.md §2 (E_ω[ℓ]), §3 (gradients in η), §5 (models)
#
# Rules this file keeps:
#   - θ is the probability vector, in the order of the categories as given in `counts`. User estimands are written in
#     terms of it, so this order and meaning never change.
#   - 0·log 0 = 0 everywhere: a category with zero count contributes nothing, even where θ_j = 0. In R, 0 * log(0)
#     is NaN, so this must be handled explicitly.
#   - log_lik() is linear in the data and accepts non-integer counts (E_ω[ℓ](θ) = log_lik(θ; n·ω)). Never dmultinom():
#     it rounds non-integer counts.
#   - The coordinate maps are deterministic and stay inside the simplex.

# Constructor --------------------------------------------------------------

#' Multinomial model
#'
#' A model for counts in \eqn{J} categories. Its parameter `theta` is the vector of category probabilities
#' \eqn{\theta = (\theta_1, \ldots, \theta_J)}, non-negative and summing to 1, in the order of the categories in
#' `counts`. An [estimand()] for this model is a function of that vector.
#'
#' @param counts Non-negative whole numbers, one per category (at least 2). Names, if given, label the categories.
#'   Categories with zero count are allowed. **Defines the estimand** (it is the data).
#'
#' @return An object of class `c("likelyr_multinomial", "likelyr_model")`.
#'
#' @seealso [experiment()], [estimand()]
#' @examples
#' multinomial(counts = c(wren = 25, robin = 18, jay = 11, finch = 6))
#' @export
multinomial <- function(counts) {
  # 1. Check the counts: a finite numeric vector with at least 2 categories, every count a non-negative whole
  #    number, and at least one observation.
  # A one-dimensional table (from table(x), the usual way to get counts in R) is converted to a named vector first;
  # its names are the category labels.
  if (is.table(counts) && length(dim(counts)) == 1) {
    counts <- stats::setNames(as.vector(counts), names(counts))
  }
  check_numeric_vector(counts, "counts", min_length = 2)
  bad <- which(counts < 0 | counts != round(counts))
  if (length(bad) > 0) {
    stop(
      "`counts` must be non-negative whole numbers, but element ", bad[1], " is ", describe_value(counts[bad[1]]),
      ".",
      call. = FALSE
    )
  }
  if (sum(counts) == 0) {
    stop("`counts` must contain at least one observation, but every count is 0.", call. = FALSE)
  }

  # 2. Category labels. They name the entries of theta, which user estimands index, so they must be unambiguous.
  labels <- names(counts)
  if (is.null(labels)) {
    labels <- as.character(seq_along(counts))
  } else if (anyNA(labels) || any(!nzchar(labels)) || anyDuplicated(labels) > 0) {
    stop(
      "`counts` names must be unique and non-empty (they label the categories), but got: ",
      paste0("\"", labels, "\"", collapse = ", "), ". Remove the names or fix them.",
      call. = FALSE
    )
  }

  # 3. Build and validate. Stored as a plain named double vector, whatever came in (integers, a named table, ...).
  #    concave = TRUE: the multinomial log-likelihood is concave in η (canonical exponential family).
  #    Later (§5a): a truth form, multinomial(theta = , n = ), for simulation.
  model <- new_model(
    data = stats::setNames(as.numeric(counts), labels),
    linear_in_data = TRUE,
    concave = TRUE,
    theta_space = "simplex",
    categories = labels,
    class = "likelyr_multinomial"
  )
  validate_model(model)
  model # returned visibly (validate_model() returns invisibly), so the model prints at the console
}

# Likelihood -----------------------------------------------------------------

#' @noRd
#' @exportS3Method
log_lik.likelyr_multinomial <- function(model, theta, data) {
  # ESTIMAND: this is the likelihood the whole method is built on.
  # Σ_j data_j · log θ_j. The multinomial coefficient is constant in θ, so it's left out.
  # Only categories with data_j > 0 contribute: a zero count contributes 0 · log θ_j = 0 even when θ_j = 0, but R
  # computes 0 * log(0) as NaN, so those terms are skipped rather than computed.
  # Where data_j > 0 and θ_j = 0 the term is -Inf: that θ is impossible for these data. That's the correct value, not
  # an error.
  observed <- data > 0
  sum(data[observed] * log(theta[observed]))
}

#' @noRd
#' @exportS3Method
log_lik_grad.likelyr_multinomial <- function(model, theta, data) {
  # d/dθ_j of Σ_k data_k log θ_k is data_j / θ_j. The gradient has one entry per category: categories with
  # data_j = 0 contribute 0 (and skipping them avoids 0 / 0 where θ_j = 0 too). It's in θ; the solver converts it to η
  # with the chain rule, which discards the meaningless (1, ..., 1) component. Hot path: no checks (STYLE.md).
  grad <- numeric(length(theta))
  observed <- data > 0
  grad[observed] <- data[observed] / theta[observed]
  grad
}

#' @noRd
#' @exportS3Method
expected_data.likelyr_multinomial <- function(model, omega) {
  # E_ω[y] = n·ω: the expected count in each category when the probabilities are ω. Non-integer in general.
  # Named like the model's data, so expected data and observed data have the same form.
  n <- sum(model[["data"]])
  stats::setNames(n * omega, names(model[["data"]]))
}

#' @noRd
#' @exportS3Method
theta_hat.likelyr_multinomial <- function(model) {
  # θ̂_j = y_j / n, the observed proportions. Has zeros when categories have zero count: θ̂ then lies on the edge of
  # the simplex (log_lik() handles that; eta_from_theta() can't, since η would be infinite there).
  counts <- model[["data"]]
  counts / sum(counts)
}

#' @noRd
#' @exportS3Method
n_obs.likelyr_multinomial <- function(model) {
  # n, the total count: the number of observations behind the counts.
  sum(model[["data"]])
}

#' @noRd
#' @export
n_params.likelyr_multinomial <- function(model) {
  # J, the number of categories: θ has one probability per category (including categories with zero count).
  length(model[["data"]])
}

# Coordinates ----------------------------------------------------------------
#
# θ = softmax(V η), V = an orthonormal basis of the sum-zero subspace {v : sum(v) = 0} of R^J (J × (J − 1)).
# Orthonormal, so the radial sampler's "uniform direction" in η is well defined; the choice of basis affects only the
# sampler's q, never π (DESIGN-DECISIONS.md §3).

#' Orthonormal basis of the sum-zero subspace of R^J
#'
#' @param J Number of categories.
#' @return A J × (J − 1) matrix V with t(V) %*% V = I and colSums(V) = 0.
#' @noRd
sum_zero_basis <- function(J) {
  # Helmert contrasts: the columns are already orthogonal and sum to zero; dividing each by its length makes them
  # orthonormal. Deterministic: the same J always gives the same V.
  # unname(): contr.helmert() labels the rows "1", ..., "J", and V %*% eta would carry those labels into theta in
  # place of the category names.
  J |>
    stats::contr.helmert() |>
    apply(2, function(x) x / sqrt(sum(x^2))) |>
    unname()
}

#' @noRd
#' @exportS3Method
eta_dim.likelyr_multinomial <- function(model) {
  # J − 1: J probabilities with one constraint (they sum to 1) leave J − 1 free coordinates, one per column of
  # sum_zero_basis(J).
  n_params(model) - 1
}

#' @noRd
#' @exportS3Method
theta_from_eta.likelyr_multinomial <- function(model, eta) {
  # θ = softmax(V η). drop() turns V %*% eta (a J × 1 matrix) into a plain vector.
  z <- drop(sum_zero_basis(n_params(model)) %*% eta)
  # Subtracting max(z) first doesn't change the softmax (it cancels between numerator and denominator), but keeps
  # exp() from overflowing: the largest term becomes exp(0) = 1.
  e <- exp(z - max(z))
  # Strictly inside the simplex for moderate η. For extreme η a small θ_j can underflow to exactly 0; log_lik()
  # handles zeros correctly, so that's acceptable rather than an error.
  stats::setNames(e / sum(e), names(model[["data"]]))
}

#' @noRd
#' @exportS3Method
eta_from_theta.likelyr_multinomial <- function(model, theta) {
  # Only defined in the interior: a zero θ_j would need an infinite η. Stop, naming the category, rather than return
  # -Inf entries. (This happens at θ̂ whenever a category has zero count.)
  zero <- which(theta <= 0)
  if (length(zero) > 0) {
    labels <- names(model[["data"]])
    stop(
      "eta_from_theta(): theta must be strictly positive (inside the simplex), but category \"", labels[zero[1]],
      "\" has probability ", describe_value(unname(theta[zero[1]])),
      if (length(zero) > 1) paste0(" (", length(zero) - 1, " more zero categor", if (length(zero) > 2) "ies" else "y", ")"),
      ". On the edge of the simplex, eta would be infinite.",
      call. = FALSE
    )
  }

  # The inverse of theta = softmax(V eta). Softmax only divides by a normalizing constant, so
  # log(theta) = V eta − c·1 for some constant c. Multiplying by t(V): t(V) V = I (orthonormal columns) and
  # t(V) 1 = 0 (each column sums to zero), so t(V) log(theta) = eta exactly; the constant drops out.
  drop(crossprod(sum_zero_basis(n_params(model)), log(theta)))
}

#' @noRd
#' @exportS3Method
theta_jacobian.likelyr_multinomial <- function(model, eta) {
  # θ = softmax(z) with z = V η. The softmax Jacobian is dθ/dz = diag(θ) − θ θᵀ, and dz/dη = V, so by the chain rule
  # dθ/dη = (diag(θ) − θ θᵀ) V: J rows (one per category), J − 1 columns (one per η coordinate).
  theta <- theta_from_eta(model, eta)
  (diag(theta, nrow = length(theta)) - tcrossprod(theta)) %*% sum_zero_basis(n_params(model))
}

# Points for checks ------------------------------------------------------------

#' @noRd
#' @exportS3Method
boundary_points.likelyr_multinomial <- function(model) {
  # Edge points where user psi functions typically break (log(0), 0/0, ...):
  #   - the J vertices: one θ_j = 1, the rest 0;
  #   - for each j, θ_j = 0 and the other categories equal: exactly one zero category.
  # For J = 2 the second kind are the vertices again, so duplicates are removed.
  J <- n_params(model)
  labels <- names(model[["data"]])
  vertices <- lapply(seq_len(J), function(j) replace(numeric(J), j, 1))
  one_zero <- lapply(seq_len(J), function(j) replace(rep(1 / (J - 1), J), j, 0))
  points <- unique(c(vertices, one_zero))
  lapply(points, stats::setNames, labels)
}

#' @noRd
#' @exportS3Method
nearby_points.likelyr_multinomial <- function(model, theta) {
  # For each category j, move 5% of the way from theta toward a target that leans toward category j: halfway between
  # the vertex e_j and the uniform point u. A weighted average of points on the simplex stays on the simplex, and
  # because u has every entry positive, every point is strictly INSIDE the simplex even when theta has zeros (the
  # contract: gradient checks need interior points). One point per direction gives the MLE spot check
  # (check_model()) a fair chance of finding a higher point if theta_hat() were wrong. Deterministic.
  a <- 0.05
  J <- length(theta)
  u <- rep(1 / J, J)
  points <- lapply(seq_len(J), function(j) (1 - a) * theta + a * (replace(numeric(J), j, 1) + u) / 2)
  # The contract also asks that each point differ from theta; with u in the target that's automatic unless theta
  # already equals a target, so the check stays as a guard.
  keep <- vapply(points, function(p) max(abs(p - theta)) > 1e-12, logical(1))
  lapply(points[keep], stats::setNames, names(model[["data"]]))
}

#' @noRd
#' @exportS3Method
in_parameter_space.likelyr_multinomial <- function(model, theta) {
  # On the simplex: non-negative probabilities summing to 1, up to rounding (theta computed elsewhere, e.g. y / n,
  # sums to 1 only within floating-point error).
  all(theta >= 0) && abs(sum(theta) - 1) < 1e-8
}

#' @noRd
#' @exportS3Method
in_interior.likelyr_multinomial <- function(model, theta) {
  # Interior of the simplex: every probability strictly positive.
  all(theta > 0)
}

# Defaults and simulation ------------------------------------------------------

#' @noRd
#' @exportS3Method
default_omega_dist.likelyr_multinomial <- function(model) {
  # ESTIMAND: the default π for this model, used whenever the user gives no omega_dist (DESIGN-DECISIONS.md §2):
  # Dirichlet(1), flat on the simplex, conditioned on the level set.
  level_set_conditioned(dirichlet(1), space = "theta")
}

#' @noRd
#' @exportS3Method
generate_data.likelyr_multinomial <- function(model, theta, n) {
  # One dataset of n observations with probabilities theta, as a count vector named like the model's data.
  # Used by simulation (§5a); checking n and theta belongs to simulate(), where they come in from the user.
  counts <- drop(stats::rmultinom(1, size = n, prob = theta))
  stats::setNames(as.numeric(counts), names(model[["data"]]))
}

# Methods ------------------------------------------------------------------

#' @noRd
#' @export
format.likelyr_multinomial <- function(x, ...) {
  # e.g. "multinomial, 4 categories (1 with zero count), n = 60"
  counts <- x[["data"]]
  n_zero <- sum(counts == 0)
  paste0(
    "multinomial, ", length(counts), " categories",
    if (n_zero > 0) paste0(" (", n_zero, " with zero count)"),
    ", n = ", format(sum(counts))
  )
}
