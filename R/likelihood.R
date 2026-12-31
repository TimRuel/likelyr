# likelihood.R
#
# L(ex): the experiment's likelihood as a callable function of the full parameter θ, with the experiment attached.
# It's what profile() and integrate() operate on, so the code reads like the math: profile(L(ex)), integrate(L(ex)).
#
# Layer:  definition
# Design: DESIGN-DECISIONS.md §5 (L(ex), and profile()/integrate() taking a likelihood)
#
# Rules this file keeps:
#   - L(ex) is created on demand and never stored in the experiment (experiments hold no session-only closures, so
#     they stay saveable and declarative).
#   - The likelihood is the model's log_lik() at the model's own data; L() adds no math of its own.
#   - It is a likelihood up to a constant factor (e.g. the multinomial coefficient is left out). Only ratios and
#     differences of log-likelihoods are meaningful, which is all profiling, integrating and LR intervals use.
#   - It holds a copy of the experiment as it was when L() was called; the documented form takes it fresh each time:
#     profile(L(ex)).

# Constructor --------------------------------------------------------------

#' The likelihood of an experiment
#'
#' Returns the likelihood of the experiment's model at its data, as a function of the full parameter
#' \eqn{\theta}, with the experiment attached. Profile and integrated likelihoods are computed from it:
#' `profile(L(ex))`, `integrate(L(ex))`.
#'
#' The likelihood is defined up to a constant factor (constants such as the multinomial coefficient are left out),
#' which doesn't affect profiling, integrating or likelihood-ratio intervals.
#'
#' @param ex An experiment, from [experiment()].
#'
#' @return A function `function(theta, log = FALSE)` of class `likelyr_likelihood`, giving
#'   \eqn{L(\theta; y)} (or \eqn{\log L} with `log = TRUE`, which is usually what you want: the likelihood itself
#'   underflows to 0 for moderate data). The experiment is attached as `attr(, "experiment")`.
#'
#' @seealso [experiment()]
#' @examples
#' # See experiment() for building `ex`; then:
#' # lik <- L(ex)
#' # lik(c(0.4, 0.3, 0.2, 0.1), log = TRUE)
#' @export
L <- function(ex) {
  # 1. ex is an experiment, and still valid. It may have been edited after experiment() built it, loaded from an
  #    older saved version, or assembled by hand, so the validators run again. This is the boundary: L() is called
  #    once per profile()/integrate(), so it costs nothing measurable. Nothing downstream re-checks in its inner loops.
  if (missing(ex)) {
    stop("`ex` is required: an experiment from experiment(), e.g. profile(L(ex)).", call. = FALSE)
  }
  validate_experiment(ex)

  # 2. The function of theta. For users evaluating the likelihood by hand, so theta is checked on every call: a theta
  #    of the wrong length, or off the parameter space (e.g. probabilities not summing to 1), would otherwise give a
  #    meaningless number. Internal hot paths never call this; they call the model's log_lik() directly (STYLE.md).
  model <- ex[["model"]]
  lik <- function(theta, log = FALSE) {
    check_numeric_vector(theta, arg = "theta")
    if (length(theta) != n_params(model)) {
      stop(
        "`theta` must have ", n_params(model), " entries (one per parameter of this model), not ", length(theta), ".",
        call. = FALSE
      )
    }
    if (!in_parameter_space(model, theta)) {
      stop(
        "`theta` = ", format_theta(theta), " is outside the parameter space of this model (",
        model[["theta_space"]], ").",
        call. = FALSE
      )
    }
    check_flag(log, arg = "log")
    value <- log_lik(model, theta, model[["data"]])
    if (log) value else exp(value)
  }

  # 3. Attach the experiment and the class, and return.
  structure(lik, class = c("likelyr_likelihood", "function"), experiment = ex)
}

# Accessor -----------------------------------------------------------------

#' The experiment a likelihood came from
#'
#' Used by profile() and integrate(): they read every choice (model, estimand, omega_dist, control, grid) from here.
#'
#' Fails loudly: anything that isn't a likelyr_likelihood with an experiment attached is an error.
#' @param lik A `likelyr_likelihood`, from L().
#' @return The attached `likelyr_experiment`.
#' @noRd
likelihood_experiment <- function(lik) {
  if (!inherits(lik, "likelyr_likelihood")) {
    stop(
      "expected a likelihood from L(ex), e.g. profile(L(ex)), not ", describe_value(lik), ".",
      call. = FALSE
    )
  }
  ex <- attr(lik, "experiment")
  if (!inherits(ex, "likelyr_experiment")) {
    stop("this likelihood has no experiment attached; create it with L(ex).", call. = FALSE)
  }
  ex
}

# Methods ------------------------------------------------------------------

#' @export
print.likelyr_likelihood <- function(x, ...) {
  # Without this method, printing would show the function's source code, which is meaningless to a user.
  ex <- likelihood_experiment(x)
  cat(
    "Likelihood L(theta; y): ", format(ex[["model"]]), "\n",
    "  Parameter of interest: ", ex[["estimand"]][["name"]], ", estimate ", format(ex[["psi_hat"]], digits = 4),
    " (maximum likelihood)\n",
    "  Use profile(L(ex)) or integrate(L(ex)); evaluate with L(ex)(theta, log = TRUE).\n",
    sep = ""
  )
  invisible(x)
}
