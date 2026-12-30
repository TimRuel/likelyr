# utils.R
#
# Small helpers shared across the package: assertion helpers for argument checks (so every check fails with the
# same kind of message), and numerical tools (log-sum-exp, numerical gradients).
#
# Layer:  numerics
# Design: STYLE.md (Validation, Error messages)
#
# Rules this file keeps:
#   - Every assertion helper takes the argument's name (`arg`), so its message names the argument and says what it
#     got: "`draws` must be a positive whole number, not -5."
#   - Assertion helpers return their input invisibly on success and stop otherwise (call. = FALSE).
#   - Numerical tools never hide a failure: a non-finite result is returned as such or is an error, never replaced.

# Describing values ----------------------------------------------------------

#' Describe a value for an error message
#'
#' Short, readable descriptions of what an argument actually was: "-5", "\"abc\"", "NULL",
#' "a numeric vector of length 3", "a function", "an object of class `data.frame`".
#'
#' @param x Any value.
#' @return One string.
#' @noRd
describe_value <- function(x) {
  # Most specific first: several of these tests overlap (a factor is also an integer vector; a data frame is also
  # a list), so the order decides which description wins.

  if (is.null(x)) {
    return("NULL")
  }
  if (is.function(x)) {
    return("a function")
  }

  # Anything with a class attribute (factor, Date, data.frame, likelyr objects...) is described by its class, before
  # the generic vector tests below would describe its internal storage instead.
  if (is.object(x)) {
    return(paste0("an object of class `", class(x)[1], "`"))
  }

  if (is.list(x)) {
    return(paste0("a list of length ", length(x)))
  }

  if (is.atomic(x)) {
    type <- mode(x) # "numeric" for both integer and double, which reads better than typeof()'s "double"

    if (!is.null(dim(x))) {
      return(paste0("a ", type, " matrix of dimension ", paste(dim(x), collapse = " x ")))
    }
    if (length(x) == 0) {
      return(paste0("an empty ", type, " vector"))
    }
    if (length(x) > 1) {
      return(paste0("a ", type, " vector of length ", length(x)))
    }

    # A single value: show the value itself. NaN before NA, since is.na(NaN) is also TRUE, and NaN is what a broken
    # psi or log-likelihood typically returns.
    if (is.numeric(x) && is.nan(x)) {
      return("NaN")
    }
    if (is.na(x)) {
      return("NA")
    }
    if (is.character(x)) {
      # Long strings are shortened so one bad argument can't flood the message.
      if (nchar(x) > 40) {
        x <- paste0(substr(x, 1, 37), "...")
      }
      return(encodeString(x, quote = "\""))
    }
    return(format(x, digits = 6))
  }

  # Catch-all for what's left (environments, symbols, calls, ...).
  paste0("an object of type `", typeof(x), "`")
}


# Assertions -----------------------------------------------------------------

#' Check for a single non-empty string
#'
#' @param x The value to check.
#' @param arg The argument's name, for the message.
#' @return `x`, invisibly.
#' @noRd
check_string <- function(x, arg) {
  # The tests are joined with &&, which stops at the first FALSE. That order matters: is.na(x) and nzchar(x) are
  # only safe to ask once x is known to be a single string (on a vector they return several values, and if() needs
  # exactly one).
  ok <- is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  if (!ok) {
    stop("`", arg, "` must be a single non-empty string, not ", describe_value(x), ".", call. = FALSE)
  }
  invisible(x)
}

#' Check for a single TRUE or FALSE
#'
#' @param x The value to check.
#' @param arg The argument's name, for the message.
#' @return `x`, invisibly.
#' @noRd
check_flag <- function(x, arg) {
  ok <- is.logical(x) && length(x) == 1 && !is.na(x)
  if (!ok) {
    stop("`", arg, "` must be a single TRUE or FALSE, not ", describe_value(x), ".", call. = FALSE)
  }
  invisible(x)
}

#' Check that a user-supplied function fits the way the package will call it
#'
#' For functions a user hands to the package (psi, its gradient, later model_def() and custom omega-base functions,
#' and functions named in a YAML config). It does not restrict how functions are written in general: it checks one
#' thing, that the package's call will work.
#'
#' The caller states how it will call the function, through `n_args`, and the function passes if it can be called
#' with exactly that many arguments:
#'   - `n_args = NULL`: only "is it a function?" is checked; any argument list is fine.
#'   - `n_args = 0`: the package will call `f()`. `function()` passes; `function(theta)` fails (theta would be
#'     missing).
#'   - `n_args = 1`: the package will call `f(theta)`, as it does for psi. Then:
#'       passes  function(theta)                 the plain case
#'       passes  function(theta, x0 = c(...))    extra arguments with defaults (a natural way to keep constants
#'                                               self-contained)
#'       passes  function(theta, ...)            `...` absorbs nothing and does no harm
#'       passes  sum                             primitives (their arguments are read through args(), since
#'                                               formals() is NULL for them)
#'       fails   function(theta, y)              y has no default, so f(theta) would error
#'       fails   function()                      it can't receive theta, so f(theta) would error ("unused argument")
#'
#' @param x The value to check.
#' @param n_args The number of arguments the package will pass when it calls `x`, or `NULL` to check only that `x`
#'   is a function.
#' @param arg The argument's name, for the message.
#' @return `x`, invisibly.
#' @noRd
check_function <- function(x, n_args = NULL, arg) {
  if (!is.function(x)) {
    stop("`", arg, "` must be a function, not ", describe_value(x), ".", call. = FALSE)
  }
  if (is.null(n_args)) {
    return(invisible(x))
  }

  # formals() is NULL for primitives such as sum; args() gives them an ordinary argument list. If even args() has
  # nothing (a few special primitives), the arguments can't be inspected, so there's nothing to refute: accept.
  fmls <- formals(args(x))
  if (is.null(fmls) && is.primitive(x)) {
    return(invisible(x))
  }

  arg_names <- names(fmls)
  has_dots <- "..." %in% arg_names
  named <- setdiff(arg_names, "...")
  # An argument is required if it has no default. In formals(), a missing default is the "empty symbol".
  required <- named[vapply(fmls[named], function(d) identical(d, quote(expr = )), logical(1))]

  too_many_required <- length(required) > n_args
  too_few_slots <- length(named) < n_args && !has_dots
  if (too_many_required || too_few_slots) {
    signature <- paste0("function(", paste(arg_names, collapse = ", "), ")")
    stop(
      "`", arg, "` must be a function that can be called with ", n_args, " argument",
      if (n_args == 1) "" else "s", ", but it is ", signature,
      if (too_many_required) {
        paste0(
          ", which requires ", length(required), ": ", paste(required, collapse = ", "),
          ". Give any extra arguments default values."
        )
      } else {
        paste0(", which takes ", length(named), ". Add the missing argument", if (n_args - length(named) > 1) "s", ".")
      },
      call. = FALSE
    )
  }
  invisible(x)
}

#' Check for a single positive whole number
#'
#' Accepts 5 and 5L; rejects 5.5, 0, -1, NA, Inf, and vectors.
#'
#' @param x The value to check.
#' @param arg The argument's name, for the message.
#' @return `x`, invisibly.
#' @noRd
check_count <- function(x, arg) {
  # is.numeric() first: without it TRUE would pass (TRUE > 0 and round(TRUE) == TRUE) and "5" would compare as text.
  # is.finite() before the comparisons: it rejects NA, NaN and Inf in one go (Inf would otherwise pass as "whole").
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) && x > 0 && x == round(x)
  if (!ok) {
    stop("`", arg, "` must be a positive whole number, not ", describe_value(x), ".", call. = FALSE)
  }
  invisible(x)
}

#' Check for a single finite number in a range
#'
#' @param x The value to check.
#' @param arg The argument's name, for the message.
#' @param lower,upper Bounds. Default: any finite number.
#' @param inclusive Whether the bounds themselves are allowed. E.g. a tolerance is (0, Inf): lower = 0,
#'   inclusive = FALSE; the concentration threshold is (0, 1).
#' @return `x`, invisibly.
#' @noRd
check_number <- function(x, arg, lower = -Inf, upper = Inf, inclusive = TRUE) {
  # The bounds are only compared once x is known to be a single finite number: on a string, a vector or NA the
  # comparisons would error or give NA, so they sit inside the same && chain, after the type tests.
  ok <- is.numeric(x) && length(x) == 1 && is.finite(x) &&
    if (inclusive) x >= lower && x <= upper else x > lower && x < upper
  if (!ok) {
    stop("`", arg, "` must be ", describe_range(lower, upper, inclusive), ", not ", describe_value(x), ".",
      call. = FALSE
    )
  }
  invisible(x)
}

#' Describe the allowed range of a number for an error message
#'
#' `"a finite number"`, `"a number > 0"`, `"a number >= 0"`, `"a number in (0, 1)"`, `"a number in [0, 1]"`.
#'
#' @param lower,upper,inclusive As in check_number().
#' @return One string.
#' @noRd
describe_range <- function(lower, upper, inclusive) {
  has_lower <- is.finite(lower)
  has_upper <- is.finite(upper)
  if (!has_lower && !has_upper) {
    return("a finite number")
  }
  if (has_lower && has_upper) {
    brackets <- if (inclusive) c("[", "]") else c("(", ")")
    return(paste0("a number in ", brackets[1], format(lower), ", ", format(upper), brackets[2]))
  }
  if (has_lower) {
    return(paste0("a number ", if (inclusive) ">= " else "> ", format(lower)))
  }
  paste0("a number ", if (inclusive) "<= " else "< ", format(upper))
}

#' Check for a vector of finite numbers
#'
#' @param x The value to check.
#' @param arg The argument's name, for the message.
#' @param min_length The fewest elements allowed.
#' @param increasing If TRUE, the values must be strictly increasing (e.g. the psi grid: sorted, no duplicates).
#' @return `x`, invisibly.
#' @noRd
check_numeric_vector <- function(x, arg, min_length = 1, increasing = FALSE) {
  # Three stages, each with its own message, because "which element is wrong" is more useful than "something is".

  # 1. A plain numeric vector, long enough. Matrices are numeric too, so dim() rules them out.
  if (!is.numeric(x) || !is.null(dim(x)) || length(x) < min_length) {
    stop(
      "`", arg, "` must be a numeric vector of length ", min_length, " or more, not ", describe_value(x), ".",
      call. = FALSE
    )
  }

  # 2. Every element finite. The message names the first bad element.
  bad <- which(!is.finite(x))
  if (length(bad) > 0) {
    stop(
      "`", arg, "` must contain only finite numbers, but element ", bad[1], " is ", describe_value(x[bad[1]]),
      if (length(bad) > 1) paste0(" (", length(bad) - 1, " more non-finite element", if (length(bad) > 2) "s", ")"),
      ".",
      call. = FALSE
    )
  }

  # 3. Strictly increasing, if asked. The message names the first pair out of order.
  if (increasing) {
    step <- which(diff(x) <= 0)
    if (length(step) > 0) {
      i <- step[1]
      problem <- if (x[i + 1] == x[i]) {
        paste0("elements ", i, " and ", i + 1, " are equal (", format(x[i]), ")")
      } else {
        paste0("element ", i + 1, " (", format(x[i + 1]), ") is smaller than element ", i, " (", format(x[i]), ")")
      }
      stop("`", arg, "` must be strictly increasing (sorted, no duplicates), but ", problem, ".", call. = FALSE)
    }
  }

  invisible(x)
}

# Random numbers -------------------------------------------------------------

#' Run code with a fixed seed, leaving the user's random number stream untouched
#'
#' For internal checks that use random numbers (e.g. check_shape()): they must be reproducible (same result every
#' run) and must not change what the user's own later runif() / rnorm() calls return. The user's RNG state is saved,
#' the seed set, the code run, and the state restored (or removed again if there was none), even if the code fails.
#'
#' @param seed The seed for the code.
#' @param code The code to run.
#' @return The value of `code`.
#' @noRd
with_preserved_seed <- function(seed, code) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) {
    saved <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  }
  on.exit(
    if (had_seed) {
      assign(".Random.seed", saved, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    },
    add = TRUE
  )
  set.seed(seed)
  code
}

# Numerics -------------------------------------------------------------------

#' Log of a sum of exponentials, computed stably
#'
#' log(sum(exp(x))) without overflow or underflow: shift by max(x) first. Used to average branches on the log scale.
#'
#' Fails loudly on +Inf, NaN or NA in x, and on an empty x. Each means a bug upstream (a log-likelihood of +Inf, a
#' failed branch passed on as NaN/NA, or no branches at all); returning a number would hide it.
#'
#' @param x Numeric vector (may contain -Inf: a term that contributes exp(-Inf) = 0).
#' @return One number. If every element is -Inf, the result is -Inf (a sum of zeros), not NaN.
#' @noRd
log_sum_exp <- function(x) {
  if (!is.numeric(x) || length(x) == 0) {
    stop("log_sum_exp() needs a non-empty numeric vector, not ", describe_value(x), ".", call. = FALSE)
  }
  # -Inf is a legitimate term; anything else non-finite is a bug upstream.
  bad <- which(is.na(x) | x == Inf)
  if (length(bad) > 0) {
    stop(
      "log_sum_exp() got ", describe_value(x[bad[1]]), " at element ", bad[1],
      " (", length(bad), " such element", if (length(bad) > 1) "s", "). Only finite values and -Inf are allowed.",
      call. = FALSE
    )
  }

  m <- max(x)
  # All -Inf: every term is exp(-Inf) = 0, so the sum is 0 and its log is -Inf. Without this, x - m would be
  # -Inf - (-Inf) = NaN.
  if (m == -Inf) {
    return(-Inf)
  }
  # Shift by the largest term, so the largest exponential is exp(0) = 1: nothing overflows, and the sum is at least 1,
  # so its log never underflows.
  m + log(sum(exp(x - m)))
}

#' Numerical gradient by central differences
#'
#' Used when the user gives no gradient for psi, and to check a gradient they do give. Call it in unconstrained
#' coordinates (eta), so f is never evaluated off the parameter space (DESIGN-DECISIONS.md §3).
#'
#' Error is O(h^2) per component.
#'
#' Fails loudly: if f is non-finite at any evaluation point, that's an error naming the point, not a gradient
#' with NaN entries.
#'
#' @param f A function of one vector argument returning one number.
#' @param x The point at which to differentiate.
#' @param h Step size, per component or one number. Default: scaled to each component's size,
#'   e.g. 1e-5 * (1 + abs(x)) (central differences balance truncation error ~h^2 against rounding ~eps/h).
#' @return The gradient, a vector the length of x.
#' @noRd
numerical_gradient <- function(f, x, h = NULL) {
  # 2 * length(x) evaluations of f. If that becomes a bottleneck (large J, many draws), revisit: e.g. require a user
  # gradient for simulations, or reuse evaluations.
  if (is.null(h)) {
    h <- 1e-5 * (1 + abs(x))
  }
  h <- rep_len(h, length(x))

  # Evaluate f at one point, insisting on one finite number (fail loudly: no NaN entries in the gradient).
  eval_at <- function(point) {
    value <- f(point)
    if (!is.numeric(value) || length(value) != 1 || !is.finite(value)) {
      stop(
        "numerical_gradient(): the function returned ", describe_value(value), " at (",
        paste(format(point, digits = 6), collapse = ", "), "); it must return one finite number there.",
        call. = FALSE
      )
    }
    value
  }

  grad <- numeric(length(x))
  for (k in seq_along(x)) {
    up <- x
    down <- x
    up[k] <- x[k] + h[k]
    down[k] <- x[k] - h[k]
    # Divide by the step actually taken, (up[k] - down[k]), not by 2 * h[k]: x[k] + h[k] is rounded to the nearest
    # representable number, and using the true difference removes that rounding from the result.
    grad[k] <- (eval_at(up) - eval_at(down)) / (up[k] - down[k])
  }
  grad
}
