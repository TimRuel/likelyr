# likelyr code style

Layout (spacing, indentation, line breaks) is handled by the Air formatter (tidyverse style). This file covers
what a formatter can't decide.

## File header

Every file in `R/` begins with:

```r
# experiment.R
#
# One paragraph: what the file is for.
#
# Layer:  definition | sampling | numerics
# Design: DESIGN-DECISIONS.md §N
#
# Rules this file keeps:
#   - Invariants that would be easy to break by accident, especially any that protect the estimand.
```

- Don't list the file's functions (the list goes stale; the outline view shows them).
- Leave out "Rules" if the file has none.

## Sections

Use foldable section markers, which Positron and RStudio show in the outline:

```r
# Validation -------------------------------------------------------------
```

Not `# =====` banners.

## Roxygen: exported functions

- **Title:** one line, sentence case, no full stop.
- **Description:** what it does, plus anything the user must know before calling it.
- **`@param`:** type, meaning, constraints, and a tag: **Defines the estimand.** or *Numerics only.* where it
  applies.
- **`@return`:** the class and what it contains.
- **`@examples`:** runnable.
- Markdown is on: `[experiment()]` links, backticks for code.
- Math in roxygen uses `\eqn{\psi}`, not Unicode (the PDF manual is built with LaTeX).
- S3 methods are grouped per class with `@rdname`.

## Roxygen: internal functions

Also documented, with `@noRd` (no help page). The point is the **contract**: what the function assumes, what it
guarantees, and how it fails. End with `Guarantees:` / `Fails loudly:` lines where they apply.

## Comments inside functions

1. Explain **why**, not what.
2. When a function follows the method, **number the steps** to mirror the math (`# 1. ...`, `# 2. ...`).
3. Math notation (ψ, θ, ω, E_ω[ℓ]) is fine in `#` comments. Point to the design section for anything non-obvious.
4. Mark every line that encodes the estimand's definition with `# ESTIMAND: ...`, so a search lists them all.
5. No commented-out code. Git keeps the history.
6. One TODO form: `# TODO: ...`.

## Validation

Checks live in helper functions, next to the thing they check, not inline in the function that uses them. Only a
check that belongs to one function alone stays inline.

- **`validate_<thing>(x)`** checks an object **by itself**. It lives in the object's file and runs in the object's
  constructor, so an invalid object can't exist.
- **`check_<thing>(x, context)`** checks an object **against something else** (e.g. an estimand against a model). It
  runs where both exist, typically `experiment()`.
- No dot prefix (`validate_model()`, not `.validate_model()`): in a package, unexported functions are internal anyway.
- Small assertion helpers in `utils.R` cover the repeated patterns (`check_string()`, `check_function()`,
  `check_count()`, ...). Each takes the argument's name (`arg = "name"`) so its message names the argument and
  what it got.
- Validators return their input invisibly on success and stop otherwise.
- **Validate once at the boundary, never in an inner loop.** Functions users call (constructors, `experiment()`,
  `L()`, and what users evaluate by hand, like `L(ex)(theta)`) check their inputs. Hot paths (the branch solver, the
  sampler, aggregation) call internal functions directly, e.g. the model's `log_lik()`, never the user-facing
  wrappers, and add no per-call checks: everything they use was validated up front, and the θ values they create
  come from the package's own maps. A few microseconds per call is invisible to a user but adds up to tens of seconds
  over the millions of evaluations in one integrated likelihood.

## S3 methods

Every S3 method is registered, or R can't find it when the generic is called from outside the package: `@export` for
methods of exported or base generics (`print`, `format`, `n_params`), `@exportS3Method` for methods of internal
generics (`theta_hat`, `log_lik`, ...). Run `devtools::document()` after adding one.

## Error messages

Every check fails loudly (no `tryCatch(..., NULL)`, no `-Inf` or `NA` standing in for a failure). Each message
says **what failed, the offending value, and what to do**, and uses `call. = FALSE`:

```r
stop(
  "estimand gradient disagrees with the numerical gradient at theta = (0.4, 0.3, 0.2, 0.1): ",
  "max relative difference 0.12 (tolerance 1e-4). Check `grad`, or omit it to use the numerical one.",
  call. = FALSE
)
```

## Naming

- Functions and arguments: `snake_case`.
- Classes: `likelyr_<thing>` (e.g. `likelyr_experiment`).
- Internal builders and validators: `new_<thing>()`, `validate_<thing>()`.
