# likelyr rework: decisions and open items (as of 2026-12-20)

Raw material for DESIGN.md. Every decision so far, organized by layer.

**Status tags:**
- **[D]** decided by Tim
- **[P]** proposed, not yet explicitly decided
- **[O]** open
- **[L]** finding about the legacy code, to be fixed in the rework

## 1. Goals and principles

- **[D]** Rework likelyr: simplify it, design it on purpose, and stop changing the method for each application.
- **[D]** It should be accessible to researchers without deep knowledge of programming or statistics, and broad
  enough for many uses without compromising the method.
- **[D] Three layers: definition, sampling, numerics.** Past bugs came from solving numerical or efficiency problems
  inside the definition layer.
- **[D] No thumb on the scale.** The IL should look like a log-likelihood because the definition makes it so, never
  because it was artificially shaped.
  - **Rule:** no step may choose, discard, or modify branches or curves based on how the result looks.
  - **What the definition does and doesn't guarantee:**
    - smoothness is forced by the definition, up to Monte Carlo error;
    - a single peak is plausible but not guaranteed; check and report it, never enforce it;
    - concavity is not a general property of log-likelihoods, because it depends on how ψ is scaled.
- **[D] Fail loudly.** No `tryCatch(..., NULL)` or `-Inf` where a failure means something.
- **[P]** A user can change the estimand only on purpose, through a small, named set of inputs. No numerical setting
  can change it.

## 2. Definition layer

**Core method [D]:**
1. ω ranges over full-parameter points on the level set {ψ(ω) = ψ̂}.
2. **Branch value [D]:** the *global* maximum of E_ω[log L(θ)] subject to g(θ) = ψ, recorded as the **observed** ℓ at
   that θ. The global maximum is chosen by E_ω[ℓ], never by observed ℓ.
3. **IL** = the average of exp(branch) over ω ~ π, using self-normalized importance weights.
4. Intervals come from LR inversion. If the IL has more than one peak, a union of intervals is the honest result.

**π [D]:**
- **Option B:** π is stated per application and reported with every result.
- π is stated as a density through **conditioned constructors**: π = a proper base distribution conditioned on
  ψ(ω) = ψ̂, e.g. `level_set_conditioned(dirichlet(1), space = "theta")`.
- Why the conditioned form:
  - it doesn't depend on coordinates; `space` only says where the base is written;
  - a proper base gives a proper π, except at ψ̂ where ∇ψ = 0, which must be detected and stopped;
  - the base can be sampled directly, so the definition itself can be checked.
- "Uniform on the surface" is **not** offered as a constructor.
- **Default π:** built-in families only; a custom `model_def()` has no default. Defaults may depend on the data.
- **Rule:** π may depend on the data, including ψ̂, but **never on the ψ being evaluated**. One set of ω's and weights
  is shared across the whole ψ grid.
- **[D] Full support (2026-12-27, Tim):** in theory the entire level set Ω_ψ̂ must be possible to sample from. π must
  have positive density at every point of the level set. Guaranteed by construction: π ∝ p(ω)/‖∇ψ(ω)‖ on the level
  set, so a base with positive density on the whole parameter space gives a full-support π (∇ψ is finite, and
  ∇ψ(θ̂) = 0 already stops the run). Enforced by:
  - base constructors accept only full-support bases (no truncated, point-mass or partial-support bases;
    Dirichlet(α) needs α > 0);
  - custom bases: log π must be finite at every draw, else error;
  - the sampler must cover the whole level set too: the radial chart's ray-crossing check (each ray crosses
    {ψ = ψ̂} exactly once), else error.
- **[D] Concentration (2026-12-27, Tim):** uniform isn't required, but π shouldn't put a lot of mass on a small subset
  of the level set. A matter of degree, so it is **measured, always reported, and warned about, never enforced**
  (no-thumb: it's the researcher's definitional choice).
  - **Reported** in `print()` and `diagnostics()`, with Monte Carlo error: (a) a spread fraction, ESS-like:
    1 / (1 + variance of π's density relative to uniform on the surface); 1 = as spread as uniform; (b) **"90% of
    π's mass lies on x% of the level set"**, the directly interpretable one.
  - **Warning** on (b) below a threshold in `likelyr_control()` (only controls the warning, can't change the
    estimand). It fires only when the estimate is clearly below the threshold, not on Monte Carlo noise.
  - Both depend on the coordinates (uniform-on-the-surface does), so the printout names them (η). A rule of
    thumb, not a coordinate-free fact about π.
  - **Separate from weight ESS:** the importance-weight ESS measures whether the sampler q matches π (numerics);
    the spread measures whether π itself is concentrated (definition). Both reported, separately labelled.
  - Dirichlet(1) is flat, so under the default only the conditioning's 1/‖∇ψ‖ factor shapes π.
  - **[O] The threshold:** set by calibration once the sampler exists (default π across entropy/Simpson, J = 3–30,
    ψ̂ from near 0 to near its maximum, vs. clearly concentrated bases like Dirichlet(0.1) and Dirichlet(20)).
    Starting guess: warn if 90% of the mass is on less than 20–30% of the level set. A spread-fraction threshold of
    90% was considered and judged too strict: it means within about ±50% of uniform everywhere, which the default
    itself likely violates at low ψ̂. Tim: may change once we can test.
- **Regression default:** must reduce exactly to the no-effects default (Dirichlet(1) on θ) when the design is
  intercept-only.
  - **[O]** The concrete construction. Candidate: center the covariates, put Dirichlet(1) on θ at the center
    (= the intercepts), and give the slopes a separate proper base (e.g. a Gaussian at the MLE). Check whether it
    depends on how covariates are centered or scaled.

**E_ω[ℓ] [D]:**
- Derived by plugging in expected data wherever that is exact (ℓ linear in the data: exponential families with
  canonical links).
- Otherwise likelyr **errors** until the user chooses `expectation =` from:
  - `"numerical"`: exact per-observation sums or quadrature, for independent observations;
  - `"monte_carlo"`: M simulated datasets, fixed per ω so the objective is deterministic; the Monte Carlo error is
    reported;
  - `"analytic"`: a user-supplied E_loglik, verified against Monte Carlo before use;
  - `"plugin_approx"`: kept, but it's an approximate, different estimand; it must be chosen explicitly and is
    labeled in every result.
- The result always records the expectation method and its error control.
- E_ω is taken **conditional on the covariates**: X is held fixed and only Y is averaged over.

**Estimands with covariates [D]:** both kinds are kept for now. Since there are no built-in estimands (§5), the user
writes either kind inside their own ψ.
- **At a reference point**, e.g. Simpson's index of the category probabilities at a fixed x₀.
- **Averaged over the sample:** the marginal, purer estimand.
  - **[O]** Its numerics. It previously caused heavy numerical problems and slowdowns.

## 3. Sampling layer

- **[D/P]** π (the target) is separate from q (the sampler's proposal). Self-normalized importance weights π/q connect
  them; normalizing constants cancel.
- **[P] Radial-chart sampler in η:**
  - q can be computed at every point, and the sampler reaches any proper π when the level set is star-shaped.
  - It factors along flat directions (MLR and fixed effects: a cylinder-shaped level set).
- **[L]** The current projection samplers have a q that can't be computed, so they can't be reweighted. They must be
  replaced.
- **Hand-derived, still to be tested:**
  - entropy and Simpson are monotone along rays softmax(t·u), via dH/dt = −t·Var_p(u) and
    d/dt Σp² = 2·Cov_p(p, u);
  - a weighted sum of rates is convex in β.
- **[P] Pipeline:** validate the base → change of variables to η → log π = log p_η − log‖∇_η ψ‖ → q from the radial
  chart → log w = log π − log q.
- **[D] Gradients are used in η, the unconstrained coordinates (2026-12-28).** The user writes ψ and its gradient in
  θ; the package converts with the chain rule through the model's θ ↔ η map: ∇_η ψ = (∂θ/∂η)ᵀ ∇_θ ψ. This
  discards the meaningless component of a θ-gradient on a constrained space automatically (on the simplex, adding a
  constant to every entry of ∇_θ ψ leaves ∇_η ψ unchanged), so no separate projection step exists.
  - **Consistency rule (affects the estimand):** π's density, the sampler's q and the gradient norm in log π must
    all be in the **same coordinates**. Mixing them (e.g. a θ-norm with an η-sampler) silently gives a different
    π. Working in η everywhere downstream makes this the default.
  - The ∇ψ(θ̂) ≠ 0 check and the user-vs-numerical gradient comparison are done on ∇_η ψ too (an unprojected
    θ-gradient is nonzero at the uniform point even though entropy is at a critical point there, so a θ-check
    would miss exactly the case it exists for).
  - The θ ↔ η maps and the Jacobian ∂θ/∂η are **model generics** (the model knows its space); `coords.R` is no
    longer multinomial-specific. The multinomial implements them with softmax and an orthonormal sum-zero basis.
  - Rejected: projecting the θ-gradient through a model generic (equivalent if used consistently, but adds a
    generic on top of the coordinate maps the sampler needs anyway); switching on `theta_space` inside
    `estimand.R` (puts parameter-space knowledge in estimand code).
- **[P] Verifying π:**
  - **Always on, cheap:** contract checks; Pareto-k̂ (≥ 1 means improper); ESS(ψ) and k̂(ψ) at every grid point;
    ray-crossing counts.
  - **`verify_pi()`, expensive:** a second, independent sampler; the thin-shell rejection check; stability as the
    number of draws grows.
  - **Results show:** π plus an interpretable summary, ESS and k̂.
  - **[O]** Which checks stop the run and which only warn. Whether `verify_pi()` is mandatory for a custom base.

## 4. Numerics layer

**Branch solving:**
- **[D] (2026-12-31) The solver is a general constrained optimizer: `nloptr::auglag()`** (Tim: the function he has
  had the most success with; alternatives need a strong case). Not the multinomial-specific two-root enumeration,
  which stays as a test oracle. One solver serves every model, so it works through the model contract only.
- **[D] (2026-12-31) How `auglag()` is used**, starting from the legacy settings that worked:
  1. **Solve in η.** The only constraint is the equality ψ(θ(η)) = ψ_g; no sum-to-one constraint, no bounds, no
     inequality constraints (every η maps to a valid θ).
  2. **Analytic gradients:** a new model generic `log_lik_grad(model, theta, data)` (multinomial: `data / theta`),
     converted to η by the chain rule like `psi_gradient()`; the constraint's gradient is `psi_gradient()`.
  3. **Global maximum, thin slice: multistart.** A few deterministic starting points (ω itself, the uniform point,
     a few random interior points); keep the solution with the highest **E_ω[ℓ]** (the objective), never ranked by
     observed ℓ (the legacy envelope bug). Peak-following later.
  4. **Success and failure:** each solve is verified (|ψ(θ*) − ψ_g| within tolerance, finite objective). Failed
     starts don't count; if every start fails, an **error** naming ω and ψ_g, never NA or a skipped value. If no start
     gets close to ψ_g, the message suggests the stated range may be too wide.
  5. **Settings in `likelyr_control()`:** `local_solver = "SLSQP"`, `local_tol = 1e-6`, `n_starts`, next to `tol`
     (→ `xtol_rel`, 1e-8) and `max_eval` (2000). Also `deprecatedBehavior = FALSE`. All numerics only.
  6. **nloptr is the first entry in Imports.** Run R via PowerShell (nloptr segfaults under Git Bash).
- **[D] (2026-12-31) Further solver details:**
  - **The objective is scaled by 1/n**, n = the number of observations in the observed data (a new model generic
    `n_obs()`; multinomial: Σ y_j). E_ω[ℓ]/n = Σ ω_j log θ_j no longer depends on the sample size, so the solver's
    tolerances mean the same for n = 60 and n = 6,000. Same maximizer. Only the solver's objective is scaled; the
    branch value stays the observed ℓ(θ*; y).
  - **Feasibility:** a solution counts as on the constraint when |ψ(θ*) − ψ_g| ≤ `constraint_tol` · (1 + |ψ_g|),
    `constraint_tol = 1e-6` in `likelyr_control()` (numerics). Rationale: an error δ in ψ shifts a branch by about
    (branch slope) × δ ≈ 1e-4 in log-likelihood for n = 60, negligible next to Monte Carlo error. Tighter than the
    legacy `resid_tol = 1e-4`; loosen the default if auglag() can't reach it (failures are loud either way).
  - **Traversal:** `branch_curve()` starts at the grid point nearest ψ̂ and moves outward in both directions,
    passing each solution to the next point as an extra start (continuation).
- **[D] (2026-12-31) No pre-screening of ω.** The legacy preprocessing step (find each branch's mode, check it
  exists, isn't at a range endpoint and has no oscillating neighbours, and otherwise discard ω and draw another) is
  not carried over. Discarding ω by how its branch looks averages over π restricted to "nice" ω, not π: a different
  estimand, one that also depends on the grid (a control setting), and a direct breach of the no-thumb rule (§1).
  Bad behaviour is handled by cause instead:
  - **Numerical failure** (local optima, jumps between peaks): continuation, multistart, and the certificate below.
  - **Genuine branch features** (a maximum near a range edge, non-concavity): part of the definition; reported,
    never removed.
  - **Monte Carlo noise:** more draws, and the MC error reported.
- **[D] (2026-12-31) The V(c) monotonicity certificate.** For a concave model (multinomial, Poisson), the optimal
  objective V(c) = max E_ω[ℓ] over {ψ = c} is non-increasing as c moves away from ψ̂ in either direction. (Proof
  sketch for c > ψ̂: if some θ with ψ(θ) > c beat V(c), the segment from ω, the unconstrained maximizer, to θ crosses
  {ψ = c}, and by concavity the crossing point beats V(c) too, a contradiction; so V(c) is the maximum over the
  shrinking sets {ψ ≥ c}.) So if the computed V(c) rises moving away from ψ̂, the solver missed the global maximum
  there: a certificate of numerical failure, not a judgment about shape. Response in `branch_curve()`: re-solve that
  grid point with more starts (including the higher neighbour's solution); if it still fails, an **error** naming ω
  and ψ_g. Never a discard. Unavailable for models not declared concave; there only diagnostics remain.
- **[D] (2026-12-31) Shape is diagnosed and reported, never enforced:** per-branch shape (where its maximum is,
  monotone on each side) and IL shape (single peak, concavity) in `diagnostics()`. **Coverage simulations are the
  test** of whether correctly computed ILs support good inference (the expectation: most legacy jaggedness was
  numerical and disappears with correct global-maximum branches).
- **[D] (2027-01-01) The ψ grid is a lattice anchored at ψ̂; its extent comes from the curves themselves.**
  Replaces "the grid is fixed when the experiment is built" and the required user grid.
  - **Lattice:** ψ̂ ± k·step (k = 0, 1, 2, ...). Anchored at ψ̂ (as R's `profile.glm` anchors at the MLE): the
    profile's maximum is exactly on the grid, every branch's solution at ψ̂ is ω itself (no solve: branch value
    ℓ(ω; y)), and the walk starts at a solved point. The benefits are modest; an evenly spaced grid with ψ̂ added would
    also work, but anchoring is cheap and standard. The profile and every integration branch use the same lattice,
    so pointwise averaging and profile/IL comparison need no interpolation. Stored in the experiment (anchor and
    step); each operation decides its own extent on it.
  - **One step, derived from the data (default; revised 2027-01-01):** the profile's curvature at ψ̂, from a
    two-sided second difference at ψ̂ ± h (two branch solves in `experiment()`), gives the standard error SE (near
    its peak a log-likelihood is close to a parabola: drop ≈ d² / (2·SE²)). step = z·SE / `grid_points`, z the normal
    quantile for `ci_level` (2.576 at 99%), `grid_points` = 20: about 20 points per side inside the interval. h starts
    at 0.01·(1 + |ψ̂|) and is refined once to SE/2 (two more solves), so the curvature is measured on the curve's own
    scale. If ψ̂ is closer than h to a range endpoint, a one-sided difference is used. Override: `grid_step` (one
    positive number). As in R's `profile.glm`, steps are in units of the standard error.
  - **Asymmetry: per-side halving, not per-side curvature.** Asymmetry mostly appears away from the peak (in the
    higher-order terms); at the small h used for curvature both sides look alike, so one-sided curvature would
    barely differ from the two-sided one and wouldn't predict the asymmetry that matters (the bird-data entropy
    profile falls equally ~0.5 at ±0.06, but reaches the 99% cutoff at −0.18 and +0.105). Instead, **after a side is
    walked, if fewer than 10 of its points lie inside its interval, its step is halved and the midpoints solved**
    (existing points stay on the halved lattice; every branch is evaluated at the new points, so the grid stays
    common). This reacts to the curve actually found. **One lattice per side, shared by the profile and every integration
    branch (2027-01-01):** any halving applies to all of them. The profile's walk decides halving first (it is
    computed first and is cheap), so the integrated likelihood usually inherits a refined lattice; if the IL's own
    interval comes out sparse on a side, the IL halves it, solving every branch at the midpoints, and the profile is
    computed at them too (one cheap branch each). So at every ψ in a region, the profile and every branch have a value
    or none do: no holes, and profile/IL comparison is always point by point. Rejected: per-side steps from one-sided curvature (more
    machinery, little gain). If sparse sides prove common, the better refinement is to set each side's step after a
    short provisional walk (e.g. until the drop reaches 1), which measures asymmetry at the right scale.
  - **The profile's extent:** walked outward from ψ̂ on each side until log PL has dropped below its maximum by more
    than the cutoff (χ²₁,`ci_level` / 2; 3.317 at 99%) plus `grid_margin` (default 0.5).
  - **The IL's extent, from an exact bound:** every branch value at c is ℓ(θ*; y) for some θ* with ψ(θ*) = c, and the
    profile is the maximum of ℓ over that set, so **IL(c) ≤ PL(c) at every c**. And at ψ̂ every branch's solution is ω,
    so IL(ψ̂) = the weighted average of L(ω), known without solving, and max IL ≥ IL(ψ̂). Hence the IL's `ci_level`
    interval lies inside **{c : log PL(c) ≥ log IL(ψ̂) − cutoff}**; with `grid_margin` on top (which also absorbs the
    Monte Carlo error in IL(ψ̂)), this set is the IL's grid. Computable from the profile and the draws before any
    integration branch is solved; no per-branch stopping, so no ψ-dependent holes. Conservative (the profile lies
    above the IL). If the bound reaches past where `profile()` stopped, `integrate()` extends the profile on the
    lattice itself (one cheap branch per point).
  - **The margin** exists so interval endpoints are bracketed by grid points, the averaged curve's smoothing isn't
    judged at its ends, and the bound's Monte Carlo error is covered. Numerics only.
  - **At the edge of ψ's range:** a side's walk also stops at the last lattice point strictly inside the range
    (points within 10% of a step of an endpoint count as beyond it: θ there is almost on the edge of the parameter
    space, where the solver struggles). The side is marked **truncated by the range**. If the curve hasn't reached
    the cutoff on a truncated side, **the interval's boundary there is the range's endpoint**, bracket per the
    range's `closed` flag, and the printout says so ("upper limit: the edge of the range of psi"). Limit: the last
    stretch (under ~1.1 steps) is never evaluated, so the interval can only err wider there (conservative).
  - **ψ̂ at an endpoint of the range** (e.g. entropy 0, all counts in one category): the anchor itself can't be solved;
    an error in `experiment()`.
  - **Settings in `likelyr_control()`:** `grid_step = NULL` (derived) or one positive number; `grid_points = 20`;
    `ci_level = 0.99`; `grid_margin = 0.5`. **[D]** The `grid` argument is dropped: a hand-made grid would break the
    anchoring and the bound's guarantee. Control over the grid is through the settings above.
  - **Simulation:** each replicate has its own ψ̂, so its own lattice (open item 8 resolved: per replicate).
  - `record()` compares the lattice (anchor and step) instead of a fixed grid.
- **[D] (2026-12-31) Grid points must lie strictly inside the range of ψ, for now**, even at an endpoint marked
  included. At an included endpoint the level set is on the edge of the parameter space (entropy 0: the vertices),
  which in η is at infinity, so `auglag()` can't reach it and the branch value there is a limit. Refusing such grid
  points (clearly, in `experiment()`) is simple and honest; computing endpoint branches specially can be revisited.
  This narrows the earlier "an included endpoint may be a grid point" (§5); `closed` still matters for checking ψ
  against the range.
- **[P]** Find the distinct peaks at a few ψ values, follow each by continuation, and at each ψ keep the path with the
  highest E_ω[ℓ].
- **[D] (2026-12-27)** An estimand may declare a shape through `estimand(shape = )`; the default is "unknown", and a
  declared shape is spot-checked (§5). Families declare concavity [P]. Plain continuation is used on sides proven to
  have a single optimum; peak-following elsewhere and whenever the shape is "unknown".
- **Hand-derived, still to be tested:**
  - **Risk condition:** the optimum is unique if f is concave and the far-side region is convex. So: linear ψ, no
    risk; entropy, risk on the low side only; Simpson, on the high side only; non-concave models, on both sides.
  - **No-effects multinomial:**
    - a branch point is the KL projection of ω onto the level set;
    - stationary points have a two-root structure, which gives exact enumeration as a test oracle;
    - **free cut:** the global optimum preserves ω's category ordering (rearrangement inequality), so the candidates
      reduce to J "top-k" options;
    - **free certificate:** the optimal *objective* V(c) is monotone moving away from ψ̂.
  - **Conjecture:** for the no-effects multinomial, the peak connected to the mode is the global one except near ties.
- **Deferred:** the small toy check (continuation vs. global optimum). It's an implementation question, to be settled
  when the branch solver is built.

**Failures and aggregation:**
- **[L]** A failed solve currently becomes a silent gap or NA, and `aggregate()` treats a gap as a zero contribution.
  That means an effective π that varies with ψ ([R/branch-aggregate.R:100](R/branch-aggregate.R#L100);
  [R/branch-traverse.R](R/branch-traverse.R) ~L257, ~L521).
- **[P]** Record each gap as either "trimmed (negligible)" or "failed". A failure inside the range that matters is an
  error.
- **[P]** Probe/sieve keep only legitimate discards: failed measurement (now an error) and an error-bounded negligibility
  screen that still counts toward R. All shape-based rejections are deleted.
  - **[O]** Confirm that the negligibility screen is acceptable under the no-thumb principle.

**The IL curve [D]:**
- Drop the concavity projection (LCM). This reverses commit 2b734db's default for the rework; `main` keeps it.
- Drop the Hampel filter, for now.
- Keep `smooth.spline()` **on the averaged IL curve only**; never smooth individual branches.
- **[P]** Later: weight the spline by the Monte Carlo variance at each ψ.

**[L] Legacy branch selection:**
- **Envelope** ranks candidate solutions by observed ℓ ([R/branch-binder.R:255](R/branch-binder.R#L255)), which biases
  the IL toward the profile likelihood. It also records an infeasible fallback
  ([R/branch-traverse.R:457](R/branch-traverse.R#L457)).
- **Continuation's rescue step** ranks the same way ([R/branch-traverse.R:478](R/branch-traverse.R#L478)).

## 5. User interface

- **[D] Hierarchical:** distribution × formula, e.g.
  - `multinomial(y ~ 1)`
  - `multinomial(y ~ age + sex)`
  - `poisson(count ~ 0 + process + x, offset = log(t))`
- **[D]** The design determines concavity, whether plugging in is exact, the expectation method and the flat
  directions. Internally, intercept-only designs use the specialized no-effects numerics and oracles.
- **Superseded (2026-12-27):** "an explicit list of supported model × estimand combinations". With user-defined
  estimands, support is decided by **property checks** (below), not by a list.
- **[D] No built-in estimands** (2026-12-27, Tim: estimands are user-specific; the package is general purpose; models
  like the multinomial are fine to build in, estimands are not). Entropy, Simpson etc. appear only in examples,
  vignettes and tests. Not even thin presets: the general path is the only path, so it is exercised from the start.
- **[D] `estimand(psi, name, range, grad = NULL, shape = "unknown")` is the single way in** (argument order
  revised 2026-12-30: the required arguments first).
  - `psi`: a function **callable with one argument**, `psi(theta)`, returning one finite number (2026-12-29: extra
    arguments with defaults and `...` are allowed, e.g. `function(theta, x0 = c(...))`, a natural way to keep
    constants self-contained; a second argument without a default is refused). `theta` is the model's parameter **in the
    form the model documents** (multinomial: the probability vector; each model's help page must say exactly what
    `theta` is; this is now part of the model contract). It must be deterministic, depend only on `theta`
    (constants such as x₀ are written inside it or next to it in the project's R file), and handle the edges of the
    parameter space (e.g. 0·log 0 = 0 for the multinomial).
  - `grad`: `NULL` → numerical gradient; or a user function of `theta`. A supplied gradient is checked against the
    numerical one at several points and a mismatch is an **error** (∇ψ enters the branch constraints and the ω
    weights through −log‖∇ψ‖). For constrained parameters (the simplex) the user gives the gradient of the formula
    as written; the package handles the constraint by working with ∇_η ψ (§3), and compares gradients in η.
  - `name`: required, non-empty; used in printouts, results and the YAML.
  - **[D] `range` (2026-12-30): required, from `psi_range(bounds, closed)`.** The package can't know the range of a
    user-defined ψ, so the user states it (Tim: force the user to supply it).
    - `bounds`: either two numbers `c(lower, upper)` (lower < upper, `-Inf`/`Inf` allowed), or a function of the model
      returning them, for ranges that depend on the model, e.g. entropy's
      `function(model) c(0, log(n_params(model)))`. `n_params()` is exported for this.
    - `closed`: required, `c(lower, upper)` flags: whether ψ actually takes each endpoint. An infinite endpoint must
      be excluded. Bounds and flags are kept together in one object (Tim's choice over two separate arguments).
    - **Checks:** the bounds and flags on their own (`psi_range()`); a function's result once the model is known
      (`experiment()`); ψ̂ inside the range; ψ at nearby, edge and random points inside it (a spot check that can
      only refute; edge points catch an attained endpoint wrongly marked excluded); every grid point inside it.
      **Grid points strictly inside, for now (2026-12-31, §4):** an endpoint is refused even when included.
    - The resolved range is stored in the experiment (`psi_bounds`).
  - `shape`: `"unknown"` (default), `"linear"`, `"quasi_concave"`, `"quasi_convex"`. A solver hint only: it can't
    change the estimand's definition, but a wrong declaration could make the solver miss the global optimum
    silently. So a declared shape is **spot-checked** on random pairs (e.g. quasi-concave:
    ψ(λa + (1−λ)b) ≥ min(ψ(a), ψ(b))); a violation is an error. The check can only refute, hence the safe default.
  - **Checks in `estimand()`:** `psi` is callable with one argument; `grad` is `NULL` or callable with one argument; `name`
    is a non-empty string; `shape` is one of the four values.
  - **Checks in `experiment()`** (once the model is known): ψ(θ̂) is one finite number; ψ is deterministic (two
    calls agree); ψ is finite at points around θ̂ and at the edges of the parameter space; a supplied gradient
    matches the numerical one; ∇ψ(θ̂) ≠ 0; a declared shape survives the spot check. Each failure names the check
    and the θ.
  - **Returns** class `likelyr_estimand`: `psi`, `grad`, `name`, `shape`, and the gradient's source.
  - **Not an argument:** the sampler's centre ([O], §8).
  - **Usable in practice** = passes these checks **and** the sampler can verify it covers the level set (each ray
    from the centre crosses {ψ = ψ̂} exactly once, checked at run time; failure stops loudly).
- **[P] Three ways in:**
  - built-in families;
  - a narrow `model_def()` contract, with `linear_in_data` required and checked by `check_model()`;
  - a custom base for π, with verification.
- **[D] An `experiment()` object; `profile()` and `integrate()` operate on its likelihood `L(ex)`; `record()` files
  the results in it** (2026-12-20, revised 2026-12-27; replaces a single `likelyr()` call that computed everything,
  and then a version where `profile(ex)` returned the experiment):
  ```r
  ex <- experiment(
    model      = multinomial(counts = y),
    estimand   = H,   # H <- estimand(psi = function(theta) ..., name = "entropy")
    omega_dist = level_set_conditioned(dirichlet(1)),  # optional: the model's default otherwise
    control    = likelyr_control(...)                  # optional: grid, draws, seed, solver settings
  )
  Lp <- profile(L(ex))     # the profile likelihood:    a function of ψ
  Li <- integrate(L(ex))   # the integrated likelihood: a function of ψ
  ex <- record(ex, Lp, Li) # optional: file them in the experiment
  ex                       # the full record: every choice, plus the results recorded so far
  ```
  - **The experiment is the complete record of the researcher's choices** (Tim): model, estimand, ω distribution and
    numerical settings are all choices that must be documented, so all live in the experiment. Also held, computed
    once at construction: θ̂, ψ̂, the ∇ψ(θ̂) ≠ 0 check, the supported-combination check, the ψ grid. Class
    `likelyr_experiment`.
  - **Defaults are resolved at construction**, not inside an operation: a missing `omega_dist` becomes the model's
    default (marked as default), or an error if the model has none (custom `model_def()`); a missing `control`
    becomes the package defaults. The printed experiment always shows every choice in force.
  - **[D] `L(ex)` is the likelihood function** (Tim: the code should show that the likelihood, not the experiment,
    is what's profiled and integrated). It returns a callable function of the full parameter θ, class
    `likelyr_likelihood`, with a copy of the experiment attached: `L(ex)(theta)` gives L(θ; y),
    `L(ex)(theta, log = TRUE)` gives log L (as in `dnorm()`). It prints the model, data size, estimand and ψ̂. It is
    created on demand and never stored in the experiment (experiments hold no session-only closures). It holds a
    copy of the experiment as it was when `L()` was called, so the documented form takes it fresh each time:
    `integrate(L(ex))`.
  - **[D] `profile()` and `integrate()` take a likelihood and return a likelihood of ψ**: `Lp` and `Li` are callable
    functions of ψ (`Li(1.2, log = TRUE)`), classes for profile and integrated results, each with its experiment
    attached, so each result alone is a complete record of how it was made. The code, the types and the math line
    up: L, L_P and L_I are all likelihoods.
  - **[D] `profile(ex)` / `integrate(ex)` on an experiment are errors** whose message points to `profile(L(ex))` /
    `integrate(L(ex))`, so code always says what is being operated on.
  - **Operations take no settings.** They read everything from the experiment attached to the likelihood, so the
    profile and the IL always use the same solver settings. `profile()` ignores `omega_dist`.
  - **[D] `record(ex, ...)` files results in the experiment** (optional). It checks that each result came from this
    experiment (same data, choices and grid) and fails loudly if not; it refuses to overwrite an existing result
    unless `replace = TRUE`; it accepts any combination of results. Not `update()`: that changes choices and clears
    results, and one verb with both meanings would be ambiguous. Exploring at the console, `Lp` and `Li` can simply
    be kept as objects (`plot(Lp, Li)`, which also checks they share an experiment).
  - **Modularity:** each operation returns a new object, so a failure in `integrate()` never touches `Lp` or `ex`.
  - **To change a choice, change the experiment:** `update(ex, omega_dist = ...)`. `update()` clears every stored
    result the change makes stale, so results always match the experiment holding them. **[D] (2026-12-28)** This
    includes solver settings: they can't change the estimand, but a recorded result must match the settings
    recorded next to it.
  - **[D] Argument order (2026-12-28):** `experiment(model, estimand, omega_dist = NULL, control = NULL)`: the
    required estimand-defining arguments first, the optional ones last.
  - **[D] Validation in `experiment()` (2026-12-28):** it re-runs every structural `validate_*()` (cheap; catches
    objects edited after construction, objects saved by an older version, hand-built lists), never `check_model()`
    (the model's math: the test suite checks it for built-in models; it runs at construction for `model_def()`).
  - **The printout separates** the choices that define the estimand (model, estimand, ω distribution) from the
    numerics (grid, draws, seed, solver), and lists which results are present.
  - **Superseded (2026-12-27):** "no `likelihood()` intermediate step". `L()` is that step, one character long.
    **[D] No wrapper** that runs both: it never makes sense to call both in one function.
  - **Name:** `experiment`, continuous with the legacy config (`config$experiment$distribution/model/estimand`).
    Not `model`: the object holds more than the model. Rejected: `likelyr`, `harness`, `workspace` (means the
    global environment in R), names containing "likelihood" (too long), and others. Documentation must say that
    "experiment" means the data-generating setup, not only a designed experiment.
  - **[D] `model`** (2026-12-27; was `dist`): the argument for the model object (`multinomial()`, later Poisson,
    `model_def()`). It holds distribution × formula × data, i.e. a model, not only a distribution; it avoids two
    "dist" arguments with different meanings next to `omega_dist`; it matches `model_def()`, `check_model()` and
    `model.R`. (The experiment object itself is still not called `model`: it holds more than the model.)
  - **Operation names `profile()` and `integrate()`.** `profile()` is a method on the existing `stats::profile`
    generic. `integrate()` must not break `stats::integrate`: likelyr defines it as a generic whose default method
    passes through to `stats::integrate`, so `integrate(f, 0, 1)` still works (users see a "masked from
    package:stats" message on loading).
  - Only `model`, `estimand` and `omega_dist` can change the estimand. Nothing in `control` can.
  - **Naming [D]:** π stays the notation in documents; in code it's `omega_dist` (class `likelyr_omega_dist`, file
    `omega-dist.R`). Not `pi`, which would mask R's constant and means nothing to users without the paper; not
    `prior`, which suggests Bayesian inference.
  - **[O]** Whether drawing ω is its own operation (`ex <- draw(ex)` before `integrate()`), so that a failed branch
    never discards the draws.
  - **[D] (2026-12-28)** The name stays `likelyr_control()`: R convention (`glm.control()`, `lmerControl()`), and it
    doesn't promise solver-only settings. Its default values stay placeholders until the solver exists to time and
    test them.
- **[D] The legacy `model_spec() |> add(...)` chain is dropped.** How its eight components map:
  `parameter` + `likelihood` → the distribution object; `estimand` → the estimand constructor; `sampler` → split
  into π (stated by the user) and q (owned by the package); `traversal`, `solver`, `execution` →
  `likelyr_control()`; `name` → generated. Reasons: validation happens all at once when the experiment is built;
  a few named arguments make every new input a visible design decision (the chain grew to ~55 arguments).
- **[D] Components are first-class objects:** `multinomial()`, `estimand()`, `dirichlet()`,
  `level_set_conditioned()` and `likelyr_control()` each return a standalone object that can be printed and checked.
  Swapping one piece: `update(ex, estimand = S)`.
- **[D]** Numerical settings go in one package-owned `likelyr_control()`. There are no mode-locator hooks and no
  rejection-reason menus.
- **Reversed (2026-12-20):** "the spec-script/yaml convention moves to likelyr-simulations". Simulation and YAML
  configuration are now part of the package; see §5a. Only cluster-specific execution stays in likelyr-simulations.
- **[D] Counted-data input:** `multinomial(counts = c(wren = 25, robin = 18, ...))` alongside the formula form.
- **Superseded (2026-12-20):** "the profile is always computed alongside the IL in one fit". The profile is now its
  own operation. It is still the branch at ω = θ̂, needs no π, and has no Monte Carlo error.
- **[D] Accessors follow R conventions**, on result objects (`Lp`, `Li`) and on the experiment, covering whichever
  results it has recorded: `print`, `confint(x, which =, level =)`, `coef`, `plot` (several curves together), `as.data.frame` (one row per grid
  point), `diagnostics` for the IL (ESS(ψ), k̂(ψ), weights, π summary), `update`. A union-of-intervals CI is returned
  as several rows.
- **Superseded (2027-01-01):** "the ψ grid is fixed when the experiment is built" and the open default-grid item.
  The grid is now a lattice anchored at ψ̂, with its extent decided by the curves (§4).
- **[D/P]** Every result prints and stores: π (marked when it is the default) with an interpretable summary, the
  expectation method and its error control, the Monte Carlo error, ESS and k̂.
- **Errors, not silent choices:** ψ̂ where ∇ψ = 0 (e.g. entropy at log J); any failed estimand check (above).

## 5a. Simulation and configuration (2026-12-20)

Goal (Tim): simulate integrated likelihoods on generated data many times within an experiment, with the package
accommodating it explicitly (the legacy package fitted one dataset at a time, so likelyr-simulations did it ad hoc),
including YAML config files for documentation.

**Decided:**
- **[D] `experiment()` is the top level.** It holds the choices and either one-off results or a whole simulation
  study. "Experiment" keeps its meaning from likelyr-simulations (`exp_vN`); no rename.
- **[D] The iteration is the unit:** one dataset, profiled and/or integrated. Run standalone it is the one-off fit;
  fed into `simulate()` it is one replicate.
- **[D] Replicates are independent and self-contained.** The failure of one never fails the others.
- **[D] YAML supports both** simulated experiments (a truth plus a sample size) and real-data experiments (the
  config names the data).

**Proposed:**
- **[P] Verbs, keeping the "never call both" rule:** `simulate()` only generates the replicate datasets; the same
  `profile()` and `integrate()` then act on every replicate:
  ```r
  ex <- experiment(model = multinomial(theta = theta0, n = 60), estimand = H)
  ex <- simulate(ex, nsim = 1000, seed = 1)
  Lp <- profile(L(ex))       # one profile likelihood per replicate
  Li <- integrate(L(ex))     # one integrated likelihood per replicate
  ex <- record(ex, Lp, Li)
  summary(ex)        # coverage, bias, interval lengths, IL vs PL, finished/failed/missing counts
  ```
  **[O] (2026-12-27)** With the `L()` / `record()` design, `L(ex)` on a simulated experiment must stand for the
  collection of replicate likelihoods, and `profile()` / `integrate()` return collections. How that interacts with
  per-replicate cluster jobs (`run_replicate()`) and per-replicate failure records needs working out.
  A model with a truth (`theta =`, `n =`) generates data; one with data (`counts =`, formula + data) is fitted
  directly. The true ψ₀ = estimand(θ₀) is recorded for coverage.
- **[P] Designs: an experiment is a design plus a list of cells.** Each cell is one setting with the simple
  single-setting structure (model with truth or data, estimand, ω distribution, control, replicates, results). An
  experiment without a design is a design with one cell, so a one-off fit, one simulation setting and a full
  factorial study run through the same code. Cells map one-to-one onto today's `sim_XX` (design types `single`,
  `sequence`, `grid`, `points` carry over). Real-data designs list their data explicitly per cell (replacing the
  dune spec's parsing of the row number out of `"sim_07"`).
- **[P] Package vs. harness split:**
  - **The package owns everything that can change a simulation's conclusions:** addressable replicates
    (reproducible from the experiment plus its seed alone); seeds derived by the package as independent streams per
    (cell, replicate, purpose), replacing the legacy offset arithmetic, whose sampler and data ranges overlap past
    10,000 iterations; one documented per-replicate result file (results, or an error record with seeds and
    message); collection that reports finished, failed and **missing** replicates, always shown in `summary()`
    (silently missing or dropped replicates bias coverage: fail-loudly one level up); resume (skip finished
    replicates).
  - **The harness (likelyr-simulations) owns cluster specifics:** Slurm directives, modules, account/partition,
    paths, array submission.
  - **Interface:** `simulate(ex, ..., store = dir)` writes the experiment YAML and a manifest;
    `run_replicate(dir, cell = k, i = 42)` is what one array task calls; `collect(dir)` reads results back into the
    experiment. Inside a replicate, operations are saved as separate steps (the profile is written before
    integration starts), so a failure in integration keeps the profile.
  - Local runs (laptop, multi-core) use the same loop in-process via `future`. `future.batchtools` was considered
    and not preferred: it needs a long-lived controlling R session, often on a login node.
- **[P] Storage:** for simulations, summaries in memory and full fits (R × G branch matrices) on disk.
- **[P] The package's YAML holds only the scientific record:** model and truth or data source, estimand, ω
  distribution, control, design, replicates, seed. Cluster paths and job settings go in a separate harness config.
  Built-ins are referenced by name and parameters, so experiments must be declarative (no R closures with captured
  state).
- **[D] User code is referenced, never embedded** (2026-12-27; Tim: code in YAML is clunky, and it's generally
  considered poor practice). The YAML names functions; the code lives in one project R file:
  ```yaml
  code: estimands.R        # the project's R file of user code
  estimand:
    name: entropy
    psi: entropy_psi       # a function defined in estimands.R
  ```
  This covers every kind of user code: estimands (and their gradients), custom `model_def()`, custom ω bases. When an
  experiment runs from a config (or is written with `write_experiment()`), the package **copies the R file into the
  run's output and stores its hash**, so results carry exactly the code that produced them and drift is detectable.
  Rejected: expression strings and whole functions embedded as YAML text. Docs: don't run configs from untrusted
  sources (the package sources the referenced file).
- **[P] Constraints on code written now:** every distribution can generate data from a truth and a sample size
  (part of the `model.R` contract); each operation's result can be saved and reloaded on its own (no references to
  session-only state).
- **Timing [P]:** designed now, built after the thin slice.

**Open:**
- **[O] The ψ grid in simulations.** "Fixed when the experiment is built" only works when the data is known then.
  Options: fixed per dataset (at construction for a one-off, per replicate in a simulation; profile and IL still
  share it within a dataset, and π still never depends on the ψ being evaluated, but average curves across
  replicates are harder to plot), or one grid per simulation cell, placed around ψ₀.

## 6. Scope

- **[D] v1:** multinomial and Poisson, with intercept-only and fixed-effects designs.
- **Later:** negative binomial ("at some point").
- **[O]** Random effects: to be decided.

## 7. Validation and process

- **[D]** `v0-legacy` is tagged; work happens on the `rework` branch; one kind of change per commit.
- **[P] Test oracles:**
  - the J = 2 closed form;
  - a degenerate ψ̂ ⇒ IL = profile likelihood;
  - J = 3 quadrature;
  - the no-effects enumeration;
  - coverage simulations.
- **[D]** Validation against legacy **must not expect the IL values to match**: π and the branch definition have both
  changed.
- **[P]** The real test of the no-thumb principle comes once the new solver exists: do correctly computed ILs come out
  smooth and single-peaked on their own?
- **[P] Build order:** contracts → branch numerics → sampler and weighted aggregation → probe/sieve → port the apps →
  validate → freeze.

## 8. Open items

1. The default-π construction for regression, and whether it depends on how covariates are centered or scaled.
2. The numerics of the sample-average estimand.
3. Which π checks stop the run and which only warn; whether `verify_pi()` is mandatory for a custom base.
4. Whether the negligibility screen in probe/sieve is acceptable under the no-thumb principle.
5. Random effects in scope or not.
6. Explicit sign-off on the remaining [P] items, especially the three ways in and the simulation design (§5a).
7. Tests for the hand-derived results: ray monotonicity, the ordering result, the two-root enumeration. With no
   built-in estimands, these entropy/Simpson results live in **tests**, as oracles for the general machinery.
8. ~~The ψ grid in simulations~~ **decided 2027-01-01:** per replicate (each replicate's own lattice, §4).
9. A separate `draw()` step before `integrate()`. (The default ψ grid: decided 2027-01-01, the lattice in §4.)
10. **The sampler's centre for an arbitrary ψ:** a point from which every ray crosses {ψ = ψ̂} exactly once. Hand-
    derived for entropy/Simpson (the uniform point); unknown in general. The thin slice uses the uniform point.
11. ~~The range of ψ for an arbitrary estimand~~ **decided 2026-12-30:** the user supplies it with `psi_range()`
    (§5). Endpoint branches: grid points must be strictly inside the range for now (§4, 2026-12-31); computing
    branches at an included endpoint (a limit, since the level set is at infinity in η) can be revisited.
12. The π-concentration warning threshold: calibrate once the sampler exists (§2; starting guess 90% of mass on
    < 20–30% of the level set).
