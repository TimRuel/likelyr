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

**Estimands with covariates [D]:** both kinds are kept for now.
- **At a reference point**, e.g. `simpson(at = x0)`.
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
- **[P] Verifying π:**
  - **Always on, cheap:** contract checks; Pareto-k̂ (≥ 1 means improper); ESS(ψ) and k̂(ψ) at every grid point;
    ray-crossing counts.
  - **`verify_pi()`, expensive:** a second, independent sampler; the thin-shell rejection check; stability as the
    number of draws grows.
  - **Results show:** π plus an interpretable summary, ESS and k̂.
  - **[O]** Which checks stop the run and which only warn. Whether `verify_pi()` is mandatory for a custom base.

## 4. Numerics layer

**Branch solving:**
- **[P]** Find the distinct peaks at a few ψ values, follow each by continuation, and at each ψ keep the path with the
  highest E_ω[ℓ].
- **[P]** Estimands declare a shape (linear, quasi-convex, quasi-concave, unknown) and families declare concavity.
  Plain continuation is used on sides proven to have a single optimum; peak-following elsewhere and whenever the
  shape is "unknown".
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
- **[D]** An explicit list of supported combinations; anything outside it is refused.
- **[P] Three ways in:**
  - built-in families;
  - a narrow `model_def()` contract, with `linear_in_data` required and checked by `check_model()`;
  - a custom base for π, with verification.
- **[D] An `experiment()` object; `profile()` and `integrate()` operate on it and store their results in it**
  (2026-12-20; replaces an earlier same-day decision for a single `likelyr()` call that computed everything):
  ```r
  ex <- experiment(
    dist       = multinomial(counts = y),
    estimand   = entropy(),
    omega_dist = level_set_conditioned(dirichlet(1)),  # optional: the dist's default otherwise
    control    = likelyr_control(...)                  # optional: grid, draws, seed, solver settings
  )
  ex <- profile(ex)
  ex <- integrate(ex)
  ex                     # the full record: every choice, plus the results computed so far
  ```
  - **The experiment is the complete record of the researcher's choices** (Tim): dist, estimand, ω distribution and
    numerical settings are all choices that must be documented, so all live in the experiment. Also held, computed
    once at construction: θ̂, ψ̂, the ∇ψ(θ̂) ≠ 0 check, the supported-combination check, the ψ grid. Class
    `likelyr_experiment`.
  - **Defaults are resolved at construction**, not inside an operation: a missing `omega_dist` becomes the dist's
    default (marked as default), or an error if the dist has none (custom `model_def()`); a missing `control`
    becomes the package defaults. The printed experiment always shows every choice in force.
  - **Operations take no settings.** `profile()` and `integrate()` read everything from the experiment, so the
    profile and the IL always use the same solver settings. `profile()` ignores `omega_dist`.
  - **Results are stored in the experiment**, R-style: the operation returns an updated copy, assigned back
    (`ex <- profile(ex)`). If an operation fails, the assignment doesn't happen and `ex` keeps its earlier results.
    In a one-line pipe (`experiment(...) |> profile() |> integrate()`) a failure loses everything, so the
    documentation recommends one line per expensive operation.
  - **To change a choice, change the experiment:** `update(ex, omega_dist = ...)`. `update()` clears every stored
    result the change makes stale, so results always match the experiment holding them.
  - **The printout separates** the choices that define the estimand (dist, estimand, ω distribution) from the
    numerics (grid, draws, seed, solver), and lists which results are present.
  - **No `likelihood()` intermediate step** (Tim: everyone will understand that profile and integrate act on the
    experiment's likelihood). **No wrapper** that runs both: it never makes sense to call both in one function.
  - **Name:** `experiment`, continuous with the legacy config (`config$experiment$distribution/model/estimand`).
    Not `model`: the object holds more than the model. Rejected: `likelyr`, `harness`, `workspace` (means the
    global environment in R), names containing "likelihood" (too long), and others. Documentation must say that
    "experiment" means the data-generating setup, not only a designed experiment.
  - `dist`: the argument for the distribution object (`multinomial()`, later Poisson, `model_def()`).
  - **Operation names `profile()` and `integrate()`.** `profile()` is a method on the existing `stats::profile`
    generic. `integrate()` must not break `stats::integrate`: likelyr defines it as a generic whose default method
    passes through to `stats::integrate`, so `integrate(f, 0, 1)` still works (users see a "masked from
    package:stats" message on loading).
  - Only `dist`, `estimand` and `omega_dist` can change the estimand. Nothing in `control` can.
  - **Naming [D]:** π stays the notation in documents; in code it's `omega_dist` (class `likelyr_omega_dist`, file
    `omega-dist.R`). Not `pi`, which would mask R's constant and means nothing to users without the paper; not
    `prior`, which suggests Bayesian inference.
  - **[O]** Whether drawing ω is its own operation (`ex <- draw(ex)` before `integrate()`), so that a failed branch
    never discards the draws.
  - **[O]** The name `likelyr_control()`, now that it holds the grid, draws and seed as well as solver settings.
- **[D] The legacy `model_spec() |> add(...)` chain is dropped.** How its eight components map:
  `parameter` + `likelihood` → the distribution object; `estimand` → the estimand constructor; `sampler` → split
  into π (stated by the user) and q (owned by the package); `traversal`, `solver`, `execution` →
  `likelyr_control()`; `name` → generated. Reasons: validation happens all at once when the experiment is built;
  a few named arguments make every new input a visible design decision (the chain grew to ~55 arguments).
- **[D] Components are first-class objects:** `multinomial()`, `entropy()`, `dirichlet()`,
  `level_set_conditioned()` and `likelyr_control()` each return a standalone object that can be printed and checked.
  Swapping one piece: `update(ex, estimand = simpson())`.
- **[D]** Numerical settings go in one package-owned `likelyr_control()`. There are no mode-locator hooks and no
  rejection-reason menus.
- **Reversed (2026-12-20):** "the spec-script/yaml convention moves to likelyr-simulations". Simulation and YAML
  configuration are now part of the package; see §5a. Only cluster-specific execution stays in likelyr-simulations.
- **[D] Counted-data input:** `multinomial(counts = c(wren = 25, robin = 18, ...))` alongside the formula form.
- **Superseded (2026-12-20):** "the profile is always computed alongside the IL in one fit". The profile is now its
  own operation. It is still the branch at ω = θ̂, needs no π, and has no Monte Carlo error.
- **[D] Accessors follow R conventions**, on the experiment and covering whichever results it holds: `print`,
  `confint(ex, which =, level =)`, `coef`, `plot` (all stored curves together), `as.data.frame` (one row per grid
  point), `diagnostics` for the IL (ESS(ψ), k̂(ψ), weights, π summary), `update`. A union-of-intervals CI is returned
  as several rows.
- **[D] The ψ grid** (refined in §5a: fixed per dataset) is fixed when the experiment is built, so every operation uses the same grid. Overridable
  through `control`.
  - **[O]** The default grid. "The profile CI, widened" now needs a profile before the experiment exists; use
    something else (e.g. the estimand range around ψ̂), or a quick coarse profile at construction.
- **[D/P]** Every result prints and stores: π (marked when it is the default) with an interpretable summary, the
  expectation method and its error control, the Monte Carlo error, ESS and k̂.
- **Errors, not silent choices:** ψ̂ where ∇ψ = 0 (e.g. entropy at log J); a covariate model with an estimand that
  doesn't say whether it's at a reference point or averaged over the sample.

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
  ex <- experiment(dist = multinomial(theta = theta0, n = 60), estimand = entropy())
  ex <- simulate(ex, nsim = 1000, seed = 1)
  ex <- profile(ex)
  ex <- integrate(ex)
  summary(ex)        # coverage, bias, interval lengths, IL vs PL, finished/failed/missing counts
  ```
  A dist with a truth (`theta =`, `n =`) generates data; one with data (`counts =`, formula + data) is fitted
  directly. The true ψ₀ = estimand(θ₀) is recorded for coverage.
- **[P] Designs: an experiment is a design plus a list of cells.** Each cell is one setting with the simple
  single-setting structure (dist with truth or data, estimand, ω distribution, control, replicates, results). An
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
- **[P] The package's YAML holds only the scientific record:** dist and truth or data source, estimand, ω
  distribution, control, design, replicates, seed. Cluster paths and job settings go in a separate harness config.
  Built-ins are referenced by name and parameters, so experiments must be declarative (no R closures with captured
  state). A custom `model_def()` or custom ω base is R code and can't live in YAML; the YAML references an R file.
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
7. Tests for the hand-derived results: ray monotonicity, the ordering result, the two-root enumeration.
8. The ψ grid in simulations: per replicate, or one per cell around ψ₀ (§5a).
9. A separate `draw()` step before `integrate()`; the name `likelyr_control()`; the default ψ grid (§5).
