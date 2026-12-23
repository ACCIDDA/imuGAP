# Changelog

## imuGAP 0.3.0

### Model Changes

- **Breaking: saved fits need refitting.** The Stan models were renamed,
  so [`predict()`](https://rdrr.io/r/stats/predict.html), `log_lik()`,
  and `loo()` stop with an error on a fit made by an earlier version.
  Refit it with
  [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md).

- **Hierarchical Tree Aggregation Solvers**:

  - Introduced calculations to equate parent aggregate coverage to
    population-weighted sum of child probabilities under nonlinear links
    (`logit`, `probit`).
  - The added rootfinding approaches are `newton`, `halley`, `builtin`,
    along with a no-change `direct`. These translate an initial guess
    into a “solved” parent aggregation shift offsets. `builtin` does
    root-finding to exhaustion using the general purpose solver included
    in stan, `newton` and `halley` do limited-step root finding using
    those tailored numerical methods, and `direct` uses the guess-as-is.
  - The solver is currently selectable at run time, though the default
    solver option is compiled in an optimized model without branching.

### User Interface Changes

- **S3 Print Methods**:
  - Added dedicated
    [`print.imugap_fit()`](https://accidda.github.io/imuGAP/reference/print.imugap_fit.md)
    providing a structured summary of the location hierarchy,
    observation data distribution, and key Stan parameters (`beta_bs`,
    `sigma_layer`, `lambda_raw`, and `lp__`).
  - Added
    [`print.imugap_predict()`](https://accidda.github.io/imuGAP/reference/print.imugap_predict.md)
    displaying target coverage metadata, location counts, and posterior
    prediction draw dimensions.
- **Vignette Architecture & Documentation Overhaul**:
  - Reorganized the vignette suite into focused modular articles:
    `imuGAP` (core workflow), `example_data` (input data schemas and
    structure), `examining_fits` (posterior diagnostics and inspection),
    and `user_specified_layers` (multi-layer and single-layer spatial
    partitions).
- **Structured Input Conditions**
  ([\#156](https://github.com/ACCIDDA/imuGAP/issues/156)):
  - Errors raised through `stop_fmt_if()` have class `imugap_error`;
    warnings from `warn_fmt_if()` have class `imugap_warning`. Both
    retain their base condition classes and carry a template `id` and
    raw values in `fields`. Front-ends can read these fields instead of
    parsing message text. Stan backend errors retain their own classes.
  - Canonicalizer column checks report the offending rows in a `rows`
    field (1-based indices into the table the caller passed), and name
    the caller’s table (`observations`, `populations`) instead of the
    internal `dt`.
  - [`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md)
    now rejects `NA` in `loc_id`, and
    [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md)
    accepts an all-`NA` logical `censored` column (as
    [`read.csv()`](https://rdrr.io/r/utils/read.table.html) gives) as
    none censored. An `NA` in a subset-checked column is reported as a
    missing value, not as “missing NA”.
- **Example Data**:
  - `latent_params_sim$coverage` is now a `data.table` of true coverage
    for every location, birth cohort, age (2 to 18), and dose, with
    `loc_id`, `cohort`, `age`, `dose`, and `coverage` columns, instead
    of a vector aligned with the rows of `target_sim`.
  - Removed the `target_sim` dataset; build prediction targets with
    [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md).
  - `observations_sim` and `observations_sim_noiseless` gain a `source`
    factor column naming the data stream of each observation
    (e.g. `'childvaxview_A2'`, `'teenvaxview'`, `'school_kentry'`).
- **Predicting Age Groups**
  ([\#79](https://github.com/ACCIDDA/imuGAP/issues/79)):
  - New vignette, “Building Prediction Targets”, walks through single
    ages, age ranges, weights by age, and full-control and post-hoc
    weighting of targets.
  - [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
    now takes `age_min` (renamed from `age`) and `age_max` (default
    `age_min + 1`), giving each target observation the half-open age
    range `[age_min, age_max)`, built from point populations (a single
    location, age, cohort, and dose) at the whole ages in the range
    (each the status on entering that age) as a snapshot in time, with
    `cohort` the cohort of the oldest age. Points are weighted uniformly
    (with a message) unless `weight` is given: a list with one vector of
    point weights per age range, or a function of age. Weights are
    normalized within each observation. A fractional bound scales the
    weight of the point nearest it by the width it covers (half for
    X.5). In `"strict"` mode, length-1 arguments are reused for every
    observation (with a message).
  - **Breaking:** the `age` column of
    [`predict()`](https://rdrr.io/r/stats/predict.html) output (and
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), and
    [`subset()`](https://rdrr.io/r/base/subset.html)) is now `age_min`
    and `age_max`; select `age_min` where you selected `age`. The `age`
    argument of
    [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
    is deprecated in favor of `age_min` (with a warning).
  - [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md)
    rejects non-integer `age`, `cohort`, and `dose` (previously only
    their ranges were checked). Weights of targets and `populations` are
    now checked alike, and the error names the groups whose weights do
    not sum to 1.
  - A target without a `weight` column is weighted uniformly within each
    observation (with a message).
  - [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md)
    accepts any `obs_c_id` numbering that corresponds one-to-one with
    `obs_id`.
  - [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md)
    accepts `obs_id` and `weight` columns: rows sharing an observation
    are combined, weighted, into one predicted coverage. `obs_c_id`
    numbers the observations, not the rows. Weights must lie in (0, 1\]
    and sum to 1 within an observation (replacing the previous
    requirement that every weight equal 1).
  - [`predict()`](https://rdrr.io/r/stats/predict.html) returns one
    prediction per observation, combining the weighted populations of an
    age group draw by draw, as when fitting observations that combine
    populations. The prediction metadata (`predict()$target`, and
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), and
    [`subset()`](https://rdrr.io/r/base/subset.html)) now has `age_min`
    and `age_max` in place of `age`, and no longer has `weight` or
    `loc_c_id`.
  - The Stan models return the predictions of mixed observations from
    `p_obs`, not only those of single populations.
  - New informational message class `imugap_message`, signaled alongside
    `imugap_error` and `imugap_warning`.

### Engineering Changes

- **Stan Modular Organization**
  - Decoupled tree accumulation into modular Stan includes
    (`functions/layer_offsets_static.stan`,
    `functions/layer_offsets_dispatch.stan`), isolating solver
    dependencies from shared QR basis projection
    (`functions/layer_offsets.stan`).
  - Standardized top-level Stan model names under the convention
    `<time>_<offsets>_<guess>_<solver>_<link>.stan` (e.g.
    `bspline_static_taylor2_halley2_logit.stan`,
    `bspline_static_dispatch_dispatch_probit.stan`) and
    `<time>_single_<link>.stan` for unpartitioned models, reflecting the
    temporal basis, hierarchy offset structure, initial guesser, solver
    module, and link function.
- **Automated Diagram Pipeline**:
  - Added automated Mermaid diagram compilation pipeline
    (`just diagrams`) generating SVG and PDF visual assets with
    dark-mode compatibility.
- **Synthetic Benchmark Suite**:
  - Added a benchmarking suite (`data-raw/benchmarks/`) with Slurm HPC
    array execution to profile runtime, effective sample size, numerical
    accuracy, and calibration across solver alternatives and hierarchy
    depths.
- **Stan Computation Optimization**:
  - Optimized dose transitions, linear predictor broadcasting, and
    blocked QR orthonormal basis calculations.
  - Decoupled observation likelihood evaluation into uncensored,
    right-censored, and left-censored streams for vectorized evaluation.
  - Added population-scaled hierarchical layer offset shrinkage with
    standardized QR basis orientation.
  - Refactored Stan initial value generation into static helper
    `make_init_fn()`.
- **Build Organization**
  - Streamlined developer and CI workflows via authoritative `just`
    recipes (`just lint`, `just docs`, `just diagrams`,
    `just data-fit`).
  - Decoupled `lintr` package execution from `devtools` in CI linting
    workflows.

## imuGAP 0.2.0

CRAN release: 2026-09-02

### Major Features

- **Arbitrary Hierarchy Layer Depth**:
  - [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md),
    [`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
    and underlying Stan models now support user-defined hierarchical
    location structures of arbitrary depth (e.g. 1-layer statewide,
    2-layer state-county, 3-layer state-county-school, or deeper
    regional partitions).
  - Added `assemble_layer_data()` helper to construct and validate
    hierarchical metadata, bounds, and parent mappings.
  - Added dedicated single-layer model
    `impute_school_coverage_process_v6_single_layer` with automatic
    dispatch when single-layer inputs are supplied.
  - Added a new vignette (`user_specified_layers`) demonstrating
    1-layer, 2-layer, and 3-layer model estimation and prediction
    workflows.
- **Backend Abstraction via `flexstanr`**:
  - Integrated `flexstanr (>= 0.2.0)` to provide uniform backend
    abstraction across `rstan` and `cmdstanr` MCMC engines.
  - Re-exported
    [`flexstanr::stan_options()`](https://accidda.github.io/flexstanr/reference/stan_options.html)
    for seamless sampler configuration.
- **Modular Stan Architecture**:
  - Refactored top-level Stan models into concise assembly skeletons
    utilizing modular `#include` directives (`functions/`, `data/`,
    `transformed_data/`, `parameters/`, `model/`).
  - Pruned legacy/vestigial Stan scripts to streamline code base
    maintenance.
- **Data Pipeline & Target Generation**:
  - Split target generation into fit-free constructor
    [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
    and validation function
    [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md).
  - Added bundled example fitted datasets for single-layer and 2-layer
    models (`fit_sim_1layer`, `fit_sim_2layer`, `predict_sim_1layer`,
    `predict_sim_2layer`, `target_sim_1layer`, `target_sim_2layer`).

### Enhancements & Bug Fixes

- **Location Hierarchy Invariant**: Enforced structural validation
  ensuring location nodes have either 0 offspring (leaf) or $`\ge 2`$
  offspring (preventing single-child degenerate chains).
- **Error Handling & Assertions**: Standardized assertion messages
  across all functions using module-level `ERR_*` format string
  constants and helper assertion functions `stop_fmt_if()` and
  `warn_fmt_if()`.
- **Validation**: Added validation against `NA` weights in population
  and target specifications.
- **Documentation Examples & Check Times**: Applied combined
  `@examplesIf interactive()` and `\donttest{}` idiom to computationally
  heavy examples, enabling fast `pkgdown` builds (~35 seconds) while
  remaining CRAN `--as-cran` compliant.
- **Vignette Dark Mode Compatibility**: Enforced solid white backgrounds
  and high-contrast styling across all vignette plots for clean
  rendering in light/dark modes.

## imuGAP 0.1.0

CRAN release: 2026-06-22

First public release. Initial feature set:

- [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md):
  fits the imuGAP Bayesian hierarchical coverage model via
  [`rstan::sampling()`](https://mc-stan.org/rstan/reference/stanmodel-method-sampling.html)
  and returns an `imugap_fit` object wrapping the underlying `stanfit`
  together with model settings and dataset metadata.
- [`predict.imugap_fit()`](https://accidda.github.io/imuGAP/reference/predict.imugap_fit.md):
  posterior-predicts coverage probabilities for a user-supplied target
  population grid using
  [`rstan::gqs()`](https://mc-stan.org/rstan/reference/stanmodel-method-gqs.html).
- [`extract_imugap()`](https://accidda.github.io/imuGAP/reference/extract_imugap.md):
  convenience wrapper around
  [`rstan::extract()`](https://mc-stan.org/rstan/reference/stanfit-method-extract.html)
  for pulling out common imuGAP parameters (defaults to the state-level
  B-spline coefficients `beta_bs`).
- [`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
  [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
  [`canonicalize_populations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md):
  validate and convert user-supplied data into the canonical forms
  required by the sampler.
- [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md):
  configures model-side settings (B-spline degrees of freedom, dose
  schedule, model object).
- [`stan_options()`](https://accidda.github.io/flexstanr/reference/stan_options.html):
  configures Stan sampler settings (`iter`, `chains`, `seed`, etc.) with
  input validation.
- Bundled Stan models:
  - `impute_school_coverage_process_v6` (adds county- and school-level
    random effects; current default).
- Bundled example datasets for end-to-end examples and tests:
  `locations_sim`, `observations_sim`, `populations_sim`,
  `latent_params_sim`, `predict_sim`, `target_sim`, and the reference
  `fit_sim` `stanfit` fixture.
- pkgdown documentation site published at
  <https://accidda.github.io/imuGAP/>.
