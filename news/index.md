# Changelog

## imuGAP 0.3.0

### Breaking changes

- **Refit saved models.** The Stan models and the fit object changed, so
  fits from 0.2.0 cannot be used with this version.
  [`predict()`](https://rdrr.io/r/stats/predict.html), `log_lik()`, and
  `loo()` stop with an error on a fit whose model no longer exists. The
  backend fit is now `fit$raw_fit` (previously `fit$stanfit`).
- **[`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md)**
  no longer has a `model` argument. Choose the model with the new
  `link`, `guesser`, `solver`, `time`, and `offsets` arguments.
- **Default link.** `link = "auto"` chooses `"logit"` or `"probit"` from
  the data; 0.2.0 always used the logit link. Set `link = "logit"` to
  keep it.
- **Prediction output.** `predict()$target`,
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html), and
  [`subset()`](https://rdrr.io/r/base/subset.html) report `age_min` and
  `age_max` instead of `age`, and no longer have the `weight` and
  `loc_c_id` columns.
- **Model options.**
  [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)
  requires `imugap_opts` made by
  [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md);
  a plain list is now an error.
- **Datasets removed:** `target_sim`, `target_sim_1layer`,
  `target_sim_2layer`, `predict_sim`, `predict_sim_1layer`, and
  `predict_sim_2layer`. Build targets with
  [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
  and call [`predict()`](https://rdrr.io/r/stats/predict.html).
- `latent_params_sim$coverage` is now a `data.table` of true coverage,
  with columns `loc_id`, `cohort`, `age`, `dose`, and `coverage`,
  instead of a vector aligned with `target_sim`.

### Model changes

- **Consistent aggregation.** A correction now targets agreement between
  each parent location’s coverage and the population-weighted coverage
  of its sublocations. How closely they agree depends on the
  root-finding method (`solver`: `"halley2"` (default), `"newton2"`,
  `"halley10"`, `"builtin"`, or `"direct"`) and its starting guess
  (`guesser`), both set in
  [`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md).
  `"direct"` uses the guess without solving, and the fixed-step solvers
  do not guarantee convergence. Use
  `guesser = "zero", solver = "direct"` to turn the correction off.
- **Left-censored observations** (`censored = 0`) are now supported,
  alongside uncensored (`NA`) and right-censored (`1`) ones.
- Location offsets are shrunk according to population size.
- Censored observations that carry no information (left-censored with
  every subject vaccinated, or right-censored with none) are dropped,
  with a message.

### Predicting age groups

- [`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
  takes `age_min` and `age_max` (default `age_min + 1`), so one
  prediction can cover the age range `[age_min, age_max)`. The `age`
  argument is deprecated in favor of `age_min`.
- `weight` sets how the ages in a range are combined: a list with one
  vector of weights per range, or a function of age. Weights are uniform
  by default (with a message) and are normalized within each
  observation. A fractional bound scales the weight of the nearest age
  by the width it covers.
- `mode = "error"` is now `"strict"`, which also reuses length-1
  arguments for every observation (with a message).
- [`predict()`](https://rdrr.io/r/stats/predict.html) and
  [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md)
  accept targets whose rows share an `obs_id`, combining their weighted
  populations draw by draw into one prediction. Weights must lie in (0,
  1\] and sum to 1 within an observation (previously every weight had to
  equal 1).
- [`canonicalize_target()`](https://accidda.github.io/imuGAP/reference/canonicalize_target.md)
  now rejects non-integer `age`, `cohort`, and `dose`.

### New features

- `log_lik()` and `loo()` methods for leave-one-out cross-validation
  (with the suggested `loo` package). Set
  `imugap_options(compute_log_lik = TRUE)` to compute the log-likelihood
  while sampling.
- **Parallel sampling.**
  [`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md)
  now defaults to `stan_options(threading = TRUE)`, which spreads the
  available cores across chains and threads within each chain.
- [`compute_phi()`](https://accidda.github.io/imuGAP/reference/compute_phi.md)
  returns the non-uptake propensity for every location and cohort.
- [`print()`](https://rdrr.io/r/base/print.html) methods for fits and
  predictions. Printing a fit explains each element of its model name:
  time structure, offsets and uptake, aggregation proposal and solver,
  and link.
- [`predict()`](https://rdrr.io/r/stats/predict.html) now supports
  `cmdstanr` fits.
- [`canonicalize_populations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md)
  accepts `imugap_opts` to check doses against the dose schedule, and no
  longer limits `dose` to 2 by default.
- Errors, warnings, and messages from input checks have classes
  `imugap_error`, `imugap_warning`, and `imugap_message`, each with a
  template `id` and raw values in `fields`. Column checks report the
  offending `rows` of the caller’s table, and name that table.
- [`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md)
  rejects `NA` in `loc_id`, and
  [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md)
  accepts an all-`NA` `censored` column.

### Data and documentation

- `observations_sim` has a new `source` column naming each observation’s
  data stream. `latent_params_sim` also records `beta_bs` and
  `over_report`. New datasets: `observations_sim_noiseless` and
  `fit_sim_noiseless`.
- New vignettes: “Included Example Datasets and Data Validation”, “Fit
  Inspection and Stan Diagnostics”, “Model Evaluation & PSIS-LOO
  Cross-Validation”, “Numerical Methods and Approximations”, and
  “Building Prediction Targets”.
- New demos: `demo("imuGAP", package = "imuGAP")` and
  `demo("observations_vs_latent", package = "imuGAP")`.

### Internal changes

- Stan models are assembled from modular includes and named
  `<time>_<offsets>_<guesser>_<solver>_<link>` (or
  `<time>_single_<link>` for one location).
- Dose transitions, linear predictors, and the offset basis are computed
  more efficiently, and the likelihood is split into uncensored,
  right-censored, and left-censored parts.
- The repository gains a benchmarking suite (`data-raw/benchmarks/`)
  comparing solvers and hierarchy depths, and `just` recipes that
  generate diagrams, data, and documentation.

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
