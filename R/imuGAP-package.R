#' The 'imuGAP' package.
#'
#' @description A package for estimating measles vaccine coverage
#'
#' @name imuGAP-package
#' @aliases imuGAP
#' @useDynLib imuGAP, .registration = TRUE
#' @import methods
#' @import Rcpp
#' @importFrom rstan sampling
#' @importFrom rstantools rstan_config
#' @importFrom RcppParallel RcppParallelLibs
#'
#' @references
#' Stan Development Team (NA). RStan: the R interface to Stan.
#' R package version NA. https://mc-stan.org
#'
"_PACKAGE"

## usethis namespace: start
#' @importFrom data.table data.table
#' @importFrom data.table :=
#' @importFrom data.table .SD
#' @importFrom data.table .BY
#' @importFrom data.table .N
#' @importFrom data.table .I
#' @importFrom data.table .GRP
#' @importFrom data.table .NGRP
#' @importFrom data.table .EACHI
## usethis namespace: end
NULL

#' @title Example Location Data
#'
#' @description
#' A dataset providing example location input.
#'
#' @format A `[data.table()]` with 28 rows and 2 columns:
#'  - `loc_id`, a string, the location
#'  - `parent_id`, a string, the location parents
#' @name locations_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Example Population Data
#'
#' @description A dataset containing the meta-data about vaccine coverage observations.
#'
#' @format A `[data.table()]` with 750 rows and 6 columns:
#'  - `obs_id`, a number, the observation (foreign key to observations)
#'  - `loc_id`, a string, the location (foreign key to locations)
#'  - `cohort`, a number, the birth cohort
#'  - `age`, a number, the age of cohort at time of observation
#'  - `dose`, a number, which dose the observation concerns
#'  - `weight`, a number (0-1), fraction of the observation this row represents
#' @name populations_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Example Observation Data
#'
#' @description A dataset containing vaccine coverage observations.
#'
#' @format A `[data.table()]` with 841 rows and 4+ columns:
#'  - `obs_id`, a number, the observation id (primary key)
#'  - `positive`, a number, how many individuals had the vaccine
#'  - `sample_n`, a number, the number of individuals in the observations
#'  - `censored`, a number: `NA` if uncensored; 0 if left censored (true
#'                coverage between 0 and observed, an upper bound); 1 if right
#'                censored (true coverage between observed and 1, a lower
#'                bound). See [canonicalize_observations()].
#'  - `source`, a factor, the data stream each observation comes from:
#'    `'childvaxview_A2'` and `'childvaxview_A3'` (state-wide surveys at ages 2
#'    and 3), `'schoolvaxview'` (state-wide kindergarten entry), `'teenvaxview'`
#'    (state-wide survey of ages 14 to 18), `'county_grade6'` (county 6th grade
#'    entry, right-censored), and `'school_kentry'` (school kindergarten entry
#'    records, some left-censored). [sampling()] ignores it;
#'    `canonicalize_observations(drop_extra = FALSE)` keeps it.
#'  - ... assorted other columns that are irrelevant to use as observations arg
#' @name observations_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Example Simulated Observations (Noiseless)
#'
#' @description
#' A noiseless counterpart to `observations_sim` where every observation count
#' (`positive`) is set to its rounded expected value (`round(sample_n * p)`)
#' under the same latent parameters, population structure, and censoring scheme.
#'
#' @format A `[data.table()]` with the same schema and dimensions as `observations_sim`.
#' @name observations_sim_noiseless
#' @docType data
#' @keywords datasets
NULL

#' @title Example Stan Fit
#'
#' @description
#' A reference `imugap_fit` object produced by running [sampling()] on the bundled
#' `locations_sim`, `populations_sim`, and `observations_sim` datasets. Intended
#' as a lightweight fixture for examples, tests, and downstream tooling that
#' needs a real fit without paying the cost of recompiling or re-running the
#' Stan model.
#'
#' @details
#' Generated with the same minimal sampler settings as the smoke test:
#'  - `iter = 100`
#'  - `chains = 1`
#'  - `seed = 1L`
#'  - `refresh = 0`
#'
#' These settings are not enough for convergence; `fit_sim` is a wiring
#' fixture, not a scientifically meaningful posterior. It is not tracked in
#' git: it is regenerated on build by `data-raw/fit_data.R` (run `just data-fit`
#' locally, or `just data` for the full pipeline).
#'
#' Note that underlying backend fit objects bundle references to the compiled Stan model
#' and can be sensitive to major version changes in `rstan` and
#' `StanHeaders`. If a future install fails to load `fit_sim`, regenerate it
#' via `data-raw/fit_data.R`.
#'
#' @format An object of class `imugap_fit` as returned by [sampling()].
#' @name fit_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Example Stan Fit (Noiseless Observations)
#'
#' @description
#' A reference `imugap_fit` object produced by running [sampling()] on
#' `locations_sim`, `populations_sim`, and `observations_sim_noiseless` with
#' the same sampler settings as `fit_sim`.
#'
#' @format An object of class `imugap_fit` as returned by [sampling()].
#' @name fit_sim_noiseless
#' @docType data
#' @keywords datasets
NULL

#' @title Example Latent Parameter Values
#'
#' @description
#' A list containing the true/latent parameter values used to simulate the
#' example datasets (`locations_sim`, `populations_sim`, `observations_sim`).
#'
#' @format A list with 11 components:
#'  - `beta_bs`, a numeric vector of length 5 containing the true state-level
#'    B-spline coefficients for baseline non-uptake propensity (`phi_state`).
#'  - `phi_state`, a numeric vector of length 30 representing the state-specific
#'    baseline vaccine uptake propensity over cohorts.
#'  - `lambda`, a numeric vector of length 2 representing the rate parameters
#'    for vaccine doses 1 and 2 respectively.
#'  - `sigma_sch`, a number, the standard deviation of school-level random effects.
#'  - `sigma_cnty`, a number, the standard deviation of county-level random effects.
#'  - `off_sch`, a numeric vector of length 24 containing school-level random offsets.
#'  - `off_cnty`, a numeric vector of length 3 containing county-level random offsets.
#'  - `censor_reduction`, a number representing the right-censoring multiplier
#'    applied to county 6th-grade observations (0.95).
#'  - `over_report`, a number representing the left-censoring over-reporting
#'    fraction applied to selected school observations (0.3).
#'  - `uptake`, a matrix of cumulative dose uptake proportions by age and dose.
#'  - `coverage`, a `[data.table()]` of true coverage, a convenience
#'    transformation of the latent parameters into probability space, with one
#'    row per location, birth cohort (1 to 30), age (2 to 18), and dose (1 or
#'    2), and columns:
#'    - `loc_id`, a string, the location ID (as in `locations_sim`)
#'    - `cohort`, an integer, the birth cohort
#'    - `age`, an integer, the age
#'    - `dose`, an integer, the vaccine dose
#'    - `coverage`, a number, the probability of having received at least
#'      `dose` doses by `age`: one minus the location's non-uptake propensity
#'      for `cohort`, times `uptake` for `age` and `dose`
#' @name latent_params_sim
#' @docType data
#' @keywords datasets
NULL

#' @title Example Stan Fit (2 Layers)
#' @description A reference `imugap_fit` object from fitting a 2-layer model (State -> County).
#' @name fit_sim_2layer
#' @docType data
#' @keywords datasets
NULL

#' @title Example Stan Fit (1 Layer)
#' @description A reference `imugap_fit` object from fitting a 1-layer model (State only).
#' @name fit_sim_1layer
#' @docType data
#' @keywords datasets
NULL

.datatable.aware <- TRUE # nolint: object_name_linter.
