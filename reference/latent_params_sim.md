# Example Latent Parameter Values

A list containing the true/latent parameter values used to simulate the
example datasets (`locations_sim`, `populations_sim`,
`observations_sim`).

## Format

A list with 11 components:

- `beta_bs`, a numeric vector of length 5 containing the true
  state-level B-spline coefficients for baseline non-uptake propensity
  (`phi_state`).

- `phi_state`, a numeric vector of length 30 representing the
  state-specific baseline vaccine uptake propensity over cohorts.

- `lambda`, a numeric vector of length 2 representing the rate
  parameters for vaccine doses 1 and 2 respectively.

- `sigma_sch`, a number, the standard deviation of school-level random
  effects.

- `sigma_cnty`, a number, the standard deviation of county-level random
  effects.

- `off_sch`, a numeric vector of length 24 containing school-level
  random offsets.

- `off_cnty`, a numeric vector of length 3 containing county-level
  random offsets.

- `censor_reduction`, a number representing the right-censoring
  multiplier applied to county 6th-grade observations (0.95).

- `over_report`, a number representing the left-censoring over-reporting
  fraction applied to selected school observations (0.3).

- `uptake`, a matrix of cumulative dose uptake proportions by age and
  dose.

- `coverage`, a `[data.table()]` of true coverage, a convenience
  transformation of the latent parameters into probability space, with
  one row per location, birth cohort (1 to 30), age (2 to 18), and dose
  (1 or 2), and columns:

  - `loc_id`, a string, the location ID (as in `locations_sim`)

  - `cohort`, an integer, the birth cohort

  - `age`, an integer, the age

  - `dose`, an integer, the vaccine dose

  - `coverage`, a number, the probability of having received at least
    `dose` doses by `age`: one minus the location's non-uptake
    propensity for `cohort`, times `uptake` for `age` and `dose`
