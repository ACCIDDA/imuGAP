# Example Observation Data

A dataset containing vaccine coverage observations.

## Format

A `[data.table()]` with 841 rows and 4+ columns:

- `obs_id`, a number, the observation id (primary key)

- `positive`, a number, how many individuals had the vaccine

- `sample_n`, a number, the number of individuals in the observations

- `censored`, a number: `NA` if uncensored; 0 if left censored (true
  coverage between 0 and observed, an upper bound); 1 if right censored
  (true coverage between observed and 1, a lower bound). See
  [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md).

- `source`, a factor, the data stream each observation comes from:
  `'childvaxview_A2'` and `'childvaxview_A3'` (state-wide surveys at
  ages 2 and 3), `'schoolvaxview'` (state-wide kindergarten entry),
  `'teenvaxview'` (state-wide survey of ages 14 to 18),
  `'county_grade6'` (county 6th grade entry, right-censored), and
  `'school_kentry'` (school kindergarten entry records, some
  left-censored).
  [`sampling()`](https://mc-stan.org/rstan/reference/stanmodel-method-sampling.html)
  ignores it; `canonicalize_observations(drop_extra = FALSE)` keeps it.

- ... assorted other columns that are irrelevant to use as observations
  arg
