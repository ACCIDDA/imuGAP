# Example Observation Data

A dataset containing vaccine coverage observations.

## Format

A `[data.table()]` with 698 rows and 4+ columns:

- `obs_id`, a number, the observation id (primary key)

- `positive`, a number, how many individuals had the vaccine

- `sample_n`, a number, the number of individuals in the observations

- `censored`, a number: `NA` if uncensored; 0 if left censored (true
  coverage between 0 and observed, an upper bound); 1 if right censored
  (true coverage between observed and 1, a lower bound). See
  [`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md).

- ... assorted other columns that are irrelevant to use as observations
  arg
