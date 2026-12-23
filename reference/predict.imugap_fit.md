# Predict coverage probabilities

Uses the output of `[sampling()]` and a target grid to generate
predicted coverage probabilities.

## Usage

``` r
# S3 method for class 'imugap_fit'
predict(object, target = NULL, posterior_size = NULL, ...)
```

## Arguments

- object:

  an object of class `imugap_fit` returned by `[sampling()]`.

- target:

  a prediction target: the output of `[create_target()]`, or a
  `[data.frame()]` of point populations to predict for (see
  `[canonicalize_target()]`), optionally grouped into weighted
  observations.

- posterior_size:

  optional single positive integer. When set, predict over only this
  many draws, taken from the end of each chain (the converged tail).
  Must be a multiple of the number of chains; a value that isn't is
  rounded up to the next multiple, with a warning. Must not exceed the
  number of draws in the fit (default: `NULL`, which uses every draw).

- ...:

  additional arguments (currently ignored).

## Value

an object of class `imugap_predict`, wrapping the 3D array of predicted
draws (iterations x chains x observations) and a `[data.table()]`
describing the observations, with columns `obs_c_id`, `loc_id`,
`age_min`, `age_max`, `cohort`, and `dose` (and `obs_id`, if the target
has one), in the order of the draws.

## Details

The `[predict()]` method takes an `imugap_fit` object (typically the
output of `[sampling()]`) and a target (typically output from
`[create_target()]`), and generates predicted coverage probabilities for
each observation in the target.

A target works like the `observations` and `populations` used to fit a
model: an observation is one coverage to predict, and its point
populations (each a single location, cohort, age, and dose), with
weights summing to 1, say how the latent coverage combines into it.
Predicting an age group is then a weighted combination of point
coverage, computed draw by draw, as when fitting observations that
combine populations. The predictions have one entry per observation: its
location, age range `[age_min, age_max)`, cohort (that of the oldest
age), and dose.

The `[predict()]` method can be used to generate estimated coverage for
any location, cohort, or age considered within the bounds of the
original sampling fit. Particularly, this includes enclosing locations
without specific observation data, as long as those locations are
*somewhere* in the locations hierarchy.

By default [`predict()`](https://rdrr.io/r/stats/predict.html) uses
every posterior draw in the fit. Supply `posterior_size` to predict over
a sub-sample taken from the end of each chain; the standard
`predict_sim` in the examples uses 100 draws. The returned draws keep
the per-chain structure (iterations x chains x targets). When a
sub-sample is taken [`predict()`](https://rdrr.io/r/stats/predict.html)
warns that it has not checked whether those draws are adequate (chain
mixing, effective sample size).

## Examples

``` r
if (FALSE) { # interactive()
# \donttest{
# Load the example fit and the data it was fitted to
data("fit_sim", package = "imuGAP")
data("locations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")
locs <- canonicalize_locations(locations_sim)

# Target coverage "now" at every location: a snapshot of ages 2 to 18, both
# doses. In snapshot mode `cohort` is the birth cohort of the oldest age; the
# latest time the fit covers every age puts the youngest age in the last
# modeled cohort, so the oldest age is `diff(range(ages))` cohorts earlier.
ages <- 2:18
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
target_sim <- create_target(
  location = locs$loc_id,
  age_min = ages,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)

# The standard `predict_sim`: predictions over 100 posterior draws
predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)

# Predict an age group: one coverage for ages 5 to 10 (the half-open range
# [5, 11)), combining those point populations with uniform weights
group_target <- create_target(
  location = "State", age_min = 5, age_max = 11, cohort = 12, dose = 2
)
predict(fit_sim, target = group_target, posterior_size = 100)
# }
}
```
