# Construct a target for prediction

Builds a prediction target, for use with `[predict.imugap_fit()]`, from
vectors of locations, age ranges, cohorts, and doses. Each target
*observation* is one coverage value to predict, for an age range at a
location, cohort, and dose, built by mixing *point* populations (each a
single location, age, cohort, and dose). The target table has one row
per point population, with a `weight` giving its share of its
observation, so it parallels the `populations` table used to fit
observations. This is pure construction and does not reference a fitted
model, so it can be called without a fit. To validate a target against a
specific fit, or to canonicalize a target you built yourself as a
`data.frame`, use `[canonicalize_target()]`; `[predict.imugap_fit()]`
does this for you.

## Usage

``` r
create_target(
  location,
  age_min,
  cohort,
  dose,
  mode = c("strict", "enumerate", "recycle", "snapshot"),
  age_max = age_min + 1,
  weight = NULL,
  age = NULL
)
```

## Arguments

- location:

  a vector of location IDs to target.

- age_min:

  numeric vector of the lower bounds (inclusive) of the age ranges for
  which to predict coverage, consistent with
  `[canonicalize_populations()]`.

- cohort:

  integer or numeric vector of cohorts for which to predict coverage,
  consistent with `[canonicalize_populations()]`. For an age range, the
  cohort of its oldest age (see `mode`).

- dose:

  integer vector of doses for which to predict coverage, consistent with
  `[canonicalize_observations()]`.

- mode:

  character string specifying how vector inputs combine (default:
  `"strict"`). One of `"strict"`, `"enumerate"`, `"recycle"`, or
  `"snapshot"`:

  - `"strict"`: each input provides one value per target observation.
    Inputs must all have the same length, or length 1, which is reused
    for every observation (with a message).

  - `"enumerate"`: all combinations of the inputs, where `age_min`,
    `age_max`, and `weight` form tuples, one per age range.

  - `"recycle"`: recycle the inputs out to the least-common-multiple
    length (with a message listing the inputs extended), then proceed as
    in `"strict"` mode.

  - `"snapshot"`: as `"enumerate"`, but `cohort` must be a single
    reference value (the cohort of the oldest age); locations, age
    ranges, and doses are enumerated with a cohort for each age such
    that `age + cohort` is constant, using the **maximum** age
    (`cohort_i = cohort_ref + max(age) - age_i`), i.e. a snapshot in
    time.

- age_max:

  numeric vector of the upper bounds (exclusive) of the age ranges, the
  same length as `age_min` (default: `age_min + 1`, i.e. a single time
  step). An age range is the half-open interval `[age_min, age_max)`.

- weight:

  how to mix the points of each age range into its observation (default:
  `NULL`, uniform weights, with a message when any range has several
  points): a list with one numeric vector per age range (`age_min`,
  `age_max` tuple), giving a positive weight for each whole age in the
  range, in order; or a function of age returning positive weights,
  applied to every range. Weights are normalized to sum to 1 within each
  observation, with a message if a supplied list was not already
  normalized. In `"strict"` mode the list has one element per
  observation (it cannot have length 1 unless there is one observation);
  in `"recycle"` mode, it must recycle exactly across the observations;
  in `"enumerate"` and `"snapshot"` modes, it has one element per
  `age_min` entry.

- age:

  deprecated; use `age_min`.

## Value

a `[data.table()]`, the target, with columns `obs_c_id`, `loc_id`,
`age`, `cohort`, `dose`, and `weight`, one row per point population, and
`obs_c_id` numbering the observations from 1 in order of first
appearance, repeated for the rows of an observation.

## Details

Ages and cohorts count time steps, in whatever unit your data use (see
`[canonicalize_populations()]`). An age `a` stands for the status of a
population as it *enters* age `a`, as in the fitted model. The points of
the range `[age_min, age_max)` are the whole ages `a` with
`age_min <= a < age_max`; e.g. `[0, 5)` has points 0, 1, 2, 3, and 4,
and `[4.5, 18.5)` has points 5 through 18. When a bound is not a whole
age, the point nearest to it, the first or last of the range, has its
weight scaled by the width of the range it covers: the first point, from
`age_min` up to its age, and the last point, from its age up to
`age_max`. For example, in `[4.2, 18.3)` the weights of points 5 and 18
are scaled by 0.8 and 0.3, and in `[4.5, 18.5)` both by 0.5.

The `cohort` of an observation is the cohort of its oldest point, and
each younger point belongs to the correspondingly later cohort, as a
snapshot in time.

By default, points are weighted uniformly, as population sizes by age
are assumed equal, and a message says so when any range has several
points. Supply `weight` to use other mixes, e.g. population sizes by
age. For ranges `[0, 5)`, `[5, 10)`, and `[10, 20)`, `weight` is a list
of three numeric vectors, of lengths 5, 5, and 10.

## See also

`[canonicalize_target()]`, `[predict.imugap_fit()]`,
`[create_observation_populations()]`

## Examples

``` r
# "strict" mode: each input has one value per observation (or length 1, reused)
create_target(
  location = c("Blue Heron School", "Bluebird Learning Center"),
  age_min = c(1, 2), cohort = c(2, 3), dose = 1, mode = "strict"
)
#> using the single value of dose for all 2 target observations
#>    obs_c_id                   loc_id   age cohort  dose weight
#>       <int>                   <char> <int>  <num> <num>  <num>
#> 1:        1        Blue Heron School     1      2     1      1
#> 2:        2 Bluebird Learning Center     2      3     1      1

# "enumerate": all combinations of the inputs.
create_target(
  location = c("Blue Heron School", "Bluebird Learning Center"),
  age_min = c(1, 2), cohort = c(2, 3), dose = c(1), mode = "enumerate"
)
#>    obs_c_id                   loc_id   age cohort  dose weight
#>       <int>                   <char> <int>  <num> <num>  <num>
#> 1:        1        Blue Heron School     1      2     1      1
#> 2:        2 Bluebird Learning Center     1      2     1      1
#> 3:        3        Blue Heron School     2      2     1      1
#> 4:        4 Bluebird Learning Center     2      2     1      1
#> 5:        5        Blue Heron School     1      3     1      1
#> 6:        6 Bluebird Learning Center     1      3     1      1
#> 7:        7        Blue Heron School     2      3     1      1
#> 8:        8 Bluebird Learning Center     2      3     1      1

# "snapshot": cohort is a single reference; cohorts are set so age + cohort is
# constant, using max(age).
create_target(
  location = c("Blue Heron School", "Bluebird Learning Center"),
  age_min = c(1, 2, 3), cohort = 5, dose = c(1), mode = "snapshot"
)
#>    obs_c_id                   loc_id   age cohort  dose weight
#>       <int>                   <char> <int>  <num> <num>  <num>
#> 1:        1        Blue Heron School     1      7     1      1
#> 2:        2 Bluebird Learning Center     1      7     1      1
#> 3:        3        Blue Heron School     2      6     1      1
#> 4:        4 Bluebird Learning Center     2      6     1      1
#> 5:        5        Blue Heron School     3      5     1      1
#> 6:        6 Bluebird Learning Center     3      5     1      1

# an age range: one observation, [5, 11), mixing the ages 5 to 10 with equal weights;
# `cohort` is the cohort of the oldest age (10)
create_target(
  location = "Blue Heron School",
  age_min = 5, age_max = 11, cohort = 14, dose = 2
)
#> weighting the ages within 1 target observation(s) uniformly, as population sizes by age are assumed equal; to weight them differently, supply `weight`
#>    obs_c_id            loc_id   age cohort  dose    weight
#>       <int>            <char> <int>  <num> <num>     <num>
#> 1:        1 Blue Heron School     5     19     2 0.1666667
#> 2:        1 Blue Heron School     6     18     2 0.1666667
#> 3:        1 Blue Heron School     7     17     2 0.1666667
#> 4:        1 Blue Heron School     8     16     2 0.1666667
#> 5:        1 Blue Heron School     9     15     2 0.1666667
#> 6:        1 Blue Heron School    10     14     2 0.1666667

# weights by age: one vector per range, with a weight for each age in the range
create_target(
  location = "Blue Heron School",
  age_min = c(0, 5), age_max = c(5, 8), cohort = 14, dose = 2,
  weight = list(c(5, 4, 3, 2, 1), c(3, 2, 1)),
  mode = "enumerate"
)
#> normalizing `weight` to sum to 1 within 2 target observation(s)
#>    obs_c_id            loc_id   age cohort  dose     weight
#>       <int>            <char> <int>  <num> <num>      <num>
#> 1:        1 Blue Heron School     0     18     2 0.33333333
#> 2:        1 Blue Heron School     1     17     2 0.26666667
#> 3:        1 Blue Heron School     2     16     2 0.20000000
#> 4:        1 Blue Heron School     3     15     2 0.13333333
#> 5:        1 Blue Heron School     4     14     2 0.06666667
#> 6:        2 Blue Heron School     5     16     2 0.50000000
#> 7:        2 Blue Heron School     6     15     2 0.33333333
#> 8:        2 Blue Heron School     7     14     2 0.16666667

# weights as a function of age, for every range
create_target(
  location = "Blue Heron School",
  age_min = 5, age_max = 8, cohort = 14, dose = 2,
  weight = function(age) exp(-0.1 * age)
)
#>    obs_c_id            loc_id   age cohort  dose    weight
#>       <int>            <char> <int>  <num> <num>     <num>
#> 1:        1 Blue Heron School     5     16     2 0.3671654
#> 2:        1 Blue Heron School     6     15     2 0.3322250
#> 3:        1 Blue Heron School     7     14     2 0.3006096
```
