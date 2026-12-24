# Building Prediction Targets

## 1. What a Target Is

[`predict()`](https://rdrr.io/r/stats/predict.html) asks a fitted model
for coverage in the populations you care about. You describe those
populations with a *target*, the prediction counterpart of the
observations and populations you give
[`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md):

- Each **observation** in a target is one predicted coverage, for an age
  range `[age_min, age_max)` (half-open, so `[5, 11)` covers ages 5
  through 10), in one location, for one birth cohort and dose.
- Each observation is built from **point populations** (a single
  location, age, cohort, and dose), one row of the target each, combined
  by `weight`. The weights of an observation sum to 1. An age stands for
  the status of a population as it *enters* that age, so the range
  `[0, 5)` mixes the points at ages 0, 1, 2, 3, and 4.
- `obs_c_id` numbers the observations (not the rows), in order of first
  appearance.

Ages and cohorts count *time steps*, in whatever unit your data use. The
example data use yearly steps, so the ages here are years.

[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
builds this table for you. The simplest targets are one point population
per observation with weight 1. The rest of this vignette covers the
other cases, from least to most manual. For the examples, load the
example fit and locations:

``` r

data("fit_sim", package = "imuGAP")
data("locations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")

schools <- locations_sim[!loc_id %in% parent_id, loc_id]
two_schools <- schools[1:2]
two_schools
#> [1] "Chickadee Elementary" "Nuthatch Academy"
```

Every example here is a *snapshot*: it describes the population at one
point in time, so `cohort + age` is the same for every population in an
observation. In `mode = "snapshot"` you give `cohort` as a single
reference value, the birth cohort of the **oldest** age in the target,
and
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
sets the cohort of each younger age. The following chunk picks the
latest time the fit covers every age from 2 through 18:

``` r

ages <- 2:18
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
```

## 2. Single Ages, Equal Weights

To predict coverage at each of a set of ages, for every location and
dose you request, give the ages as `age_min` and combine the inputs with
`mode = "snapshot"` (or `"enumerate"`, which takes `cohort` as given
instead of adjusting it for age):

``` r

by_age <- create_target(
  location = two_schools,
  age_min = c(5, 10, 15),
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)
by_age
#>     obs_c_id               loc_id   age cohort  dose weight
#>        <int>               <char> <int>  <num> <num>  <num>
#>  1:        1 Chickadee Elementary     5     24     1      1
#>  2:        2     Nuthatch Academy     5     24     1      1
#>  3:        3 Chickadee Elementary    10     19     1      1
#>  4:        4     Nuthatch Academy    10     19     1      1
#>  5:        5 Chickadee Elementary    15     14     1      1
#>  6:        6     Nuthatch Academy    15     14     1      1
#>  7:        7 Chickadee Elementary     5     24     2      1
#>  8:        8     Nuthatch Academy     5     24     2      1
#>  9:        9 Chickadee Elementary    10     19     2      1
#> 10:       10     Nuthatch Academy    10     19     2      1
#> 11:       11 Chickadee Elementary    15     14     2      1
#> 12:       12     Nuthatch Academy    15     14     2      1
```

Each row is its own observation (`obs_c_id` counts the rows) with weight
1.

## 3. Age Ranges, Equal Weights

To predict one coverage for each age range, add `age_max`. Each range is
`[age_min, age_max)`, and
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
expands it into the point populations it spans, weighting them equally,
and tells you so with a message:

``` r

by_range <- create_target(
  location = two_schools,
  age_min = c(5, 11),
  age_max = c(11, 19),
  cohort = reference_cohort,
  dose = 2,
  mode = "snapshot"
)
#> weighting the ages within 4 target observation(s) uniformly, as population
#>   sizes by age are assumed equal;
#> to weight them differently, supply `weight`
by_range
#>     obs_c_id               loc_id   age cohort  dose    weight
#>        <int>               <char> <int>  <num> <num>     <num>
#>  1:        1 Chickadee Elementary     5     27     2 0.1666667
#>  2:        1 Chickadee Elementary     6     26     2 0.1666667
#>  3:        1 Chickadee Elementary     7     25     2 0.1666667
#>  4:        1 Chickadee Elementary     8     24     2 0.1666667
#>  5:        1 Chickadee Elementary     9     23     2 0.1666667
#>  6:        1 Chickadee Elementary    10     22     2 0.1666667
#>  7:        2     Nuthatch Academy     5     27     2 0.1666667
#>  8:        2     Nuthatch Academy     6     26     2 0.1666667
#>  9:        2     Nuthatch Academy     7     25     2 0.1666667
#> 10:        2     Nuthatch Academy     8     24     2 0.1666667
#> 11:        2     Nuthatch Academy     9     23     2 0.1666667
#> 12:        2     Nuthatch Academy    10     22     2 0.1666667
#> 13:        3 Chickadee Elementary    11     21     2 0.1250000
#> 14:        3 Chickadee Elementary    12     20     2 0.1250000
#> 15:        3 Chickadee Elementary    13     19     2 0.1250000
#> 16:        3 Chickadee Elementary    14     18     2 0.1250000
#> 17:        3 Chickadee Elementary    15     17     2 0.1250000
#> 18:        3 Chickadee Elementary    16     16     2 0.1250000
#> 19:        3 Chickadee Elementary    17     15     2 0.1250000
#> 20:        3 Chickadee Elementary    18     14     2 0.1250000
#> 21:        4     Nuthatch Academy    11     21     2 0.1250000
#> 22:        4     Nuthatch Academy    12     20     2 0.1250000
#> 23:        4     Nuthatch Academy    13     19     2 0.1250000
#> 24:        4     Nuthatch Academy    14     18     2 0.1250000
#> 25:        4     Nuthatch Academy    15     17     2 0.1250000
#> 26:        4     Nuthatch Academy    16     16     2 0.1250000
#> 27:        4     Nuthatch Academy    17     15     2 0.1250000
#> 28:        4     Nuthatch Academy    18     14     2 0.1250000
#>     obs_c_id               loc_id   age cohort  dose    weight
#>        <int>               <char> <int>  <num> <num>     <num>
```

The `cohort` of a range is the cohort of its **oldest** age, and each
younger age belongs to the correspondingly later cohort. A range with a
fractional bound, such as `[4.5, 18.5)`, mixes the whole ages inside it
(5 through 18), and scales the weight of the points nearest a fractional
bound by the width they cover: here half for 5 and 18, while
`[4.2, 18.3)` scales them by 0.8 and 0.3.

## 4. Age Ranges, Your Weights by Age

Equal weights assume the populations at each age are the same size. If
you know better, for example from census counts, give `weight` as a list
with one numeric vector for each age range, with a weight for each whole
age in the range, in order. For the ranges `[5, 11)` and `[11, 19)`
these are vectors of 6 and 8 weights:

``` r

age_counts <- list(
  c(120, 110, 100, 95, 90, 85),
  c(80, 78, 75, 70, 66, 60, 55, 50)
)
weighted_ranges <- create_target(
  location = two_schools,
  age_min = c(5, 11),
  age_max = c(11, 19),
  cohort = reference_cohort,
  dose = 2,
  mode = "snapshot",
  weight = age_counts
)
#> normalizing `weight` to sum to 1 within 4 target observation(s)
weighted_ranges[obs_c_id == 1L]
#>    obs_c_id               loc_id   age cohort  dose    weight
#>       <int>               <char> <int>  <num> <num>     <num>
#> 1:        1 Chickadee Elementary     5     27     2 0.2000000
#> 2:        1 Chickadee Elementary     6     26     2 0.1833333
#> 3:        1 Chickadee Elementary     7     25     2 0.1666667
#> 4:        1 Chickadee Elementary     8     24     2 0.1583333
#> 5:        1 Chickadee Elementary     9     23     2 0.1500000
#> 6:        1 Chickadee Elementary    10     22     2 0.1416667
```

In the `"enumerate"` and `"snapshot"` modes, `age_min`, `age_max`, and
`weight` form tuples, one for each age range, and
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
combines each tuple with every location, cohort, and dose. Your weights
are relative:
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
normalizes them to sum to 1 within each observation, and tells you when
it does.

If a simple rule gives the weights, give `weight` as a function of age
instead. It applies to every range, location, and dose in the call:

``` r

declining <- create_target(
  location = two_schools,
  age_min = c(5, 11),
  age_max = c(11, 19),
  cohort = reference_cohort,
  dose = 2,
  mode = "snapshot",
  weight = function(age) exp(-0.05 * age)
)
declining[obs_c_id == 1L]
#>    obs_c_id               loc_id   age cohort  dose    weight
#>       <int>               <char> <int>  <num> <num>     <num>
#> 1:        1 Chickadee Elementary     5     27     2 0.1881713
#> 2:        1 Chickadee Elementary     6     26     2 0.1789941
#> 3:        1 Chickadee Elementary     7     25     2 0.1702644
#> 4:        1 Chickadee Elementary     8     24     2 0.1619605
#> 5:        1 Chickadee Elementary     9     23     2 0.1540616
#> 6:        1 Chickadee Elementary    10     22     2 0.1465480
```

A weight function must return a positive weight for every age in the
ranges, or
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
stops and lists the ages that lack one.

## 5. Different Weights for Each Observation

When the weights depend on the location, or on anything else that varies
by observation, use the default `mode = "strict"`. Each argument then
provides one value for each target observation, and `weight` is a list
with one vector for each. An argument of length 1 is reused for every
observation, and
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
tells you when it does so:

``` r

by_location <- create_target(
  location = two_schools,
  age_min = 5,
  age_max = 8,
  cohort = reference_cohort,
  dose = 2,
  weight = list(c(50, 30, 20), c(20, 30, 50))
)
#> normalizing `weight` to sum to 1 within 2 target observation(s)
#> using the single value of age_min, age_max, cohort, dose for all 2 target
#>   observations
by_location
#>    obs_c_id               loc_id   age cohort  dose weight
#>       <int>               <char> <int>  <num> <num>  <num>
#> 1:        1 Chickadee Elementary     5     16     2    0.5
#> 2:        1 Chickadee Elementary     6     15     2    0.3
#> 3:        1 Chickadee Elementary     7     14     2    0.2
#> 4:        2     Nuthatch Academy     5     16     2    0.2
#> 5:        2     Nuthatch Academy     6     15     2    0.3
#> 6:        2     Nuthatch Academy     7     14     2    0.5
```

Here the two observations share the age range `[5, 8)`, but each
location mixes the ages with its own weights. In `"recycle"` mode,
`weight` must recycle exactly across the observations.

## 6. Adjusting Weights After Creating the Target

If you have complicated weights but a simple set of features, create the
target as in sections 2 to 4, then change the `weight` column. For
example, to weight the ages of the range `[5, 11)` by location-specific
counts:

``` r

adjusted <- copy(by_range)
loc_counts <- list(
  c(120, 110, 100, 95, 90, 85),
  c(60, 70, 80, 90, 100, 110)
)
names(loc_counts) <- two_schools

# rows with age < 11 belong to each location's [5, 11) range
adjusted[age < 11, weight := loc_counts[[loc_id[1L]]][age - 4L], by = loc_id]
adjusted[, weight := weight / sum(weight), by = obs_c_id]
adjusted[obs_c_id %in% 1:2]
#>     obs_c_id               loc_id   age cohort  dose    weight
#>        <int>               <char> <int>  <num> <num>     <num>
#>  1:        1 Chickadee Elementary     5     27     2 0.2000000
#>  2:        1 Chickadee Elementary     6     26     2 0.1833333
#>  3:        1 Chickadee Elementary     7     25     2 0.1666667
#>  4:        1 Chickadee Elementary     8     24     2 0.1583333
#>  5:        1 Chickadee Elementary     9     23     2 0.1500000
#>  6:        1 Chickadee Elementary    10     22     2 0.1416667
#>  7:        2     Nuthatch Academy     5     27     2 0.1176471
#>  8:        2     Nuthatch Academy     6     26     2 0.1372549
#>  9:        2     Nuthatch Academy     7     25     2 0.1568627
#> 10:        2     Nuthatch Academy     8     24     2 0.1764706
#> 11:        2     Nuthatch Academy     9     23     2 0.1960784
#> 12:        2     Nuthatch Academy    10     22     2 0.2156863
```

Re-normalize the weights within each `obs_c_id` after any edit, since
the weights of an observation must sum to 1. To combine different rows
into observations, change the `obs_id` and `obs_c_id` columns.
`obs_c_id` must number the observations consecutively from 1, and agree
with `obs_id` if both are present, and each observation must have one
location, one dose, distinct contiguous ages, and a consistent snapshot
in time. [`predict()`](https://rdrr.io/r/stats/predict.html) checks all
of this, and stops with an informative message if your edits break a
rule.

## 7. Predicting

Pass any of these targets to
[`predict()`](https://rdrr.io/r/stats/predict.html). You get one
predicted coverage for each observation, with the weighted populations
combined draw by draw:

``` r

preds <- predict(fit_sim, adjusted, posterior_size = 100)
#> Warning in subset_draws_tail(draws_array, posterior_size): predict() is
#>   using a
#> sub-sample of 100 posterior draws and does not check whether it is adequate
#> (chain mixing, effective sample size); verify sufficiency statistics
#>   yourself
#> 
#>  Elapsed Time: 0.008 seconds (Generated Quantities)
summary(preds)
#>    obs_c_id               loc_id age_min age_max cohort  dose      mean
#>       <int>               <char>   <int>   <int>  <int> <int>     <num>
#> 1:        1 Chickadee Elementary       5      11     22     2 0.9512841
#> 2:        2     Nuthatch Academy       5      11     22     2 0.9513091
#> 3:        3 Chickadee Elementary      11      19     14     2 0.9522318
#> 4:        4     Nuthatch Academy      11      19     14     2 0.9464678
#>         q2_5       q50     q97_5
#>        <num>     <num>     <num>
#> 1: 0.9402981 0.9521748 0.9615879
#> 2: 0.9452897 0.9515780 0.9568018
#> 3: 0.9383711 0.9524542 0.9662122
#> 4: 0.9388792 0.9467111 0.9525724
```

The `age_min` and `age_max` columns of the summary give the range each
observation covers. They are whole ages: the first and last point of the
observation, with the last plus one.
