# Getting Started with imuGAP

## Introduction

`imuGAP` (Immunity: Geographic & Age-based Projection) solves the
problem of getting vaccine-derived immunity estimates for populations
where we do not have direct estimates, such as when a particular
location reports intermittently or we only have stale observations for a
cohort from many years ago.

`imuGAP` works with your [population
structure](https://accidda.github.io/imuGAP/articles/user_specified_layers.md)
and your [mixture of data
streams](https://accidda.github.io/imuGAP/articles/example_data.md)
(e.g. national surveys, local school entry records, and/or one-off
coverage censuses) to create a vaccination uptake model. Essentially,
`imuGAP` performs a custom regression, which you can then use like other
regression models for example to:

1.  **Estimate current vaccination coverage** across arbitrary
    sub-populations and geographic levels.
2.  **Project cohort trajectories** (e.g. coverage at each age from
    birth through adolescence for a given birth cohort).
3.  **Impute missing data gaps** across unobserved years, age groups, or
    sub-regions by leveraging inferred relationships via the process
    model.

This vignette walks through a complete `imuGAP` analysis from start to
finish: preparing the hierarchical inputs, configuring and fitting the
Bayesian process model, generating predictions on a target grid, and
summarizing and plotting the resulting coverage estimates.

#### Core Model Intuition

The core `imuGAP` model represents each target population slice
$`(i, a)`$ (location $`i`$, cohort born at time $`a`$) as having an
underlying non-uptake probability $`\phi_{i,a}`$, with complementary
uptake probability $`1 - \phi_{i,a}`$. Given a dose eligibility schedule
$`\nu(\tau)`$ (in terms of time-in-life) and a force-of-vaccination rate
$`\lambda(t)`$ (in terms of absolute time), cumulative coverage at age
$`t`$ for the first dose is modeled as:

``` math
\Pr_{i, a}(\ge\textrm{1 dose}\mid t) = \left(1 - \phi_{i, a}\right) \left(1 - \exp\left\{-\int_a^{t} \lambda(s)\nu(s-a) \mathrm{d}s\right\}\right)
```

This formulation extends sequentially to multiple vaccine doses,
conditional on receipt of prior doses. Sequential multi-dose regimens
(e.g. Dose 1 at $`\ge 12`$ months, Dose 2 at $`\ge 4`$ years) are
modeled as a continuous-time Markov transition process.

------------------------------------------------------------------------

## The Fit & Predict Loop

The following diagram shows the end-to-end fit and predict workflow:

![](figures/fit_predict_workflow.svg)

------------------------------------------------------------------------

### 1. Preparing the Inputs

`imuGAP` requires three core input tables:

1.  `locations`: The nested population hierarchy (e.g. State
    $`\rightarrow`$ County $`\rightarrow`$ School). Where possible,
    include a population size for the leaf locations (i.e. locations
    with no sub-locations). For the Schools in this example, population
    could be total enrollment (or average enrollment over the estimation
    period). When population sizes are not provided, `imuGAP` assumes
    all leaf locations have the same relative size, which is fine and
    convenient when leaves are comparable in size, but leads to
    estimation error when that assumption does not hold.
2.  `observations`: Empirical survey counts (`positive` and `sample_n`)
    and censoring indicators (for left-censored, right-censored, and
    uncensored observations).
3.  `populations`: Observation metadata indicating the weighted mixture
    of contributions by location, cohort/age, and dose.
    Single-population observations default to `weight = 1`, while
    observations that mix populations can be weighted to reflect their
    relative size in the sample.

``` r

library(imuGAP)
library(data.table)
library(ggplot2)

data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")

head(locations_sim)
#>                  loc_id population parent_id
#>                  <char>      <num>    <char>
#> 1:                State  2895.1333      <NA>
#> 2:              Scruggs  1527.7000     State
#> 3:               Simone   746.6333     State
#> 4:               Watson   620.8000     State
#> 5: Chickadee Elementary   147.8333   Scruggs
#> 6:     Nuthatch Academy   368.5333   Scruggs

head(observations_sim[, .(obs_id, loc_id, positive, sample_n, censored)])
#>    obs_id               loc_id positive sample_n censored
#>     <int>               <char>    <num>    <int>    <num>
#> 1:      1 Chickadee Elementary      142      155        0
#> 2:      2 Chickadee Elementary      132      152        0
#> 3:      3 Chickadee Elementary      140      156        0
#> 4:      4 Chickadee Elementary      136      155        0
#> 5:      5 Chickadee Elementary      147      155        0
#> 6:      6 Chickadee Elementary      146      158        0

head(populations_sim)
#>    obs_id               loc_id cohort   age  dose weight
#>     <int>               <char>  <int> <int> <int>  <num>
#> 1:     15 Chickadee Elementary     15     5     2      1
#> 2:     16 Chickadee Elementary     16     5     2      1
#> 3:     17 Chickadee Elementary     17     5     2      1
#> 4:     18 Chickadee Elementary     18     5     2      1
#> 5:     19 Chickadee Elementary     19     5     2      1
#> 6:     20 Chickadee Elementary     20     5     2      1
```

Input datasets are automatically validated and canonicalized during
sampling via
[`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
[`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
and
[`canonicalize_populations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md).

For an in-depth walkthrough of data stream flexibility (e.g. censored
observations or composite observations that mix multiple age groups or
populations), see **[our example
datasets](https://accidda.github.io/imuGAP/articles/example_data.md)**.

`imuGAP` counts ages and cohorts in *time steps*, in whatever unit your
data use (weeks, months, years, and so on). The example data use yearly
steps, so ages here are years. If your steps differ, set the
`dose_schedule` in
[`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md)
to match.

------------------------------------------------------------------------

### 2. Fitting the Model

You can fit the model to your data by calling
[`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md).
Configure model options (e.g. dose eligibility ages) with
[`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md),
and specify numerical settings (e.g. MCMC chains, iterations, backend)
with
[`stan_options()`](https://accidda.github.io/flexstanr/reference/stan_options.html):

``` r

# Configure model options
im_opts <- imugap_options(df = 5L, dose_schedule = c(1L, 4L))

# Configure Stan MCMC sampler
st_opts <- stan_options(chains = 4, iter = 2000, seed = 1L)

# Fit the model
fit <- sampling(
  observations = observations_sim,
  populations = populations_sim,
  locations = locations_sim,
  imugap_opts = im_opts,
  stan_opts = st_opts
)
```

For this vignette, you can load the pre-computed fit fixture `fit_sim`
bundled with the package:

``` r

data("fit_sim", package = "imuGAP")
fit_sim
#> An imuGAP model fit (`imugap_fit`):
#>   Hierarchy:    28 locations across 3 layers (root: 'State')
#>   Observations: 841 total (719 uncensored, 56 left-censored, 66 right-censored)
#> 
#> Inference for Stan model: bspline_static_taylor2_halley2_logit.
#> 4 chains, each with iter=125; warmup=0; thin=1; 
#> post-warmup draws per chain=125, total post-warmup draws=500.
#> 
#>                 mean se_mean   sd  2.5%   50% 97.5% n_eff Rhat
#> beta_bs[1]     -1.67    0.00 0.03 -1.73 -1.67 -1.61  1491 1.00
#> beta_bs[2]     -1.87    0.00 0.05 -1.98 -1.87 -1.77   961 1.01
#> beta_bs[3]     -2.46    0.00 0.09 -2.63 -2.46 -2.30  1111 1.01
#> beta_bs[4]     -3.12    0.00 0.11 -3.34 -3.12 -2.93   916 1.00
#> beta_bs[5]     -2.55    0.00 0.09 -2.73 -2.55 -2.39  1182 1.00
#> sigma_layer[1]  0.57    0.01 0.29  0.20  0.49  1.30   639 1.00
#> sigma_layer[2]  0.73    0.01 0.13  0.52  0.71  1.01   259 1.01
#> lambda_raw[1]   1.03    0.00 0.03  0.97  1.02  1.08  1297 1.00
#> lambda_raw[2]   1.07    0.00 0.02  1.04  1.07  1.10  1060 1.00
#> 
#> Samples were drawn using NUTS(diag_e) at Wed Dec 23 07:21:36 2026.
#> For each parameter, n_eff is a crude measure of effective sample size,
#> and Rhat is the potential scale reduction factor on split chains (at 
#> convergence, Rhat=1).
#> 
#> Omitting raw_phi_root, off_layer, mu_offset, p_obs, log_lik, lp__; pass `pars = "all"` or `pars = c(...)` to display.
```

------------------------------------------------------------------------

### 3. Defining Prediction Targets

To generate coverage predictions for specific populations, you define
target grids. This example uses two: a *validation* target that
reproduces the observed data (so you can check the fit), and an
out-of-sample target for coverage “now”, the estimate you actually want.

#### Validation Target

To check how well the fit captures the data, you can compare
observations with predicted trend. In this example case, we use a few
routinely collected series, which makes for convenient comparison. If
your data are similar, you might want to copy some helper scripts from
`imuGAP`: `observation_series.R` replicates each series’ fixed elements
over the cohorts where that series is observed, so you can predict its
expected value, and `plots.R` plots the comparison. Locate them with
[`system.file()`](https://rdrr.io/r/base/system.file.html) to load them:

``` r

for (helper in c("observation_series.R", "plots.R")) {
  source(system.file("helpers", helper, package = "imuGAP", mustWork = TRUE))
}

locs <- canonicalize_locations(locations_sim)
obs <- canonicalize_observations(observations_sim)
pops <- canonicalize_populations(populations_sim, observations_sim, locations_sim)

# replicate each observation series over the cohorts where it is observed
series_target <- create_series_target(pops)
head(series_target)
#>                  loc_id cohort   age  dose series cohort_ref series_weight
#>                  <char>  <int> <int> <int>  <int>      <int>         <num>
#> 1: Chickadee Elementary      1     5     2      1          1             1
#> 2: Chickadee Elementary      2     5     2      1          2             1
#> 3: Chickadee Elementary      3     5     2      1          3             1
#> 4: Chickadee Elementary      4     5     2      1          4             1
#> 5: Chickadee Elementary      5     5     2      1          5             1
#> 6: Chickadee Elementary      6     5     2      1          6             1
```

#### Out-of-Sample Target: Coverage Now

To estimate coverage across populations, define a target grid using
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md).
For example, to evaluate a cross-sectional “snapshot” across all
locations for ages 2 through 18 and doses 1 and 2:

``` r

ages <- 2:18

# A snapshot shows every age at a single point in time (birth cohort + age). In
# snapshot mode, `cohort` is the reference cohort: the birth cohort of the oldest
# age at that time. Target "now" as the latest time the fit covers every age: the
# last modeled birth cohort at the youngest age, which places the oldest
# age `diff(range(ages))` cohorts earlier.
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))

target_sim <- create_target(
  location = locs$loc_id,
  age_min = ages,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)
head(target_sim)
#>    obs_c_id                   loc_id   age cohort  dose weight
#>       <int>                   <char> <int>  <num> <num>  <num>
#> 1:        1                    State     2     30     1      1
#> 2:        2                  Scruggs     2     30     1      1
#> 3:        3                   Simone     2     30     1      1
#> 4:        4                   Watson     2     30     1      1
#> 5:        5        Blue Heron School     2     30     1      1
#> 6:        6 Bluebird Learning Center     2     30     1      1
```

Each row of this target is a point population (a single location, age,
cohort, and dose), and
[`predict()`](https://rdrr.io/r/stats/predict.html) returns one coverage
for each row. You can also predict a coverage for an age group, as the
observations in your fit can cover several ages. Give the half-open
range `[age_min, age_max)` of each group, and `imuGAP` predicts one
coverage by combining the point populations at the ages the group spans,
weighting them equally. For example, the following target asks for
state-wide two-dose coverage at ages 5 to 10 (`[5, 11)`) and 11 to 18
(`[11, 19)`). In snapshot mode, `cohort` remains the cohort of the
oldest age, 18 here:

``` r

target_groups <- create_target(
  location = locs[layer == 1L, loc_id],
  age_min = c(5, 11),
  age_max = c(11, 19),
  cohort = reference_cohort,
  dose = 2,
  mode = "snapshot"
)
#> weighting the ages within 2 target observation(s) uniformly, as population sizes by age are assumed equal; to weight them differently, supply `weight`
target_groups
#>     obs_c_id loc_id   age cohort  dose    weight
#>        <int> <char> <int>  <num> <num>     <num>
#>  1:        1  State     5     27     2 0.1666667
#>  2:        1  State     6     26     2 0.1666667
#>  3:        1  State     7     25     2 0.1666667
#>  4:        1  State     8     24     2 0.1666667
#>  5:        1  State     9     23     2 0.1666667
#>  6:        1  State    10     22     2 0.1666667
#>  7:        2  State    11     21     2 0.1250000
#>  8:        2  State    12     20     2 0.1250000
#>  9:        2  State    13     19     2 0.1250000
#> 10:        2  State    14     18     2 0.1250000
#> 11:        2  State    15     17     2 0.1250000
#> 12:        2  State    16     16     2 0.1250000
#> 13:        2  State    17     15     2 0.1250000
#> 14:        2  State    18     14     2 0.1250000
```

The `obs_c_id` column numbers the age groups, and each row’s `weight` is
its share of its group. To weight ages differently, for example by
population size, give
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md)
a `weight` as a list of weights for each age range, or a function of
age. The “Building Prediction Targets” vignette covers this and the
other ways to build targets.

------------------------------------------------------------------------

### 4. Predicting Coverage

Pass the model fit and each target to
[`predict()`](https://rdrr.io/r/stats/predict.html) to generate
posterior draws of coverage on the natural (probability) scale:

``` r

# Generate posterior draws for each target slice
series_preds <- predict(object = fit_sim, target = series_target, posterior_size = 100)
#> Warning in subset_draws_tail(draws_array, posterior_size): predict() is using a
#> sub-sample of 100 posterior draws and does not check whether it is adequate
#> (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.014 seconds (Generated Quantities)
predict_sim <- predict(object = fit_sim, target = target_sim, posterior_size = 100)
#> Warning in subset_draws_tail(draws_array, posterior_size): predict() is using a
#> sub-sample of 100 posterior draws and does not check whether it is adequate
#> (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.014 seconds (Generated Quantities)
predict_groups <- predict(object = fit_sim, target = target_groups, posterior_size = 100)
#> Warning in subset_draws_tail(draws_array, posterior_size): predict() is using a
#> sub-sample of 100 posterior draws and does not check whether it is adequate
#> (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.012 seconds (Generated Quantities)
predict_sim
#> An imuGAP predictions object (`imugap_predict`):
#>   Targets:   952 target observations across 28 locations
#>   Posterior: 100 draws (4 chains x 25 iterations)
#> 
#> Use summary() to compute quantiles or as.data.frame() to convert to a long table.
```

------------------------------------------------------------------------

### 5. Comparing Observations with Predicted Trends

To validate the fit, pair each series’ expected values with its
observations:

``` r

series_cmp <- compare_series(
  obs,
  pops,
  summarise_series(series_preds, series_target)
)
# add each location's layer and parent, for selecting and faceting
series_cmp[locs, on = .(loc_id), `:=`(layer = i.layer, parent_id = i.parent_id)]
```

In the following figures, dashed lines and ribbons show each series’
predicted trend (posterior mean and 95% credible interval). Points show
single-cohort observations; horizontal segments show observations
spanning several cohorts. The plots are regular `ggplot` objects, so you
can add facets, scales, and coordinate limits as usual.

#### State-Wide Series

The following plot compares the state-wide observation series with their
predicted trends:

``` r

plot_series_comparison(series_cmp[layer == 1L]) +
  coord_cartesian(ylim = c(0.75, 1))
```

![](imuGAP_files/figure-html/series-state-1.png)

#### County Series

The following plot compares each county’s middle school survey series
with its predicted trend. These surveys are right-censored (lower bounds
on true coverage), so the trends sit above them:

``` r

plot_series_comparison(series_cmp[layer == 2L]) +
  facet_wrap(~loc_id) +
  coord_cartesian(ylim = c(0.6, 1)) +
  theme(legend.position = "bottom")
```

![](imuGAP_files/figure-html/series-county-1.png)

#### Kindergarten Enrollment Series

The following plot compares each school’s kindergarten enrollment series
with its predicted trend, colored by school and faceted by county. Some
schools over-report, so their records are left-censored (upper bounds on
true coverage):

``` r

plot_series_comparison(series_cmp[layer == 3L]) +
  aes(color = loc_id, fill = loc_id) +
  facet_wrap(~parent_id) +
  guides(color = "none", fill = "none") +
  theme(legend.position = "bottom")
```

![](imuGAP_files/figure-html/series-school-1.png)

------------------------------------------------------------------------

### 6. Summarizing Predictions

You can compute vaccination coverage estimate summary statistics
(posterior mean, median, and credible intervals) on the natural
(probability) scale across your prediction targets using
[`summary()`](https://rdrr.io/r/base/summary.html):

``` r

summary_predict <- summary(predict_sim)

# Filter coverage estimate statistics to a specific target slice (e.g. age 5, dose 2)
subset(
  summary_predict,
  age_min == 5 & dose == 2,
  select = -c(age_min, age_max, dose, cohort, obs_c_id)
) |>
  print(row.names = FALSE)
#>                     loc_id      mean      q2_5       q50     q97_5
#>                     <char>     <num>     <num>     <num>     <num>
#>                      State 0.8910700 0.8874299 0.8908970 0.8947388
#>                    Scruggs 0.8942106 0.8904380 0.8940902 0.8980352
#>                     Simone 0.8688694 0.8629599 0.8687329 0.8753000
#>                     Watson 0.9100418 0.9061802 0.9101948 0.9137518
#>          Blue Heron School 0.9129601 0.9080405 0.9128059 0.9187470
#>   Bluebird Learning Center 0.9253155 0.9165852 0.9253908 0.9341541
#>            Catbird Academy 0.8918384 0.8867612 0.8920174 0.8967454
#>       Chickadee Elementary 0.9073918 0.8965726 0.9078850 0.9163717
#>           Finch Elementary 0.8965414 0.8844821 0.8966411 0.9092059
#>      Flycatcher Elementary 0.9291863 0.9220921 0.9294340 0.9364090
#>           Nuthatch Academy 0.9039392 0.8988549 0.9039495 0.9082881
#>             Sparrow School 0.9209480 0.9139159 0.9210762 0.9284594
#>  Towhee Children's Academy 0.8395883 0.8314860 0.8395106 0.8486439
#>         Warbler Elementary 0.8570960 0.8403724 0.8576267 0.8716957
#>             Bunting School 0.7982408 0.7826671 0.7973526 0.8136834
#>           Cardinal Academy 0.6832924 0.6420013 0.6826289 0.7185757
#>           Egret Elementary 0.9200279 0.9123747 0.9201246 0.9267679
#>   Grosbeak Learning Center 0.6897690 0.6606108 0.6901467 0.7183563
#>           Junco Elementary 0.8918525 0.8849282 0.8922299 0.8976932
#>       Oriole Youth Academy 0.8730680 0.8650883 0.8725989 0.8816309
#>            Tanager Academy 0.9359652 0.9267224 0.9356637 0.9450234
#>       Cormorant Elementary 0.9095439 0.9036690 0.9093753 0.9149813
#>       Goldfinch Elementary 0.9077656 0.8993732 0.9082280 0.9140349
#>         Kingfisher Academy 0.8895360 0.8774309 0.8894224 0.9050335
#>    Kinglet Learning Center 0.9340186 0.9272310 0.9338476 0.9395703
#>          Meadowlark School 0.8941595 0.8829730 0.8938228 0.9036621
#>        Mockingbird Academy 0.8960597 0.8893657 0.8957155 0.9037005
#>               Vireo School 0.9340852 0.9264123 0.9346502 0.9395800
#>                     loc_id      mean      q2_5       q50     q97_5
#>                     <char>     <num>     <num>     <num>     <num>
```

The predictions have one entry per observation, with its age range
`[age_min, age_max)`. For the age groups, the summary gives one coverage
for each group:

``` r

summary(predict_groups)
#>    obs_c_id loc_id age_min age_max cohort  dose      mean      q2_5       q50
#>       <int> <char>   <int>   <int>  <int> <int>     <num>     <num>     <num>
#> 1:        1  State       5      11     22     2 0.9357416 0.9314595 0.9358367
#> 2:        2  State      11      19     14     2 0.9302701 0.9251470 0.9301892
#>        q97_5
#>        <num>
#> 1: 0.9412609
#> 2: 0.9364240
```

------------------------------------------------------------------------

### 7. Coverage Now, by Age and School

The snapshot predictions from section 4 give coverage “now” for every
age and location. The following plot shows predicted two-dose coverage
for school-age children (ages 5 to 18) in each school, grouped by
county:

``` r

school_now <- summary_predict[
  locs[layer == 3L, .(loc_id, county = parent_id)],
  on = .(loc_id)
][dose == 2 & age_min >= 5]

plot_coverage_snapshot(school_now) +
  facet_grid(county ~ ., scales = "free_y", space = "free_y")
```

![](imuGAP_files/figure-html/coverage-now-1.png)

------------------------------------------------------------------------

### 8. Putting It All Together

The following script runs this whole analysis from start to finish. It
loads the bundled `fit_sim` instead of fitting the model, which takes
several minutes; set `run_fit <- TRUE` in the script to run the fit
yourself. You can run it with `demo("imuGAP", package = "imuGAP")`, or
copy it from `system.file("demo", "imuGAP.R", package = "imuGAP")` and
replace the example data with your own:

``` r

# imuGAP: start-to-finish analysis
#
# This demo runs the analysis from the introductory vignette,
# `vignette("imuGAP", package = "imuGAP")`: fit the model to the bundled
# example data, predict both the observation series and coverage "now" for
# every location, compare the observation series with their predicted trends,
# and plot coverage now by age for each school. Replace the example data with
# your own inputs to adapt it.
#
# The plotting and series helpers are not part of the package API; they are
# scripts installed with the package (`helpers/observation_series.R` and
# `helpers/plots.R`, located with `system.file()`), which you can copy and
# adapt.
#
# Run with: demo("imuGAP", package = "imuGAP")

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop(
    "This demo requires the 'ggplot2' package; ",
    "install it with install.packages(\"ggplot2\").",
    call. = FALSE
  )
}

library(imuGAP)
library(data.table)
library(ggplot2)

for (helper in c("observation_series.R", "plots.R")) {
  source(system.file("helpers", helper, package = "imuGAP", mustWork = TRUE))
}

# Wait for <Return> between figures when run interactively via
# `demo(..., ask = TRUE)` (the interactive default); never blocks otherwise.
pause <- function() {
  if (interactive() && isTRUE(getOption("device.ask.default"))) {
    invisible(readline("\nPress <Return> to continue: "))
  }
}

# --- 1. Inputs ---------------------------------------------------------------
data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")

locs <- canonicalize_locations(locations_sim)
obs <- canonicalize_observations(observations_sim)
pops <- canonicalize_populations(
  populations_sim,
  observations_sim,
  locations_sim
)

# --- 2. Fit the model --------------------------------------------------------
#
# Fitting takes several minutes, so by default this demo loads `fit_sim`, a fit
# bundled with the package that was made by exactly this `sampling()` call. To
# run the fit yourself, set `run_fit <- TRUE`.
run_fit <- FALSE
if (run_fit) {
  fit_sim <- sampling(
    observations = observations_sim,
    populations = populations_sim,
    locations = locations_sim,
    stan_opts = stan_options(
      chains = 4L,
      iter = 1000L,
      threading = TRUE,
      seed = 1L
    )
  )
} else {
  data("fit_sim", package = "imuGAP")
}

# --- 3. Define prediction targets --------------------------------------------
#
# Validation target: replicate each observation series over the cohorts where
# it is observed, to compare the fit with the data.
series_target <- create_series_target(pops)

# Out-of-sample target: coverage "now". A snapshot shows every age at a single
# point in time (birth cohort + age). In snapshot mode, `cohort` is the
# reference cohort: the birth cohort of the oldest age at that time. Target
# "now" as the latest time the fit covers every age: the last modeled birth
# cohort at the youngest age, which places the oldest age `diff(range(ages))`
# cohorts earlier.
ages <- 2:18
reference_cohort <- max(populations_sim$cohort) - diff(range(ages))
target_sim <- create_target(
  location = locs$loc_id,
  age_min = ages,
  cohort = reference_cohort,
  dose = c(1, 2),
  mode = "snapshot"
)

# --- 4. Predict coverage ------------------------------------------------------
series_preds <- predict(fit_sim, target = series_target, posterior_size = 100)
predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)

# --- 5. Compare observation series with predicted trends ---------------------
#
# Pair each series' expected values with its observations.
series_cmp <- compare_series(
  obs,
  pops,
  summarise_series(series_preds, series_target)
)
# add each location's layer and parent, for selecting and faceting
series_cmp[locs, on = .(loc_id), `:=`(layer = i.layer, parent_id = i.parent_id)]

# State-wide observation series
p_state <- plot_series_comparison(series_cmp[layer == 1L]) +
  coord_cartesian(ylim = c(0.75, 1))
print(p_state)
pause()

# County observation series (right-censored: lower bounds on coverage)
p_county <- plot_series_comparison(series_cmp[layer == 2L]) +
  facet_wrap(~loc_id) +
  coord_cartesian(ylim = c(0.6, 1)) +
  theme(legend.position = "bottom")
print(p_county)
pause()

# Kindergarten enrollment series by school, faceted by county (some schools
# over-report: upper bounds on coverage)
p_school <- plot_series_comparison(series_cmp[layer == 3L]) +
  aes(color = loc_id, fill = loc_id) +
  facet_wrap(~parent_id) +
  guides(color = "none", fill = "none") +
  theme(legend.position = "bottom")
print(p_school)
pause()

# --- 6. Coverage now, by age and school --------------------------------------
#
# Two-dose coverage for school-age children (ages 5 to 18), from the snapshot
# predictions, with schools grouped by county.
summary_predict <- summary(predict_sim)
school_now <- summary_predict[
  locs[layer == 3L, .(loc_id, county = parent_id)],
  on = .(loc_id)
][dose == 2 & age_min >= 5]
p_now <- plot_coverage_snapshot(school_now) +
  facet_grid(county ~ ., scales = "free_y", space = "free_y")
print(p_now)
```

------------------------------------------------------------------------

## Further Reading

To explore advanced features and deeper technical details, see the
companion vignettes:

- **[Included Example Datasets and Data
  Validation](https://accidda.github.io/imuGAP/articles/example_data.md)**:
  Detailed documentation of the bundled simulation fixtures,
  surveillance stream types (ChildVaxView, SchoolVaxView, TeenVaxView,
  county 6th-grade surveys, and school records, including left- and
  right-censored streams and noiseless fixtures), canonicalization
  rules, and validation error diagnostics.

- **[Flexible Location Layers in
  imuGAP](https://accidda.github.io/imuGAP/articles/user_specified_layers.md)**:
  Demonstrates how `imuGAP` estimates the process model across 1-layer,
  2-layer, and multi-layer hierarchical population structures, showing
  how inferred relationships enable sub-regional estimation and cohort
  projection.

- **[Fit Inspection and Stan
  Diagnostics](https://accidda.github.io/imuGAP/articles/examining_fits.md)**:
  Comprehensive guide to MCMC convergence assessment, parameter
  extraction with
  [`extract_imugap()`](https://accidda.github.io/imuGAP/reference/extract_imugap.md),
  and parameter recovery trace plots for $`\beta_{\text{bs}}`$,
  $`\sigma_{\text{layer}}`$, $`\delta_{\text{loc}}`$, and $`\lambda`$.

- **[Model Evaluation & PSIS-LOO
  Cross-Validation](https://accidda.github.io/imuGAP/articles/leave_some_out.md)**:
  Shows how to compute pointwise log-likelihoods and compare models
  using [`loo::loo()`](https://mc-stan.org/loo/reference/loo.html) and
  Pareto-smoothed importance sampling diagnostics.

- **[Numerical Approximations in
  imuGAP](https://accidda.github.io/imuGAP/articles/numerical_approximations.md)**:
  Documents the numerical methods used inside Stan, including
  Camp-Paulson approximations for large-sample censored binomial CDFs
  and Taylor guards for coinciding dose hazard rates.
