# Getting Started with imuGAP

## Introduction

`imuGAP` (Immunity: Geographic & Age-based Projection) solves the
problem of getting vaccine-derived immunity estimates for populations
where we do not have direct estimates, such as when a particular
location reports intermittently or we only have stale observations for a
cohort from many years ago.

`imuGAP` works with your [population
structure](https://accidda.github.io/imuGAP/articles/user_specified_layers.md)
and your mixture of data streams (e.g. national surveys, local school
entry records, and/or one-off coverage censuses) to create a vaccination
uptake model. In essence, `imuGAP` performs a custom regression, which
you can then use like any other regression model, for example to:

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

------------------------------------------------------------------------

### 2. Fitting the Model

You can fit the model to your data by calling
[`sampling()`](https://accidda.github.io/imuGAP/reference/sampling.md).
Configure model options (such as B-spline degrees of freedom and dose
eligibility ages) with
[`imugap_options()`](https://accidda.github.io/imuGAP/reference/imugap_options.md),
and specify MCMC sampler settings (chains, iterations, backend) with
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
#> Inference for Stan model: bspline_static_zero_halley2_logit.
#> 4 chains, each with iter=125; warmup=0; thin=1; 
#> post-warmup draws per chain=125, total post-warmup draws=500.
#> 
#>                 mean se_mean   sd  2.5%   50% 97.5% n_eff Rhat
#> beta_bs[1]     -1.67    0.00 0.03 -1.73 -1.67 -1.60  1193 1.00
#> beta_bs[2]     -1.87    0.00 0.05 -1.98 -1.87 -1.77  1037 1.01
#> beta_bs[3]     -2.46    0.00 0.09 -2.64 -2.46 -2.29   982 1.00
#> beta_bs[4]     -3.12    0.00 0.10 -3.33 -3.12 -2.92  1118 1.01
#> beta_bs[5]     -2.55    0.00 0.09 -2.74 -2.55 -2.38  1534 1.00
#> sigma_layer[1]  0.56    0.01 0.30  0.20  0.49  1.30   583 1.00
#> sigma_layer[2]  0.72    0.01 0.13  0.51  0.71  1.03   305 1.01
#> lambda_raw[1]   1.03    0.00 0.03  0.98  1.03  1.08  1046 1.01
#> lambda_raw[2]   1.07    0.00 0.02  1.04  1.07  1.10  1022 1.01
#> 
#> Samples were drawn using NUTS(diag_e) at Wed Dec  9 02:09:32 2026.
#> For each parameter, n_eff is a crude measure of effective sample size,
#> and Rhat is the potential scale reduction factor on split chains (at 
#> convergence, Rhat=1).
#> 
#> Omitting raw_phi_root, off_layer, mu_offset, p_obs, log_lik, lp__; pass `pars = "all"` or `pars = c(...)` to display.
```

------------------------------------------------------------------------

### 3. Defining a Prediction Target Grid

To generate coverage predictions for specific populations, define a
target grid using
[`create_target()`](https://accidda.github.io/imuGAP/reference/create_target.md).

For example, to evaluate a cross-sectional “snapshot” across all
locations for ages 1 through 18 and doses 1 and 2:

``` r

target_grid <- create_target(
  location = unique(locations_sim$loc_id),
  age = 1:18,
  cohort = max(populations_sim$cohort) - 18,
  dose = c(1, 2),
  mode = "snapshot"
)
head(target_grid)
#>    obs_c_id               loc_id   age cohort  dose weight
#>       <int>               <char> <int>  <num> <num>  <num>
#> 1:        1                State     1     29     1      1
#> 2:        2              Scruggs     1     29     1      1
#> 3:        3               Simone     1     29     1      1
#> 4:        4               Watson     1     29     1      1
#> 5:        5 Chickadee Elementary     1     29     1      1
#> 6:        6     Nuthatch Academy     1     29     1      1
```

------------------------------------------------------------------------

### 4. Predicting Coverage

Pass the model fit and target grid to
[`predict()`](https://rdrr.io/r/stats/predict.html) to generate
posterior draws of coverage on the natural (probability) scale:

``` r

# Generate posterior draws for each target slice
predict_res <- predict(object = fit_sim, target = target_grid, posterior_size = 100)
```

You can generate predictions for `target_sim` using
[`predict()`](https://rdrr.io/r/stats/predict.html):

``` r

data("target_sim", package = "imuGAP")
predict_sim <- predict(fit_sim, target = target_sim, posterior_size = 100)
#> Warning in subset_draws_tail(draws_array, posterior_size): predict() is using a
#> sub-sample of 100 posterior draws and does not check whether it is adequate
#> (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.008 seconds (Generated Quantities)
predict_sim
#> An imuGAP predictions object (`imugap_predict`):
#>   Targets:   1008 target population slices across 28 locations
#>   Posterior: 100 draws (4 chains x 25 iterations)
#> 
#> Use summary() to compute quantiles or as.data.frame() to convert to a long table.
```

------------------------------------------------------------------------

### 5. Summarizing and Visualizing Predictions

You can compute vaccination coverage estimate summary statistics
(posterior mean, median, and credible intervals) on the natural
(probability) scale across your prediction targets using
[`summary()`](https://rdrr.io/r/base/summary.html):

``` r

summary_predict <- summary(predict_sim)

# Filter coverage estimate statistics to a specific target slice (e.g. age 5, dose 2)
subset(
  summary_predict,
  age == 5 & dose == 2,
  select = -c(age, dose, weight, cohort, obs_c_id, loc_c_id)
) |>
  print(row.names = FALSE)
#>                     loc_id      mean      q2_5       q50     q97_5
#>                     <char>     <num>     <num>     <num>     <num>
#>                      State 0.8940079 0.8907832 0.8941679 0.8969310
#>                    Scruggs 0.8970034 0.8939307 0.8969319 0.9003074
#>                     Simone 0.8731541 0.8683365 0.8730422 0.8783824
#>                     Watson 0.9117171 0.9075245 0.9116770 0.9153120
#>       Chickadee Elementary 0.9089543 0.9003977 0.9094833 0.9174278
#>           Nuthatch Academy 0.9061930 0.9018515 0.9064959 0.9101608
#>          Blue Heron School 0.9147722 0.9082263 0.9148792 0.9205813
#>      Flycatcher Elementary 0.9305548 0.9224438 0.9306615 0.9372493
#>   Bluebird Learning Center 0.9262699 0.9167084 0.9262983 0.9347834
#>            Catbird Academy 0.8950420 0.8896678 0.8947968 0.8996156
#>           Finch Elementary 0.8988180 0.8856018 0.8990310 0.9107243
#>             Sparrow School 0.9222156 0.9146473 0.9221608 0.9286918
#>  Towhee Children's Academy 0.8454037 0.8374972 0.8455044 0.8517553
#>         Warbler Elementary 0.8603803 0.8438555 0.8615025 0.8741101
#>           Egret Elementary 0.9217564 0.9153553 0.9217696 0.9271527
#>           Cardinal Academy 0.6986351 0.6622681 0.6996499 0.7299611
#>             Bunting School 0.8066969 0.7933845 0.8060293 0.8204780
#>            Tanager Academy 0.9356521 0.9286317 0.9362545 0.9415323
#>       Oriole Youth Academy 0.8770423 0.8707696 0.8770191 0.8842683
#>   Grosbeak Learning Center 0.7032824 0.6665578 0.7065027 0.7359064
#>           Junco Elementary 0.8947359 0.8889247 0.8949465 0.8999059
#>          Meadowlark School 0.8970573 0.8862063 0.8972759 0.9067078
#>       Goldfinch Elementary 0.9095987 0.9007702 0.9102498 0.9155249
#>        Mockingbird Academy 0.8987596 0.8897538 0.8982862 0.9086905
#>    Kinglet Learning Center 0.9340020 0.9284816 0.9342274 0.9397870
#>               Vireo School 0.9341416 0.9275038 0.9344877 0.9395761
#>         Kingfisher Academy 0.8919293 0.8798403 0.8928968 0.9013893
#>       Cormorant Elementary 0.9114282 0.9063228 0.9113392 0.9170623
#>                     loc_id      mean      q2_5       q50     q97_5
#>                     <char>     <num>     <num>     <num>     <num>
```

#### State-Level Coverage Trajectory

The following plot shows predicted state-level two-dose coverage across
ages 5 to 18 against the true simulation baseline:

**Show plot code**

``` r

data("latent_params_sim", package = "imuGAP")

state_predict <- summary_predict[loc_id == "State" & dose == 2 & age > 4]
state_idx <- predict_sim$target[loc_id == "State" & dose == 2 & age > 4, which = TRUE]
state_predict[, latent := latent_params_sim$coverage[state_idx]]

ggplot(state_predict) +
  aes(x = age) +
  geom_ribbon(aes(ymin = q2_5, ymax = q97_5, fill = "95% Credible Interval"), alpha = 0.25) +
  geom_line(aes(y = q50, color = "Posterior Median"), linewidth = 0.8) +
  geom_line(aes(y = latent, color = "True Latent"), linetype = "dashed", linewidth = 0.8) +
  scale_x_continuous(breaks = 5:18, minor_breaks = NULL) +
  coord_cartesian(ylim = c(0.8, 1.0)) +
  scale_color_manual(
    name = NULL,
    values = c("Posterior Median" = "black", "True Latent" = "firebrick")
  ) +
  scale_fill_manual(name = NULL, values = c("95% Credible Interval" = "grey50")) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.05, 0.05),
    legend.justification.inside = c(0, 0)
  ) +
  labs(x = "Age", y = "State-Level Two-Dose Coverage")
```

![](imuGAP_files/figure-html/state-viz-1.png)

------------------------------------------------------------------------

#### County-Level Estimates

The following plot compares county-level coverage estimates across
counties:

**Show plot code**

``` r

summary_predict |>
  subset(loc_id %in% c("Scruggs", "Simone", "Watson") & dose == 2 & age > 4) |>
  transform(loc_id = factor(loc_id, levels = c("Simone", "Watson", "Scruggs"))) |>
  ggplot() +
  aes(x = age) +
  geom_line(aes(y = q50, color = loc_id)) +
  geom_ribbon(aes(ymin = q2_5, ymax = q97_5, fill = loc_id), alpha = 0.2) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.12, 0.05),
    legend.justification.inside = c(0, 0)
  ) +
  scale_x_continuous(breaks = 5:18, minor_breaks = NULL) +
  coord_cartesian(ylim = c(0.8, 1.0)) +
  scale_color_discrete(NULL, aesthetics = c("color", "fill")) +
  labs(x = "Age", y = "County-Level Two-Dose Coverage")
```

![](imuGAP_files/figure-html/county-viz-1.png)

------------------------------------------------------------------------

### 6. Putting It All Together

The following block shows the complete start-to-finish analysis workflow
in one place:

``` r

library(imuGAP)

# 1. Load inputs - replace loading the example data with your inputs
data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")
data("populations_sim", package = "imuGAP")

# 2. Configure options and fit the model
model_opts <- imugap_options(df = 5L, dose_schedule = c(1, 4))
stan_opts <- stan_options(chains = 4L, iter = 1000L, threading = TRUE)
fit <- sampling(
  observations = observations_sim,
  populations = populations_sim,
  locations = locations_sim,
  imugap_opts = model_opts,
  stan_opts = stan_opts
)

# 3. Define a target grid, predict, and summarize coverage
target <- create_target(
  location = unique(locations_sim$loc_id),
  age = 1:18,
  cohort = max(populations_sim$cohort) - 18,
  dose = c(1, 2),
  mode = "snapshot"
)
preds <- predict(fit, target = target, posterior_size = 100)
summary(preds)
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
