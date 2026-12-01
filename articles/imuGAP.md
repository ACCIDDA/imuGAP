# Getting Started with imuGAP

## Introduction

`imuGAP` (Immunity: Geographic & Age-based Projection) estimates an
underlying process model for vaccination on an arbitrary hierarchical
population structure, which can then be used to predict vaccination
coverage. Internally, `imuGAP` performs Bayesian inference via the Stan
probabilistic programming language.

The package enables researchers and public health analysts to synthesize
across multiple heterogeneous surveillance streams (such as national
surveys, state school entry records, and local coverage censuses) to:

1.  **Estimate current vaccination coverage** across arbitrary
    sub-populations and geographic levels.
2.  **Project cohort trajectories** (e.g. coverage at each age from
    birth through adolescence for a given birth cohort).
3.  **Impute missing data gaps** across unobserved years, age groups, or
    sub-regions by leveraging inferred relationships via the process
    model.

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
    $`\rightarrow`$ County $`\rightarrow`$ School). This may optionally
    include population sizes, which may be necessary to ensure accurate
    results when entities within the same layer differ substantially in
    size.
2.  `observations`: Empirical survey counts (`positive` and `sample_n`)
    and censoring indicators.
3.  `populations`: Metadata and fractional weights mapping observations
    to discrete location/age/cohort/dose slices.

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
#> 1:      1 Chickadee Elementary      136      155       NA
#> 2:      2 Chickadee Elementary      126      152       NA
#> 3:      3 Chickadee Elementary      134      156       NA
#> 4:      4 Chickadee Elementary      129      155       NA
#> 5:      5 Chickadee Elementary      143      155       NA
#> 6:      6 Chickadee Elementary      140      158       NA
head(populations_sim)
#>    obs_id               loc_id cohort   age  dose weight
#>     <int>               <char>  <int> <int> <int>  <num>
#> 1:      1 Chickadee Elementary      1     5     2      1
#> 2:      2 Chickadee Elementary      2     5     2      1
#> 3:      3 Chickadee Elementary      3     5     2      1
#> 4:      4 Chickadee Elementary      4     5     2      1
#> 5:      5 Chickadee Elementary      5     5     2      1
#> 6:      6 Chickadee Elementary      6     5     2      1
```

Input datasets are automatically validated and canonicalized during
sampling via
[`canonicalize_locations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
[`canonicalize_observations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md),
and
[`canonicalize_populations()`](https://accidda.github.io/imuGAP/reference/canonicalize.md).

For an in-depth walkthrough of flexible surveillance stream
structures—including right-censored observations (such as when
surveillance reports only complete coverage for a bundle of vaccines,
not specifically the target vaccine) and composite observations that mix
multiple age groups or populations—see **[Included Example Datasets and
Data
Validation](https://accidda.github.io/imuGAP/articles/example_data.md)**.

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
#>   Observations: 841 total (775 uncensored, 66 right-censored)
#> 
#> Inference for Stan model: bspline_static_zero_halley2_logit.
#> 4 chains, each with iter=125; warmup=0; thin=1; 
#> post-warmup draws per chain=125, total post-warmup draws=500.
#> 
#>                       mean se_mean   sd      2.5%       25%       50%       75%
#> beta_bs[1]           -1.68    0.00 0.03     -1.74     -1.70     -1.68     -1.65
#> beta_bs[2]           -1.88    0.00 0.06     -1.98     -1.91     -1.88     -1.84
#> beta_bs[3]           -2.47    0.00 0.09     -2.65     -2.53     -2.47     -2.41
#> beta_bs[4]           -3.13    0.00 0.10     -3.33     -3.20     -3.13     -3.06
#> beta_bs[5]           -2.58    0.00 0.09     -2.77     -2.64     -2.58     -2.52
#> sigma_layer[1]        0.57    0.01 0.30      0.21      0.34      0.50      0.71
#> sigma_layer[2]        0.72    0.01 0.12      0.52      0.63      0.70      0.78
#> lambda_raw[1]         1.02    0.00 0.03      0.97      1.00      1.02      1.04
#> lambda_raw[2]         1.07    0.00 0.02      1.04      1.06      1.07      1.08
#> raw_phi_root[1]      -1.68    0.00 0.03     -1.74     -1.70     -1.68     -1.65
#> raw_phi_root[2]      -1.72    0.00 0.03     -1.77     -1.74     -1.72     -1.70
#> raw_phi_root[3]      -1.76    0.00 0.02     -1.81     -1.78     -1.76     -1.75
#> raw_phi_root[4]      -1.81    0.00 0.02     -1.86     -1.83     -1.81     -1.80
#> raw_phi_root[5]      -1.86    0.00 0.03     -1.91     -1.88     -1.86     -1.85
#> raw_phi_root[6]      -1.92    0.00 0.03     -1.97     -1.93     -1.91     -1.90
#> raw_phi_root[7]      -1.97    0.00 0.03     -2.02     -1.99     -1.97     -1.95
#> raw_phi_root[8]      -2.03    0.00 0.03     -2.08     -2.04     -2.03     -2.01
#> raw_phi_root[9]      -2.08    0.00 0.03     -2.14     -2.10     -2.08     -2.07
#> raw_phi_root[10]     -2.14    0.00 0.03     -2.20     -2.16     -2.14     -2.12
#> raw_phi_root[11]     -2.20    0.00 0.03     -2.26     -2.22     -2.20     -2.18
#> raw_phi_root[12]     -2.26    0.00 0.03     -2.32     -2.29     -2.27     -2.25
#> raw_phi_root[13]     -2.33    0.00 0.03     -2.39     -2.35     -2.33     -2.31
#> raw_phi_root[14]     -2.39    0.00 0.03     -2.46     -2.41     -2.39     -2.37
#> raw_phi_root[15]     -2.46    0.00 0.04     -2.52     -2.48     -2.46     -2.43
#> raw_phi_root[16]     -2.52    0.00 0.04     -2.59     -2.55     -2.52     -2.49
#> raw_phi_root[17]     -2.58    0.00 0.04     -2.66     -2.61     -2.58     -2.56
#> raw_phi_root[18]     -2.65    0.00 0.04     -2.72     -2.67     -2.65     -2.62
#> raw_phi_root[19]     -2.70    0.00 0.04     -2.79     -2.73     -2.70     -2.67
#> raw_phi_root[20]     -2.76    0.00 0.05     -2.85     -2.79     -2.76     -2.73
#> raw_phi_root[21]     -2.80    0.00 0.05     -2.89     -2.84     -2.80     -2.77
#> raw_phi_root[22]     -2.84    0.00 0.05     -2.93     -2.87     -2.84     -2.80
#> raw_phi_root[23]     -2.86    0.00 0.05     -2.96     -2.90     -2.86     -2.83
#> raw_phi_root[24]     -2.88    0.00 0.05     -2.98     -2.91     -2.87     -2.84
#> raw_phi_root[25]     -2.87    0.00 0.05     -2.98     -2.91     -2.87     -2.84
#> raw_phi_root[26]     -2.85    0.00 0.05     -2.96     -2.89     -2.85     -2.82
#> raw_phi_root[27]     -2.82    0.00 0.05     -2.92     -2.85     -2.82     -2.78
#> raw_phi_root[28]     -2.76    0.00 0.06     -2.88     -2.80     -2.76     -2.72
#> raw_phi_root[29]     -2.68    0.00 0.07     -2.83     -2.73     -2.68     -2.64
#> raw_phi_root[30]     -2.58    0.00 0.09     -2.77     -2.64     -2.58     -2.52
#> mu_offset[1,1]       -0.03    0.00 0.00     -0.03     -0.03     -0.03     -0.02
#> mu_offset[1,2]       -0.09    0.00 0.01     -0.11     -0.10     -0.09     -0.08
#> mu_offset[1,3]       -0.20    0.00 0.03     -0.27     -0.21     -0.20     -0.18
#> mu_offset[1,4]       -0.13    0.00 0.04     -0.21     -0.15     -0.12     -0.10
#> mu_offset[2,1]       -0.03    0.00 0.00     -0.03     -0.03     -0.03     -0.02
#> mu_offset[2,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.08
#> mu_offset[2,3]       -0.21    0.00 0.03     -0.27     -0.22     -0.20     -0.19
#> mu_offset[2,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.10
#> mu_offset[3,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[3,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.08
#> mu_offset[3,3]       -0.21    0.00 0.03     -0.28     -0.23     -0.21     -0.19
#> mu_offset[3,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.10
#> mu_offset[4,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[4,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.09
#> mu_offset[4,3]       -0.22    0.00 0.03     -0.29     -0.23     -0.21     -0.20
#> mu_offset[4,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.11
#> mu_offset[5,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[5,2]       -0.10    0.00 0.01     -0.12     -0.10     -0.10     -0.09
#> mu_offset[5,3]       -0.22    0.00 0.03     -0.29     -0.24     -0.22     -0.20
#> mu_offset[5,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.11
#> mu_offset[6,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[6,2]       -0.10    0.00 0.01     -0.12     -0.10     -0.10     -0.09
#> mu_offset[6,3]       -0.23    0.00 0.03     -0.30     -0.24     -0.23     -0.21
#> mu_offset[6,4]       -0.13    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[7,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[7,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[7,3]       -0.24    0.00 0.03     -0.31     -0.25     -0.23     -0.22
#> mu_offset[7,4]       -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[8,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[8,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[8,3]       -0.24    0.00 0.03     -0.31     -0.26     -0.24     -0.22
#> mu_offset[8,4]       -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[9,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[9,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[9,3]       -0.25    0.00 0.03     -0.32     -0.26     -0.24     -0.23
#> mu_offset[9,4]       -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[10,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[10,2]      -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[10,3]      -0.25    0.00 0.03     -0.33     -0.27     -0.25     -0.23
#> mu_offset[10,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.13     -0.11
#> mu_offset[11,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[11,2]      -0.11    0.00 0.01     -0.13     -0.11     -0.10     -0.10
#> mu_offset[11,3]      -0.26    0.00 0.03     -0.33     -0.28     -0.26     -0.24
#> mu_offset[11,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.13     -0.11
#> mu_offset[12,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[12,2]      -0.11    0.00 0.01     -0.14     -0.11     -0.11     -0.10
#> mu_offset[12,3]      -0.27    0.00 0.03     -0.34     -0.28     -0.26     -0.24
#> mu_offset[12,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.13     -0.11
#> mu_offset[13,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[13,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[13,3]      -0.27    0.00 0.03     -0.35     -0.29     -0.27     -0.25
#> mu_offset[13,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.13     -0.11
#> mu_offset[14,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[14,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[14,3]      -0.28    0.00 0.03     -0.35     -0.29     -0.27     -0.25
#> mu_offset[14,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.11
#> mu_offset[15,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[15,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[15,3]      -0.28    0.00 0.03     -0.36     -0.30     -0.28     -0.26
#> mu_offset[15,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.11
#> mu_offset[16,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[16,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[16,3]      -0.29    0.00 0.03     -0.36     -0.31     -0.28     -0.27
#> mu_offset[16,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.11
#> mu_offset[17,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[17,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[17,3]      -0.29    0.00 0.03     -0.37     -0.31     -0.29     -0.27
#> mu_offset[17,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[18,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[18,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[18,3]      -0.30    0.00 0.03     -0.37     -0.32     -0.29     -0.27
#> mu_offset[18,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[19,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[19,2]      -0.12    0.00 0.01     -0.15     -0.12     -0.11     -0.11
#> mu_offset[19,3]      -0.30    0.00 0.03     -0.38     -0.32     -0.30     -0.28
#> mu_offset[19,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[20,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[20,2]      -0.12    0.00 0.01     -0.15     -0.12     -0.12     -0.11
#> mu_offset[20,3]      -0.30    0.00 0.03     -0.38     -0.32     -0.30     -0.28
#> mu_offset[20,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[21,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[21,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[21,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.30     -0.28
#> mu_offset[21,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[22,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[22,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[22,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[22,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[23,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[23,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[23,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[23,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[24,1]      -0.04    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[24,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[24,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[24,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[25,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[25,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[25,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[25,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[26,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[26,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[26,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[26,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[27,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[27,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[27,3]      -0.31    0.00 0.03     -0.39     -0.33     -0.31     -0.29
#> mu_offset[27,4]      -0.15    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[28,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[28,2]      -0.12    0.00 0.01     -0.15     -0.12     -0.12     -0.11
#> mu_offset[28,3]      -0.31    0.00 0.03     -0.38     -0.32     -0.30     -0.28
#> mu_offset[28,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[29,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[29,2]      -0.12    0.00 0.01     -0.14     -0.12     -0.11     -0.11
#> mu_offset[29,3]      -0.30    0.00 0.03     -0.38     -0.32     -0.30     -0.28
#> mu_offset[29,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[30,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[30,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[30,3]      -0.29    0.00 0.03     -0.37     -0.31     -0.29     -0.27
#> mu_offset[30,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> lp__             -76846.17    0.28 5.08 -76857.33 -76849.38 -76845.82 -76842.69
#>                      97.5% n_eff Rhat
#> beta_bs[1]           -1.61  1287 1.00
#> beta_bs[2]           -1.77   564 1.01
#> beta_bs[3]           -2.30   744 1.00
#> beta_bs[4]           -2.94   607 1.00
#> beta_bs[5]           -2.41  1245 1.00
#> sigma_layer[1]        1.34   538 1.01
#> sigma_layer[2]        0.99   248 1.01
#> lambda_raw[1]         1.08   809 1.00
#> lambda_raw[2]         1.10   766 1.00
#> raw_phi_root[1]      -1.61  1287 1.00
#> raw_phi_root[2]      -1.67  1184 1.00
#> raw_phi_root[3]      -1.72   962 1.00
#> raw_phi_root[4]      -1.77   830 1.00
#> raw_phi_root[5]      -1.81   749 1.00
#> raw_phi_root[6]      -1.87   715 1.01
#> raw_phi_root[7]      -1.92   718 1.00
#> raw_phi_root[8]      -1.97   763 1.00
#> raw_phi_root[9]      -2.03   866 1.00
#> raw_phi_root[10]     -2.09   899 1.00
#> raw_phi_root[11]     -2.15   912 1.00
#> raw_phi_root[12]     -2.21   908 1.00
#> raw_phi_root[13]     -2.27   895 1.00
#> raw_phi_root[14]     -2.33   884 1.00
#> raw_phi_root[15]     -2.39   877 1.00
#> raw_phi_root[16]     -2.45   875 1.00
#> raw_phi_root[17]     -2.51   871 1.00
#> raw_phi_root[18]     -2.57   860 1.00
#> raw_phi_root[19]     -2.62   842 1.00
#> raw_phi_root[20]     -2.67   819 1.00
#> raw_phi_root[21]     -2.71   797 1.00
#> raw_phi_root[22]     -2.74   780 1.00
#> raw_phi_root[23]     -2.76   774 1.00
#> raw_phi_root[24]     -2.77   777 1.00
#> raw_phi_root[25]     -2.77   800 1.00
#> raw_phi_root[26]     -2.76   860 1.00
#> raw_phi_root[27]     -2.72  1008 1.00
#> raw_phi_root[28]     -2.66  1222 1.00
#> raw_phi_root[29]     -2.55  1323 1.00
#> raw_phi_root[30]     -2.41  1245 1.00
#> mu_offset[1,1]       -0.02  1805 1.00
#> mu_offset[1,2]       -0.07   877 1.00
#> mu_offset[1,3]       -0.16   936 1.00
#> mu_offset[1,4]       -0.07   991 1.00
#> mu_offset[2,1]       -0.02  1779 1.00
#> mu_offset[2,2]       -0.07   864 1.00
#> mu_offset[2,3]       -0.16   931 1.00
#> mu_offset[2,4]       -0.07   993 1.00
#> mu_offset[3,1]       -0.02  1758 1.00
#> mu_offset[3,2]       -0.07   857 1.00
#> mu_offset[3,3]       -0.17   929 1.00
#> mu_offset[3,4]       -0.07   995 1.00
#> mu_offset[4,1]       -0.02  1746 1.00
#> mu_offset[4,2]       -0.07   854 1.00
#> mu_offset[4,3]       -0.17   928 1.00
#> mu_offset[4,4]       -0.07   997 1.00
#> mu_offset[5,1]       -0.02  1741 1.00
#> mu_offset[5,2]       -0.07   855 1.00
#> mu_offset[5,3]       -0.18   930 1.00
#> mu_offset[5,4]       -0.07   999 1.00
#> mu_offset[6,1]       -0.02  1743 1.00
#> mu_offset[6,2]       -0.08   858 1.00
#> mu_offset[6,3]       -0.18   932 1.00
#> mu_offset[6,4]       -0.07  1001 1.00
#> mu_offset[7,1]       -0.02  1748 1.00
#> mu_offset[7,2]       -0.08   863 1.00
#> mu_offset[7,3]       -0.19   936 1.00
#> mu_offset[7,4]       -0.08  1003 1.00
#> mu_offset[8,1]       -0.02  1756 1.00
#> mu_offset[8,2]       -0.08   869 1.00
#> mu_offset[8,3]       -0.19   941 1.00
#> mu_offset[8,4]       -0.08  1004 1.00
#> mu_offset[9,1]       -0.02  1765 1.00
#> mu_offset[9,2]       -0.08   875 1.00
#> mu_offset[9,3]       -0.20   945 1.00
#> mu_offset[9,4]       -0.08  1006 1.00
#> mu_offset[10,1]      -0.02  1774 1.00
#> mu_offset[10,2]      -0.08   882 1.00
#> mu_offset[10,3]      -0.21   950 1.00
#> mu_offset[10,4]      -0.08  1008 1.00
#> mu_offset[11,1]      -0.02  1781 1.00
#> mu_offset[11,2]      -0.08   888 1.00
#> mu_offset[11,3]      -0.21   955 1.00
#> mu_offset[11,4]      -0.08  1009 1.00
#> mu_offset[12,1]      -0.02  1786 1.00
#> mu_offset[12,2]      -0.08   893 1.00
#> mu_offset[12,3]      -0.22   959 1.00
#> mu_offset[12,4]      -0.08  1010 1.00
#> mu_offset[13,1]      -0.03  1790 1.00
#> mu_offset[13,2]      -0.08   898 1.00
#> mu_offset[13,3]      -0.22   963 1.00
#> mu_offset[13,4]      -0.08  1011 1.00
#> mu_offset[14,1]      -0.03  1792 1.00
#> mu_offset[14,2]      -0.09   901 1.00
#> mu_offset[14,3]      -0.23   967 1.00
#> mu_offset[14,4]      -0.08  1012 1.00
#> mu_offset[15,1]      -0.03  1791 1.00
#> mu_offset[15,2]      -0.09   904 1.00
#> mu_offset[15,3]      -0.23   971 1.00
#> mu_offset[15,4]      -0.08  1013 1.00
#> mu_offset[16,1]      -0.03  1788 1.00
#> mu_offset[16,2]      -0.09   905 1.00
#> mu_offset[16,3]      -0.24   974 1.00
#> mu_offset[16,4]      -0.08  1014 1.00
#> mu_offset[17,1]      -0.03  1783 1.00
#> mu_offset[17,2]      -0.09   906 1.00
#> mu_offset[17,3]      -0.24   977 1.00
#> mu_offset[17,4]      -0.08  1015 1.00
#> mu_offset[18,1]      -0.03  1778 1.00
#> mu_offset[18,2]      -0.09   906 1.00
#> mu_offset[18,3]      -0.24   980 1.00
#> mu_offset[18,4]      -0.08  1015 1.00
#> mu_offset[19,1]      -0.03  1772 1.00
#> mu_offset[19,2]      -0.09   906 1.00
#> mu_offset[19,3]      -0.25   982 1.00
#> mu_offset[19,4]      -0.08  1016 1.00
#> mu_offset[20,1]      -0.03  1766 1.00
#> mu_offset[20,2]      -0.09   906 1.00
#> mu_offset[20,3]      -0.25   983 1.00
#> mu_offset[20,4]      -0.08  1016 1.00
#> mu_offset[21,1]      -0.03  1761 1.00
#> mu_offset[21,2]      -0.09   906 1.00
#> mu_offset[21,3]      -0.25   985 1.00
#> mu_offset[21,4]      -0.08  1017 1.00
#> mu_offset[22,1]      -0.03  1757 1.00
#> mu_offset[22,2]      -0.09   907 1.00
#> mu_offset[22,3]      -0.25   986 1.00
#> mu_offset[22,4]      -0.08  1017 1.00
#> mu_offset[23,1]      -0.03  1754 1.00
#> mu_offset[23,2]      -0.09   908 1.00
#> mu_offset[23,3]      -0.26   986 1.00
#> mu_offset[23,4]      -0.08  1017 1.00
#> mu_offset[24,1]      -0.03  1754 1.00
#> mu_offset[24,2]      -0.09   909 1.00
#> mu_offset[24,3]      -0.26   986 1.00
#> mu_offset[24,4]      -0.08  1017 1.00
#> mu_offset[25,1]      -0.03  1755 1.00
#> mu_offset[25,2]      -0.09   912 1.00
#> mu_offset[25,3]      -0.26   986 1.00
#> mu_offset[25,4]      -0.08  1017 1.00
#> mu_offset[26,1]      -0.03  1760 1.00
#> mu_offset[26,2]      -0.09   916 1.00
#> mu_offset[26,3]      -0.26   986 1.00
#> mu_offset[26,4]      -0.08  1017 1.00
#> mu_offset[27,1]      -0.03  1768 1.00
#> mu_offset[27,2]      -0.09   922 1.00
#> mu_offset[27,3]      -0.25   986 1.00
#> mu_offset[27,4]      -0.08  1017 1.00
#> mu_offset[28,1]      -0.03  1790 1.00
#> mu_offset[28,2]      -0.09   931 1.00
#> mu_offset[28,3]      -0.25   986 1.00
#> mu_offset[28,4]      -0.08  1017 1.00
#> mu_offset[29,1]      -0.03  1854 1.00
#> mu_offset[29,2]      -0.09   946 1.00
#> mu_offset[29,3]      -0.25   987 1.00
#> mu_offset[29,4]      -0.08  1017 1.00
#> mu_offset[30,1]      -0.03  1875 1.00
#> mu_offset[30,2]      -0.09   969 1.00
#> mu_offset[30,3]      -0.24   988 1.00
#> mu_offset[30,4]      -0.08  1017 1.00
#> lp__             -76836.68   319 1.01
#> 
#> Samples were drawn using NUTS(diag_e) at Tue Dec  1 20:41:42 2026.
#> For each parameter, n_eff is a crude measure of effective sample size,
#> and Rhat is the potential scale reduction factor on split chains (at 
#> convergence, Rhat=1).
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

You can load the pre-computed prediction fixture `predict_sim`:

``` r

data("predict_sim", package = "imuGAP")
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
#>                      State 0.8946846 0.8922339 0.8948873 0.8971920
#>                    Scruggs 0.8976135 0.8944025 0.8977119 0.9000276
#>                     Simone 0.8740263 0.8702716 0.8741054 0.8779297
#>                     Watson 0.9123229 0.9093072 0.9125625 0.9151970
#>       Chickadee Elementary 0.9158870 0.9094654 0.9160909 0.9218682
#>           Nuthatch Academy 0.9062046 0.9017810 0.9065708 0.9106041
#>          Blue Heron School 0.9147420 0.9092952 0.9143120 0.9212208
#>      Flycatcher Elementary 0.9292722 0.9221567 0.9295157 0.9353412
#>   Bluebird Learning Center 0.9255289 0.9194345 0.9253411 0.9312465
#>            Catbird Academy 0.8946931 0.8907585 0.8944527 0.8990549
#>           Finch Elementary 0.8986755 0.8848123 0.8987856 0.9116592
#>             Sparrow School 0.9220000 0.9144540 0.9220681 0.9286148
#>  Towhee Children's Academy 0.8460053 0.8366341 0.8463007 0.8539324
#>         Warbler Elementary 0.8621233 0.8491254 0.8621163 0.8796947
#>           Egret Elementary 0.9241777 0.9204567 0.9241913 0.9281442
#>           Cardinal Academy 0.7184355 0.6963561 0.7171640 0.7432860
#>             Bunting School 0.8044767 0.7927573 0.8042476 0.8157532
#>            Tanager Academy 0.9357704 0.9290887 0.9358668 0.9438119
#>       Oriole Youth Academy 0.8767250 0.8704948 0.8771573 0.8833795
#>   Grosbeak Learning Center 0.7005329 0.6695616 0.7002781 0.7294782
#>           Junco Elementary 0.8948648 0.8894788 0.8948102 0.9003277
#>          Meadowlark School 0.8970496 0.8876181 0.8972428 0.9080062
#>       Goldfinch Elementary 0.9131173 0.9069441 0.9135106 0.9191155
#>        Mockingbird Academy 0.8981719 0.8855793 0.8990021 0.9062142
#>    Kinglet Learning Center 0.9349153 0.9295702 0.9352129 0.9394386
#>               Vireo School 0.9341816 0.9276439 0.9339608 0.9424143
#>         Kingfisher Academy 0.8917432 0.8827495 0.8918402 0.9011339
#>       Cormorant Elementary 0.9112174 0.9057917 0.9110888 0.9169442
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

#### Extracting Long-Format Draws for Custom Analysis

Use [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) to
extract individual MCMC draws in a tidy, long format:

``` r

draws_df <- as.data.frame(predict_sim)
head(draws_df)
#>    iteration chain obs_c_id loc_id   age cohort  dose weight loc_c_id coverage
#>        <int> <int>    <int> <char> <int>  <num> <num>  <num>    <int>    <num>
#> 1:         1     1        1  State     1     29     1      1        1        0
#> 2:         2     1        1  State     1     29     1      1        1        0
#> 3:         3     1        1  State     1     29     1      1        1        0
#> 4:         4     1        1  State     1     29     1      1        1        0
#> 5:         5     1        1  State     1     29     1      1        1        0
#> 6:         6     1        1  State     1     29     1      1        1        0
```

------------------------------------------------------------------------

## Summary and Guide to Other Vignettes

To explore advanced features and deeper technical details, see the
following companion vignettes:

- **[Included Example Datasets and Data
  Validation](https://accidda.github.io/imuGAP/articles/example_data.md)**:
  Detailed documentation of the bundled simulation fixtures,
  surveillance stream types (ChildVaxView, SchoolVaxView, TeenVaxView),
  canonicalization rules, and validation error diagnostics.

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
