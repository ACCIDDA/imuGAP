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
#>   Observations: 841 total (775 uncensored, 0 left-censored, 66 right-censored)
#> 
#> Inference for Stan model: bspline_static_zero_halley2_logit.
#> 4 chains, each with iter=125; warmup=0; thin=1; 
#> post-warmup draws per chain=125, total post-warmup draws=500.
#> 
#>                       mean se_mean   sd      2.5%       25%       50%       75%
#> beta_bs[1]           -1.68    0.00 0.03     -1.74     -1.70     -1.68     -1.65
#> beta_bs[2]           -1.88    0.00 0.05     -1.98     -1.92     -1.88     -1.84
#> beta_bs[3]           -2.47    0.00 0.09     -2.64     -2.53     -2.47     -2.41
#> beta_bs[4]           -3.14    0.00 0.10     -3.34     -3.20     -3.14     -3.07
#> beta_bs[5]           -2.58    0.00 0.09     -2.75     -2.64     -2.58     -2.52
#> sigma_layer[1]        0.57    0.01 0.28      0.21      0.35      0.50      0.72
#> sigma_layer[2]        0.72    0.01 0.13      0.51      0.63      0.70      0.79
#> lambda_raw[1]         1.02    0.00 0.03      0.97      1.00      1.02      1.04
#> lambda_raw[2]         1.07    0.00 0.02      1.04      1.06      1.07      1.08
#> raw_phi_root[1]      -1.68    0.00 0.03     -1.74     -1.70     -1.68     -1.65
#> raw_phi_root[2]      -1.72    0.00 0.02     -1.77     -1.73     -1.72     -1.70
#> raw_phi_root[3]      -1.76    0.00 0.02     -1.81     -1.78     -1.76     -1.75
#> raw_phi_root[4]      -1.81    0.00 0.02     -1.86     -1.83     -1.81     -1.80
#> raw_phi_root[5]      -1.86    0.00 0.02     -1.91     -1.88     -1.86     -1.85
#> raw_phi_root[6]      -1.92    0.00 0.03     -1.97     -1.93     -1.91     -1.90
#> raw_phi_root[7]      -1.97    0.00 0.03     -2.02     -1.99     -1.97     -1.95
#> raw_phi_root[8]      -2.03    0.00 0.03     -2.08     -2.04     -2.03     -2.01
#> raw_phi_root[9]      -2.08    0.00 0.03     -2.14     -2.10     -2.08     -2.07
#> raw_phi_root[10]     -2.14    0.00 0.03     -2.20     -2.16     -2.14     -2.12
#> raw_phi_root[11]     -2.20    0.00 0.03     -2.26     -2.22     -2.20     -2.18
#> raw_phi_root[12]     -2.26    0.00 0.03     -2.32     -2.28     -2.27     -2.24
#> raw_phi_root[13]     -2.33    0.00 0.03     -2.39     -2.35     -2.33     -2.31
#> raw_phi_root[14]     -2.39    0.00 0.03     -2.46     -2.41     -2.39     -2.37
#> raw_phi_root[15]     -2.46    0.00 0.03     -2.52     -2.48     -2.45     -2.43
#> raw_phi_root[16]     -2.52    0.00 0.04     -2.59     -2.54     -2.52     -2.50
#> raw_phi_root[17]     -2.59    0.00 0.04     -2.66     -2.61     -2.59     -2.56
#> raw_phi_root[18]     -2.65    0.00 0.04     -2.73     -2.68     -2.65     -2.62
#> raw_phi_root[19]     -2.71    0.00 0.04     -2.79     -2.73     -2.71     -2.68
#> raw_phi_root[20]     -2.76    0.00 0.05     -2.85     -2.79     -2.76     -2.73
#> raw_phi_root[21]     -2.80    0.00 0.05     -2.90     -2.84     -2.80     -2.77
#> raw_phi_root[22]     -2.84    0.00 0.05     -2.94     -2.87     -2.84     -2.81
#> raw_phi_root[23]     -2.87    0.00 0.05     -2.97     -2.90     -2.87     -2.83
#> raw_phi_root[24]     -2.88    0.00 0.05     -2.98     -2.91     -2.88     -2.84
#> raw_phi_root[25]     -2.88    0.00 0.05     -2.98     -2.91     -2.87     -2.84
#> raw_phi_root[26]     -2.86    0.00 0.05     -2.96     -2.89     -2.86     -2.82
#> raw_phi_root[27]     -2.82    0.00 0.05     -2.92     -2.85     -2.82     -2.78
#> raw_phi_root[28]     -2.76    0.00 0.05     -2.87     -2.80     -2.76     -2.72
#> raw_phi_root[29]     -2.68    0.00 0.07     -2.81     -2.73     -2.68     -2.64
#> raw_phi_root[30]     -2.58    0.00 0.09     -2.75     -2.64     -2.58     -2.52
#> mu_offset[1,1]       -0.03    0.00 0.00     -0.03     -0.03     -0.03     -0.02
#> mu_offset[1,2]       -0.09    0.00 0.01     -0.11     -0.10     -0.09     -0.08
#> mu_offset[1,3]       -0.20    0.00 0.03     -0.26     -0.21     -0.20     -0.18
#> mu_offset[1,4]       -0.13    0.00 0.03     -0.21     -0.15     -0.12     -0.10
#> mu_offset[2,1]       -0.03    0.00 0.00     -0.03     -0.03     -0.03     -0.02
#> mu_offset[2,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.08
#> mu_offset[2,3]       -0.20    0.00 0.03     -0.26     -0.22     -0.20     -0.19
#> mu_offset[2,4]       -0.13    0.00 0.04     -0.21     -0.15     -0.13     -0.10
#> mu_offset[3,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[3,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.08
#> mu_offset[3,3]       -0.21    0.00 0.03     -0.27     -0.22     -0.21     -0.19
#> mu_offset[3,4]       -0.13    0.00 0.04     -0.21     -0.15     -0.13     -0.11
#> mu_offset[4,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[4,2]       -0.09    0.00 0.01     -0.12     -0.10     -0.09     -0.09
#> mu_offset[4,3]       -0.22    0.00 0.03     -0.28     -0.23     -0.21     -0.20
#> mu_offset[4,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.11
#> mu_offset[5,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[5,2]       -0.10    0.00 0.01     -0.12     -0.10     -0.09     -0.09
#> mu_offset[5,3]       -0.22    0.00 0.03     -0.28     -0.24     -0.22     -0.20
#> mu_offset[5,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.11
#> mu_offset[6,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[6,2]       -0.10    0.00 0.01     -0.12     -0.11     -0.10     -0.09
#> mu_offset[6,3]       -0.23    0.00 0.03     -0.29     -0.24     -0.23     -0.21
#> mu_offset[6,4]       -0.13    0.00 0.04     -0.22     -0.15     -0.13     -0.11
#> mu_offset[7,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[7,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[7,3]       -0.23    0.00 0.03     -0.30     -0.25     -0.23     -0.22
#> mu_offset[7,4]       -0.13    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[8,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[8,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[8,3]       -0.24    0.00 0.03     -0.30     -0.26     -0.24     -0.22
#> mu_offset[8,4]       -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[9,1]       -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[9,2]       -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.09
#> mu_offset[9,3]       -0.25    0.00 0.03     -0.31     -0.26     -0.24     -0.23
#> mu_offset[9,4]       -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[10,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[10,2]      -0.10    0.00 0.01     -0.13     -0.11     -0.10     -0.10
#> mu_offset[10,3]      -0.25    0.00 0.03     -0.32     -0.27     -0.25     -0.23
#> mu_offset[10,4]      -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[11,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[11,2]      -0.11    0.00 0.01     -0.13     -0.11     -0.10     -0.10
#> mu_offset[11,3]      -0.26    0.00 0.03     -0.32     -0.28     -0.26     -0.24
#> mu_offset[11,4]      -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[12,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[12,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[12,3]      -0.26    0.00 0.03     -0.33     -0.28     -0.26     -0.24
#> mu_offset[12,4]      -0.14    0.00 0.04     -0.22     -0.16     -0.13     -0.11
#> mu_offset[13,1]      -0.03    0.00 0.00     -0.04     -0.03     -0.03     -0.03
#> mu_offset[13,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[13,3]      -0.27    0.00 0.03     -0.34     -0.29     -0.27     -0.25
#> mu_offset[13,4]      -0.14    0.00 0.04     -0.22     -0.16     -0.14     -0.11
#> mu_offset[14,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[14,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[14,3]      -0.28    0.00 0.03     -0.34     -0.29     -0.27     -0.26
#> mu_offset[14,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.11
#> mu_offset[15,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[15,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[15,3]      -0.28    0.00 0.03     -0.35     -0.30     -0.28     -0.26
#> mu_offset[15,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.12
#> mu_offset[16,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[16,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[16,3]      -0.29    0.00 0.03     -0.36     -0.31     -0.28     -0.27
#> mu_offset[16,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.12
#> mu_offset[17,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[17,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[17,3]      -0.29    0.00 0.03     -0.36     -0.31     -0.29     -0.27
#> mu_offset[17,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.12
#> mu_offset[18,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[18,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.11
#> mu_offset[18,3]      -0.30    0.00 0.03     -0.37     -0.31     -0.29     -0.27
#> mu_offset[18,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.12
#> mu_offset[19,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[19,2]      -0.12    0.00 0.01     -0.15     -0.12     -0.11     -0.11
#> mu_offset[19,3]      -0.30    0.00 0.03     -0.37     -0.32     -0.30     -0.28
#> mu_offset[19,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[20,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[20,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[20,3]      -0.30    0.00 0.03     -0.37     -0.32     -0.30     -0.28
#> mu_offset[20,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[21,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[21,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[21,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.30     -0.28
#> mu_offset[21,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[22,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[22,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[22,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[22,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[23,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[23,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[23,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[23,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[24,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[24,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[24,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[24,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[25,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[25,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[25,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[25,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[26,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[26,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[26,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[26,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[27,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[27,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[27,3]      -0.31    0.00 0.03     -0.38     -0.33     -0.31     -0.29
#> mu_offset[27,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[28,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[28,2]      -0.12    0.00 0.01     -0.15     -0.13     -0.12     -0.11
#> mu_offset[28,3]      -0.30    0.00 0.03     -0.37     -0.32     -0.30     -0.28
#> mu_offset[28,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[29,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[29,2]      -0.12    0.00 0.01     -0.14     -0.12     -0.11     -0.11
#> mu_offset[29,3]      -0.30    0.00 0.03     -0.37     -0.32     -0.30     -0.28
#> mu_offset[29,4]      -0.14    0.00 0.04     -0.23     -0.17     -0.14     -0.12
#> mu_offset[30,1]      -0.03    0.00 0.00     -0.04     -0.04     -0.03     -0.03
#> mu_offset[30,2]      -0.11    0.00 0.01     -0.14     -0.12     -0.11     -0.10
#> mu_offset[30,3]      -0.29    0.00 0.03     -0.36     -0.31     -0.29     -0.27
#> mu_offset[30,4]      -0.14    0.00 0.04     -0.23     -0.16     -0.14     -0.12
#> lp__             -76846.09    0.28 5.12 -76856.90 -76849.51 -76845.75 -76842.48
#>                      97.5% n_eff Rhat
#> beta_bs[1]           -1.61  1364 1.00
#> beta_bs[2]           -1.78  1055 1.00
#> beta_bs[3]           -2.30  1130 1.00
#> beta_bs[4]           -2.94   997 1.00
#> beta_bs[5]           -2.42  1534 1.00
#> sigma_layer[1]        1.28   690 1.00
#> sigma_layer[2]        1.01   259 1.01
#> lambda_raw[1]         1.07  1147 1.00
#> lambda_raw[2]         1.10   911 1.00
#> raw_phi_root[1]      -1.61  1364 1.00
#> raw_phi_root[2]      -1.67  1248 1.00
#> raw_phi_root[3]      -1.72  1063 1.00
#> raw_phi_root[4]      -1.77   971 1.00
#> raw_phi_root[5]      -1.82   966 1.00
#> raw_phi_root[6]      -1.87   988 1.00
#> raw_phi_root[7]      -1.92  1018 1.00
#> raw_phi_root[8]      -1.98  1059 1.00
#> raw_phi_root[9]      -2.04  1102 1.00
#> raw_phi_root[10]     -2.09  1140 1.00
#> raw_phi_root[11]     -2.15  1162 1.00
#> raw_phi_root[12]     -2.21  1187 1.00
#> raw_phi_root[13]     -2.27  1189 1.00
#> raw_phi_root[14]     -2.33  1183 1.00
#> raw_phi_root[15]     -2.39  1175 1.00
#> raw_phi_root[16]     -2.45  1164 1.00
#> raw_phi_root[17]     -2.51  1148 1.00
#> raw_phi_root[18]     -2.57  1127 1.00
#> raw_phi_root[19]     -2.62  1101 1.00
#> raw_phi_root[20]     -2.67  1075 1.00
#> raw_phi_root[21]     -2.71  1051 1.00
#> raw_phi_root[22]     -2.74  1032 1.00
#> raw_phi_root[23]     -2.76  1015 1.01
#> raw_phi_root[24]     -2.78  1008 1.01
#> raw_phi_root[25]     -2.77  1019 1.01
#> raw_phi_root[26]     -2.75  1068 1.00
#> raw_phi_root[27]     -2.72  1193 1.00
#> raw_phi_root[28]     -2.66  1408 1.00
#> raw_phi_root[29]     -2.55  1550 1.00
#> raw_phi_root[30]     -2.42  1534 1.00
#> mu_offset[1,1]       -0.02  1406 1.00
#> mu_offset[1,2]       -0.07  1383 1.00
#> mu_offset[1,3]       -0.16  1085 1.00
#> mu_offset[1,4]       -0.07   912 1.00
#> mu_offset[2,1]       -0.02  1410 1.00
#> mu_offset[2,2]       -0.07  1375 1.00
#> mu_offset[2,3]       -0.16  1084 1.00
#> mu_offset[2,4]       -0.07   914 1.00
#> mu_offset[3,1]       -0.02  1413 1.00
#> mu_offset[3,2]       -0.07  1372 1.00
#> mu_offset[3,3]       -0.17  1086 1.00
#> mu_offset[3,4]       -0.07   915 1.00
#> mu_offset[4,1]       -0.02  1415 1.00
#> mu_offset[4,2]       -0.07  1372 1.00
#> mu_offset[4,3]       -0.17  1089 1.00
#> mu_offset[4,4]       -0.08   916 1.00
#> mu_offset[5,1]       -0.02  1417 1.00
#> mu_offset[5,2]       -0.07  1374 1.00
#> mu_offset[5,3]       -0.18  1095 1.00
#> mu_offset[5,4]       -0.08   918 1.00
#> mu_offset[6,1]       -0.02  1419 1.00
#> mu_offset[6,2]       -0.08  1379 1.00
#> mu_offset[6,3]       -0.18  1101 1.00
#> mu_offset[6,4]       -0.08   920 1.00
#> mu_offset[7,1]       -0.02  1421 1.00
#> mu_offset[7,2]       -0.08  1385 1.00
#> mu_offset[7,3]       -0.19  1108 1.00
#> mu_offset[7,4]       -0.08   921 1.00
#> mu_offset[8,1]       -0.02  1422 1.00
#> mu_offset[8,2]       -0.08  1391 1.00
#> mu_offset[8,3]       -0.19  1115 1.00
#> mu_offset[8,4]       -0.08   923 1.00
#> mu_offset[9,1]       -0.02  1423 1.00
#> mu_offset[9,2]       -0.08  1398 1.00
#> mu_offset[9,3]       -0.20  1122 1.00
#> mu_offset[9,4]       -0.08   925 1.00
#> mu_offset[10,1]      -0.02  1424 1.00
#> mu_offset[10,2]      -0.08  1404 1.00
#> mu_offset[10,3]      -0.21  1128 1.00
#> mu_offset[10,4]      -0.08   927 1.00
#> mu_offset[11,1]      -0.02  1424 1.00
#> mu_offset[11,2]      -0.08  1410 1.00
#> mu_offset[11,3]      -0.21  1134 1.00
#> mu_offset[11,4]      -0.08   928 1.00
#> mu_offset[12,1]      -0.02  1424 1.00
#> mu_offset[12,2]      -0.08  1415 1.00
#> mu_offset[12,3]      -0.21  1139 1.00
#> mu_offset[12,4]      -0.08   930 1.00
#> mu_offset[13,1]      -0.02  1424 1.00
#> mu_offset[13,2]      -0.08  1419 1.00
#> mu_offset[13,3]      -0.22  1143 1.00
#> mu_offset[13,4]      -0.08   932 1.00
#> mu_offset[14,1]      -0.02  1424 1.00
#> mu_offset[14,2]      -0.09  1422 1.00
#> mu_offset[14,3]      -0.22  1147 1.00
#> mu_offset[14,4]      -0.08   933 1.00
#> mu_offset[15,1]      -0.02  1424 1.00
#> mu_offset[15,2]      -0.09  1423 1.00
#> mu_offset[15,3]      -0.23  1150 1.00
#> mu_offset[15,4]      -0.08   934 1.00
#> mu_offset[16,1]      -0.03  1424 1.00
#> mu_offset[16,2]      -0.09  1424 1.00
#> mu_offset[16,3]      -0.23  1152 1.00
#> mu_offset[16,4]      -0.08   936 1.00
#> mu_offset[17,1]      -0.03  1424 1.00
#> mu_offset[17,2]      -0.09  1424 1.00
#> mu_offset[17,3]      -0.24  1154 1.00
#> mu_offset[17,4]      -0.08   937 1.00
#> mu_offset[18,1]      -0.03  1424 1.00
#> mu_offset[18,2]      -0.09  1423 1.00
#> mu_offset[18,3]      -0.24  1155 1.00
#> mu_offset[18,4]      -0.08   938 1.00
#> mu_offset[19,1]      -0.03  1424 1.00
#> mu_offset[19,2]      -0.09  1423 1.00
#> mu_offset[19,3]      -0.25  1157 1.00
#> mu_offset[19,4]      -0.08   939 1.00
#> mu_offset[20,1]      -0.03  1424 1.00
#> mu_offset[20,2]      -0.09  1422 1.00
#> mu_offset[20,3]      -0.25  1158 1.00
#> mu_offset[20,4]      -0.08   940 1.00
#> mu_offset[21,1]      -0.03  1424 1.00
#> mu_offset[21,2]      -0.09  1421 1.00
#> mu_offset[21,3]      -0.25  1158 1.00
#> mu_offset[21,4]      -0.08   941 1.00
#> mu_offset[22,1]      -0.03  1424 1.00
#> mu_offset[22,2]      -0.09  1421 1.00
#> mu_offset[22,3]      -0.25  1158 1.00
#> mu_offset[22,4]      -0.08   941 1.00
#> mu_offset[23,1]      -0.03  1424 1.00
#> mu_offset[23,2]      -0.09  1421 1.00
#> mu_offset[23,3]      -0.25  1159 1.00
#> mu_offset[23,4]      -0.08   941 1.00
#> mu_offset[24,1]      -0.03  1424 1.00
#> mu_offset[24,2]      -0.09  1421 1.00
#> mu_offset[24,3]      -0.26  1160 1.00
#> mu_offset[24,4]      -0.08   941 1.00
#> mu_offset[25,1]      -0.03  1425 1.00
#> mu_offset[25,2]      -0.09  1423 1.00
#> mu_offset[25,3]      -0.26  1161 1.00
#> mu_offset[25,4]      -0.08   941 1.00
#> mu_offset[26,1]      -0.03  1425 1.00
#> mu_offset[26,2]      -0.09  1425 1.00
#> mu_offset[26,3]      -0.26  1164 1.00
#> mu_offset[26,4]      -0.08   941 1.00
#> mu_offset[27,1]      -0.03  1426 1.00
#> mu_offset[27,2]      -0.09  1429 1.00
#> mu_offset[27,3]      -0.25  1167 1.00
#> mu_offset[27,4]      -0.08   940 1.00
#> mu_offset[28,1]      -0.03  1428 1.00
#> mu_offset[28,2]      -0.09  1435 1.00
#> mu_offset[28,3]      -0.25  1174 1.00
#> mu_offset[28,4]      -0.08   939 1.00
#> mu_offset[29,1]      -0.03  1429 1.00
#> mu_offset[29,2]      -0.09  1445 1.00
#> mu_offset[29,3]      -0.24  1183 1.00
#> mu_offset[29,4]      -0.08   938 1.00
#> mu_offset[30,1]      -0.03  1432 1.00
#> mu_offset[30,2]      -0.09  1460 1.00
#> mu_offset[30,3]      -0.24  1198 1.00
#> mu_offset[30,4]      -0.08   936 1.00
#> lp__             -76836.83   323 1.00
#> 
#> Samples were drawn using NUTS(diag_e) at Wed Dec  2 07:49:19 2026.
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
#>                      State 0.8944352 0.8916369 0.8942962 0.8973251
#>                    Scruggs 0.8974216 0.8943033 0.8974953 0.9008034
#>                     Simone 0.8738884 0.8698935 0.8739856 0.8781489
#>                     Watson 0.9117975 0.9093352 0.9118835 0.9144222
#>       Chickadee Elementary 0.9155076 0.9101406 0.9155886 0.9217560
#>           Nuthatch Academy 0.9060167 0.9018004 0.9061854 0.9098747
#>          Blue Heron School 0.9147311 0.9088843 0.9145306 0.9210418
#>      Flycatcher Elementary 0.9301858 0.9239129 0.9297747 0.9370062
#>   Bluebird Learning Center 0.9263772 0.9177822 0.9259379 0.9364199
#>            Catbird Academy 0.8943749 0.8904098 0.8943149 0.8985794
#>           Finch Elementary 0.8975453 0.8823744 0.8978984 0.9106333
#>             Sparrow School 0.9226479 0.9163556 0.9223304 0.9290307
#>  Towhee Children's Academy 0.8453598 0.8357860 0.8450556 0.8549006
#>         Warbler Elementary 0.8617545 0.8481477 0.8624566 0.8734003
#>           Egret Elementary 0.9247237 0.9201253 0.9247583 0.9293147
#>           Cardinal Academy 0.7142828 0.6900586 0.7132885 0.7422466
#>             Bunting School 0.8047909 0.7909252 0.8052058 0.8177946
#>            Tanager Academy 0.9356312 0.9256896 0.9364988 0.9428231
#>       Oriole Youth Academy 0.8761343 0.8698524 0.8765847 0.8832363
#>   Grosbeak Learning Center 0.6982231 0.6704905 0.7003417 0.7264470
#>           Junco Elementary 0.8951261 0.8896702 0.8955137 0.8996504
#>          Meadowlark School 0.8949384 0.8827676 0.8948024 0.9057839
#>       Goldfinch Elementary 0.9129133 0.9056870 0.9128166 0.9206710
#>        Mockingbird Academy 0.8970290 0.8876036 0.8970019 0.9056310
#>    Kinglet Learning Center 0.9347624 0.9302304 0.9350553 0.9382186
#>               Vireo School 0.9341870 0.9278345 0.9346021 0.9402030
#>         Kingfisher Academy 0.8905452 0.8795099 0.8912049 0.9007483
#>       Cormorant Elementary 0.9111202 0.9053609 0.9113953 0.9165273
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
