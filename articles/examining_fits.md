# Fit Inspection and Stan Diagnostics

## Introduction

Because `imuGAP` estimates an underlying process model for vaccination
(including baseline uptake splines $`\beta_{\text{bs}}`$,
force-of-vaccination rates $`\lambda`$, and hierarchical location
offsets $`\delta`$) via Bayesian inference in Stan, evaluating a model
fit entails assessing whether MCMC chains converged without pathologies.
Ideally, you would also synthesize data in a way you think is
representative of your system and attempt to recover the latent process
parameters. The example data in the package demonstrates that workflow.

This vignette demonstrates how to:

1.  Load and extract posterior parameter draws from an `imugap_fit`
    object using
    [`extract_imugap()`](https://accidda.github.io/imuGAP/reference/extract_imugap.md).
2.  Inspect parameter trace plots across multiple chains.
3.  Compare posterior parameter estimates against true data-generating
    simulation values (`latent_params_sim`).
4.  Evaluate spatial variance components ($`\sigma`$) and
    location-specific random offsets ($`\delta`$).

------------------------------------------------------------------------

## 1. Loading the Model Fit and Extracting Parameters

You can load the bundled `fit_sim` object, which wraps the underlying
Stan model fit along with dataset and options metadata:

``` r

data("fit_sim", package = "imuGAP")
data("fit_sim_noiseless", package = "imuGAP")
data("latent_params_sim", package = "imuGAP")
data("locations_sim", package = "imuGAP")
data("observations_sim", package = "imuGAP")

fit_sim
#> An imuGAP model fit (`imugap_fit`):
#>   Hierarchy:    28 locations across 3 layers (root: 'State')
#>   Observations: 841 total (719 uncensored, 56 left-, 66 right-censored)
#> 
#> Inference for Stan model: bspline_static_taylor2_halley2_logit.
#>   Time structure:       B-spline over birth cohorts ['bspline']
#>   Offsets and uptake:   static (one per location, constant uptake) ['static']
#>   Aggregation proposal: second-order Taylor expansion ['taylor2']
#>   Aggregation solver:   two Halley iterations ['halley2']
#>   Link:                 logit
#> 
#> 4 chains, each with iter=125; warmup=0; thin=1; 
#> post-warmup draws per chain=125, total post-warmup draws=500.
#> 
#>                 mean se_mean   sd  2.5%   50% 97.5% n_eff Rhat
#> beta_bs[1]     -1.67    0.00 0.03 -1.74 -1.67 -1.61  1594 1.00
#> beta_bs[2]     -1.87    0.00 0.05 -1.97 -1.87 -1.77  1233 1.00
#> beta_bs[3]     -2.47    0.00 0.09 -2.64 -2.47 -2.29  1210 1.00
#> beta_bs[4]     -3.12    0.00 0.10 -3.32 -3.11 -2.93  1021 1.00
#> beta_bs[5]     -2.56    0.00 0.09 -2.74 -2.56 -2.39  1208 1.00
#> sigma_layer[1]  0.59    0.01 0.32  0.20  0.50  1.40   694 1.01
#> sigma_layer[2]  0.72    0.01 0.13  0.51  0.70  1.00   282 1.01
#> lambda_raw[1]   1.03    0.00 0.03  0.97  1.03  1.08  1251 1.00
#> lambda_raw[2]   1.07    0.00 0.02  1.04  1.07  1.10  1036 1.00
#> 
#> Samples were drawn using NUTS(diag_e) at Thu Dec 24 18:54:38 2026.
#> For each parameter, n_eff is a crude measure of effective sample size,
#> and Rhat is the potential scale reduction factor on split chains (at 
#> convergence, Rhat=1).
#> 
#> Omitting raw_phi_root, off_layer, mu_offset, p_obs, log_lik, lp__;
#> pass `pars = "all"` or `pars = c(...)` to display.
```

To extract posterior draws for specific model parameters, use
[`extract_imugap()`](https://accidda.github.io/imuGAP/reference/extract_imugap.md):

``` r

# Extract B-spline basis coefficients
beta_draws <- extract_imugap(fit_sim, pars = "beta_bs")
str(beta_draws)
#> List of 1
#>  $ beta_bs: num [1:500, 1:5] -1.69 -1.71 -1.65 -1.71 -1.59 ...
#>   ..- attr(*, "dimnames")=List of 2
#>   .. ..$ iterations: NULL
#>   .. ..$           : NULL

# Extract unconstrained force of vaccination rate parameters
lambda_draws <- extract_imugap(fit_sim, pars = "lambda_raw")
str(lambda_draws)
#> List of 1
#>  $ lambda_raw: num [1:500, 1:2] 1.005 1.024 0.971 1.045 1.021 ...
#>   ..- attr(*, "dimnames")=List of 2
#>   .. ..$ iterations: NULL
#>   .. ..$           : NULL
```

------------------------------------------------------------------------

## 2. Visual Diagnostics with `bayesplot` and Parameter Recovery

#### State-Level Cohort Uptake: Basis Spline Coefficients ($`\beta_{\text{bs}}`$)

The state-level baseline propensity curve is parameterized as a B-spline
over birth cohorts with coefficients $`\beta_{\text{bs}}`$. The
following trace plots compare parameter draws across all 4 MCMC chains
for the noisy (`fit_sim`, top row) and noiseless (`fit_sim_noiseless`,
bottom row) fits alongside within-chain medians and the true simulation
parameters (dashed red lines):

**Show plot code**

``` r

extract_trace_dt <- function(pars, par_labels) {
  get_one <- function(fit_obj, label) {
    arr <- as.array(fit_obj$raw_fit, pars = pars)
    n_iter <- dim(arr)[1]
    n_chain <- dim(arr)[2]
    rbindlist(lapply(seq_along(pars), function(j) {
      p <- pars[j]
      rbindlist(lapply(seq_len(n_chain), function(ch) {
        data.table(
          Iteration = seq_len(n_iter),
          Chain = factor(ch),
          parameter = factor(par_labels[j], levels = par_labels),
          dataset = label,
          value = as.numeric(arr[, ch, p])
        )
      }))
    }))
  }
  dt <- rbind(
    get_one(fit_sim, "Noisy"),
    get_one(fit_sim_noiseless, "Noiseless")
  )
  dt[, dataset := factor(dataset, levels = c("Noisy", "Noiseless"))]
  dt
}

beta_pars <- paste0("beta_bs[", seq_along(latent_params_sim$beta_bs), "]")
beta_labs <- paste0("beta[", seq_along(latent_params_sim$beta_bs), "]")
beta_dt <- extract_trace_dt(beta_pars, beta_labs)
beta_meds <- beta_dt[,
  .(med_val = median(value)),
  by = .(dataset, parameter, Chain)
]
beta_ref <- data.table(
  parameter = factor(beta_labs, levels = beta_labs),
  true_val = latent_params_sim$beta_bs,
  ref_label = "True Parameter"
)

ggplot(beta_dt, aes(x = Iteration, y = value, color = Chain)) +
  geom_line(alpha = 0.55, linewidth = 0.35) +
  geom_hline(
    data = beta_meds,
    aes(yintercept = med_val, color = Chain),
    linetype = "solid",
    linewidth = 0.5,
    alpha = 0.85
  ) +
  geom_hline(
    data = beta_ref,
    aes(yintercept = true_val, linetype = ref_label),
    color = "firebrick",
    linewidth = 0.8
  ) +
  facet_grid(
    dataset ~ parameter,
    labeller = ggplot2::labeller(parameter = ggplot2::label_parsed)
  ) +
  scale_linetype_manual(name = NULL, values = c("True Parameter" = "dashed")) +
  coord_cartesian(xlim = c(1, max(beta_dt$Iteration))) +
  labs(y = "Parameter Value") +
  theme(legend.position = "bottom")
```

![](examining_fits_files/figure-html/trace-plot-beta-1.png)

------------------------------------------------------------------------

#### Hierarchy Layer Variances ($`\sigma_{\text{layer}}`$)

In multi-layer models, `sigma_layer` captures the standard deviation of
location random offsets at each level of the tree
(e.g. $`\sigma_{\text{county}}`$ at layer 1 and
$`\sigma_{\text{school}}`$ at layer 2):

**Show plot code**

``` r

sigma_pars <- c("sigma_layer[1]", "sigma_layer[2]")
sigma_labs <- c("sigma[County]", "sigma[School]")
sigma_dt <- extract_trace_dt(sigma_pars, sigma_labs)
sigma_meds <- sigma_dt[,
  .(med_val = median(value)),
  by = .(dataset, parameter, Chain)
]
sigma_ref <- data.table(
  parameter = factor(sigma_labs, levels = sigma_labs),
  true_val = c(latent_params_sim$sigma_cnty, latent_params_sim$sigma_sch),
  ref_label = "True Parameter"
)

ggplot(sigma_dt, aes(x = Iteration, y = value, color = Chain)) +
  geom_line(alpha = 0.55, linewidth = 0.35) +
  geom_hline(
    data = sigma_meds,
    aes(yintercept = med_val, color = Chain),
    linetype = "solid",
    linewidth = 0.5,
    alpha = 0.85
  ) +
  geom_hline(
    data = sigma_ref,
    aes(yintercept = true_val, linetype = ref_label),
    color = "firebrick",
    linewidth = 0.8
  ) +
  facet_grid(
    dataset ~ parameter,
    labeller = ggplot2::labeller(parameter = ggplot2::label_parsed)
  ) +
  scale_linetype_manual(name = NULL, values = c("True Parameter" = "dashed")) +
  coord_cartesian(xlim = c(1, max(sigma_dt$Iteration)), ylim = c(0, 1.8)) +
  labs(y = "Standard Deviation") +
  theme(legend.position = "bottom")
```

![](examining_fits_files/figure-html/trace-plot-sigmas-1.png)

------------------------------------------------------------------------

#### County Location Offsets ($`\delta_{\text{county}}`$)

Location offsets represent deviation in vaccination propensity from the
parent region. The following trace plots show offset trajectories for
Scruggs, Simone, and Watson counties.

Indicator arrows show:

- **Red arrows (left edge, iteration 1)**: Expected offset shift from
  finite-sample binomial noise in the uncensored child school
  observations, computed as a 1-step Fisher-scoring update ([Nelder and
  Wedderburn 1972](#ref-nelder1972); [McCullagh and Nelder
  1989](#ref-mccullagh1989)) centered across counties:
  ``` math
  \Delta \delta_c = \tilde{\Delta}_c - \frac{\sum_{c'} \mathcal{I}_{c'} \tilde{\Delta}_{c'}}{\sum_{c'} \mathcal{I}_{c'}}, \qquad \tilde{\Delta}_c = \frac{\sum_{i \in c} U_i}{\mathcal{I}_c},
  ```
  where
  $`U_i = \frac{y_{\text{noisy}, i} - y_{\text{nl}, i}}{p_i (1 - p_i)} \frac{\partial p_i}{\partial \eta_i}`$,
  $`\mathcal{I}_i = n_i \left(\frac{\partial p_i}{\partial \eta_i}\right)^2 / [p_i (1 - p_i)]`$,
  $`\mathcal{I}_c = \sum_{i \in c} \mathcal{I}_i`$, and
  $`\frac{\partial p_i}{\partial \eta_i} = -u_{5,2}\,\phi_i(1 - \phi_i)`$
  maps the Binomial score onto the link-scale non-uptake propensity
  $`\eta_i = \text{logit}(\phi_i)`$.
- **Blue arrows (right edge, iteration 125)**: Realized difference
  between the posterior median estimate and the true latent offset.

**Show plot code**

``` r

loc_info <- canonicalize_locations(locations_sim)
county_names <- names(latent_params_sim$off_cnty)
non_root_locs <- loc_info$loc_id[-1]
county_pars <- paste0("off_layer[", match(county_names, non_root_locs), "]")

cnty_dt <- extract_trace_dt(county_pars, county_names)
cnty_meds <- cnty_dt[,
  .(med_val = median(value)),
  by = .(dataset, parameter, Chain)
]
n_cnty_iter <- max(cnty_dt$Iteration)

data("observations_sim_noiseless", package = "imuGAP")
u52 <- latent_params_sim$uptake[5, 2]
phi_st <- latent_params_sim$phi_state
off_cnty <- latent_params_sim$off_cnty
off_sch <- latent_params_sim$off_sch

sch_locs <- loc_info[parent_id %in% county_names]
sch_noise <- merge(
  observations_sim[
    loc_id %in% sch_locs$loc_id & is.na(censored),
    .(obs_id, loc_id, cohort, pos_noisy = positive, n = sample_n)
  ],
  observations_sim_noiseless[
    loc_id %in% sch_locs$loc_id & is.na(censored),
    .(obs_id, pos_nl = positive)
  ],
  by = "obs_id"
)
sch_noise <- merge(
  sch_noise,
  sch_locs[, .(loc_id, county = parent_id)],
  by = "loc_id"
)
sch_noise[,
  phi_i := plogis(
    qlogis(phi_st[cohort]) + unname(off_cnty[county]) + unname(off_sch[loc_id])
  )
]
sch_noise[, `:=`(
  p_i = (1 - phi_i) * u52,
  dp_deta = -u52 * phi_i * (1 - phi_i)
)]
sch_noise[, `:=`(
  score = (pos_noisy - pos_nl) / (p_i * (1 - p_i)) * dp_deta,
  info = n * dp_deta^2 / (p_i * (1 - p_i))
)]

cnty_errs <- sch_noise[,
  .(raw_err = sum(score) / sum(info), tot_info = sum(info)),
  by = .(loc_id = county)
]
cnty_errs[, expected_delta_err := raw_err - weighted.mean(raw_err, tot_info)]
cnty_post_meds <- cnty_dt[,
  .(post_med = median(value)),
  by = .(dataset, parameter)
]

county_ref <- data.table(
  parameter = factor(county_names, levels = county_names),
  loc_id = county_names,
  true_val = unname(latent_params_sim$off_cnty[county_names]),
  ref_label = "True Parameter"
)
county_ref <- merge(county_ref, cnty_errs, by = "loc_id")
county_arrows <- merge(
  cnty_post_meds,
  county_ref[, .(parameter, true_val, expected_delta_err)],
  by = "parameter"
)
county_arrows[, `:=`(
  red_arrow_x = 1,
  red_arrow_yend = true_val + expected_delta_err,
  blue_arrow_x = n_cnty_iter,
  blue_arrow_yend = post_med
)]
county_red <- county_arrows[dataset == "Noisy"]

ggplot(cnty_dt, aes(x = Iteration, y = value, color = Chain)) +
  geom_line(alpha = 0.55, linewidth = 0.35) +
  geom_hline(
    data = cnty_meds,
    aes(yintercept = med_val, color = Chain),
    linetype = "solid",
    linewidth = 0.5,
    alpha = 0.85
  ) +
  geom_hline(
    data = county_ref,
    aes(yintercept = true_val, linetype = ref_label),
    color = "firebrick",
    linewidth = 0.8
  ) +
  geom_segment(
    data = county_red,
    aes(
      x = red_arrow_x,
      xend = red_arrow_x,
      y = true_val,
      yend = red_arrow_yend
    ),
    arrow = arrow(length = unit(0.04, "inches"), type = "closed"),
    color = "firebrick",
    linewidth = 0.8,
    inherit.aes = FALSE
  ) +
  geom_segment(
    data = county_arrows,
    aes(
      x = blue_arrow_x,
      xend = blue_arrow_x,
      y = true_val,
      yend = blue_arrow_yend
    ),
    arrow = arrow(length = unit(0.04, "inches"), type = "closed"),
    color = "royalblue",
    linewidth = 0.8,
    inherit.aes = FALSE
  ) +
  facet_grid(parameter ~ dataset, scales = "free_y") +
  scale_linetype_manual(name = NULL, values = c("True Parameter" = "dashed")) +
  coord_cartesian(xlim = c(0, n_cnty_iter)) +
  labs(y = "County Spatial Offset (link scale)") +
  theme(legend.position = "bottom")
```

![](examining_fits_files/figure-html/trace-plot-county-offsets-1.png)

------------------------------------------------------------------------

#### Force of Vaccination Rate ($`\lambda`$)

The unconstrained rate parameters $`\lambda_{\text{raw}}`$ govern the
speed at which eligible individuals receive vaccine doses once reaching
age eligibility. The following trace plots show posterior draws on the
exponentiated rate scale:

**Show plot code**

``` r

lambda_pars <- c("lambda_raw[1]", "lambda_raw[2]")
lambda_labs <- c("lambda[1]", "lambda[2]")
lambda_dt <- extract_trace_dt(lambda_pars, lambda_labs)
lambda_meds <- lambda_dt[,
  .(med_val = median(value)),
  by = .(dataset, parameter, Chain)
]
lambda_ref <- data.table(
  parameter = factor(lambda_labs, levels = lambda_labs),
  true_val = log(latent_params_sim$lambda),
  ref_label = "True Parameter"
)
lambda_ylim <- range(c(lambda_dt$value, lambda_ref$true_val)) + c(-0.04, 0.04)

ggplot(lambda_dt, aes(x = Iteration, y = value, color = Chain)) +
  geom_line(alpha = 0.55, linewidth = 0.35) +
  geom_hline(
    data = lambda_meds,
    aes(yintercept = med_val, color = Chain),
    linetype = "solid",
    linewidth = 0.5,
    alpha = 0.85
  ) +
  geom_hline(
    data = lambda_ref,
    aes(yintercept = true_val, linetype = ref_label),
    color = "firebrick",
    linewidth = 0.8
  ) +
  facet_grid(
    dataset ~ parameter,
    labeller = ggplot2::labeller(parameter = ggplot2::label_parsed)
  ) +
  scale_linetype_manual(name = NULL, values = c("True Parameter" = "dashed")) +
  coord_cartesian(xlim = c(1, max(lambda_dt$Iteration)), ylim = lambda_ylim) +
  scale_y_continuous(
    transform = "exp",
    labels = function(x) sprintf("%.2f", exp(x))
  ) +
  labs(y = "Uptake Rate (exponential scale)") +
  theme(legend.position = "bottom")
```

![](examining_fits_files/figure-html/trace-plot-lambdas-1.png)

------------------------------------------------------------------------

#### Left-Censored School Offset Recovery

`observations_sim` marks 4 schools with time-varying left-censored
over-reporting (`censored = 0`). The following plot compares posterior
`off_layer` estimates from `fit_sim` (median and 95% credible interval)
against the true school offsets `latent_params_sim$off_sch` for those 4
schools alongside 4 uncensored schools:

**Show plot code**

``` r

left_sch <- unique(observations_sim[censored == 0, loc_id])
uncens_sch <- setdiff(names(latent_params_sim$off_sch), left_sch)[1:4]
sel_sch <- c(left_sch, uncens_sch)
sel_pars <- paste0("off_layer[", match(sel_sch, non_root_locs), "]")

sch_draws <- as.matrix(fit_sim$raw_fit, pars = sel_pars)
sch_rec_dt <- data.table(
  loc_id = sel_sch,
  group = ifelse(
    sel_sch %in% left_sch,
    "Has left-censored cohorts",
    "Uncensored only"
  ),
  true_val = unname(latent_params_sim$off_sch[sel_sch]),
  q025 = apply(sch_draws, 2, quantile, probs = 0.025),
  q50 = apply(sch_draws, 2, median),
  q975 = apply(sch_draws, 2, quantile, probs = 0.975)
)

ggplot(sch_rec_dt, aes(x = reorder(loc_id, true_val), color = group)) +
  geom_linerange(aes(ymin = q025, ymax = q975), linewidth = 0.9) +
  geom_point(aes(y = q50), size = 2.4) +
  geom_point(
    aes(y = true_val),
    shape = 4,
    size = 3,
    stroke = 1.1,
    color = "firebrick"
  ) +
  coord_flip() +
  theme(legend.position = "bottom") +
  labs(
    x = NULL,
    y = "School Spatial Offset (link scale)",
    color = NULL
  )
```

![](examining_fits_files/figure-html/left-censored-school-recovery-1.png)

------------------------------------------------------------------------

#### Noiseless vs. Noisy Fit Comparison (`fit_sim_noiseless`)

You can load `fit_sim_noiseless` (fitted to `observations_sim_noiseless`
with the same sampler settings as `fit_sim`) to compare posterior
coverage predictions with and without binomial sampling noise against
the ground-truth `latent_params_sim$coverage`:

**Show plot code**

``` r

data("fit_sim_noiseless", package = "imuGAP")
data("populations_sim", package = "imuGAP")

# State dose-2 snapshot: ages 2 to 18, for the cohorts reaching age 18 at the
# last observed cohort
target_state <- create_target(
  location = "State",
  age_min = 2:18,
  cohort = max(populations_sim$cohort) - 18,
  dose = 2,
  mode = "snapshot"
)

pred_noisy <- predict(fit_sim, target = target_state, posterior_size = 100)
```

    #> 
    #>  Elapsed Time: 0.009 seconds (Generated Quantities)

**Show plot code**

``` r

pred_noiseless <- predict(
  fit_sim_noiseless,
  target = target_state,
  posterior_size = 100
)
```

    #> 
    #>  Elapsed Time: 0.008 seconds (Generated Quantities)

**Show plot code**

``` r


sum_noisy <- summary(pred_noisy)
sum_noiseless <- summary(pred_noiseless)
truth_state <- latent_params_sim$coverage[
  target_state,
  on = .(loc_id, cohort, age, dose),
  .(loc_id, age, dose, truth = coverage)
]

# the summaries give each observation's age range; for single time steps,
# `age_min` is the age
by_age <- list(
  by.x = c("loc_id", "age_min", "dose"),
  by.y = c("loc_id", "age", "dose")
)
cmp_state <- rbind(
  do.call(merge, c(list(sum_noisy, truth_state), by_age))[,
    source := "Noisy (fit_sim)"
  ],
  do.call(merge, c(list(sum_noiseless, truth_state), by_age))[,
    source := "Noiseless (fit_sim_noiseless)"
  ]
)

ggplot(cmp_state, aes(x = age_min)) +
  geom_ribbon(aes(ymin = q2_5, ymax = q97_5, fill = source), alpha = 0.18) +
  geom_line(aes(y = q50, color = source), linewidth = 0.85) +
  geom_line(
    aes(y = truth, linetype = "True Coverage"),
    color = "firebrick",
    linewidth = 0.85
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  theme(legend.position = "bottom") +
  labs(
    x = "Age",
    y = "State Coverage (Dose 2)",
    color = NULL,
    fill = NULL,
    linetype = NULL
  )
```

![](examining_fits_files/figure-html/noiseless-vs-noisy-1.png)

------------------------------------------------------------------------

## Summary and Related Vignettes

- For an overview of estimating the underlying process model and
  predicting coverage, see **[Getting Started with
  imuGAP](https://accidda.github.io/imuGAP/articles/imuGAP.md)**.
- To explore input data preparation and surveillance streams, see
  **[Included Example Datasets and Data
  Validation](https://accidda.github.io/imuGAP/articles/example_data.md)**.
- To learn how `imuGAP` estimates parameters across arbitrary spatial
  hierarchy resolutions, see **[Flexible Location Layers in
  imuGAP](https://accidda.github.io/imuGAP/articles/user_specified_layers.md)**.

------------------------------------------------------------------------

## References

McCullagh, Peter, and John A. Nelder. 1989. *Generalized Linear Models*.
2nd ed. Chapman & Hall / CRC.
<https://doi.org/10.1007/978-1-4899-3242-6>.

Nelder, John A., and Robert W. M. Wedderburn. 1972. “Generalized Linear
Models.” *Journal of the Royal Statistical Society: Series A (General)*
135 (3): 370–84. <https://doi.org/10.2307/2344614>.
