# Print an imuGAP model fit

Prints a concise summary of an `imugap_fit` object, including the
location hierarchy dimensions, observation counts, and MCMC parameter
summaries for core structural parameters.

## Usage

``` r
# S3 method for class 'imugap_fit'
print(x, pars = NULL, ...)
```

## Arguments

- x:

  an object of class `imugap_fit` returned by `[sampling()]`.

- pars:

  character vector; parameter names to display (default: `NULL`, which
  excludes high-dimensional latent/offset/pointwise vectors and log
  posterior density, i.e. `'z_layer'`, `'raw_phi_root'`,
  `'raw_phi_mat'`, `'off_layer'`, `'mu_offset'`, `'p_obs'`, `'log_lik'`,
  and `'lp__'`). Pass `"all"` to display all parameters.

- ...:

  additional arguments passed to the underlying backend print method.

## Value

invisibly returns `x`.

## Examples

``` r
data("fit_sim", package = "imuGAP")
print(fit_sim)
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
