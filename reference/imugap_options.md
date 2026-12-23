# imuGAP Model Options

Configures model-side options for `imuGAP` estimation.

## Usage

``` r
imugap_options(
  df = 5L,
  dose_schedule = c(1, 4),
  compute_log_lik = FALSE,
  time = c("bspline"),
  offsets = c("static"),
  link = c("auto", "logit", "probit"),
  guesser = c("auto", "zero", "taylor2", "taylor4", "pade", "asymptotic", "conditioned"),
  solver = c("halley2", "direct", "newton2", "builtin", "halley10")
)
```

## Arguments

- df:

  single positive integer; degrees of freedom to use for the cohort
  B-spline basis expansion (default: 5L).

- dose_schedule:

  ascending integer vector of ages at which each dose `1..n` becomes
  eligible, in time steps (default: `c(1, 4)`, for a 2-dose vaccine with
  yearly steps; set it to match your unit).

- compute_log_lik:

  logical scalar; compute pointwise log-likelihood during sampling?
  (default: `FALSE`).

- time:

  character string specifying the temporal model component (default:
  `"bspline"`). Options include `"bspline"`.

- offsets:

  character string specifying the spatial offset model component
  (default: `"static"`). Options include `"static"`.

- link:

  character string specifying the link function formulation (default:
  `"auto"`). Options include `"auto"` (which dynamically evaluates
  boundary saturation, zero-count incidence, and spatial dispersion
  across cohorts and parent partitions), `"logit"`, and `"probit"`.

- guesser:

  character string specifying the initial shift guess method (default:
  `"auto"`). Options include `"auto"` (resolving to `"taylor2"` for
  `"logit"` and `"pade"` for `"probit"`), `"zero"`, `"taylor2"`,
  `"taylor4"`, `"pade"`, `"asymptotic"`, and `"conditioned"`.

- solver:

  character string specifying the rootfinder solver method (default:
  `"halley2"`). Options include `"halley2"`, `"newton2"`, `"builtin"`,
  `"halley10"`, and `"direct"` (experimental/benchmark-only: uses the
  raw `guesser` shift without iterative refinement, so piecewise
  guessers such as `"pade"` or `"conditioned"` are not smoothed by a
  rootfinder).

## Value

an object of class `imugap_options`, wrapping a named list of model
options.

## Details

Options supporting dynamic `"auto"` resolution:

- `link`: Defaults to `"auto"`. When set to `"auto"`, the link function
  is deferred during options initialization and dynamically resolved at
  the beginning of
  [`sampling()`](https://mc-stan.org/rstan/reference/stanmodel-method-sampling.html)
  via `resolve_link_auto()`. The selection evaluates empirical boundary
  saturation, zero-count degeneracy, and sample spatial standard
  deviations across cohort x parent location slices in logit space.

- `guesser`: Defaults to `"auto"`. When `link` is fixed, resolves
  immediately to `"taylor2"` for `"logit"` or `"pade"` for `"probit"`.
  When `link = "auto"`, it is dynamically updated in
  [`sampling()`](https://mc-stan.org/rstan/reference/stanmodel-method-sampling.html)
  to match the resolved link.

## Examples

``` r
imugap_options()
#> $df
#> [1] 5
#> 
#> $dose_schedule
#> [1] 1 4
#> 
#> $compute_log_lik
#> [1] FALSE
#> 
#> $time
#> [1] "bspline"
#> 
#> $offsets
#> [1] "static"
#> 
#> $link
#> [1] "auto"
#> 
#> $model
#> [1] "auto"
#> 
#> $guesser
#> [1] "auto"
#> 
#> $guesser_module
#> [1] "dispatch"
#> 
#> $guess_type
#> [1] NA
#> 
#> $solver
#> [1] "halley2"
#> 
#> $solver_module
#> [1] "halley2"
#> 
#> $solver_type
#> [1] 2
#> 
#> $is_dispatch
#> [1] TRUE
#> 
#> attr(,"class")
#> [1] "imugap_options"
imugap_options(dose_schedule = c(1, 3))
#> $df
#> [1] 5
#> 
#> $dose_schedule
#> [1] 1 3
#> 
#> $compute_log_lik
#> [1] FALSE
#> 
#> $time
#> [1] "bspline"
#> 
#> $offsets
#> [1] "static"
#> 
#> $link
#> [1] "auto"
#> 
#> $model
#> [1] "auto"
#> 
#> $guesser
#> [1] "auto"
#> 
#> $guesser_module
#> [1] "dispatch"
#> 
#> $guess_type
#> [1] NA
#> 
#> $solver
#> [1] "halley2"
#> 
#> $solver_module
#> [1] "halley2"
#> 
#> $solver_type
#> [1] 2
#> 
#> $is_dispatch
#> [1] TRUE
#> 
#> attr(,"class")
#> [1] "imugap_options"
imugap_options(link = "probit", guesser = "pade", solver = "halley2")
#> $df
#> [1] 5
#> 
#> $dose_schedule
#> [1] 1 4
#> 
#> $compute_log_lik
#> [1] FALSE
#> 
#> $time
#> [1] "bspline"
#> 
#> $offsets
#> [1] "static"
#> 
#> $link
#> [1] "probit"
#> 
#> $model
#> [1] "bspline_static_pade_halley2_probit"
#> 
#> $guesser
#> [1] "pade"
#> 
#> $guesser_module
#> [1] "pade"
#> 
#> $guess_type
#> [1] 4
#> 
#> $solver
#> [1] "halley2"
#> 
#> $solver_module
#> [1] "halley2"
#> 
#> $solver_type
#> [1] 2
#> 
#> $is_dispatch
#> [1] FALSE
#> 
#> attr(,"class")
#> [1] "imugap_options"
imugap_options(link = "auto")
#> $df
#> [1] 5
#> 
#> $dose_schedule
#> [1] 1 4
#> 
#> $compute_log_lik
#> [1] FALSE
#> 
#> $time
#> [1] "bspline"
#> 
#> $offsets
#> [1] "static"
#> 
#> $link
#> [1] "auto"
#> 
#> $model
#> [1] "auto"
#> 
#> $guesser
#> [1] "auto"
#> 
#> $guesser_module
#> [1] "dispatch"
#> 
#> $guess_type
#> [1] NA
#> 
#> $solver
#> [1] "halley2"
#> 
#> $solver_module
#> [1] "halley2"
#> 
#> $solver_type
#> [1] 2
#> 
#> $is_dispatch
#> [1] TRUE
#> 
#> attr(,"class")
#> [1] "imugap_options"
```
