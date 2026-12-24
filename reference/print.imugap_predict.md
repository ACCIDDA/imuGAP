# Print coverage predictions

Prints a concise summary of an `imugap_predict` object, including target
grid dimensions and posterior draw dimensions.

## Usage

``` r
# S3 method for class 'imugap_predict'
print(x, ...)
```

## Arguments

- x:

  an object of class `imugap_predict` returned by `[predict()]`.

- ...:

  additional arguments (currently ignored).

## Value

invisibly returns `x`.

## Examples

``` r
data("fit_sim", package = "imuGAP")
target <- create_target(
  location = "State",
  age_min = 2:18,
  cohort = 12,
  dose = c(1, 2),
  mode = "snapshot"
)
predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#> Warning: predict() is using a sub-sample of 20 posterior draws and does not check whether it is adequate (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.002 seconds (Generated Quantities)
#> 
print(predict_sim)
#> An imuGAP predictions object (`imugap_predict`):
#>   Targets:   34 target observations across 1 location
#>   Posterior: 20 draws (4 chains x 5 iterations)
#> 
#> Use summary() to compute quantiles,
#> or as.data.frame() to convert to a long table.
```
