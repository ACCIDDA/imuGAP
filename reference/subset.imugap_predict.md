# Subset coverage predictions

Subsets predicted coverage draws by target metadata (variables),
iterations, and chains.

## Usage

``` r
# S3 method for class 'imugap_predict'
subset(x, subset, iteration, chain, ...)
```

## Arguments

- x:

  an object of class `imugap_predict` returned by `[predict()]`.

- subset:

  logical expression indicating which target variables to keep.
  Evaluated in the context of the `target` metadata `[data.table()]`.

- iteration:

  numeric, integer, or logical vector of iterations to keep.

- chain:

  numeric, integer, or logical vector of chains to keep.

- ...:

  additional arguments (currently ignored).

## Value

an object of class `imugap_predict`, subsetted with corresponding
`draws` and `target` metadata.

## Examples

``` r
# Generate example prediction object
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
#>  Elapsed Time: 0.001 seconds (Generated Quantities)
#> 

# Subset predictions by target metadata
subset(predict_sim, dose == 2)
#> An imuGAP predictions object (`imugap_predict`):
#>   Targets:   17 target observations across 1 location
#>   Posterior: 20 draws (4 chains x 5 iterations)
#> 
#> Use summary() to compute quantiles,
#> or as.data.frame() to convert to a long table.

# Subset predictions by iteration and chain
subset(predict_sim, iteration = 1:5, chain = 1)
#> An imuGAP predictions object (`imugap_predict`):
#>   Targets:   34 target observations across 1 location
#>   Posterior: 5 draws (1 chain x 5 iterations)
#> 
#> Use summary() to compute quantiles,
#> or as.data.frame() to convert to a long table.
```
