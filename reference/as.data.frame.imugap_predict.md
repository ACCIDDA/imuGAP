# Convert coverage predictions to a data.frame

Converts the 3D draws array of an `imugap_predict` object into a
long-format `data.frame` containing `iteration`, `chain`, target
metadata, and a `coverage` column.

## Usage

``` r
# S3 method for class 'imugap_predict'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)
```

## Arguments

- x:

  an object of class `imugap_predict` returned by `[predict()]`.

- row.names:

  `NULL` or a character vector giving the row names for the data frame.

- optional:

  logical scalar; make setting row and column names optional? (default:
  `FALSE`).

- ...:

  additional arguments (currently ignored).

## Value

a `[data.table()]`, with columns `iteration`, `chain`, the target
metadata columns, and `coverage`.

## Examples

``` r
# Generate example prediction object
data("fit_sim", package = "imuGAP")
target <- create_target(
  location = "State",
  age = 2:18,
  cohort = 12,
  dose = c(1, 2),
  mode = "snapshot"
)
predict_sim <- predict(fit_sim, target = target, posterior_size = 20)
#> Warning: predict() is using a sub-sample of 20 posterior draws and does not check whether it is adequate (chain mixing, effective sample size); verify sufficiency statistics yourself
#> 
#>  Elapsed Time: 0.002 seconds (Generated Quantities)
#> 

# Convert predictions to a data.frame/data.table
df <- as.data.frame(predict_sim)
head(df)
#>    iteration chain obs_c_id loc_id   age cohort  dose weight loc_c_id  coverage
#>        <int> <int>    <int> <char> <int>  <num> <num>  <num>    <int>     <num>
#> 1:         1     1        1  State     2     28     1      1        1 0.8900747
#> 2:         2     1        1  State     2     28     1      1        1 0.8919872
#> 3:         3     1        1  State     2     28     1      1        1 0.8752588
#> 4:         4     1        1  State     2     28     1      1        1 0.8881300
#> 5:         5     1        1  State     2     28     1      1        1 0.8875824
#> 6:         1     2        1  State     2     28     1      1        1 0.8897017
```
