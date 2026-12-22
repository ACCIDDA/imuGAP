# Canonicalize a target against a fit

Normalizes a prediction target and validates it against a specific
`imugap_fit`.

## Usage

``` r
canonicalize_target(target, fit)
```

## Arguments

- target:

  a target: the output of `[create_target()]`, or a `[data.frame()]`
  with `loc_id`, `age`, `cohort`, and `dose` columns.

- fit:

  an object of class `imugap_fit` returned by `[sampling()]`.

## Value

a `[data.table()]`, validated target with columns `obs_c_id`, `loc_id`,
`age`, `cohort`, `dose`, and `weight` (and `obs_id`, when supplied), one
row per point population, plus the canonical `loc_c_id` added.

## Details

Accepts either the output of `[create_target()]` or a plain `data.frame`
/ `data.table` with `loc_id`, `age`, `cohort`, and `dose` columns
(optionally `weight`, `obs_id`, and `obs_c_id`). Each row is a *point*
population (a single location, age, cohort, and dose), and rows sharing
an observation (`obs_id` or `obs_c_id`) are combined into one predicted
coverage, weighted by `weight`; without either column, each row is its
own observation. Without a `weight` column, the rows of each observation
are weighted uniformly (so a single row has weight 1), with a message
when any observation has several rows; a supplied `weight` column is not
rescaled. The rows of an observation must:

- have weights in (0, 1\] that sum to 1;

- share one `loc_id` and one `dose`;

- cover distinct, contiguous ages; and

- be a snapshot in time, i.e. `cohort + age` is constant.

These let `[predict.imugap_fit()]` report each observation as an age
group at one location, cohort, and dose. The function also fills
`obs_c_id` (numbering the observations from 1 in order of first
appearance of `obs_id`) and `weight` when absent (a supplied `obs_c_id`
may number the observations in any order, but must match `obs_id`
one-to-one when both are present), sorts rows by `obs_c_id`, checks that
every `loc_id` exists in the fit and that `dose`, `age`, and `cohort`
are within the fit's ranges, and adds the canonical `loc_c_id`. Errors
on any invalid value. `[predict.imugap_fit()]` calls this internally, so
most users do not call it directly.

## See also

`[create_target()]`, `[predict.imugap_fit()]`

## Examples

``` r
data("fit_sim")
target <- create_target(
  location = c("Blue Heron School", "Bluebird Learning Center"),
  age_min = c(1, 2, 3), cohort = 5, dose = c(1), mode = "snapshot"
)
canonicalize_target(target, fit_sim)
#>    obs_c_id                   loc_id   age cohort  dose weight loc_c_id
#>       <int>                   <char> <int>  <int> <int>  <num>    <int>
#> 1:        1        Blue Heron School     1      7     1      1        5
#> 2:        2 Bluebird Learning Center     1      7     1      1        6
#> 3:        3        Blue Heron School     2      6     1      1        5
#> 4:        4 Bluebird Learning Center     2      6     1      1        6
#> 5:        5        Blue Heron School     3      5     1      1        5
#> 6:        6 Bluebird Learning Center     3      5     1      1        6
```
