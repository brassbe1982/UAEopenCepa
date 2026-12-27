# How wide the results are, given what is not known about the responses

GETAB-D's results depend on responses that are only known roughly. These
three functions turn that into a range in three steps.
`parameter_sets()` chooses sets of parameters that cover their likely
values evenly (a Latin hypercube). `solve_sets()` solves the baseline
and the scenario for each of them. `result_range()` fits a curved
surface through the solved results, and reads many random draws of the
parameters from it.

## Usage

``` r
parameter_sets(n = 20, spread = RESPONSE_SPREAD)

solve_sets(
  dataset,
  schedules,
  years,
  sets,
  measures = GETABD_RANGE,
  cores = 1,
  progress = message
)

result_range(solved, region, year, draws = 20000, level = 0.95)
```

## Arguments

- n:

  Number of sets. The first is always the usual parameters. A curved
  surface for five responses needs 16 or more.

- spread:

  Standard deviation of the logarithm of each response

- dataset:

  A GETAB-D dataset

- schedules:

  The scenario's changes, as for run_model()

- years:

  Years to simulate

- sets:

  Result of `parameter_sets()`

- measures:

  Results to keep, such as `"gdp"`

- cores:

  Number of sets to solve at the same time. Each needs its own memory:
  about 3.5 GB with 40 regions.

- progress:

  Function called with a message after each set

- solved:

  Result of `solve_sets()`

- region:

  Region code

- year:

  One year

- draws:

  Number of random draws

- level:

  Share of the draws inside the range

## Value

`parameter_sets()` gives a matrix with one row for each set. Each number
says how many standard deviations a response is from its usual value.

`solve_sets()` gives a data frame with the percentage change from the
baseline by set, measure, region and year, with the sets in the
attribute `sets`.

`result_range()` gives a data frame with one row for each measure: the
result with the usual parameters, the middle, lower and upper ends of
the range, the share of draws above zero, and `surface_error`, how far
the surface misses a set that was left out. When that error is close to
the width of the range, solve more sets.

## Details

The range covers the responses in `spread` only. It says nothing about
errors in the data or in the equations, so it is not a confidence
interval for what will happen.

The five responses are `trade` (all trade elasticities), `home` (owners'
choice between home and abroad, `TH1`), `hosts` (their choice among
hosts, `TH2` and `TH3`), `returns` (how fast returns fall as capital
grows, `RFLX`) and `migrants` (how strongly the number of migrant
workers follows wages, `SUPM`).

## Examples

``` r
set.seed(7)
sets <- parameter_sets(8)
head(sets, 3)
#>           trade       home     hosts    returns   migrants
#> [1,]  0.0000000  0.0000000 0.0000000  0.0000000  0.0000000
#> [2,] -0.5376541 -0.5376541 0.9758612 -0.9758612 -1.6875326
#> [3,] -0.1730418  0.5376541 0.5376541 -0.1730418 -0.5376541
# \donttest{
economy <- example_dataset(years = 2025:2026)
cuts <- tariff_schedule("boreal", "alba", start = 2026)
solved <- solve_sets(economy, cuts, 2025:2026, sets, progress = function(...) NULL)
result_range(solved, "alba", 2026)
#>            measure       usual      middle          low        high above_zero
#> 1              gdp  0.19971052  0.19959033  0.141399285  0.25764439    1.00000
#> 2          exports  1.27420273  1.31688133  0.732777101  1.90050378    1.00000
#> 3      consumption  0.13645624  0.13546074  0.079538616  0.19163300    1.00000
#> 4          welfare  0.08266929  0.08148720  0.026606644  0.13610730    0.99875
#> 5       investment  0.14933931  0.16110030  0.006681281  0.31270365    0.97905
#> 6   gdp_per_person -0.02601928 -0.02677683 -0.086112218  0.03239031    0.18905
#> 7 nationals_income -0.20155790 -0.20617825 -0.250170909 -0.16218903    0.00000
#>   surface_error
#> 1   0.006738186
#> 2   0.923311074
#> 3   0.023346366
#> 4   0.031077639
#> 5   0.214486263
#> 6   0.029188260
#> 7   0.096537931
# }
```
