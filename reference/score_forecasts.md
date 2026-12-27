# Score forecasts of trade or investment against what happened

Compares forecasts by pair of countries with the actual figures. Each
forecast is first scaled to the actual total, so that the score is about
the pattern over pairs. The error is the sum of the absolute gaps as a
percentage of the actual total. The first forecast is the benchmark for
the others: use one without a model, such as shares that stay the same.

## Usage

``` r
score_forecasts(forecasts, actual, start, which = TRUE, repeats = 1000)
```

## Arguments

- forecasts:

  Named list of matrices, exporter or investor by importer or host

- actual:

  Matrix with what happened

- start:

  Matrix with the starting figures. Pairs with nothing at the start, or
  nothing in `actual`, are left out.

- which:

  Logical matrix with the pairs to count

- repeats:

  Number of random samples of importers for the 95% range of the
  difference from the benchmark. 0 leaves it out.

## Value

A data frame with one row for each forecast: `error` in percent, and
`low` and `high`, the range of its difference from the benchmark in
percentage points. A range that holds zero means that the data cannot
tell the two apart.

## Examples

``` r
countries <- c("a", "b", "c", "d")
start <- matrix(c(0, 5, 3, 8, 2, 0, 4, 4, 6, 1, 0, 2, 3, 7, 5, 0), 4,
                dimnames = list(countries, countries))
actual <- start * matrix(c(1, 2, 1, 1, 1, 1, 3, 1, 1, 1, 1, 2, 1, 1, 1, 1), 4)
good <- start * matrix(c(1, 1.8, 1, 1, 1, 1, 2.5, 1, 1, 1, 1, 1.5, 1, 1, 1, 1), 4)
set.seed(1)
score_forecasts(list("Same shares" = start, "A good model" = good), actual, start)
#>       forecast     error       low      high
#> 1  Same shares 36.000000   0.00000  0.000000
#> 2 A good model  7.868852 -41.90476 -7.333333
```
