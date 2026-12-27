# Add what is needed for a range of results to GETAB-D's baseline

Solves the baseline again with weaker and with stronger responses.
run_model() can then show how far a scenario's results depend on them.

## Usage

``` r
add_range(baseline, dataset, progress = message)
```

## Arguments

- baseline:

  Result of run_baseline() for `dataset`

- dataset:

  Result of build_getabd_dataset()

- progress:

  Function called with a message after each year

## Value

The baseline, with its two variants

## See also

parameter_sets() for a range over many sets of parameters

## Examples

``` r
# \donttest{
economy <- example_dataset(years = 2025:2027)
quiet <- function(...) NULL
baseline <- add_range(run_baseline(economy, 2025:2027, progress = quiet), economy, quiet)
cuts <- tariff_schedule("boreal", "alba", start = 2026)
run <- run_model(economy, baseline, cuts, "Tariff cuts", progress = quiet, range = TRUE)
responses_table(run, "alba", 2027)
#>                    Measure Weaker responses This scenario Stronger responses
#> 1                 Real GDP           +0.13%        +0.20%             +0.28%
#> 2      Real GDP per person           -0.04%        -0.04%             -0.01%
#> 3 Real income of nationals           -0.22%        -0.20%             -0.20%
#> 4    Household consumption           +0.07%        +0.14%             +0.21%
#> 5    Welfare (real income)           +0.02%        +0.09%             +0.16%
#> 6                  Exports           +1.04%        +1.33%             +1.68%
#> 7               Investment           +0.04%        +0.14%             +0.33%
# }
```
