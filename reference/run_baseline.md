# Run the baseline: growth with no agreement

Every scenario is compared with this run. It finds the productivity
growth that gives the GDP per person in the dataset's growth
projections. Then it runs the model again with that productivity and no
agreement, the way every scenario runs, so that the difference between
the two holds no rounding error.

## Usage

``` r
run_baseline(dataset, years, steps = c(2, 4), progress = message)
```

## Arguments

- dataset:

  Result of load_dataset()

- years:

  Years to simulate. The first must follow the data's base year.

- steps:

  Steps in each solution pass

- progress:

  Function called with a message after each year

## Value

A list with the yearly `levels` of every measure, the `productivity`
that was found, and the years, for run_model()

## Examples

``` r
economy <- example_dataset(years = 2025:2026)
baseline <- run_baseline(economy, 2025:2026, progress = function(...) NULL)
# Real GDP, USD million
sapply(baseline$levels, `[[`, "gdp")
#>           y2025      y2026
#> alba     346620   358485.6
#> boreal  1287133  1343740.0
#> world  82472794 84563932.4
```
