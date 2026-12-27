# Check that the four levels of an agreement behave as they should

Each check compares figures of the runs with what the model should do. A
check that fails is not always an error: trade can move away from a
partner, for example. It shows where to look before the results are
used.

## Usage

``` r
level_checks(set, year = max(set$S1$years))
```

## Arguments

- set:

  Named list of four runs, S1 to S4

- year:

  Year to look at

## Value

Data frame with one row per check

## Examples

``` r
# \donttest{
economy <- example_dataset(years = 2025:2027)
quiet <- function(...) NULL
baseline <- run_baseline(economy, 2025:2027, progress = quiet)
cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026),
              tariff_schedule("alba", "boreal", start = 2026))
levels <- agreement_levels(cuts, economy, goods = 1, services = 2, investment = 10, phase_in = 1)
runs <- lapply(names(levels), function(k) {
  run_model(economy, baseline, levels[[k]], paste("Level", k), progress = quiet)
})
level_checks(setNames(runs, names(levels)))
#>    Level                                                        Check Passed
#> 1    All                 The four levels start from the same baseline   TRUE
#> 2    All        Nothing changes before 2026 when the first cut starts   TRUE
#> 3     S1        Tariff cuts raise trade in goods between the partners   TRUE
#> 4     S1 Each importer that cuts tariffs collects less tariff revenue   TRUE
#> 5     S2            Lower barriers for goods raise that trade further   TRUE
#> 6     S2               Real GDP of every partner is higher than in S1   TRUE
#> 7     S3          Lower barriers for services raise trade in services   TRUE
#> 8     S3               Real GDP of every partner is higher than in S2   TRUE
#> 9     S4           Investment measures raise FDI between the partners   TRUE
#> 10    S4       Real GDP of the partners together is higher than in S3   TRUE
#>                                                   Found
#> 1                     Every baseline figure is the same
#> 2                          No total changes before then
#> 3        Boreal to Alba: +35.8%; Alba to Boreal: +58.6%
#> 4  Alba: -1,419 USD million; Boreal: -2,548 USD million
#> 5        Boreal to Alba: +4.99%; Alba to Boreal: +5.64%
#> 6                       Boreal: +0.0265%; Alba: +0.219%
#> 7        Boreal to Alba: +5.26%; Alba to Boreal: +5.64%
#> 8                     Boreal: +0.00504%; Alba: +0.0592%
#> 9                              FDI between them: +1.04%
#> 10                               Boreal, Alba: +0.0031%
# }
```
