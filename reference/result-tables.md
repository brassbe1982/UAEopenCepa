# Tables of one run's results

`results_table()` has every result with readable names. `sector_table()`
shows output and jobs by sector. `responses_table()` shows a GETAB-D run
solved with weaker and stronger responses, or `NULL` for a run without
them. `level_table()` shows what each of the four levels of an agreement
adds.

## Usage

``` r
level_table(set, region, year)

responses_table(run, region, year)

sector_table(run, region, year)

results_table(run)
```

## Arguments

- set:

  Named list of four runs, S1 to S4

- region:

  Region code

- year:

  One year

- run:

  Result of run_model()

## Value

A data frame

## Examples

``` r
run <- example_result()
head(results_table(run))
#>                             Scenario                                Dataset
#> 1 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#> 2 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#> 3 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#> 4 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#> 5 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#> 6 Free trade between Alba and Boreal Invented economy, 3 regions, 4 sectors
#>     Model Year  Measure        Unit            Region Item Partner   Baseline
#> 1 GETAB-D 2025 Real GDP USD million              Alba                346620.0
#> 2 GETAB-D 2025 Real GDP USD million            Boreal               1287132.7
#> 3 GETAB-D 2025 Real GDP USD million Rest of the world              82472794.3
#> 4 GETAB-D 2025  Exports USD million              Alba                160259.9
#> 5 GETAB-D 2025  Exports USD million            Boreal                362321.2
#> 6 GETAB-D 2025  Exports USD million Rest of the world                495064.4
#>    Agreement Change Change_percent
#> 1   346620.0      0              0
#> 2  1287132.7      0              0
#> 3 82472794.3      0              0
#> 4   160259.9      0              0
#> 5   362321.2      0              0
#> 6   495064.4      0              0
sector_table(run, "alba", 2030)
#>         Sector Share of output (%) Output (%) Jobs (%) Unskilled jobs (%)
#> 1 Manufactures               16.7%     +6.65%   +7.50%             +7.51%
#> 2         Food                1.4%     +3.35%   +3.80%             +3.80%
#> 3  Oil and gas               19.7%     +0.41%   +0.56%             +0.56%
#> 4     Services               62.2%     -0.03%   +0.76%             +0.77%
#>   Skilled jobs (%)
#> 1           +7.50%
#> 2           +3.80%
#> 3           +0.55%
#> 4           +0.76%
```
