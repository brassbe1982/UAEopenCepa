# Run a trade agreement and compare it with the baseline

Solves the model year by year with the changes in `schedules`, and
compares every measure with the baseline.

## Usage

``` r
# S3 method for class 'cepa_run'
print(x, ...)

run_model(
  dataset,
  baseline,
  schedules,
  name,
  about = "",
  steps = c(2, 4),
  progress = message,
  link = fdi_link(),
  closure = closure_choice(),
  range = FALSE
)
```

## Arguments

- x:

  A run

- ...:

  Not used

- dataset:

  Result of build_dataset(), build_gdyn_dataset(),
  build_getabd_dataset(), load_dataset() or example_dataset()

- baseline:

  Result of run_baseline() for the same dataset

- schedules:

  Rows from tariff_schedule(), trade_cost_schedule() and fdi_schedule()

- name:

  Name of the scenario

- about:

  Where the cuts come from, shown with the results

- steps:

  Steps in each solution pass

- progress:

  Function called with a message after each year

- link:

  Result of fdi_link(). The model is solved a second time when part of
  the extra FDI becomes new capital.

- closure:

  What stays fixed and what adjusts, from closure_choice()

- range:

  For GETAB-D: also solve the scenario with weaker and stronger
  responses, to show how far its results depend on them. Needs a
  baseline from add_range(), and takes three times as long. GETAB-D does
  not use `link`, because it has FDI inside.

## Value

A run, of class `cepa_run`: the settings, and `results` with one row for
each measure, region, year and, where they apply, sector and partner. It
has the baseline, the figure with the agreement (`policy`), the change
and the change in percent.

## See also

save_run(), write_report(), agreement_levels()

## Examples

``` r
economy <- example_dataset(years = 2025:2026)
quiet <- function(...) NULL
baseline <- run_baseline(economy, 2025:2026, progress = quiet)
cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026),
              tariff_schedule("alba", "boreal", start = 2026))
run <- run_model(economy, baseline, cuts, "Free trade with Boreal", progress = quiet)
run
#> Free trade with Boreal
#> GETAB-D, Invented economy, 3 regions, 4 sectors
#> All figures are invented. They say nothing about any real country.
#> 
#> Alba in 2026, change from the baseline
#>                              change          
#>  Real GDP                    +0.77%          
#>  Real GDP per person         -0.04%          
#>  Real income of nationals    +0.72%          
#>  Household consumption       +1.30%          
#>  Welfare (real income)       +1.25%          
#>  Exports                     +4.08%          
#>  Imports                     +4.41%          
#>  Trade balance               USD -702 million
#>  Tariff revenue              -22.67%         
#>  Consumer prices             +0.59%          
#>  Investment                  +0.11%          
#>  FDI in the economy          0.00%           
#>  FDI held abroad             0.00%           
#>  Capital owned by foreigners 0.00%           
#>  Assets held abroad          0.00%           
#>  Population                  +0.81%          
#>  Migrant workers             +2.23%          
```
