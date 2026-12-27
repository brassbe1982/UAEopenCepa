# Build the four levels of an agreement, S1 to S4

S1 holds only the tariff cuts. S2 adds lower trade costs for goods, S3
lower trade costs for services, and S4 more investment, each between the
regions of the tariff cuts and in the same directions. The model does
not estimate the last three, so use figures you can defend.

## Usage

``` r
agreement_levels(
  tariffs,
  dataset,
  goods,
  services,
  investment,
  start = min(tariffs$year),
  phase_in = 5
)
```

## Arguments

- tariffs:

  Rows from tariff_schedule() or schedule_from_lines()

- dataset:

  The dataset the levels are for

- goods, services:

  Final fall in trade costs, in percent of the import value

- investment:

  Final rise in FDI, in percent

- start, phase_in:

  First year and number of years of the changes in S2 to S4

## Value

Named list of schedules, one for each level

## Examples

``` r
economy <- example_dataset()
cuts <- tariff_schedule("boreal", "alba", c("c_food", "c_manuf"), start = 2026)
levels <- agreement_levels(cuts, economy, goods = 1, services = 2, investment = 10)
sapply(levels, nrow)
#> S1 S2 S3 S4 
#>  2 17 22 27 
```
