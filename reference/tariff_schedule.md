# More investment between two countries, for investment chapters

More investment between two countries, for investment chapters

Tariff cuts by commodity, country pair and year

Lower trade costs, for non-tariff measures and services barriers

## Usage

``` r
fdi_schedule(exporter, importer, commodities = NULL, cut, start, phase_in = 1)

tariff_schedule(
  exporter,
  importer,
  commodities = NULL,
  cut = 1,
  start,
  phase_in = 1
)

trade_cost_schedule(
  exporter,
  importer,
  commodities = NULL,
  cut,
  start,
  phase_in = 1
)
```

## Arguments

- exporter, importer:

  Region codes. Use one call for each direction.

- commodities:

  Commodity codes, or NULL for all

- cut:

  Final fall in trade costs, in percent of the import value

- start:

  First year of the cut

- phase_in:

  Number of years over which the cut is made in equal parts

## Value

Data frame with one row per commodity and year. `cut` is the total cut
reached in that year, as a share of the starting tariff. For trade costs
and investment, it is in percent.

## Examples

``` r
# Tariffs on food fall to zero in four equal steps, in both directions
cuts <- rbind(tariff_schedule("boreal", "alba", "c_food", start = 2026, phase_in = 4),
              tariff_schedule("alba", "boreal", "c_food", start = 2026, phase_in = 4))
cuts
#>   measure exporter importer commodity year  cut
#> 1  tariff   boreal     alba    c_food 2026 0.25
#> 2  tariff   boreal     alba    c_food 2027 0.50
#> 3  tariff   boreal     alba    c_food 2028 0.75
#> 4  tariff   boreal     alba    c_food 2029 1.00
#> 5  tariff     alba   boreal    c_food 2026 0.25
#> 6  tariff     alba   boreal    c_food 2027 0.50
#> 7  tariff     alba   boreal    c_food 2028 0.75
#> 8  tariff     alba   boreal    c_food 2029 1.00
# Customs procedures that save 2 percent of the value of all goods
trade_cost_schedule("boreal", "alba", cut = 2, start = 2026)
#>      measure exporter importer commodity year cut
#> 1 trade_cost   boreal     alba       all 2026   2
# Investment measures that raise investment from Boreal in Alba by 20 percent
fdi_schedule("boreal", "alba", cut = 20, start = 2026, phase_in = 5)
#>   measure exporter importer commodity year cut
#> 1     fdi   boreal     alba       all 2026   4
#> 2     fdi   boreal     alba       all 2027   8
#> 3     fdi   boreal     alba       all 2028  12
#> 4     fdi   boreal     alba       all 2029  16
#> 5     fdi   boreal     alba       all 2030  20
```
