# Turn a product-level tariff schedule into cuts for the model

An agreement's schedule lists thousands of products, each with its own
rate for every year. The model has a tariff for each of its sectors. For
each sector and year, this works out how much of the duty is gone: one
minus the duty due on the sector's imports at that year's rates, as a
share of the duty due at the starting rates.

## Usage

``` r
schedule_from_lines(
  lines,
  trade = NULL,
  flows,
  exporter,
  importer,
  start,
  years
)

sector_flows(database, mapping = read_mapping(), exporter, importer)
```

## Arguments

- lines:

  Table with one row per product: `hs` (6 to 12 digits), `base`
  (starting rate in percent) and a column for each year of the
  agreement, `y1`, `y2` and so on, with the rate in percent. Rows with
  no `base` are left out. An optional column `share` says how the trade
  under one six-digit code divides over its products, between 0 and 1.
  Where it is empty, they share the trade equally.

- trade:

  Table with `hs6` and `value`, the importer's imports from the
  exporter, or NULL

- flows:

  Imports and tariffs by GTAP sector, from sector_flows()

- exporter, importer:

  GTAP region codes, such as "are" and "ind"

- start:

  Calendar year of `y1`

- years:

  Last calendar year to give a cut for is the last of these

- database:

  Folder with one year of GTAP 10

- mapping:

  Result of read_mapping()

## Value

A list: `schedule`, for run_model(), and `sectors`, a table that shows
how much trade, how many products and which starting tariff are behind
each cut

## Details

Products count by their import value, from `trade`. Within a GTAP sector
that has no trade in the table, all products count equally, and GTAP's
own trade and tariff for the sector set how much it matters. The figures
use the trade from before the agreement, so they do not show trade that
high tariffs keep out.

## Examples

``` r
lines <- data.frame(hs = c("100630", "870323", "870899"), base = c(5, 5, 10),
                    y1 = c(5, 2.5, 5), y2 = c(5, 0, 0))
trade <- data.frame(hs6 = lines$hs, value = c(40, 100, 60))
# What sector_flows() reads from GTAP: imports and tariffs by sector
flows <- data.frame(gtap = c("pcr", "mvh"), sector = c("c_food", "c_cars"),
                    imports = c(50, 200), tariff = c(5, 7))
result <- schedule_from_lines(lines, trade, flows, "india", "uae", start = 2022, years = 2022:2030)
result$schedule
#>   measure exporter importer commodity year cut
#> 1  tariff    india      uae    c_food 2022 0.0
#> 2  tariff    india      uae    c_cars 2022 0.5
#> 3  tariff    india      uae    c_cars 2023 1.0
result$sectors
#>   sector products imports starting_tariff first_cut final_cut
#> 1 c_food        1      50           5.000       0.0         0
#> 2 c_cars        2     200           6.875       0.5         1
```
