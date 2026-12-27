# Convert a scenario's changes to other regions and sectors

Each new cut is an average over the GTAP regions and sectors in the
group. Tariff cuts count by the duty paid in GTAP, trade costs by trade,
and investment by the host's capital and the investor's assets abroad. A
country without the change counts as zero.

## Usage

``` r
convert_schedules(schedules, from, to, source)

published_agreements()

published_cuts(agreement, to, source = NULL)
```

## Arguments

- schedules:

  Rows from tariff_schedule(), trade_cost_schedule() and fdi_schedule()

- from, to:

  Mappings, as in the `mapping` of a dataset or run

- source:

  Result of load_source(). Not needed for the platform's own regions and
  sectors.

- agreement:

  One of the names in `extdata/agreements.csv`, such as "india"

## Value

Rows for the new regions and sectors. The attribute `averaged` is TRUE
when some cuts had to be averaged. `published_agreements()` gives the
names of the agreements.

## Details

`published_cuts()` gives the tariff cuts of one of the UAE's agreements,
worked out from its published schedules, for any regions and sectors.

## Examples

``` r
published_agreements()
#>               UAE-Australia              UAE-Azerbaijan 
#>                 "australia"                "azerbaijan" 
#>                UAE-Cambodia                   UAE-Chile 
#>                  "cambodia"                     "chile" 
#>              UAE-Costa Rica UAE-Eurasian Economic Union 
#>                 "costarica"                      "eaeu" 
#>                 UAE-Georgia                   UAE-India 
#>                   "georgia"                     "india" 
#>               UAE-Indonesia                  UAE-Israel 
#>                 "indonesia"                    "israel" 
#>                UAE-Malaysia               UAE-Mauritius 
#>                  "malaysia"                 "mauritius" 
#>             UAE-New Zealand             UAE-South Korea 
#>                "newzealand"                     "korea" 
#>                 UAE-Türkiye                 UAE-Ukraine 
#>                   "turkiye"                   "ukraine" 
#>                UAE-Viet Nam 
#>                   "vietnam" 
# India's and the UAE's tariff cuts, for the package's own regions and sectors
mapping <- read_mapping()
standard <- list(regions = setNames(mapping$regions$region, mapping$regions$gtap),
                 sectors = setNames(mapping$sectors$sector, mapping$sectors$gtap))
head(published_cuts("india", standard))
#>   measure exporter importer commodity year      cut
#> 1  tariff      uae    india    c_agri 2022 0.327745
#> 2  tariff      uae    india    c_agri 2023 0.357639
#> 3  tariff      uae    india    c_agri 2024 0.388167
#> 4  tariff      uae    india    c_agri 2025 0.418698
#> 5  tariff      uae    india    c_agri 2026 0.449252
#> 6  tariff      uae    india    c_agri 2027 0.449267
```
