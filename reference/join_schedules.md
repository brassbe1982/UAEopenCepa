# Join the cuts of several countries that are one region in the model

Each country's cut counts by the duty that is paid in GTAP on its trade
with the other side. A country without an agreement, or without a
published schedule, has no schedule but still counts in the total.

## Usage

``` r
join_schedules(parts, exporter, importer)
```

## Arguments

- parts:

  A list with, for each country, `schedule` (or NULL), from
  schedule_from_lines(), and `flows`, from sector_flows()

- exporter, importer:

  Region codes in the model

## Value

A schedule for run_model()

## Examples

``` r
cars <- function(imports) data.frame(gtap = "mvh", sector = "c_cars", imports = imports, tariff = 5)
# Two countries in one region, and only the first has an agreement
parts <- list(list(schedule = tariff_schedule("group", "uae", "c_cars", start = 2026),
                   flows = cars(300)),
              list(schedule = NULL, flows = cars(100)))
join_schedules(parts, "group", "uae")
#>   measure exporter importer commodity year  cut
#> 1  tariff    group      uae    c_cars 2026 0.75
```
