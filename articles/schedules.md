# From a published tariff schedule to cuts by sector

A trade agreement lists thousands of products, each with its own duty
for every year. A model has a few sectors. This tutorial shows how one
becomes the other.

## An example with three products

`base` is the duty before the agreement, and `y1`, `y2` and so on the
duty in each of its years.

``` r

library(UAEopenCepa)
lines <- data.frame(hs = c("100630", "870323", "870899"), base = c(5, 5, 10),
                    y1 = c(5, 2.5, 5), y2 = c(5, 0, 0))
```

Rice (100630) stays out of the agreement. Cars (870323) and car parts
(870899) become free in the second year. `trade` gives the imports of
each product, and `flows` the imports and duty of the sectors in the
model.

``` r

trade <- data.frame(hs6 = lines$hs, value = c(40, 100, 60))
flows <- data.frame(gtap = c("pcr", "mvh"), sector = c("c_food", "c_cars"),
                    imports = c(50, 200), tariff = c(5, 7))
result <- schedule_from_lines(lines, trade, flows, "ind", "are", start = 2022, years = 2022:2025)
result$schedule
#>   measure exporter importer commodity year cut
#> 1  tariff      ind      are    c_food 2022 0.0
#> 2  tariff      ind      are    c_cars 2022 0.5
#> 3  tariff      ind      are    c_cars 2023 1.0
```

The cut of a sector is the share of its duty that is gone. A product
with much trade and a high duty counts more than one with little.

``` r

result$sectors
#>   sector products imports starting_tariff first_cut final_cut
#> 1 c_food        1      50           5.000       0.0         0
#> 2 c_cars        2     200           6.875       0.5         1
```

These weights are the trade from before the agreement. A very high duty
keeps a product out, so its cut counts too little. Average cuts always
have this weakness.

## The agreements of the United Arab Emirates

The package holds the cuts of these agreements, made from their
published schedules:

``` r

file <- system.file("extdata/agreements.csv", package = "UAEopenCepa")
agreements <- read.csv(file, encoding = "UTF-8")
knitr::kable(agreements[c("label", "start")], col.names = c("Partner", "First year"), row.names = FALSE)
```

| Partner                 | First year |
|:------------------------|-----------:|
| India                   |       2022 |
| Israel                  |       2023 |
| Türkiye                 |       2024 |
| Indonesia               |       2024 |
| Georgia                 |       2024 |
| Cambodia                |       2024 |
| Costa Rica              |       2025 |
| Mauritius               |       2025 |
| Australia               |       2026 |
| Malaysia                |       2026 |
| New Zealand             |       2026 |
| Chile                   |       2026 |
| Viet Nam                |       2026 |
| South Korea             |       2026 |
| Azerbaijan              |       2026 |
| Ukraine                 |       2026 |
| Eurasian Economic Union |       2027 |
| Eurasian Economic Union |       2027 |
| Eurasian Economic Union |       2027 |
| Eurasian Economic Union |       2027 |
| Eurasian Economic Union |       2027 |

``` r

india <- read.csv(system.file("extdata/uae_india_cuts.csv", package = "UAEopenCepa"))
head(india)
#>   measure exporter importer commodity year      cut
#> 1  tariff      uae    india    c_agri 2022 0.327745
#> 2  tariff      uae    india    c_agri 2023 0.357639
#> 3  tariff      uae    india    c_agri 2024 0.388167
#> 4  tariff      uae    india    c_agri 2025 0.418698
#> 5  tariff      uae    india    c_agri 2026 0.449252
#> 6  tariff      uae    india    c_agri 2027 0.449267
```

The files with the products, such as `uae_india_products.csv.gz`, and
the scripts in the folder `examples` of the package show how each table
was made.
