# Data in this folder

There is no GTAP data here, and no trade figures by product.

| File | Content | Source |
|---|---|---|
| `agreements.csv` | Agreements of the United Arab Emirates and the first year in the model | Texts of the agreements |
| `uae_*_products.csv.gz` | Duty by product before the agreement and in each of its years | The agreements' published schedules |
| `uae_*_cuts.csv`, `published_cuts.csv.gz` | Cuts by sector, as shares of the duty | Worked out with `schedule_from_lines()`, weighted by imports in UN Comtrade |
| `hs_to_gtap.csv` | GTAP sector of each product code | GTAP's public concordance |
| `regions_uae.csv`, `sectors_uae.csv` | Standard groups of regions and sectors | This package |
| `countries_gtap.csv` | GTAP region of each country | GTAP's public list of regions |
| `fdi_pairs.csv`, `fdi_stocks.csv` | Foreign direct investment by country pair and sector | UAE Federal Competitiveness and Statistics Centre (end of 2014), IMF Direct Investment Positions (2019, 2021), and shares by sector estimated from company data of the US International Trade Commission |
| `uae_crude_exports_2014.csv` | UAE crude oil exports by destination | United Nations energy statistics |
| `getabd/` | Migrants, money sent home and public finances of the UAE | See the README there |
| `example_result.rds` | A run of the invented economy | `data-raw/example_result.R` in the source repository |

The scripts in the package's `examples` folder show how the tables were made.
