# Real data, other models and other countries

The package holds no GTAP data, and no equations of GTAP’s models. With
your own copies of these files it builds real datasets. The code on this
page is not run here, because it needs them.

| What you need | From |
|----|----|
| GTAP Data Base 10, one folder for each year | GTAP, under a licence |
| Files of the model GTAP-RD | GTAP |
| Growth projections `sspScenV9_2.har` | GTAP |
| Files and data of the model GDyn, for GDyn and GETAB-D | GTAP |

## GTAP-RD

``` r

library(UAEopenCepa)
dataset <- build_dataset("gtap10a/2014", "gtap-rd", "sspScenV9_2.har",
                         name = "GTAP 10, 2014", base_year = 2014, years = 2015:2035)
baseline <- run_baseline(dataset, 2015:2035)
```

With the standard 40 regions and 14 sectors, a run to 2035 takes 3 to 6
minutes and about 4 GB of memory. Start with fewer regions and sectors
to try things out.

## GDyn and GETAB-D

GDyn’s data say who owns capital abroad. GETAB-D takes that from them.

``` r

gdyn <- build_gdyn_dataset(dataset, baseline, "gdyn/data", "gdyn/model")
getabd <- build_getabd_dataset(dataset, gdyn)
```

GETAB-D adds migrant workers and the foreign assets of the state. The
package has figures for the United Arab Emirates. For another country,
give your own, or `NULL` to leave a part out:

``` r

getabd <- build_getabd_dataset(dataset, gdyn, people = NULL, state = NULL)
```

## Another country

The country under study is a setting. `mapping` says which GTAP regions
and sectors form each group. Start from the two tables of
[`read_mapping()`](https://brassbe1982.github.io/UAEopenCepa/reference/read_mapping.md),
and keep your country on its own.

``` r

mapping <- read_mapping("my-regions.csv", "my-sectors.csv")
check_grouping(mapping, country = "kenya", gtap = "ken")
dataset <- build_dataset("gtap10a/2014", "gtap-rd", "sspScenV9_2.har", mapping = mapping,
                         name = "Kenya, GTAP 10, 2014", base_year = 2014, years = 2015:2035,
                         country = c(kenya = "Kenya"))
```

Labels, reports and the rule in which the number of workers adjusts then
follow that country. The figures for foreign investment and the
published tariff schedules in the package are for the United Arab
Emirates.

## Which model?

- **GTAP-RD** is the most used and best documented. All income from
  capital stays at home.
- **GDyn** adds foreign owners, who hold capital through one world fund.
- **GETAB-D** adds direct investment by country pair, migrant workers
  and state-held assets. It is new, and nobody outside its authors has
  reviewed it.

Run the same cuts with more than one. Where the models differ, the
result depends on how the economy is described, and a report should say
so.

## Rules for the data

GTAP’s licence does not let you pass its data on. Datasets, baselines
and detailed results made from them are GTAP data too, so keep them out
of public repositories. Cite GTAP in all work that uses its data.
