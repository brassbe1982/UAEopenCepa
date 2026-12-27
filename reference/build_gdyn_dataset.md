# Build a GDyn dataset next to a GTAP-RD dataset

GTAP's GDyn data for the same base year has the same trade and
production as the standard GTAP 10 data. It adds who owns capital, the
rates of return and the settings for investors. The regions, sectors,
growth rates and foreign investment figures come from the GTAP-RD
dataset, so that both models start from the same economy.

## Usage

``` r
build_gdyn_dataset(
  dataset,
  baseline,
  database,
  model,
  mapping = read_mapping(),
  earlier = NULL
)
```

## Arguments

- dataset:

  Result of build_dataset()

- baseline:

  The GTAP-RD baseline of `dataset`, from run_baseline(). GDyn's
  baseline follows its investment: with GDyn's own settings, investment
  in the UAE grows to more than half of GDP.

- database:

  Folder with GTAP's GDyn data (gddat.har, gdpar.har, gdpextra.har and
  gdset.har)

- model:

  Folder with gdyn_v36.tab

- mapping:

  The mapping that `dataset` was built with, from read_mapping()

- earlier:

  Folder with the 2011 GTAP 10 data, if `dataset` was built with it

## Value

A dataset for run_baseline() and run_model()

## References

Ianchovichina, E., and Walmsley, T. L., editors (2012). *Dynamic
Modeling and Applications for Global Economic Analysis*. Cambridge
University Press.
[doi:10.1017/CBO9781139059923](https://doi.org/10.1017/CBO9781139059923)

## Examples

``` r
if (FALSE) { # \dontrun{
# `dataset` is from build_dataset(). The two folders hold files from GTAP.
baseline <- run_baseline(dataset, 2015:2035)
gdyn <- build_gdyn_dataset(dataset, baseline, "gdyn-data/2014", "gdyn-model")
} # }
```
