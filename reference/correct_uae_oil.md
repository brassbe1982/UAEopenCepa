# Correct where the UAE's crude oil goes in the GTAP 10 data for 2014

GTAP 10 sends almost no UAE crude oil to Japan, India, Korea or Thailand
in 2014, which are its largest buyers in the 2011 data and in the
importers' own figures. This replaces the UAE's destination shares and
keeps its total oil exports. Importers in `tonnes` share the exports by
weight, at one price for all. Every other country buys the same part of
its oil imports from the UAE as in the 2011 data.

## Usage

``` r
correct_uae_oil(
  data,
  earlier,
  tonnes = utils::read.csv(system.file("extdata/uae_crude_exports_2014.csv", package =
    "UAEopenCepa"))
)
```

## Arguments

- data:

  basedata.har for 2014, read with HARr

- earlier:

  basedata.har for 2011, read with HARr

- tonnes:

  Table with the columns gtap and thousand_tonnes. The default is Table
  15 of the United Nations 2014 Energy Statistics Yearbook,
  <https://unstats.un.org/unsd/energy/yearbook/2014/t15.pdf>

## Value

`data` with new trade in crude oil

## Details

Other countries' oil trade then moves by as little as possible
(biproportional scaling), so that every country's total oil exports, oil
imports, freight, tariff revenue and export tax revenue stay as they
were. The accounts therefore still balance.

## Examples

``` r
# The importers' own figures that replace GTAP's
read.csv(system.file("extdata/uae_crude_exports_2014.csv", package = "UAEopenCepa"))
#>    gtap       country thousand_tonnes
#> 1   jpn         Japan           41630
#> 2   ind         India           15012
#> 3   kor         Korea           14702
#> 4   tha      Thailand           13350
#> 5   sgp     Singapore           12549
#> 6   chn         China           11652
#> 7   aus     Australia            2967
#> 8   zaf  South Africa             924
#> 9   phl   Philippines             895
#> 10  usa United States             658
#> 11  fra        France             339
if (FALSE) { # \dontrun{
data <- correct_uae_oil(HARr::read_har("2014/basedata.har"), HARr::read_har("2011/basedata.har"))
} # }
```
