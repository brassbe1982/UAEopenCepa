# Yearly growth rates from SSP projections, for a baseline

Reads the projections in the gtapssp package's data file (iiasa_raw.rda,
from github.com/tsimonato/gtapssp). GDP comes from the OECD ENV-Growth
model and population from IIASA-WiC. Values between the projected years
are filled in with a constant growth rate.

## Usage

``` r
growth_from_ssp(path, regions, years, scenario = "SSP2")
```

## Arguments

- path:

  Path of iiasa_raw.rda

- regions:

  Named list of country names (as in the file), one entry per model
  region

- years:

  Years to return growth rates for

- scenario:

  SSP1 to SSP5

## Value

List of matrices (region by year) of growth rates in percent

## Details

Check the result against national statistics before using it. For the
UAE, the SSP2 population for 2025 is 9.8 million, but the official
figure for 2024 is 11.3 million.

## Examples

``` r
if (FALSE) { # \dontrun{
growth_from_ssp("iiasa_raw.rda", list(uae = "United Arab Emirates", india = "India"), 2025:2035)
} # }
```
