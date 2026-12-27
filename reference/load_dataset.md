# Load a GTAP-RD model and its data

The folder holds the unzipped GTAP-RD files: gtapuv7-rd.tab, sets.har,
basedata.har, default.prm, BASE.CLS and BaseScen.har. GTAP data is
licensed, so keep this folder outside the package and outside version
control.

## Usage

``` r
load_dataset(folder, name, base_year, note = "", labels = character())
```

## Arguments

- folder:

  Path of the folder

- name:

  Name shown with every result

- base_year:

  Year of the data

- note:

  Warning shown with every result, for example about coverage

- labels:

  Named vector of display names for regions, commodities and activities

## Value

A dataset for run_baseline() and run_model(): a list with the model's
equations, the data, the sets, growth rates and tariffs.
example_dataset() gives a small one.

## See also

build_dataset() for the full GTAP 10 data

## Examples

``` r
if (FALSE) { # \dontrun{
# The folder needs GTAP's files, which their licence keeps out of this package
dataset <- load_dataset("gtap-rd", "GTAP-RD's own example", base_year = 2011)
} # }
```
