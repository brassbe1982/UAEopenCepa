# Build a GTAP-RD dataset from the full GTAP 10 data base

Groups the 141 regions and 65 sectors into the ones in the mapping, and
changes the data to the GTAP version 7 layout that GTAP-RD reads. The
method follows GTAP's own programs: GTAPv7-DataConv.tab, aggdat.tab and
aggpar.tab (resource 12590) for the data and parameters, bagg.tab for
the growth rates.

The result holds everything needed to make a dataset for any mapping.
Save it in the platform's folder with save_source(), so that users can
choose their own regions and sectors. It is GTAP data, so keep it
outside version control.

## Usage

``` r
save_source(source, folder)

load_source(folder)

build_dataset(
  database,
  model,
  projections,
  mapping = read_mapping(),
  name,
  base_year,
  years = base_year + 1:36,
  note = "",
  scenario = "SSP2",
  earlier = NULL,
  country = c(uae = "UAE")
)

read_source(
  database,
  projections,
  base_year,
  years = base_year + 1:36,
  scenario = "SSP2",
  earlier = NULL,
  gdyn = NULL
)
```

## Arguments

- source:

  Result of read_source()

- folder:

  Folder to save the source in, and to load it from

- database:

  Folder with one year of GTAP 10: basedata.har, sets.har, default.prm

- model:

  Folder with the GTAP-RD files gtapuv7-rd.tab and BASE.CLS

- projections:

  Path of sspScenV9_2.har, the SSP projections in resource 12590

- mapping:

  Result of read_mapping()

- name, note:

  Name and warning shown with every result

- base_year:

  Year of the data

- years:

  Years to keep growth rates for

- scenario:

  SSP1 to SSP5

- earlier:

  Folder with the 2011 data, to correct where the UAE's oil goes
  in 2014. See correct_uae_oil(). Leave it out to use the data as
  published.

- country:

  The country under study: its region code in the mapping and a short
  name for texts. It must be a region of its own.

- gdyn:

  Folder with GTAP's GDyn data for the same year, to make datasets for
  GDyn too

## Value

`build_dataset()` gives a dataset for run_baseline() and run_model().
Save it with saveRDS(). `read_source()` and `load_source()` give a list
with GTAP's detailed data, growth and parameters. `save_source()` gives
the folder, invisibly.

## Details

GTAP data must be cited in anything that uses it. Keep it outside the
package and outside version control.

## References

Aguiar, A., Chepeliev, M., Corong, E., McDougall, R., and van der
Mensbrugghe, D. (2019). The GTAP Data Base: Version 10. *Journal of
Global Economic Analysis*, 4(1), 1-27.
[doi:10.21642/JGEA.040101AF](https://doi.org/10.21642/JGEA.040101AF)

## Examples

``` r
if (FALSE) { # \dontrun{
# These folders hold files from GTAP, under its licence
dataset <- build_dataset("gtap10a/2014", "gtap-rd", "sspScenV9_2.har",
                         name = "GTAP 10, 2014", base_year = 2014, years = 2015:2035)
saveRDS(dataset, "dataset.rds")
} # }
```
