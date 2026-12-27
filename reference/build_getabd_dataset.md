# Build a GETAB-D dataset next to those of GTAP-RD and GDyn

Production, trade, growth rates and FDI stocks come from the GTAP-RD
dataset, and what each region owns abroad from the GDyn dataset. GETAB-D
also has two parts on the country under study: migrant workers and the
foreign assets of its governments. For the United Arab Emirates, their
data come with the package, in `extdata/getabd`. For another country,
give your own or leave the parts out.

## Usage

``` r
build_getabd_dataset(
  dataset,
  gdyn,
  people = "package",
  state = "package",
  inflow = "package",
  receipts = NULL
)
```

## Arguments

- dataset:

  Result of build_dataset()

- gdyn:

  Result of build_gdyn_dataset() for the same regions and sectors

- people:

  Data on migrant workers. `"package"` uses the package's data for the
  UAE and leaves this part out for other countries, and `NULL` always
  leaves it out. Otherwise a list with

  - `host`: the region code of the country,

  - `growth`: growth of the number of nationals, percent a year,

  - `nationals`: their share in the wages of unskilled and of skilled
    workers,

  - `wage_share`: matrix of home region by skill with the share of each
    home region in the wages of migrants, so that each column adds up to
    1,

  - `sent`: money sent home by region, USD million,

  - `persons`: migrants by home region, and `population` by region,
    thousands,

  - `sign`, `sigm`, `supm`: how easily nationals and migrants, and
    migrants from different regions, replace each other, and how
    strongly the number of migrants responds to wages.

- state:

  Data on the foreign assets of the country's governments. `"package"`
  and `NULL` as for `people`, or a list with

  - `region`: the region code,

  - `income`: income from foreign assets, and `saving`: net saving
    abroad, USD million,

  - `direct_share`: part of the country's direct investment abroad that
    the state holds,

  - `from_oil`, `from_assets`: the share it saves of a change in income
    from oil and from its assets,

  - `offset`: the fall in private saving for each dollar that the state
    saves.

- inflow:

  Net FDI inflow in the base year for regions where it is known, USD
  million, as a named vector. `"package"` uses the official figure for
  the UAE.

- receipts:

  Yearly income from abroad that GTAP's data leave out, USD million, as
  a named vector. With state-held assets it is worked out from the
  recorded saving of the state. Give the same amount to datasets without
  them to compare the two fairly.

## Value

A dataset for run_baseline() and run_model()

## See also

example_dataset() for a small GETAB-D dataset that needs no GTAP data

## Examples

``` r
if (FALSE) { # \dontrun{
# `dataset` is from build_dataset() and `gdyn` from build_gdyn_dataset()
getabd <- build_getabd_dataset(dataset, gdyn)
# Without the two parts on one country
plain <- build_getabd_dataset(dataset, gdyn, people = NULL, state = NULL, inflow = NULL)
} # }
```
