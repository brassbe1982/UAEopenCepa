# A small invented economy, to try the package without GTAP data

Three economies with invented figures: Alba, which is the country under
study, its partner Boreal, and the rest of the world. They trade in
food, oil and gas, manufactures and services. The accounts balance, as
those of a real dataset do. The dataset runs with GETAB-D, whose
equations come with the package. GTAP-RD and GDyn need GTAP's own model
files: see build_dataset().

## Usage

``` r
example_dataset(people = TRUE, state = TRUE, years = 2025:2040)
```

## Arguments

- people, state:

  Include invented migrant workers, and foreign assets held by Alba's
  government

- years:

  Years with growth rates

## Value

A dataset for run_baseline() and run_model()

## Details

The figures say nothing about any real country.

## Examples

``` r
economy <- example_dataset()
economy$labels
#>                alba              boreal               world              c_food 
#>              "Alba"            "Boreal" "Rest of the world"              "Food" 
#>               c_oil             c_manuf          c_services              a_food 
#>       "Oil and gas"      "Manufactures"          "Services"              "Food" 
#>               a_oil             a_manuf          a_services               sklab 
#>       "Oil and gas"      "Manufactures"          "Services"    "Skilled labour" 
#>             unsklab 
#>  "Unskilled labour" 
# Starting tariffs of Alba on goods from Boreal, percent
economy$tariff[, "boreal", "alba"]
#>     c_food      c_oil    c_manuf c_services 
#>          5          5          5          0 
```
