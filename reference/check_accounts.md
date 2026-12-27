# Check that a dataset's accounts balance

Costs must equal sales, imports must equal use of imports, transport
services sold must equal those bought, and each region's income must
equal its spending and saving. For GETAB-D, what people own must also
equal the capital that there is.

## Usage

``` r
check_accounts(d, tolerance = 1e-04)
```

## Arguments

- d:

  A dataset, or data in the version 7 layout

- tolerance:

  Largest gap allowed, as a share of the total

## Value

The largest gap in each account, invisibly. Stops if one is too large.

## Examples

``` r
economy <- example_dataset()
signif(check_accounts(economy), 2)
#>               goods                cost             imports           transport 
#>             2.2e-16             0.0e+00             1.0e-14             1.1e-16 
#>              income   saving_investment       capital_owned      wealth_capital 
#>             0.0e+00             6.7e-16             0.0e+00             0.0e+00 
#> income_from_capital 
#>             0.0e+00 
```
