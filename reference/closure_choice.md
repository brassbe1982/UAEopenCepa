# Choose what adjusts in the economy

Choose what adjusts in the economy

## Usage

``` r
closure_choice(investment = "returns", labour = "full", taxes = "rates")
```

## Arguments

- investment:

  `"returns"`: investors move to where returns are higher, so foreign
  money can pay for investment. `"savings"`: each country's net foreign
  saving stays at its baseline share of GDP, so its investment follows
  its own saving, and its trade balance hardly moves. Only for GTAP-RD.

- labour:

  `"full"`: the number of workers is as in the baseline, and wages
  adjust. `"country"`: real wages in the country under study are as in
  the baseline, and the number of workers there adjusts, as with workers
  from abroad (`"uae"`, its name in earlier versions, means the same).
  `"unskilled"`: the same for unskilled workers in every country, as
  with unemployment.

- taxes:

  `"rates"`: tax rates stay as they are, and tariff cuts lower tax
  revenue. `"revenue"`: each country keeps its tax revenue at the
  baseline share of income, through a tax on household consumption.

## Value

A named vector for run_model(). GETAB-D has its own rules, so use the
standard ones there.

## Examples

``` r
closure_choice()
#> investment     labour      taxes 
#>  "returns"     "full"    "rates" 
closure_choice(labour = "unskilled", taxes = "revenue")
#>  investment      labour       taxes 
#>   "returns" "unskilled"   "revenue" 
```
