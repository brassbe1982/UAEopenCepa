# Estimate how strongly trade and direct investors respond

Both functions fit a gravity equation by Poisson pseudo-maximum
likelihood, which keeps the pairs without any trade or investment. They
need the package 'fixest'.

## Usage

``` r
estimate_trade_response(data, controls = character())

estimate_investor_response(data, controls = character(), net_share = 0.633)
```

## Arguments

- data:

  A data frame. For trade: `exporter`, `importer`, `sector`, `imports`
  and `duty` in percent, and any controls. For investment: `host`,
  `investor`, `year`, `stock`, `tax` (the host's rate in percent, for
  the year before) and any controls.

- controls:

  Names of columns to add, such as the logarithm of distance, or the
  logarithm of the host's GDP

- net_share:

  Income of capital after tax and depreciation, as a share of income
  after tax. The default is the world average in GTAP 10.

## Value

A data frame with the estimate, its standard error (clustered by pair
for trade, by host for investment) and the number of observations. For
trade, there is one row for each sector.

## Details

`estimate_trade_response()` gives the elasticity between suppliers,
which is GTAP's `ESUBM`. It compares what importers buy from exporters
that pay different duties, with effects for each exporter and importer
in each sector.

`estimate_investor_response()` uses changes in the host's company tax,
which move the part of the return that investors keep. It has effects
for each pair, and for each investor in each year. Divided by the net
share of the return, the response to taxes becomes the response to
returns, which is the model's `TH2`.

## References

Santos Silva, J. M. C., and Tenreyro, S. (2006). The Log of Gravity.
*Review of Economics and Statistics*, 88(4), 641-658.
[doi:10.1162/rest.88.4.641](https://doi.org/10.1162/rest.88.4.641)

## Examples

``` r
# Invented trade with an elasticity of 5
set.seed(1)
trade <- expand.grid(exporter = letters[1:12], importer = letters[1:12], sector = c("food", "cars"))
trade <- trade[trade$exporter != trade$importer, ]
trade$duty <- runif(nrow(trade), 0, 20)
trade$imports <- 100 * (1 + trade$duty / 100)^-5 * rexp(nrow(trade))
estimate_trade_response(trade)
#>   sector elasticity       se observations
#> 1   cars   5.569544 1.864633          132
#> 2   food   3.384187 1.659499          132
```
