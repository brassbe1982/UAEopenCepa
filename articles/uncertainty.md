# How far can the results be trusted?

The results of a model depend on how strongly trade, investors and
workers respond to prices. Nobody knows these responses exactly. This
tutorial shows three ways to deal with that. All data here are invented.

``` r

library(UAEopenCepa)
```

## Estimate a response

[`estimate_trade_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
finds how much less a country buys from a partner when the duty is
higher. It uses a Poisson regression with effects for each exporter and
importer (Santos Silva and Tenreyro, 2006). Here the invented trade was
made with elasticities of 3 and 6.

``` r

set.seed(1)
trade <- expand.grid(exporter = LETTERS[1:15], importer = LETTERS[1:15], sector = c("food", "cars"),
                     stringsAsFactors = FALSE)
trade <- trade[trade$exporter != trade$importer, ]
trade$duty <- runif(nrow(trade), 0, 25)
made <- c(food = 3, cars = 6)[trade$sector]
trade$imports <- 1000 * (1 + trade$duty / 100)^-made * exp(rnorm(nrow(trade), sd = 0.3))
estimate_trade_response(trade)
#>   sector elasticity        se observations
#> 1   cars   6.102023 0.4259203          210
#> 2   food   2.818379 0.3478616          210
```

[`estimate_investor_response()`](https://brassbe1982.github.io/UAEopenCepa/reference/estimate_trade_response.md)
does the same for foreign investment and taxes on profits.

## Weaker and stronger responses

[`add_range()`](https://brassbe1982.github.io/UAEopenCepa/reference/add_range.md)
prepares a baseline with all responses weaker and one with all stronger.
A run with `range = TRUE` then shows the results of both.

``` r

responses_table(example_result(), "alba", 2030)
#>                    Measure Weaker responses This scenario Stronger responses
#> 1                 Real GDP           +0.49%        +0.76%             +1.11%
#> 2      Real GDP per person           -0.12%        -0.09%             +0.02%
#> 3 Real income of nationals           +0.67%        +0.80%             +0.94%
#> 4    Household consumption           +1.11%        +1.38%             +1.71%
#> 5    Welfare (real income)           +1.06%        +1.32%             +1.66%
#> 6                  Exports           +3.21%        +4.41%             +6.06%
#> 7               Investment           -0.53%        -0.15%             +0.60%
```

These two are not the ends of a confidence interval. They are the
results with the trade and investment settings one standard error down
or up, and migrants at the ends of what a published study allows.

## A range from many sets of responses

[`parameter_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
draws sets of responses,
[`solve_sets()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
solves the agreement with each, and
[`result_range()`](https://brassbe1982.github.io/UAEopenCepa/reference/parameter_sets.md)
describes the results. With real data, use at least 30 sets and check
`surface_error`: it should be small next to the width of the range.

``` r

economy <- example_dataset(years = 2025:2027)
cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026),
              tariff_schedule("alba", "boreal", start = 2026))
set.seed(42)
solved <- solve_sets(economy, cuts, 2025:2027, parameter_sets(9), progress = quiet)
ranges <- result_range(solved, "alba", 2027)
numbers <- vapply(ranges, is.numeric, NA)
ranges[numbers] <- round(ranges[numbers], 3)
ranges
#>            measure  usual middle    low  high above_zero surface_error
#> 1              gdp  0.772  0.772  0.493 1.044      1.000         0.030
#> 2          exports  4.191  4.325  1.788 6.840      1.000         0.474
#> 3      consumption  1.329  1.332  1.021 1.642      1.000         0.033
#> 4          welfare  1.281  1.284  0.977 1.587      1.000         0.033
#> 5       investment  0.037  0.106 -0.607 0.802      0.614         0.178
#> 6   gdp_per_person -0.054 -0.046 -0.145 0.053      0.184         0.034
#> 7 nationals_income  0.751  0.749  0.612 0.881      1.000         0.020
```

The range covers only what is unknown about the responses. It leaves out
doubts about the data, the growth projections and the form of the model.

## Compare a model with history

[`score_forecasts()`](https://brassbe1982.github.io/UAEopenCepa/reference/score_forecasts.md)
compares forecasts of trade or investment between countries with what
happened, and with a simple benchmark such as unchanged shares.

``` r

countries <- c("a", "b", "c", "d")
start <- matrix(c(0, 5, 3, 8, 2, 0, 4, 4, 6, 1, 0, 2, 3, 7, 5, 0), 4,
                dimnames = list(countries, countries))
actual <- start
actual["b", "a"] <- 9
model <- start
model["b", "a"] <- 7
set.seed(1)
score_forecasts(list("Unchanged shares" = start, "Model" = model), actual, start)
#>           forecast     error       low high
#> 1 Unchanged shares 13.333333   0.00000    0
#> 2            Model  6.410256 -13.90086    0
```

With GTAP data for 2014 to 2023, none of the three models clearly beats
unchanged shares. An agreement’s effect is small next to everything else
that happens in ten years. So use the models to compare a world with an
agreement and one without it, not to forecast trade.

## Reference

Santos Silva, J. M. C., and Tenreyro, S. (2006). The Log of Gravity.
*Review of Economics and Statistics*, 88(4), 641-658.
