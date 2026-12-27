# How trade agreements change FDI

How trade agreements change FDI

## Usage

``` r
fdi_link(tariff = 0.6, speed = 0.4, new_capital = 0.8)
```

## Arguments

- tariff:

  Rise in FDI between two countries, in percent, for each percentage
  point off the host's average tariff on goods from the investor. The
  default follows Nicoletti and others (2003, OECD Economic Studies 36,
  table 3). Their estimates for FDI are 0.4 to 0.7 of those for exports,
  which they read as about 1% for each point.

- speed:

  Share of the remaining gap that FDI closes each year. The same paper
  finds that 37% to 48% of it closes in a year (table 3a).

- new_capital:

  Share of the extra FDI that becomes new capital in the host. The rest
  replaces other investment. Bosworth and Collins (1999, Brookings
  Papers on Economic Activity, table 4) estimate 0.81. Use 0 to leave
  the model's results as they are without FDI.

## Value

A list with the three settings, for run_model(). GETAB-D does not use
them, because it follows investment inside the model.

## Examples

``` r
fdi_link()
#> $tariff
#> [1] 0.6
#> 
#> $speed
#> [1] 0.4
#> 
#> $new_capital
#> [1] 0.8
#> 
# As if tariffs did not matter to investors
fdi_link(tariff = 0)
#> $tariff
#> [1] 0
#> 
#> $speed
#> [1] 0.4
#> 
#> $new_capital
#> [1] 0.8
#> 
```
