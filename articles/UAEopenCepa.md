# A trade agreement from start to report

This tutorial runs a trade agreement on a small invented economy. It
needs no other data and no other software. All countries and figures are
invented.

``` r

library(UAEopenCepa)
economy <- example_dataset(years = 2025:2030)
economy
#> Invented economy, 3 regions, 4 sectors
#> GETAB-D, 3 regions, 4 sectors, data for 2024
#> All figures are invented. They say nothing about any real country.
economy$labels[economy$sets$reg]
#>                alba              boreal               world 
#>              "Alba"            "Boreal" "Rest of the world"
```

Alba is the country under study. It is small, exports oil, and has many
migrant workers. Boreal is a larger neighbour with higher tariffs. These
are the tariffs each charges on the other’s goods, in percent:

``` r

cbind(alba_charges = economy$tariff[, "boreal", "alba"],
      boreal_charges = economy$tariff[, "alba", "boreal"])
#>            alba_charges boreal_charges
#> c_food                5             25
#> c_oil                 5              5
#> c_manuf               5             10
#> c_services            0              0
```

## The baseline

The baseline is the future without an agreement. It follows given growth
of population and of output for each person.

``` r

baseline <- run_baseline(economy, 2025:2030, progress = quiet)
round(sapply(baseline$levels, `[[`, "gdp"))
#>           y2025    y2026    y2027    y2028    y2029    y2030
#> alba     346620   358486   370386   382310   394246   406183
#> boreal  1287133  1343740  1401051  1459001  1517525  1576559
#> world  82472794 84563932 86643434 88709832 90761732 92797815
```

## The agreement

An agreement is a table of cuts. Here both countries remove all tariffs
in three equal steps from 2026.

``` r

cuts <- rbind(
  tariff_schedule("boreal", "alba", start = 2026, phase_in = 3),
  tariff_schedule("alba", "boreal", start = 2026, phase_in = 3))
run <- run_model(economy, baseline, cuts, "Free trade", progress = quiet)
run
#> Free trade
#> GETAB-D, Invented economy, 3 regions, 4 sectors
#> All figures are invented. They say nothing about any real country.
#> 
#> Alba in 2030, change from the baseline
#>                              change          
#>  Real GDP                    +0.76%          
#>  Real GDP per person         -0.09%          
#>  Real income of nationals    +0.80%          
#>  Household consumption       +1.38%          
#>  Welfare (real income)       +1.32%          
#>  Exports                     +4.41%          
#>  Imports                     +4.65%          
#>  Trade balance               USD -871 million
#>  Tariff revenue              -25.47%         
#>  Consumer prices             +0.58%          
#>  Investment                  -0.15%          
#>  FDI in the economy          +0.39%          
#>  FDI held abroad             +1.49%          
#>  Capital owned by foreigners +0.75%          
#>  Assets held abroad          +1.28%          
#>  Population                  +0.85%          
#>  Migrant workers             +2.32%
```

GDP rises by more than GDP for each person, because the agreement raises
wages and more migrant workers come. The income of nationals is a third
view of the same agreement. Read the three together: none of them alone
says who gains.

## Tables

`run$results` has every figure by measure, year, region, sector and
partner.
[`sector_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
and
[`results_table()`](https://brassbe1982.github.io/UAEopenCepa/reference/result-tables.md)
put them in readable tables.

``` r

knitr::kable(sector_table(run, "alba", 2030))
```

| Sector | Share of output (%) | Output (%) | Jobs (%) | Unskilled jobs (%) | Skilled jobs (%) |
|:---|:---|:---|:---|:---|:---|
| Manufactures | 16.7% | +6.65% | +7.50% | +7.51% | +7.50% |
| Food | 1.4% | +3.35% | +3.80% | +3.80% | +3.80% |
| Oil and gas | 19.7% | +0.41% | +0.56% | +0.56% | +0.55% |
| Services | 62.2% | -0.03% | +0.76% | +0.77% | +0.76% |

``` r

d <- run$results
d <- d[d$measure == "exports" & d$region %in% c("alba", "boreal"), ]
wide <- tapply(d$percent, list(d$year, d$region), sum)
matplot(as.integer(rownames(wide)), wide, type = "b", pch = 19, lty = 1, xlab = "",
        ylab = "Change in exports (%)")
legend("topleft", c("Alba", "Boreal"), col = 1:2, pch = 19, bty = "n")
```

![Line chart of the change in the exports of Alba and Boreal from 2025
to 2030](UAEopenCepa_files/figure-html/unnamed-chunk-7-1.png)

## More than tariffs

[`trade_cost_schedule()`](https://brassbe1982.github.io/UAEopenCepa/reference/tariff_schedule.md)
lowers other costs of trade, such as waiting at the border, and
[`fdi_schedule()`](https://brassbe1982.github.io/UAEopenCepa/reference/tariff_schedule.md)
raises investment between two countries.
[`agreement_levels()`](https://brassbe1982.github.io/UAEopenCepa/reference/agreement_levels.md)
builds four scenarios, each with one kind of change more than the one
before.

``` r

levels <- agreement_levels(cuts, economy, goods = 2, services = 3, investment = 21, phase_in = 3)
runs <- lapply(names(levels), function(k) {
  run_model(economy, baseline, levels[[k]], paste0("Alba-Boreal, ", k), progress = quiet)
})
sapply(setNames(runs, names(levels)), function(r) {
  r <- r$results
  round(r$percent[r$measure == "gdp" & r$region == "alba" & r$year == 2030], 2)
})
#>   S1   S2   S3   S4 
#> 0.76 1.23 1.32 1.31
```

The sizes of the last three are assumptions. Use your own estimates.

## A report

[`write_report()`](https://brassbe1982.github.io/UAEopenCepa/reference/write_report.md)
writes one to four runs to Word, PowerPoint, Excel or PDF, with tables,
charts, the method, its limits and the sources. The PDF needs Chrome or
Edge.

``` r

write_report(list(run), "free-trade.docx", region = "alba", year = 2030)
```

Save runs with
[`save_run()`](https://brassbe1982.github.io/UAEopenCepa/reference/save_run.md)
and read them again with
[`load_runs()`](https://brassbe1982.github.io/UAEopenCepa/reference/save_run.md).
