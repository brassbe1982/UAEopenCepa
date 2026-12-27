# UAEopenCepa

What would a trade agreement change, for whom, and how sure can we be?
UAEopenCepa answers these questions year by year with dynamic general
equilibrium models of world trade, solved entirely in R.

- **No GEMPACK needed.** The solver reads models written in GEMPACK’s
  TABLO language.
- **Three models.** GETAB-D comes with the package. GTAP-RD and GDyn run
  from your own copy of GTAP’s files.
- **From schedule to report.** Published tariff schedules become cuts by
  sector, and results become Word, PowerPoint, Excel or PDF reports.
- **Doubt is part of the result.** Tools estimate responses, show ranges
  and test forecasts against history.

The package was made for the agreements of the United Arab Emirates and
holds their published tariff cuts. Any other country can be the one
under study.

## Install

``` r

# install.packages("remotes")
remotes::install_github("brassbe1982/UAEopenCepa")
```

## Try it, without any other data

``` r

library(UAEopenCepa)

economy  <- example_dataset(years = 2025:2030)   # an invented economy
baseline <- run_baseline(economy, 2025:2030)
cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026, phase_in = 3),
              tariff_schedule("alba", "boreal", start = 2026, phase_in = 3))
run <- run_model(economy, baseline, cuts, "Free trade")
run
write_report(list(run), "free-trade.docx", region = "alba", year = 2030)
```

This takes a few seconds. The tutorials explain each step:
`browseVignettes("UAEopenCepa")`.

## What to know before you use results

- GETAB-D is new and has not been reviewed by others. In a test against
  trade and investment from 2014 to 2023 it did not predict them better
  than GTAP-RD, and no model clearly beat unchanged shares.
- More migrant workers can raise GDP while GDP per person falls. Report
  GDP, GDP per person and the income of nationals together.
- The package holds no GTAP data and no GTAP model files. Real datasets
  need a GTAP licence.

## The platform

[UAEopenCepApp](https://github.com/brassbe1982/UAEopenCepApp) puts the
same models behind a web page with accounts, projects and reports.

## Related publications by the author

Background to the package. For the models, cite the sources that the
reports name.

- Niankara, I., Aljallad, Y., Soussi, O., Maghrabi, K., Alkhyeli, M. and
  Alghool, S. (2025). The Impact of Artificial Intelligence on Fresh
  Graduate Labor Demand: A Theoretical and Empirical Analysis with
  Industry and Firm Heterogeneity. *2025 Global Congress on Emerging
  Technologies (GCET)*, 181-190, IEEE.
  [doi:10.1109/GCET68529.2025.11450624](https://doi.org/10.1109/GCET68529.2025.11450624)
- Niankara, I. and Gnegne, Y. (2025). Mapping the Intellectual Structure
  and Emerging Trends in Artificial Intelligence Applications to Social
  Network Analysis: A Bibliometric and Network Perspective (2010-2024).
  *2025 12th International Conference on Social Networks Analysis,
  Management and Security (SNAMS)*, 124-131, IEEE.
  [doi:10.1109/SNAMS67467.2025.11391230](https://doi.org/10.1109/SNAMS67467.2025.11391230)
- Niankara, I. (2024). Evaluating the influence of digital strategy on
  the interplay between quality certification and sales performance
  using data science and machine learning algorithms. *Journal of Open
  Innovation: Technology, Market, and Complexity*, 10(3), 100354.
  [doi:10.1016/j.joitmc.2024.100354](https://doi.org/10.1016/j.joitmc.2024.100354)
- Niankara, I. (2023). The impact of financial inclusion on digital
  payment solution uptake within the Gulf Cooperation Council Economies.
  *International Journal of Innovation Studies*, 7(1), 1-17.
  [doi:10.1016/j.ijis.2022.09.004](https://doi.org/10.1016/j.ijis.2022.09.004)
- Niankara, I. and Traoret, R. I. (2023). Towards an encompassing
  concept of remittance in the digital era: Assessing the role of formal
  banking and mobile money accounting in its spatial flow. *Journal of
  Open Innovation: Technology, Market, and Complexity*, 9(3), 100107.
  [doi:10.1016/j.joitmc.2023.100107](https://doi.org/10.1016/j.joitmc.2023.100107)
- Niankara, I. (2022). Sustainability through open data sharing and
  reuse in the Digital Economy. *2022 International Arab Conference on
  Information Technology (ACIT)*, 1-11, IEEE.
  [doi:10.1109/ACIT57182.2022.9994191](https://doi.org/10.1109/ACIT57182.2022.9994191)
- Niankara, I. (2022). Empirical Analysis of the Global Supply and
  Demand of Entrepreneurial Finance: A Random Utility Theory
  Perspective. *Journal of Open Innovation: Technology, Market, and
  Complexity*, 8(1), 26.
  [doi:10.3390/joitmc8010026](https://doi.org/10.3390/joitmc8010026)
- Niankara, I. (2022). Government and private sectors’ electronic
  transfer practices and financial inclusion in the economic community
  of the West African States. *International Journal of Finance &
  Economics*, 27(4), 4018-4047.
  [doi:10.1002/ijfe.2357](https://doi.org/10.1002/ijfe.2357)

## Licence and support

GPL-3. Written by Ibrahim Niankara, funded by BRASS Digital Lab. See
`citation("UAEopenCepa")`.
