# Solves the three example scenarios on the GTAP-RD sample data (GTAP resource
# 12642) and saves them for run_app(). Takes about 5 minutes.
# Usage: Rscript sample_runs.R <GTAP-RD folder> <folder for saved runs>

library(UAEopenCepa)
args <- commandArgs(trailingOnly = TRUE)

labels <- c(
  oceania = "Oceania", eastasia = "East Asia", seasia = "Southeast Asia",
  southasia = "South Asia", namerica = "North America", latinamer = "Latin America",
  eu_28 = "European Union (28)", mena = "Middle East and North Africa (includes the UAE)",
  ssa = "Sub-Saharan Africa", restofworld = "Rest of world",
  c_crops = "Crops", c_meatlstk = "Meat and livestock", c_extraction = "Oil, gas and mining",
  c_procfood = "Processed food", c_textwapp = "Textiles and clothing",
  c_lightmnfc = "Light manufacturing", c_heavymnfc = "Heavy manufacturing",
  c_util_cons = "Utilities and construction", c_transcomm = "Transport and communications",
  c_othservice = "Other services",
  a_agricultur = "Agriculture", a_extraction = "Oil, gas and mining", a_procfood = "Processed food",
  a_textwapp = "Textiles and clothing", a_lightmnfc = "Light manufacturing",
  a_heavymnfc = "Heavy manufacturing", a_util_cons = "Utilities and construction",
  a_transcomm = "Transport and communications", a_othservice = "Other services",
  sklab = "Skilled labour", unsklab = "Unskilled labour")

dataset <- load_dataset(args[1], "GTAP 9A sample, 10 regions", 2011, labels = labels, note = paste(
  "Example on 2011 sample data. The UAE is part of a wider region, so these",
  "figures do not describe a UAE agreement."))
baseline <- run_baseline(dataset, 2012:2021)

# Both sides make the same cuts, in equal steps from 2014 to 2018
both <- function(make, ...) rbind(make("mena", "southasia", ..., start = 2014, phase_in = 5),
                                  make("southasia", "mena", ..., start = 2014, phase_in = 5))
services <- c("c_transcomm", "c_othservice")
goods <- setdiff(dataset$sets$comm, c("c_util_cons", services))
scenarios <- list(
  "Halve all tariffs over 5 years" = both(tariff_schedule, cut = 0.5),
  "Remove all tariffs over 5 years" = both(tariff_schedule, cut = 1),
  # The trade cost figures are illustrative, not estimates
  "Remove tariffs and lower trade costs" = rbind(
    both(tariff_schedule, cut = 1),
    both(trade_cost_schedule, commodities = goods, cut = 2),
    both(trade_cost_schedule, commodities = services, cut = 3)))
for (name in names(scenarios)) {
  save_run(run_model(dataset, baseline, scenarios[[name]], name), args[2])
}
