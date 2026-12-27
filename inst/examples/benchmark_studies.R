# Repeats three published studies with the platform's two models, and compares
# the results. Used for the validation report of version 0.17.0.
# Usage: Rscript benchmark_studies.R <platform folder> <output folder>
# It makes 22 runs, and takes about an hour on four processor cores.
#
# The studies, all with a static model and GTAP 10 data for 2014:
# - Department for International Trade (2022), UK-GCC scoping assessment. Table 4
#   of its technical annexes gives the cuts in percentage points.
# - Department for International Trade (2022), UK-India scoping assessment, Table 4.
# - Yi, C.-D. (2022), Economic Effects of a UK-Korea-Japan FTA, CEASG Working
#   Paper 2022003-PE, University of Groningen. Manufacturing tariffs go to zero.
# The extra effect of FDI is left out, because the studies do not have it.
library(UAEopenCepa)
args <- commandArgs(trailingOnly = TRUE)
platform <- args[1]
out <- args[2]
dir.create(out, showWarnings = FALSE, recursive = TRUE)

START <- 2022
GCC <- c("uae", "saudi", "oman", "qatar", "kuwait", "bahrain")
GOODS <- list(
  agri = c("c_agri", "c_food"),
  goods = c("c_mining", "c_oilgas", "c_textiles", "c_othermfg", "c_petchem", "c_metals", "c_machinery"),
  services = c("c_utilcons", "c_tradetour", "c_transport", "c_business", "c_public"))

# In each pair, the first figure is for UK imports and the second for UK exports.
# `points` is the published cut in tariffs in percentage points, and `costs` the
# published fall in other barriers in percent of the value.
STUDIES <- list(
  gcc = list(
    partners = GCC,
    s1 = list(points = list(agri = c(2.9, 3.7), goods = c(1.8, 3.2)),
              costs = list(agri = c(3.1, 1.9), goods = c(1.6, 1.2), services = c(2.0, 2.1))),
    s2 = list(points = list(agri = c(3.6, 4.6), goods = c(2.0, 3.5)),
              costs = list(agri = c(9.4, 5.6), goods = c(4.9, 3.5), services = c(6.1, 6.2)))),
  india = list(
    partners = "india",
    s1 = list(points = list(agri = c(3, 11), goods = c(1, 7)),
              costs = list(agri = c(12, 11), goods = c(5, 4), services = c(2, 3))),
    s2 = list(points = list(agri = c(5, 17), goods = c(1, 8)),
              costs = list(agri = c(22, 19), goods = c(8, 7), services = c(4, 5)))))

# Average tariff of a group of products in the baseline, weighted by trade
average_tariff <- function(dataset, baseline, from, to, products) {
  trade <- baseline$levels[[paste0("y", START - 1)]]$trade[products, from, to]
  sum(trade * dataset$tariff[products, from, to]) / sum(trade)
}

# UK-GCC: scenario 2 removes all tariffs, and scenario 1 the share that its cuts
# are of those in scenario 2. UK-India: the published cuts in percentage points,
# because the 2014 tariff on UK drinks is 150% and dominates everything else.
study_schedules <- function(study, scenario, dataset, baseline, oil_costs = TRUE) {
  s <- STUDIES[[study]]
  now <- s[[if (scenario == "tariffs") "s2" else scenario]]
  parts <- list()
  add <- function(x) parts[[length(parts) + 1]] <<- x
  for (partner in s$partners) for (group in names(GOODS)) {
    ways <- list(c(partner, "uk"), c("uk", partner))
    for (k in 1:2) {
      from <- ways[[k]][1]
      to <- ways[[k]][2]
      if (!is.null(now$points[[group]])) {
        full <- if (study == "gcc") s$s2$points[[group]][k] else average_tariff(dataset, baseline, from, to, GOODS[[group]])
        add(tariff_schedule(from, to, GOODS[[group]], min(1, now$points[[group]][k] / full), START))
      }
      products <- setdiff(GOODS[[group]], if (!oil_costs) "c_oilgas")
      if (scenario != "tariffs") add(trade_cost_schedule(from, to, products, now$costs[[group]][k], START))
    }
  }
  do.call(rbind, parts)
}

free_trade <- function(countries) {
  pairs <- subset(expand.grid(from = countries, to = countries, stringsAsFactors = FALSE), from != to)
  do.call(rbind, Map(function(from, to) tariff_schedule(from, to, GOODS$goods, 1, START), pairs$from, pairs$to))
}

change <- function(run, measure, region, partner = "") {
  r <- run$results
  r <- r[r$measure == measure & r$year == 2035 & r$region %in% region & r$partner %in% partner, ]
  100 * (sum(r$policy) / sum(r$baseline) - 1)
}

rows <- list()
for (model in c("GTAP-RD", "GDyn")) {
  file <- function(name) readRDS(file.path(platform, "model", if (model == "GDyn") "gdyn" else "", name))
  dataset <- file("dataset.rds")
  dataset$fdi <- dataset$fdi_basis <- NULL
  baseline <- file("baseline.rds")
  solve <- function(name, schedules, partners, regions) {
    run <- run_model(dataset, baseline, schedules, name, progress = function(...) NULL)
    saveRDS(run, file.path(out, paste0(gsub("[^A-Za-z0-9]+", "-", paste(model, name)), ".rds")))
    gdp <- vapply(regions, function(r) change(run, "gdp", r), 0)
    rows[[length(rows) + 1]] <<- data.frame(
      Model = model, Scenario = name, GDP_UK = gdp[1], GDP_partner_1 = gdp[2], GDP_partner_2 = gdp[3],
      UK_exports_to_partners = change(run, "trade", "uk", partners), UK_imports_from_partners = change(run, "trade", partners, "uk"))
    message(model, ": ", name)
  }
  for (s in c("s1", "s2", "tariffs")) {
    solve(paste("UK-GCC", s), study_schedules("gcc", s, dataset, baseline), GCC, list("uk", GCC))
    if (s != "tariffs") solve(paste("UK-GCC", s, "without lower costs for oil and gas"),
                              study_schedules("gcc", s, dataset, baseline, FALSE), GCC, list("uk", GCC))
    solve(paste("UK-India", s), study_schedules("india", s, dataset, baseline), "india", list("uk", "india"))
  }
  solve("UK-Korea", free_trade(c("uk", "korea")), "korea", list("uk", "korea", "japan"))
  solve("UK-Korea-Japan", free_trade(c("uk", "korea", "japan")), c("korea", "japan"), list("uk", "korea", "japan"))
}
utils::write.csv(do.call(rbind, rows), file.path(out, "benchmark_studies.csv"), row.names = FALSE)
