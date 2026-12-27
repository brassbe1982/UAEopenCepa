# Builds the 2014 dataset from GTAP 10, with the UAE as its own region, and
# solves three example agreements to 2035. Takes about two hours.
# Usage: Rscript gtap10_runs.R <GTAP 10 2014 folder> <GTAP-RD folder>
#                              <sspScenV9_2.har> <model folder> <folder for saved runs>
#                              <GTAP 10 2011 folder> [<GDyn data folder> <GDyn model folder>]
# The last two are GTAP's GDyn data for 2014 and the folder with gdyn_v36.tab.
# With them, it also makes the datasets and baselines of GDyn and GETAB-D, in
# <model folder>/gdyn and <model folder>/getab-d.
# <model folder>/source gets GTAP's data with all regions and sectors, so that users
# can choose their own.
# The dataset and baseline are saved in the model folder, to use for new scenarios.

library(UAEopenCepa)
args <- commandArgs(trailingOnly = TRUE)

dataset <- build_dataset(args[1], args[2], args[3],
  name = "GTAP 10, 2014, 40 regions, UAE oil trade corrected, official UAE FDI", base_year = 2014,
  earlier = args[6], note = paste(
    "Data: GTAP 10, base year 2014, with the destinations of UAE crude oil corrected",
    "from United Nations energy statistics."))
baseline <- run_baseline(dataset, 2015:2035)
dir.create(args[4], showWarnings = FALSE, recursive = TRUE)
save_source(read_source(args[1], args[3], 2014, earlier = args[6], gdyn = if (length(args) > 6) args[7]), file.path(args[4], "source"))
saveRDS(dataset, file.path(args[4], "dataset.rds"))
saveRDS(baseline, file.path(args[4], "baseline.rds"))

if (length(args) > 6) {
  gdyn <- build_gdyn_dataset(dataset, baseline, args[7], args[8], earlier = args[6])
  dir.create(file.path(args[4], "gdyn"), showWarnings = FALSE)
  saveRDS(gdyn, file.path(args[4], "gdyn", "dataset.rds"))
  saveRDS(run_baseline(gdyn, 2015:2035), file.path(args[4], "gdyn", "baseline.rds"))

  # GETAB-D starts from the same trade, and from who owns what in GDyn's data
  getabd <- build_getabd_dataset(dataset, gdyn)
  dir.create(file.path(args[4], "getab-d"), showWarnings = FALSE)
  saveRDS(getabd, file.path(args[4], "getab-d", "dataset.rds"))
  saveRDS(add_range(run_baseline(getabd, 2015:2035), getabd), file.path(args[4], "getab-d", "baseline.rds"))
}

both <- function(make, partner, ...) rbind(make("uae", partner, ...), make(partner, "uae", ...))
goods <- c("c_agri", "c_mining", "c_oilgas", "c_food", "c_textiles", "c_othermfg", "c_petchem",
           "c_metals", "c_machinery")
services <- c("c_tradetour", "c_transport", "c_business")
india <- both(tariff_schedule, "india", start = 2022, phase_in = 10)
scenarios <- list(
  "UAE-India, all tariffs removed by 2031" = india,
  # The trade cost figures are illustrative, not estimates
  "UAE-India, tariffs and lower trade costs" = rbind(india,
    both(trade_cost_schedule, "india", goods, cut = 2, start = 2022, phase_in = 5),
    both(trade_cost_schedule, "india", services, cut = 3, start = 2022, phase_in = 5)),
  # Start years follow the dates the agreements came into force
  "UAE and all CEPA partners, all tariffs removed" = rbind(india,
    both(tariff_schedule, "turkiye", start = 2024, phase_in = 5),
    both(tariff_schedule, "indonesia", start = 2024, phase_in = 5),
    both(tariff_schedule, "othercepa", start = 2025, phase_in = 5),
    both(tariff_schedule, "israel", start = 2023, phase_in = 5),
    do.call(rbind, lapply(c("australia", "malaysia", "vietnam", "korea", "newzealand", "chile", "ukraine"), function(partner) {
      both(tariff_schedule, partner, start = 2026, phase_in = 5)
    })),
    both(tariff_schedule, "russia", start = 2027, phase_in = 5),
    both(tariff_schedule, "othereaeu", start = 2027, phase_in = 5)))
for (name in names(scenarios)) {
  save_run(run_model(dataset, baseline, scenarios[[name]], name,
                     about = "The cuts are illustrations, not the terms of a signed agreement."), args[5])
}

# The four levels of two agreements, from their published tariff cuts. The first
# level is the scenario made by published_schedule.R. The other sizes are examples.
for (partner in c("india", "turkiye")) {
  cuts <- read.csv(system.file("extdata", paste0("uae_", partner, "_cuts.csv"), package = "UAEopenCepa"))
  levels <- agreement_levels(cuts, dataset, goods = 2, services = 3, investment = 21)
  for (k in c("S2", "S3", "S4")) {
    save_run(run_model(dataset, baseline, levels[[k]], paste0("UAE-", partner, ", ", k)), args[5])
  }
}

# The published cuts of some agreements again with the other models, to compare them
if (length(args) > 6) {
  gdyn_baseline <- readRDS(file.path(args[4], "gdyn", "baseline.rds"))
  getabd_baseline <- readRDS(file.path(args[4], "getab-d", "baseline.rds"))
  for (partner in c("india", "turkiye")) {
    cuts <- read.csv(system.file("extdata", paste0("uae_", partner, "_cuts.csv"), package = "UAEopenCepa"))
    save_run(run_model(gdyn, gdyn_baseline, cuts, paste0("UAE-", partner, ", published tariff cuts, GDyn")), args[5])
    save_run(run_model(getabd, getabd_baseline, cuts, paste0("UAE-", partner, ", published tariff cuts, GETAB-D"), range = TRUE), args[5])
  }
}
