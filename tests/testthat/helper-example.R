# A small invented run, so the screens can be tested without GTAP data
example_run <- function(name = "Test A", effect = 10, dataset = "Invented data") {
  reg <- c("uae", "india")
  level <- function(up) {
    one <- function(x) setNames(rep(x, 2), reg)
    two <- function(items) array(100 * up, c(length(items), 2), list(items, reg))
    list(gdp = one(1000 * up), exports = one(200 * up), imports = one(100), consumption = one(500 * up),
         consumer_prices = one(100), real_wage = two(c("skilled", "unskilled")),
         output = two(c("food", "cars")), employment = two(c("food", "cars")),
         trade = array(50 * up, c(2, 2, 2), list(c("food", "cars"), reg, reg)),
         tariff_revenue = one(0))
  }
  up <- 1 + effect / 100
  structure(list(
    name = name, dataset = dataset, note = "Invented", base_year = 2024, years = 2025:2026,
    schedules = tariff_schedule("india", "uae", start = 2025, phase_in = 2),
    model = "GTAP-RD", engine_version = "0", created = as.POSIXct("2026-01-01", tz = "UTC"), labels = c(uae = "United Arab Emirates"),
    results = compare_runs(list(y2025 = level(1), y2026 = level(1)),
                           list(y2025 = level(up), y2026 = level(up)))), class = "cepa_run")
}

# The same run with foreign investment: 100 from India in UAE cars, up by 2, 3 and 0
example_fdi_run <- function(...) {
  run <- example_run(...)
  run$link <- fdi_link()
  run$fdi <- data.frame(year = 2025:2026, sector = "cars", investor = "india", host = "uae",
                        baseline = 100, market = c(1, 2), tariff = 3, measures = 0)
  extra <- data.frame(measure = rep(c("fdi_in", "fdi_out", "fdi_income"), each = 4), year = 2025:2026,
                      region = rep(c("uae", "uae", "india", "india"), 3), item = "", partner = "",
                      baseline = c(100, 100, 0, 0, 0, 0, 100, 100, 0, 0, 0, 0),
                      policy = c(104, 105, 0, 0, 0, 0, 104, 105, -3, -3, 3, 3))
  run$results <- rbind(run$results, with_change(extra))
  run
}

# A small invented dataset with foreign investment: 100 from India in each UAE sector
example_fdi_dataset <- function() {
  sets <- list(reg = c("uae", "india"), comm = c("c_food", "c_bank"), acts = c("a_food", "a_bank"))
  pairs <- list(commodity = sets$comm, exporter = sets$reg, importer = sets$reg)
  tariff <- array(0, c(2, 2, 2), pairs)
  tariff["c_food", "india", "uae"] <- 10
  fdi <- array(0, c(2, 2, 2), list(sector = sets$acts, investor = sets$reg, host = sets$reg))
  fdi[, "india", "uae"] <- 100
  evos <- array(100, c(1, 2, 2), list("capital", sets$acts, sets$reg))
  list(sets = sets, tariff = tariff, fdi = fdi, files = list(gtapdata = list(
    vcif = array(50, c(2, 2, 2), pairs), evos = evos, vkb = c(uae = 1000, india = 1000), vdep = c(uae = 40, india = 40))))
}

# Real model tests need the GTAP-RD files, which are not part of the package
sample_dataset <- function() {
  folder <- Sys.getenv("CEPA_GTAPRD")
  skip_if(!nzchar(folder), "Set CEPA_GTAPRD to the GTAP-RD folder to run the model tests")
  load_dataset(folder, "Sample", 2011)
}

# Reports need packages that are only suggested. CRAN also tests without them.
skip_without_report_packages <- function() {
  for (package in c("ggplot2", "flextable", "officer", "htmltools", "writexl", "withr")) skip_if_not_installed(package)
}
