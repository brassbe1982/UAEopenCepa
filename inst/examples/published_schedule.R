# Works out an agreement's tariff cuts by sector from its product schedules, and
# solves it. The product rates come with the package. The import values do not:
# download them from https://comtradeplus.un.org (imports by HS six-digit code,
# before the agreement) as tables with the columns hs6 and value, one for each
# importer and exporter, named <importer>_from_<exporter>.csv, such as
# malaysia_from_uae.csv. The figures in the package use the average of 2019 and
# 2021, and for Israel, which had no trade with the UAE in 2019, of 2021 and 2022.
# Usage: Rscript published_schedule.R <agreement, from the list below>
#          <GTAP 10 2014 folder> <folder with the import tables> <file for the cuts, csv>
#          <model folder> <folder for saved runs>
# Leave out the last two to work out the cuts without solving the model.

library(UAEopenCepa)

# The first year in the model, and whether to leave out the schedule's first year
# because the agreement was in force for less than half of it
agreements <- list(
  india = list(start = 2022, countries = c(india = "ind")),
  israel = list(start = 2023, countries = c(israel = "isr")),
  turkiye = list(start = 2024, skip = TRUE, countries = c(turkiye = "tur")),
  indonesia = list(start = 2024, skip = TRUE, countries = c(indonesia = "idn")),
  georgia = list(start = 2024, countries = c(georgia = "geo")),
  cambodia = list(start = 2024, countries = c(cambodia = "khm")),
  costarica = list(start = 2025, countries = c(costarica = "cri")),
  mauritius = list(start = 2025, countries = c(mauritius = "mus")),
  australia = list(start = 2026, skip = TRUE, countries = c(australia = "aus")),
  malaysia = list(start = 2026, skip = TRUE, countries = c(malaysia = "mys")),
  newzealand = list(start = 2026, skip = TRUE, countries = c(newzealand = "nzl")),
  chile = list(start = 2026, skip = TRUE, countries = c(chile = "chl")),
  vietnam = list(start = 2026, countries = c(vietnam = "vnm")),
  korea = list(start = 2026, countries = c(korea = "kor")),
  azerbaijan = list(start = 2026, countries = c(azerbaijan = "aze")),
  ukraine = list(start = 2026, countries = c(ukraine = "ukr")),
  eaeu = list(start = 2027, skip = TRUE, countries = c(
    russia = "rus", kazakhstan = "kaz", belarus = "blr", armenia = "arm", kyrgyzstan = "kgz")))

args <- commandArgs(trailingOnly = TRUE)
regions <- read_mapping()$regions
region_of <- function(gtap) regions$region[match(gtap, regions$gtap)]

# The cuts for one country in both directions, with the trade and tariffs in GTAP
country_cuts <- function(country, gtap, agreement, details) {
  products <- read.csv(gzfile(system.file(sprintf("extdata/uae_%s_products.csv.gz", agreement), package = "UAEopenCepa")),
                       colClasses = c(hs = "character"))
  if (isTRUE(details$skip)) products$y1 <- NULL
  one_way <- function(exporter, importer) {
    code <- function(x) if (x == "uae") "are" else gtap
    flows <- sector_flows(args[2], exporter = code(exporter), importer = code(importer))
    trade <- read.csv(file.path(args[3], sprintf("%s_from_%s.csv", importer, exporter)), colClasses = c(hs6 = "character"))
    # The members of the Eurasian Economic Union have one schedule together
    lines <- products[products$importer == if (importer == "uae") "uae" else agreement, ]
    out <- schedule_from_lines(lines, trade, flows, region_of(code(exporter)), region_of(code(importer)),
                               start = details$start, years = 2015:2035)
    cat("\n", exporter, "to", importer, "\n")
    print(out$sectors)
    list(schedule = out$schedule, flows = flows)
  }
  list(out = one_way("uae", country), back = one_way(country, "uae"))
}

# One region of the model can have several countries, and one agreement several regions
smaller <- c("georgia", "cambodia", "costarica", "mauritius", "azerbaijan")
chosen <- if (args[1] == "othercepa") agreements[smaller] else agreements[args[1]]
parts <- do.call(c, lapply(names(chosen), function(a) {
  countries <- chosen[[a]]$countries
  lapply(setNames(names(countries), region_of(countries)), function(country) {
    country_cuts(country, countries[[country]], a, chosen[[a]])
  })
}))
if (args[1] == "othercepa") {
  # Jordan's agreement is in force too, but no schedule has been published
  jordan <- function(exporter, importer) list(schedule = NULL, flows = sector_flows(args[2], exporter = exporter, importer = importer))
  parts <- c(parts, list(othercepa = list(out = jordan("are", "jor"), back = jordan("jor", "are"))))
}
schedule <- do.call(rbind, lapply(unique(names(parts)), function(region) {
  own <- unname(parts[names(parts) == region])
  if (length(own) == 1) return(rbind(own[[1]]$out$schedule, own[[1]]$back$schedule))
  rbind(join_schedules(lapply(own, `[[`, "out"), "uae", region),
        join_schedules(lapply(own, `[[`, "back"), region, "uae"))
}))
write.csv(schedule, args[4], row.names = FALSE, quote = FALSE)

if (length(args) == 6) {
  run <- run_model(readRDS(file.path(args[5], "dataset.rds")), readRDS(file.path(args[5], "baseline.rds")), schedule,
                   paste("UAE and", args[1], "with published tariff cuts"),
                   about = "Tariff cuts from the agreement's published schedules, weighted by imports in UN Comtrade.")
  save_run(run, args[6])
}
