flows <- data.frame(gtap = c("nfm", "omf", "tex"), sector = c("c_metals", "c_other", "c_textiles"),
                    imports = c(100, 50, 20), tariff = c(9, 10, 5))
lines <- data.frame(hs = c("71081200", "74031100", "71131910", "71131920", "52081100"),
                    base = c(10, 5, 20, 20, 5), y1 = c(9, 2.5, 20, 10, 0), y2 = c(9, 0, 20, 0, 0))
make <- function(...) schedule_from_lines(..., flows = flows, exporter = "uae", importer = "india",
                                          start = 2022, years = 2015:2025)
# A cut stays in force until the next year that is listed
cut <- function(out, sector, year) {
  s <- out$schedule
  utils::tail(s$cut[s$commodity == sector & s$year <= year], 1)
}

test_that("products count by their imports", {
  trade <- data.frame(hs6 = c("710812", "740311"), value = c(90, 10))
  out <- make(lines, trade)
  # Duty before: 90 * 10% + 10 * 5% = 9.5. After year 2: 90 * 9% = 8.1
  expect_equal(cut(out, "c_metals", 2022), 1 - (8.1 + 0.25) / 9.5, tolerance = 1e-5)
  expect_equal(cut(out, "c_metals", 2023), 1 - 8.1 / 9.5, tolerance = 1e-5)
  expect_equal(cut(out, "c_metals", 2025), cut(out, "c_metals", 2023))
  expect_equal(out$sectors$starting_tariff[1], 9.5)
})

test_that("a share divides the trade under one six-digit code", {
  two <- rbind(lines[3:4, ], lines[1, ])
  trade <- data.frame(hs6 = c("711319", "710812"), value = c(50, 100))
  # Equal: rates 20 and 10 in year 1. With all trade in the second product: 10
  expect_equal(cut(make(two, trade), "c_other", 2022), 0.25)
  two$share <- c(0, 1, NA)
  expect_equal(cut(make(two, trade), "c_other", 2022), 0.5)
  two$share <- c(0.5, 0.2, NA)
  expect_error(make(two, trade), "do not add up")
})

test_that("a sector without trade figures uses the plain average", {
  out <- make(lines)
  expect_equal(cut(out, "c_other", 2022), 0.25)
  expect_equal(cut(out, "c_other", 2023), 0.5)
  expect_equal(cut(out, "c_textiles", 2022), 1)
  expect_equal(out$sectors$imports, c(100, 50, 20))
})

test_that("product codes find their sector, also without the first zero", {
  expect_equal(hs_to_gtap(clean_hs(c(4031000, 27090010, 27111300, 71023910, 71023100, 30049099))),
               c("mil", "oil", "p_c", "omf", "oxt", "bph"))
  expect_error(clean_hs("12"), "Not a product code")
})

test_that("a schedule with a missing rate or a repeated product is refused", {
  broken <- lines
  broken$y2[2] <- NA
  expect_error(make(broken), "74031100")
  expect_error(make(rbind(lines, lines[1, ])), "Listed twice")
})

test_that("the agreements' tables in the package are complete", {
  # The number of products that the UAE cuts to zero in equal steps
  in_steps <- list(india = c("zero by 2026" = 1089), turkiye = c("to zero in 5 years" = 298),
                   indonesia = c("to zero in 5 years" = 1474), vietnam = c("to zero in 5 years" = 577),
                   australia = c("to zero by year 3" = 309), korea = c("to zero by year 10" = 2385),
                   malaysia = c("to zero by 2030" = 476),
                   israel = c("to zero in 5 steps" = 814), newzealand = c("to zero in 3 steps" = 19),
                   chile = c("to zero in 3 steps" = 83), ukraine = c("to zero in 5 steps" = 1789),
                   georgia = c("to zero in 4 steps" = 317), cambodia = c("to zero in 5 steps" = 851),
                   costarica = c("to zero in 5 steps" = 276), mauritius = c("to zero in 5 steps" = 266),
                   azerbaijan = c("zero at entry into force" = 6200), eaeu = c("to zero in 8 steps" = 2036))
  years <- list(india = c(2022, 2031), turkiye = c(2024, 2032), indonesia = c(2024, 2033), vietnam = c(2026, 2035),
                australia = c(2026, 2029), korea = c(2026, 2035),
                malaysia = c(2026, 2032),
                israel = c(2023, 2027), newzealand = c(2026, 2027), chile = c(2026, 2027), ukraine = c(2026, 2030),
                eaeu = c(2027, 2033))
  for (partner in names(in_steps)) {
    file <- function(what) system.file(sprintf("extdata/uae_%s_%s", partner, what), package = "UAEopenCepa")
    products <- read.csv(gzfile(file("products.csv.gz")), colClasses = c(hs = "character"))
    rates <- as.matrix(products[grep("^(base|y[0-9]+)$", names(products))])
    expect_false(anyNA(rates))
    expect_true(all(rates >= 0 & rates <= if (partner == "korea") 900 else 250))
    expect_true(all(rates[, -1] <= rates[, -ncol(rates)] + 1e-9), info = partner)
    expect_false(anyDuplicated(products[c("importer", "hs")]) > 0)
    kind <- in_steps[[partner]]
    expect_equal(sum(products$importer == "uae" & products$treatment == names(kind)), kind[[1]])

    # The smallest agreements share one table of cuts, tested below
    if (!partner %in% names(years)) next
    cuts <- read.csv(file("cuts.csv"))
    expect_true(all(cuts$cut >= 0 & cuts$cut <= 1))
    expect_equal(range(cuts$year), years[[partner]])
  }
})

test_that("Türkiye's twelve-digit codes are read, also without the first zero", {
  expect_equal(clean_hs(c("30111000000", "711319000011")), c("030111000000", "711319000011"))
})

test_that("countries in one region are joined by the duty they pay", {
  flows <- function(imports, tariff) data.frame(gtap = c("a", "b"), sector = c("c_agri", "c_food"), imports = imports, tariff = tariff)
  schedule <- function(year, cut) data.frame(measure = "tariff", exporter = "x", importer = "y", commodity = "c_agri", year = year, cut = cut)
  out <- join_schedules(list(list(schedule = schedule(c(2024, 2026), c(0.5, 1)), flows = flows(c(100, 0), c(10, 0))),
                             list(schedule = schedule(2025, 1), flows = flows(c(100, 0), c(20, 0))),
                             list(schedule = NULL, flows = flows(c(100, 50), c(10, 0)))), "group", "uae")
  expect_equal(out$year, 2024:2026)
  expect_equal(out$cut, c(0.125, 0.625, 0.75))
  expect_true(all(out$exporter == "group" & out$commodity == "c_agri"))
})

test_that("the smallest agreements share one table of cuts for their region", {
  cuts <- read.csv(system.file("extdata/uae_othercepa_cuts.csv", package = "UAEopenCepa"))
  expect_setequal(c(cuts$exporter, cuts$importer), c("uae", "othercepa"))
  expect_true(all(cuts$cut >= 0 & cuts$cut <= 1))
  expect_equal(range(cuts$year), c(2024, 2035))
  for (pair in split(cuts, paste(cuts$exporter, cuts$commodity))) expect_false(is.unsorted(pair$cut))
})
