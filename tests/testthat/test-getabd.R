test_that("the figures on migrants and on public finances are read", {
  folder <- system.file("extdata/getabd", package = "UAEopenCepa")
  who <- utils::read.csv(file.path(folder, "uae_residents.csv"))
  region_of <- function(iso3) ifelse(iso3 == "IND", "india", "other")
  people <- read_people(folder, region_of, c("uae", "india", "other"), 0.6, c(uae = 9086, india = 1295000, other = 6e6))
  expect_equal(unname(colSums(people$wage_share)), c(1, 1))
  expect_equal(sum(people$sent), 29000)
  expect_equal(sum(people$persons), 9086 - 1085)
  expect_equal(people$persons[1], 0)
  expect_error(read_people(folder, function(iso3) NA, "uae", 0.6, c(uae = 9086)), "No region for")
  state <- read_state(folder)
  expect_equal(state$from_oil, 0.84, tolerance = 0.01)
  expect_equal(read_state(folder, from_oil = 0)$from_oil, 0)
})

# An invented run with the measures that only GETAB-D has
example_getabd_run <- function(name = "C") {
  run <- example_run(name, 5)
  run$model <- "GETAB-D"
  run$fdi <- data.frame(year = 2025:2026, sector = "all", investor = "india", host = "uae", baseline = 100, model = c(1, 4))
  own <- expand.grid(year = 2025:2026, measure = c("gdp_per_person", "nationals_income", "population", "migrant_workers"),
                     stringsAsFactors = FALSE)
  own <- data.frame(own, region = "uae", item = "", partner = "", baseline = 100, policy = 102)
  run$results <- rbind(run$results, with_change(own[names(run$results)[1:7]]))
  run$range <- data.frame(measure = "gdp", year = 2025:2026, region = "uae", weaker = 3, used = 5, stronger = 8)
  run
}

test_that("a report on three models names them, their rules and their limits", {
  skip_without_report_packages()
  runs <- list(A = example_run("A"), B = example_run("B", 20), C = example_getabd_run())
  runs$B$model <- "GDyn"
  expect_match(models_note(runs), "three models, GTAP-RD, GDyn and GETAB-D. All start", fixed = TRUE)
  text <- paste(unlist(report_content(runs, "uae", 2026)), collapse = " ")
  expect_match(text, "GTAP-RD, GDyn and GETAB-D, computable general equilibrium models")
  expect_match(text, "C. Labour: the number of migrant workers in the UAE rises", fixed = TRUE)
  expect_match(text, "GETAB-D is solved in R")
  expect_match(text, "in scenarios with a fixed number of workers.", fixed = TRUE)
  for (type in c("docx", "xlsx")) {
    file <- withr::local_tempfile(fileext = paste0(".", type))
    write_report(runs, file, "uae", 2026)
    expect_true(file.exists(file))
  }
})

test_that("a report on GETAB-D shows people, the range and FDI by country only", {
  skip_without_report_packages()
  run <- example_getabd_run()
  text <- paste(unlist(report_content(list(C = run), "uae", 2026)), collapse = " ")
  expect_match(text, "Real GDP per person is 2.00% above the baseline", fixed = TRUE)
  expect_match(text, "the change in real GDP is +3.00% and +8.00%", fixed = TRUE)
  expect_match(text, "FDI in the United Arab Emirates|FDI in United Arab Emirates")
  expect_false(grepl("Sectors of", text))
  expect_false(grepl("total employment does not change", text))
  expect_false(grepl("closes 40%", text))
  expect_null(responses_table(run, "india", 2026))
  expect_null(responses_table(example_run(), "uae", 2026))
})

# ---- With GTAP's files ------------------------------------------------------------------

# Puts rows of a mapping in one group
put_in_group <- function(table, code, rows, name) {
  table[rows, c(code, "label")] <- rep(c(tolower(gsub(" ", "", name)), name), each = sum(rows))
  table
}

# Three regions and three sectors, or oil and gas together with other goods
small_getabd <- function(oil_alone = TRUE) {
  folder <- Sys.getenv("CEPA_PLATFORM_MODEL")
  skip_if(!nzchar(folder) || !dir.exists(file.path(folder, "source")), "Set CEPA_PLATFORM_MODEL to platform/model to test GETAB-D")
  mapping <- read_mapping()
  mapping$regions <- put_in_group(mapping$regions, "region", !mapping$regions$gtap %in% c("are", "ind"), "Rest of the world")
  mapping$sectors <- put_in_group(mapping$sectors, "sector", mapping$sectors$gtap %in% GTAP_SERVICES, "Services")
  goods <- !mapping$sectors$gtap %in% c(GTAP_SERVICES, if (oil_alone) c("oil", "gas"))
  mapping$sectors <- put_in_group(mapping$sectors, "sector", goods, "Other goods")
  source <- load_source(file.path(folder, "source"))
  first <- readRDS(file.path(folder, "dataset.rds"))
  rd <- dataset_from_source(source, mapping, first[c("statements", "exogenous")], "Small", first$note)
  rd_baseline <- run_baseline(rd, 2015:2016, progress = quiet)
  gdyn <- gdyn_from_source(source, mapping, rd, rd_baseline, readRDS(file.path(folder, "gdyn", "dataset.rds"))$statements)
  list(rd = rd, rd_baseline = rd_baseline, gdyn = gdyn, data = build_getabd_dataset(rd, gdyn))
}
quiet <- function(...) NULL

test_that("GETAB-D starts from GTAP-RD's economy, follows its GDP, and lets workers move", {
  small <- small_getabd()
  data <- small$data
  first <- getabd_start_levels(tablo_load(data$statements, data$files))
  same <- start_levels(tablo_load(small$rd$statements, small$rd$files))
  for (v in names(same)) expect_equal(as.vector(first[[v]]), as.vector(same[[v]]), tolerance = if (v == "welfare") 0.1 else 1e-5, label = v)
  # What the data say about foreign ownership is in the model
  expect_equal(first$direct["india", "uae"], sum(small$rd$fdi[, "india", "uae"]), tolerance = 1e-6)

  # Without its parts, a dataset can get the same income from abroad
  from_abroad <- function(d) d$files$getdata$ntrf[["uae"]]
  plain <- build_getabd_dataset(small$rd, small$gdyn, people = NULL, state = NULL)
  wanted <- c(uae = from_abroad(data) - from_abroad(plain))
  equal <- build_getabd_dataset(small$rd, small$gdyn, people = NULL, state = NULL, receipts = wanted)
  expect_equal(from_abroad(equal), from_abroad(data))
  expect_error(build_getabd_dataset(small$rd, small$gdyn, receipts = c(nowhere = 1)), "nowhere")

  baseline <- run_baseline(data, 2015:2016, progress = quiet)
  gap <- function(v) max(abs(baseline$levels$y2016[[v]] / small$rd_baseline$levels$y2016[[v]] - 1))
  expect_lt(gap("gdp"), 0.002)
  expect_error(run_model(small$rd, baseline, tariff_schedule("uae", "india", start = 2015), "x"), "another model")
  expect_error(run_model(data, baseline, tariff_schedule("uae", "india", start = 2015), "x", closure = closure_choice(taxes = "revenue")),
               "its own rules")

  figure <- function(run, measure, region = "uae", year = 2016) {
    r <- run$results
    r$percent[r$measure == measure & r$region == region & r$year == year & r$item == ""]
  }
  both <- rbind(tariff_schedule("uae", "india", start = 2016), tariff_schedule("india", "uae", start = 2016))
  nothing <- run_model(data, baseline, transform(both, cut = 0), "Nothing", progress = quiet)
  expect_lt(max(abs(nothing$results$change)), 1e-6)

  baseline <- add_range(baseline, data, progress = quiet)
  solved <- 0
  run <- run_model(data, baseline, both, "Cut", progress = function(...) solved <<- solved + 1, range = TRUE)
  expect_equal(solved, 2 * solutions_needed(data, both, 2015:2016, fdi_link(), range = TRUE))
  expect_equal(run$model, "GETAB-D")
  expect_true(all(abs(run$results$percent[run$results$year == 2015]) < 1e-9, na.rm = TRUE))
  # Workers come, and output for each person rises by less than output
  expect_gt(figure(run, "migrant_workers"), 0)
  expect_gt(figure(run, "gdp"), figure(run, "gdp_per_person"))
  expect_length(figure(run, "migrant_workers", "india"), 0)
  expect_equal(run$range$used[run$range$measure == "gdp" & run$range$region == "uae" & run$range$year == 2016], figure(run, "gdp"))
  expect_false(anyNA(run$range))

  # The world's accounts hold in the data of the next year
  m <- tablo_load(data$statements, data$files)
  at <- GETABD_RULES$growth(m, data$growth, "y2015", TRUE)
  tablo_solve(m, getabd_closure(m, policy = TRUE), list(at = c(at$at, getabd_carried(m)), value = c(at$value, baseline$productivity$y2015)), steps = c(2, 4))
  expect_lt(max(getabd_accounts(m)), 1e-4)
})

test_that("investment measures raise FDI between the two countries in GETAB-D", {
  small <- small_getabd(oil_alone = FALSE)
  data <- small$data
  expect_match(paste(data$limits, collapse = " "), "does not follow oil income")
  baseline <- run_baseline(data, 2015:2016, progress = quiet)
  run <- run_model(data, baseline, fdi_schedule("india", "uae", cut = 21, start = 2015), "Investment", progress = quiet)
  rise <- run$fdi$model / run$fdi$baseline
  at <- function(investor, host) rise[run$fdi$investor == investor & run$fdi$host == host & run$fdi$year == 2016]
  expect_gt(at("india", "uae"), 0.001)
  # Holdings build up: far from the 21% of the long run after a year
  expect_lt(at("india", "uae"), 0.1)
  expect_lt(abs(at("uae", "india")), at("india", "uae") / 10)
  expect_null(run$link)
})
