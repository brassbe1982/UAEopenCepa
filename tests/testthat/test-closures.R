test_that("the choices have names, and the standard one stays out of a scenario's name", {
  expect_true(is_standard(closure_choice()))
  expect_error(closure_choice(labour = "none"), "Unknown choice for labour")
  run <- example_run()
  expect_equal(method_name(run), "GTAP-RD")
  run$closure <- closure_choice("savings", "uae")
  expect_equal(method_name(run), "GTAP-RD, own saving pays for investment, UAE workforce adjusts")
  expect_length(closure_sentences(closure_of(run)), 3)
})

test_that("a closure that cannot be used is refused", {
  data <- list(model = "GDyn", sets = list(reg = c("uae", "india")))
  expect_error(check_closure(closure_choice("savings"), data, list(paths = 1)), "Choose GTAP-RD")
  expect_error(check_closure(closure_choice(taxes = "revenue"), data, list()), "Run it again")
  expect_silent(check_closure(closure_choice(), data, list()))
  data$sets$reg <- "india"
  expect_error(check_closure(closure_choice(labour = "uae"), data, list(paths = 1)), "no region for the country under study")
})

test_that("reports name the rules, and only claim a fixed workforce where it holds", {
  skip_without_report_packages()
  runs <- list(A = example_run("A"), B = example_run("B", 20))
  runs$B$closure <- closure_choice(labour = "uae")
  expect_equal(series_names(runs), c("A [GTAP-RD]", "B [GTAP-RD, UAE workforce adjusts]"))
  expect_match(models_note(runs), "different rules")
  lines <- closure_lines(runs)
  expect_length(lines, 4)
  expect_match(lines[4], "^B. Labour: Wages in the UAE are fixed")
  expect_true(any(grepl("does not change in scenarios with a fixed number of workers.", model_limits(runs), fixed = TRUE)))
  expect_false(any(grepl("does not change", model_limits(runs["B"]))))
  expect_true(any(grepl("does not change.", model_limits(runs["A"]), fixed = TRUE)))
  text <- unlist(lapply(report_content(runs, "uae", 2026), `[[`, "text"))
  expect_true("What adjusts in the economy" %in% text)
})

test_that("each closure fixes what it says, and changes nothing without an agreement", {
  dataset <- sample_dataset()
  dataset$sets$reg
  years <- dataset$base_year + 1:2
  quiet <- function(...) NULL
  baseline <- run_baseline(dataset, years, progress = quiet)
  regions <- dataset$sets$reg
  cuts <- rbind(tariff_schedule(regions[1], regions[2], start = years[1]), tariff_schedule(regions[2], regions[1], start = years[1]))
  run <- function(closure, cuts) run_model(dataset, baseline, cuts, "Test", progress = quiet, closure = closure)$results
  figure <- function(r, measure, item = "") r[r$measure == measure & r$item == item & r$year == years[2], ]

  standard <- run(closure_choice(), cuts)
  choice <- closure_choice("savings", "unskilled", "revenue")
  nothing <- run(choice, transform(cuts, cut = 0))
  expect_lt(max(abs(nothing$change)), 1e-6)
  expect_equal(figure(nothing, "gdp")$baseline, figure(standard, "gdp")$baseline, tolerance = 1e-5)

  wages <- run(closure_choice(labour = "unskilled"), cuts)
  expect_lt(max(abs(figure(wages, "real_wage", "unsklab")$percent)), 1e-3)
  expect_gt(max(abs(figure(wages, "jobs_unskilled", dataset$sets$acts[1])$percent)), 1e-3)
  expect_gt(max(abs(figure(standard, "real_wage", "unsklab")$percent)), 1e-3)

  # With its own saving, a country's trade balance moves less
  saving <- run(closure_choice("savings"), cuts)
  parties <- function(r) { x <- figure(r, "trade_balance"); sum(abs(x$change[x$region %in% regions[1:2]])) }
  expect_lt(parties(saving), parties(standard))

  taxed <- run(closure_choice(taxes = "revenue"), cuts)
  prices <- function(r) { x <- figure(r, "consumer_prices"); sum(x$percent[x$region %in% regions[1:2]]) }
  expect_gt(prices(taxed), prices(standard))
})
