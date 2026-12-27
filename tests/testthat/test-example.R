# The invented economy runs everywhere, so these tests check GETAB-D without GTAP data

quiet <- function(...) NULL
figure <- function(run, measure, region = "alba", year = max(run$years)) {
  r <- run$results
  r$percent[r$measure == measure & r$region == region & r$year == year & r$item == "" & r$partner == ""]
}
both_ways <- function(year = 2026) {
  rbind(tariff_schedule("boreal", "alba", start = year), tariff_schedule("alba", "boreal", start = year))
}

test_that("the invented economy is complete and its accounts balance", {
  economy <- example_dataset()
  expect_s3_class(economy, "cepa_dataset")
  expect_equal(country_of(economy), c(alba = "Alba"))
  expect_lt(max(check_accounts(economy)), 1e-6)
  wrong <- economy
  wrong$files$getdata$save <- 1.01 * wrong$files$getdata$save
  expect_error(check_accounts(wrong), "do not balance")
  expect_output(print(economy), "3 regions, 4 sectors")
})

test_that("the baseline follows the growth asked for, and no change gives no effect", {
  economy <- example_dataset(years = 2025:2026)
  baseline <- run_baseline(economy, 2025:2026, progress = quiet)
  gdp <- vapply(baseline$levels, function(l) l$gdp[["boreal"]], 0)
  # 1% more people and 3.5% more output for each
  expect_equal(gdp[[2]] / gdp[[1]], 1.01 * 1.035, tolerance = 2e-3)
  nothing <- run_model(economy, baseline, transform(both_ways(), cut = 0), "Nothing", progress = quiet)
  expect_lt(max(abs(nothing$results$change)), 1e-6)
})

test_that("removing tariffs raises trade between the two, and all accounts still hold", {
  economy <- example_dataset(years = 2025:2026)
  baseline <- run_baseline(economy, 2025:2026, progress = quiet)
  run <- run_model(economy, baseline, both_ways(), "Free trade", progress = quiet)
  expect_equal(unname(figure(run, "gdp", year = 2025)), 0, tolerance = 1e-9)
  trade <- run$results[run$results$measure == "trade" & run$results$year == 2026 & run$results$item == "c_manuf", ]
  expect_gt(trade$percent[trade$region == "boreal" & trade$partner == "alba"], 1)
  expect_gt(trade$percent[trade$region == "alba" & trade$partner == "boreal"], 1)
  duty <- run$results[run$results$measure == "tariff_revenue" & run$results$region == "alba" & run$results$year == 2026, ]
  expect_lt(duty$change, 0)
  # Workers come, so output rises by more than output for each person
  expect_gt(figure(run, "migrant_workers"), 0)
  expect_gt(figure(run, "gdp"), figure(run, "gdp_per_person"))
  expect_error(run_model(economy, baseline, both_ways(), "x", closure = closure_choice(taxes = "revenue")), "its own rules")
})

test_that("each part of GETAB-D can be left out", {
  for (people in c(TRUE, FALSE)) for (state in c(TRUE, FALSE)) {
    economy <- example_dataset(people, state, years = 2025)
    expect_equal(modules_of(economy), c(people = people, state = state))
    baseline <- run_baseline(economy, 2025, progress = quiet)
    run <- run_model(economy, baseline, both_ways(2025), "Try", progress = quiet)
    expect_equal("migrant_workers" %in% run$results$measure, people)
    expect_equal(any(grepl("migrant workers", run_rules(run))), people)
    expect_gt(figure(run, "consumption"), 0)
  }
})

test_that("the run in the package is the one that its script makes", {
  kept <- example_result()
  economy <- example_dataset(years = 2025:2026)
  baseline <- run_baseline(economy, 2025:2026, progress = quiet)
  run <- run_model(economy, baseline, kept$schedules[kept$schedules$year <= 2026, ], "Try", progress = quiet)
  for (measure in c("gdp", "gdp_per_person", "exports", "consumption")) {
    expect_equal(figure(run, measure), figure(kept, measure, year = 2026), tolerance = 1e-5)
  }
  expect_output(print(kept), "Real GDP per person")
})

test_that("reports on the invented economy name its country, never the UAE", {
  skip_without_report_packages()
  run <- example_result()
  text <- paste(unlist(report_content(list(A = run), "alba", 2030)), collapse = " ")
  expect_match(text, "Alba")
  expect_no_match(text, "UAE([^o]|$)|Emirates")
  expect_no_match(paste(method_name(run), series_names(list(A = run))), "UAE")
})

test_that("runs from version 0.21.0 and earlier are still about the UAE", {
  old <- example_run()
  expect_equal(country_of(old), c(uae = "UAE"))
  old$closure <- c(investment = "returns", labour = "uae", taxes = "rates")
  expect_equal(closure_of(old)[["labour"]], "country")
  expect_match(method_name(old), "UAE workforce adjusts")
  expect_equal(closure_choice(labour = "uae"), closure_choice(labour = "country"))
  expect_match(closure_rules("Alba")$labour[["country"]], "Wages in Alba")
})
