test_that("results hold the change from the baseline", {
  r <- example_run()$results
  gdp <- r[r$measure == "gdp" & r$region == "uae" & r$year == 2026, ]
  expect_equal(c(gdp$baseline, gdp$policy, gdp$change, gdp$percent), c(1000, 1100, 100, 10))
  expect_true(all(is.na(r$percent[r$measure == "tariff_revenue"])))
  expect_equal(sum(r$measure == "trade" & r$year == 2025), 8)
})

test_that("runs are saved, loaded and never overwritten", {
  folder <- withr::local_tempdir()
  save_run(example_run("A"), folder)
  save_run(example_run("B"), folder)
  expect_error(save_run(example_run("A"), folder), "already saved")
  expect_named(load_runs(folder), c("A", "B"))
})

test_that("a saved run comes back with the same figures", {
  folder <- withr::local_tempdir()
  run <- example_run("Saved", 1 / 3)
  save_run(run, folder)
  expect_equal(load_runs(folder)$Saved$results, run$results, tolerance = 1e-7)
  x <- c(0, -1 / 3, 1e9 / 7, NA)
  expect_equal(short(x), x, tolerance = 1e-9)
})

test_that("trade between two regions outside the agreement is left out", {
  trade <- data.frame(measure = c("trade", "trade", "gdp"), region = c("a", "b", "b"), partner = c("b", "c", ""))
  expect_equal(nrow(trade_with(trade, "a")), 2)
})

test_that("small changes keep their size and sign", {
  expect_equal(format_percent(c(0.0022, -0.004, 0, 0.0004, 0.01, -12, NA)),
               c("+0.002%", "-0.004%", "0.00%", "0.00%", "+0.01%", "-12.00%", "n/a"))
})

test_that("the trade balance is exports minus imports, also for runs saved without it", {
  r <- example_run()$results
  balance <- r[r$measure == "trade_balance" & r$region == "uae" & r$year == 2026, ]
  expect_equal(c(balance$baseline, balance$policy, balance$change), c(100, 120, 20))
  expect_true(is.na(balance$percent))
  old <- with_change(with_balance(r[r$measure != "trade_balance", ]))
  expect_equal(old[old$measure == "trade_balance", "change"], r[r$measure == "trade_balance", "change"])
  expect_equal(format_effect("trade_balance", NA, 20), "USD +20 million")
  table <- economy_table(list(A = example_run("A"), B = example_run("B", 20)), "uae", 2026)
  expect_equal(unlist(table[table$Measure == "Trade balance", -1], use.names = FALSE), c("USD +20 million", "USD +40 million"))
})

test_that("jobs by skill are shown when the run has them", {
  run <- example_run()
  expect_false("Skilled jobs (%)" %in% names(sector_table(run, "uae", 2026)))
  jobs <- run$results[run$results$measure == "employment", ]
  for (skill in c("jobs_unskilled", "jobs_skilled")) {
    jobs$measure <- skill
    run$results <- rbind(run$results, jobs)
  }
  expect_equal(sector_table(run, "uae", 2026)[["Skilled jobs (%)"]], sector_table(run, "uae", 2026)[["Jobs (%)"]])
})

test_that("a shrinking baseline for assets abroad is explained", {
  run <- example_run()
  expect_equal(assets_note(list(run), "uae", 2026), "")
  run$results <- rbind(run$results, with_change(data.frame(
    measure = "assets_abroad", year = 2025:2026, region = "uae", item = "", partner = "", baseline = c(1000, 400), policy = c(1000, 390))))
  expect_match(assets_note(list(run), "uae", 2026), "fall from USD 1,000 million in 2025 to USD 400 million in 2026")
  expect_equal(assets_note(list(run), "uae", 2025), "")
})
