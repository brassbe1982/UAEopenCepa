quiet <- function(...) NULL

test_that("the model removes tariffs, leaves others alone, and does nothing without a policy", {
  dataset <- sample_dataset()
  baseline <- run_baseline(dataset, 2012:2013, progress = quiet)

  none <- run_model(dataset, baseline, tariff_schedule("mena", "southasia", cut = 0, start = 2012),
                    "None", progress = quiet)
  expect_lt(max(abs(none$results$percent), na.rm = TRUE), 1e-9)

  # The baseline must give the projected growth in GDP per person
  gdp <- vapply(baseline$levels, `[[`, numeric(length(dataset$sets$reg)), "gdp")
  growth <- 100 * (gdp[, 2] / gdp[, 1] - 1)
  g <- dataset$growth
  expected <- 100 * ((1 + g$population[, "y2013"] / 100) * (1 + g$gdp_per_person[, "y2013"] / 100) - 1)
  expect_lt(max(abs(growth - expected[names(growth)])), 0.02)

  cut <- run_model(dataset, baseline, tariff_schedule("southasia", "mena", start = 2012, phase_in = 2),
                   "Cut", progress = quiet)
  r <- cut$results
  exports <- r[r$measure == "trade" & r$region == "southasia" & r$partner == "mena" & r$year == 2013, ]
  protected <- dataset$tariff[exports$item, "southasia", "mena"] > 1
  expect_true(all(exports$percent[protected] > 0))
  revenue <- r[r$measure == "tariff_revenue" & r$year == 2013, ]
  expect_lt(revenue$change[revenue$region == "mena"], 0)
})

test_that("a full cut brings the tariff to zero in the last phase-in year", {
  dataset <- sample_dataset()
  m <- tablo_load(dataset$statements, dataset$files)
  s <- tariff_schedule("southasia", "mena", start = 2012, phase_in = 4)
  shocks <- policy_shocks(m, dataset, s, 2015)
  rate <- as.vector(dataset$tariff)[shocks$at - m$offset$tms]
  expect_equal((100 + rate) * (1 + shocks$value / 100), rep(100, length(rate)))
  expect_length(policy_shocks(m, dataset, s, 2011)$at, 0)
})

test_that("world investment equals world saving, although no equation asks for it", {
  dataset <- sample_dataset()
  m <- tablo_load(dataset$statements, dataset$files)
  s <- rbind(tariff_schedule("southasia", "mena", start = 2012), trade_cost_schedule("southasia", "mena", cut = 3, start = 2012))
  shocks <- policy_shocks(m, dataset, s, 2012)
  shocks$at <- c(shocks$at, var_index(m, "del_unity"))
  shocks$value <- c(shocks$value, 1)
  solution <- tablo_solve(m, model_closure(m, dataset$exogenous, TRUE), shocks, steps = c(2, 4))
  expect_gt(max(abs(get_result(m, solution, "walras_sup"))), 1e-4)
  expect_lt(abs(get_result(m, solution, "walraslack")), 1e-6)
})

test_that("a run that starts from a kept year gives the same results as a full run", {
  dataset <- sample_dataset()
  baseline <- run_baseline(dataset, 2012:2014, progress = quiet)
  s <- tariff_schedule("southasia", "mena", start = 2013)
  full <- simulate(dataset, 2012:2014, s, baseline$productivity, c(2, 4), quiet, keep = 2013)
  expect_equal(full$kept$year, 2013)
  rest <- simulate(dataset, 2012:2014, s, baseline$productivity, c(2, 4), quiet, resume = full$kept)
  expect_equal(rest$levels$y2012, full$levels$y2012)
  expect_equal(rest$levels$y2014, full$levels$y2014, tolerance = 1e-8)
  expect_equal(full$levels$y2012$gdp, baseline$levels$y2012$gdp)
})
