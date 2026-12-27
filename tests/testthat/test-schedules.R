sets <- list(comm = c("food", "cars"), reg = c("uae", "india", "row"))

test_that("cuts are phased in equal steps and then stay", {
  s <- tariff_schedule("india", "uae", cut = 0.8, start = 2025, phase_in = 4)
  expect_equal(s$cut, c(0.2, 0.4, 0.6, 0.8))
  reached <- function(y) cut_in_year(s, "tariff", y, sets)["food", "india", "uae"]
  expect_equal(c(reached(2024), reached(2026), reached(2028), reached(2040)), c(0, 0.4, 0.8, 0.8))
})

test_that("only the named direction and commodity are cut", {
  s <- tariff_schedule("india", "uae", "cars", start = 2025)
  cut <- cut_in_year(s, "tariff", 2025, sets)
  expect_equal(sum(cut), 1)
  expect_equal(cut["cars", "india", "uae"], 1)
})

test_that("a cut for one commodity overrides the cut for all, in every year", {
  s <- rbind(tariff_schedule("india", "uae", "food", cut = 0.1, start = 2025),
             tariff_schedule("india", "uae", cut = 1, start = 2026))
  cut <- cut_in_year(s, "tariff", 2030, sets)
  expect_equal(unname(cut[, "india", "uae"]), c(0.1, 1))
})

test_that("mistakes in a schedule are reported", {
  dataset <- list(sets = sets)
  good <- tariff_schedule("india", "uae", start = 2025)
  expect_silent(check_schedules(good, dataset, 2025:2030))
  expect_error(check_schedules(good, dataset, 2026:2030), "before the first")
  expect_error(check_schedules(rbind(good, good), dataset, 2025:2030), "Two cuts")
  expect_error(check_schedules(tariff_schedule("indai", "uae", start = 2025), dataset, 2025:2030), "Unknown exporter")
  expect_error(check_schedules(tariff_schedule("uae", "uae", start = 2025), dataset, 2025:2030), "two different regions")
  expect_error(tariff_schedule("india", "uae", cut = 90, start = 2025), "between 0 and 1")
})
