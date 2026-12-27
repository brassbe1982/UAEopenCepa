quiet <- function(...) NULL

test_that("the estimates find the elasticities that made the data", {
  skip_if_not_installed("fixest")
  set.seed(3)
  pairs <- expand.grid(exporter = sprintf("c%02d", 1:20), importer = sprintf("c%02d", 1:20), sector = c("food", "cars"),
                       stringsAsFactors = FALSE)
  pairs <- pairs[pairs$exporter != pairs$importer, ]
  pairs$duty <- runif(nrow(pairs), 0, 30)
  made <- c(food = 3, cars = 7)
  pairs$imports <- 1000 * (1 + pairs$duty / 100)^-made[pairs$sector] * exp(rnorm(nrow(pairs), sd = 0.1))
  found <- estimate_trade_response(pairs)
  expect_equal(found$elasticity, unname(made[found$sector]), tolerance = 0.05)
  expect_true(all(abs(found$elasticity - made[found$sector]) < 4 * found$se))
  expect_equal(found$observations, c(380, 380))
  expect_error(estimate_trade_response(pairs[names(pairs) != "duty"]), "duty")
})

test_that("sets of parameters spread as asked, and the first is the usual one", {
  set.seed(1)
  sets <- parameter_sets(40)
  expect_equal(dim(sets), c(40, length(RESPONSE_SPREAD)))
  expect_true(all(sets[1, ] == 0))
  expect_true(all(abs(colMeans(sets)) < 0.15))
  expect_error(parameter_sets(1), "at least 2")
  expect_error(parameter_sets(5, c(unknown = 1)), "The responses are")
  expect_error(parameter_sets(5, 0 * RESPONSE_SPREAD), "above 0")
})

test_that("the range of results holds the usual result", {
  economy <- example_dataset(years = 2025:2026)
  set.seed(2)
  sets <- parameter_sets(9)
  cuts <- tariff_schedule("boreal", "alba", start = 2026)
  solved <- solve_sets(economy, cuts, 2025:2026, sets, progress = quiet)
  range <- result_range(solved, "alba", 2026, draws = 2000)
  gdp <- range[range$measure == "gdp", ]
  expect_lt(gdp$low, gdp$high)
  usual <- run_model(economy, run_baseline(economy, 2025:2026, progress = quiet), cuts, "x", progress = quiet)$results
  usual <- usual$percent[usual$measure == "gdp" & usual$region == "alba" & usual$year == 2026]
  expect_equal(gdp$usual, usual, tolerance = 1e-6)
  expect_error(solve_sets(list(model = "GDyn"), cuts, 2025, sets), "GETAB-D")
  # Several cores give the same
  skip_on_cran()
  few <- parameter_sets(2)
  expect_equal(solve_sets(economy, cuts, 2025:2026, few, cores = 2, progress = quiet), solve_sets(economy, cuts, 2025:2026, few, progress = quiet))
})

test_that("forecasts are scored against the outcome", {
  countries <- c("a", "b", "c")
  start <- matrix(c(0, 10, 10, 10, 0, 10, 10, 10, 0), 3, dimnames = list(countries, countries))
  actual <- start
  actual["a", "b"] <- 20
  scores <- score_forecasts(list(Same = start, Perfect = actual), actual, start, repeats = 0)
  expect_equal(scores$error[2], 0)
  expect_gt(scores$error[1], 0)
})
