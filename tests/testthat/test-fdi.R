test_that("the starting investment covers every region and sector of the default mapping", {
  map <- read_mapping()
  sectors <- unique(map$sectors$sector)
  sets <- list(reg = unique(map$regions$region), acts = paste0("a_", sectors), comm = paste0("c_", sectors))
  fdi <- fdi_stocks(sets)
  expect_true(all(fdi >= 0))
  expect_equal(sum(diag(apply(fdi, 2:3, sum))), 0)
  # The official total for the UAE at the end of 2014 less what has no country,
  # in USD million. Cells below zero count as zero, which adds 0.2%.
  expect_equal(sum(fdi[, , "uae"]), (101350.9 - 10930.3), tolerance = 3e-3)
  expect_gt(sum(fdi[, "uae", "india"]), 0)
  expect_null(fdi_stocks(list(reg = c("x", "y"), acts = "a_1", comm = "c_1")))
})

test_that("investment closes part of the gap to its new level each year", {
  d <- example_fdi_dataset()
  s <- rbind(tariff_schedule("india", "uae", start = 2025), fdi_schedule("india", "uae", "c_food", 20, start = 2026))
  e <- fdi_effects(d, s, 2025:2027, fdi_link(tariff = 1, speed = 0.5))
  # 10 points of tariff on food, half of it in the first year, at 1% a point
  expect_equal(unname(e$y2025$tariff[, "india", "uae"]), c(0.05, 0.05))
  expect_equal(unname(e$y2026$tariff[, "india", "uae"]), c(0.075, 0.075))
  expect_equal(unname(e$y2026$measures[, "india", "uae"]), c(0.2, 0))
  expect_equal(sum(e$y2027$tariff[, "uae", "india"]), 0)
})

test_that("the causes add up, and the extra capital needs matching investment", {
  d <- example_fdi_dataset()
  capital <- function(x) matrix(x, 2, 2, dimnames = d$sets[c("acts", "reg")])
  level <- function(k) list(capital = capital(k), investment = c(uae = 200, india = 200))
  years <- paste0("y", 2025:2026)
  base <- setNames(list(level(500), level(550)), years)
  policy <- setNames(list(level(500), level(561)), years)
  s <- fdi_schedule("india", "uae", cut = 10, start = 2025)
  f <- fdi_results(d, base, policy, fdi_effects(d, s, 2025:2026, fdi_link()))
  food <- function(part, y) f[[y]][[part]]["a_food", "india", "uae"]
  expect_equal(food("baseline", "y2026"), 110)
  expect_equal(food("market", "y2026"), 2.2)
  expect_equal(food("measures", "y2026"), 11.22)
  extra <- extra_fdi(f)
  expect_equal(unname(extra["uae", ]), c(20, 22.44))
  target <- investment_targets(d, policy, extra)
  expect_equal(rownames(target), "uae")
  # The second year adds to the stock and replaces 4% of the first year's part
  expect_equal(unname(target["uae", ]), c(220, 200 + 22.44 - 0.96 * 20))
  expect_null(investment_targets(d, policy, 0 * extra))

  r <- fdi_rows(d, f)
  expect_equal(r$change[r$measure == "fdi_in" & r$region == "uae" & r$year == 2026], 2 * (2.2 + 11.22))
  # Capital earns 20% less 4% for wear, so 16% of 22.44 goes from the UAE to India
  income <- r$change[r$measure == "fdi_income" & r$year == 2026]
  expect_equal(income, c(-1, 1) * 0.16 * 22.44)
  expect_equal(nrow(fdi_detail(f, "uae")), 4)
})

test_that("wrong settings are refused", {
  expect_error(fdi_link(tariff = NA), "between 0 and 10")
  expect_error(fdi_link(new_capital = 2), "between 0 and 1")
  d <- example_fdi_dataset()
  d$fdi <- NULL
  expect_error(check_schedules(fdi_schedule("india", "uae", cut = 5, start = 2025), d, 2025:2026), "no figures")
})

test_that("reports show foreign investment, and say so when a run has none", {
  skip_without_report_packages()
  with <- report_content(list(A = example_fdi_run("A")), "uae", 2026)
  captions <- unlist(lapply(with, `[[`, "caption"))
  expect_true("FDI in the United Arab Emirates in 2026 from its partners, USD million" %in% captions)
  t <- Filter(function(b) isTRUE(grepl("^FDI in", b$caption)), with)[[1]]$data
  expect_equal(unlist(t[1, ], use.names = FALSE), c("india", "100", "+5", "+5.00%", "+2", "+3"))
  text <- unlist(lapply(with, `[[`, "text"))
  expect_match(text, "pays USD 3 million more income a year", all = FALSE)
  expect_true(FDI_MISSING %in% unlist(lapply(report_content(list(A = example_run("A")), "uae", 2026), `[[`, "text")))
})

test_that("pairs without investment data are named", {
  run <- example_fdi_run("A")
  expect_null(fdi_gaps(list(run)))
  run$schedules <- rbind(run$schedules, tariff_schedule("uae", "india", start = 2025))
  expect_match(fdi_gaps(list(run)), "from the United Arab Emirates in india", fixed = TRUE)
})

test_that("extra investment raises capital by the amount asked for", {
  dataset <- sample_dataset()
  years <- 2012:2014
  quiet <- function(...) NULL
  baseline <- run_baseline(dataset, years, progress = quiet)
  host <- "mena"
  extra <- matrix(c(500, 1000, 1000), 1, dimnames = list(host, paste0("y", years)))
  targets <- investment_targets(dataset, baseline$levels, extra)
  more <- simulate(dataset, years, NULL, baseline$productivity, c(2, 4), quiet, targets)$levels
  capital <- function(l) sum(l$y2014$capital[, host])
  # Capital at the start of 2014 holds what was added by the end of 2013
  expect_equal(capital(more) - capital(baseline$levels), 1000, tolerance = 0.03)
  expect_gt(more$y2014$gdp[host], baseline$levels$y2014$gdp[host])
})

test_that("every starting figure has a source, and gaps are not shown as zero", {
  skip_without_report_packages()
  p <- fdi_pairs()
  expect_true(all(p$basis %in% names(FDI_BASIS)))
  expect_true(all(is.na(p$stock[p$basis == "none"])))
  map <- read_mapping()
  sectors <- unique(map$sectors$sector)
  fdi <- fdi_stocks(list(reg = unique(map$regions$region), acts = paste0("a_", sectors), comm = paste0("c_", sectors)))
  total <- apply(fdi, 2:3, sum)[as.matrix(p[c("investor", "host")])]
  expect_equal(total, ifelse(is.na(p$stock), 0, p$stock), tolerance = 1e-3)
  run <- example_fdi_run("A")
  expect_null(fdi_basis(run, "uae", "host", "india"))
  run$fdi_basis <- p[c("host", "investor", "basis")]
  expect_equal(fdi_basis(run, "uae", "host", c("india", "israel")), unname(FDI_BASIS[c("official", "none")]))
  expect_true("Starting figure" %in% names(Filter(function(b) isTRUE(grepl("^FDI in", b$caption)),
                                                  report_content(list(A = run), "uae", 2026))[[1]]$data))
})

test_that("the range runs from no FDI effect to the highest published estimates", {
  d <- example_fdi_dataset()
  one <- function(gdp, capital) list(capital = matrix(capital, 2, 2, dimnames = d$sets[c("acts", "reg")]),
    gdp = c(uae = gdp, india = 100), consumption = c(100, 100), exports = c(100, 100), investment = c(uae = 200, india = 200))
  s <- tariff_schedule("india", "uae", start = 2025)
  base <- list(y2025 = one(100, 500))
  link <- fdi_link()
  without <- list(y2025 = one(101, 500))
  fdi <- fdi_results(d, base, without, fdi_effects(d, s, 2025, link))
  r <- fdi_range(d, base, without, list(y2025 = one(102, 500)), s, 2025, link, fdi)
  r <- r[r$measure == "gdp" & r$region == "uae", ]
  expect_equal(c(r$without, r$used), c(1, 2))
  # 0.7 x 48% x 90% against 0.6 x 40% x 80%
  expect_equal(r$upper, 1 + (0.7 * 0.48 * 0.9) / (0.6 * 0.4 * 0.8))
})
