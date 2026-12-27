level_dataset <- function() {
  sets <- list(reg = c("uae", "india"), comm = c("c_food", "c_business"), acts = c("a_food", "a_business"))
  list(name = "Invented data", sets = sets, labels = c(uae = "UAE"), fdi = array(1, c(2, 2, 2), list(sets$acts, sets$reg, sets$reg)))
}

both_ways <- function() rbind(tariff_schedule("uae", "india", "c_food", start = 2025),
                              tariff_schedule("india", "uae", "c_food", start = 2025))

# Invented runs in which each level has `up` percent more of everything
level_runs <- function(up = c(1, 2, 3, 4)) {
  schedules <- agreement_levels(both_ways(), level_dataset(), 2, 3, 21, phase_in = 2)
  runs <- lapply(1:4, function(k) {
    run <- example_run(paste0("Test, S", k), up[k])
    run$years <- 2024:2026
    run$schedules <- schedules[[k]]
    run$link <- fdi_link()
    r <- run$results[run$results$measure != "tariff_revenue", ]
    r$item[r$item == "food"] <- "c_food"
    r$item[r$item == "cars"] <- "c_business"
    before <- transform(r[r$year == 2025, ], year = 2024, policy = baseline)
    duty <- expand.grid(year = 2025:2026, region = c("uae", "india"), stringsAsFactors = FALSE)
    duty <- data.frame(measure = "tariff_revenue", duty, item = "", partner = "", baseline = 10, policy = 5)
    run$results <- with_change(rbind(before[1:7], r[1:7], duty[names(r)[1:7]]))
    run$fdi <- data.frame(year = 2025:2026, sector = "a_food", investor = "india", host = "uae",
                          baseline = 100, market = 1, tariff = 0, measures = if (k == 4) 21 else 0)
    run
  })
  setNames(runs, vapply(runs, `[[`, "", "name"))
}

test_that("each level keeps the one before and adds one kind of change", {
  l <- agreement_levels(both_ways(), level_dataset(), 2, 3, 21, phase_in = 2)
  expect_named(l, paste0("S", 1:4))
  for (k in 2:4) expect_equal(l[[k]][seq_len(nrow(l[[k - 1]])), ], l[[k - 1]])
  goods <- l$S2[l$S2$measure == "trade_cost", ]
  expect_equal(unique(goods$commodity), "c_food")
  services <- l$S3[l$S3$measure == "trade_cost" & l$S3$commodity == "c_business", ]
  expect_equal(services$cut, c(1.5, 3, 1.5, 3))
  expect_setequal(l$S4$measure, c("tariff", "trade_cost", "fdi"))
  expect_error(agreement_levels(l$S2, level_dataset(), 2, 3, 21), "only hold tariff cuts")
  expect_error(agreement_levels(both_ways(), level_dataset(), 0, 3, 21), "above 0")
})

test_that("the four levels are found by what they hold, not by their names", {
  runs <- level_runs()
  extra <- example_run("Other")
  sets <- level_sets(c(list(Other = extra), rev(runs)))
  expect_named(sets, "Test")
  expect_equal(vapply(sets$Test, `[[`, "", "name"), setNames(names(runs), paste0("S", 1:4)))
  expect_length(level_sets(runs[1:3]), 0)
  expect_length(level_sets(list()), 0)
  other <- runs
  other[[2]]$dataset <- "Other data"
  expect_length(level_sets(other), 0)
  # Lower trade costs for all products mix goods and services
  mixed <- runs
  mixed[[4]]$schedules <- rbind(mixed[[4]]$schedules, trade_cost_schedule("uae", "india", cut = 2, start = 2025))
  expect_length(level_sets(mixed), 0)
})

test_that("the table shows what each level adds", {
  set <- level_sets(level_runs(c(1, 1.5, 3, 4)))$Test
  t <- level_table(set, "uae", 2026)
  gdp <- t[t$Measure == "Real GDP", ]
  expect_equal(unname(unlist(gdp[-1])), c("+1.00%", "+1.50%", "+3.00%", "+4.00%", "+0.50", "+1.50", "+1.00"))
})

test_that("good runs pass the checks and faulty ones do not", {
  good <- level_checks(level_sets(level_runs())$Test, 2026)
  expect_true(all(good$Passed))
  expect_equal(nrow(good), 10)

  # Services that do not help, and a level that changes the years before the start
  bad <- level_runs(c(1, 2, 2, 4))
  early <- bad[[2]]$results$year == 2024
  bad[[2]]$results$policy[early] <- bad[[2]]$results$baseline[early] * 1.01
  bad[[2]]$results <- with_change(bad[[2]]$results)
  bad <- level_checks(level_sets(bad)$Test, 2026)
  expect_equal(bad$Passed, c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE))

  # Without FDI in the data, the fourth level has nothing to raise
  none <- lapply(level_runs(), function(run) {
    run$fdi <- run$fdi[0, ]
    run
  })
  none <- level_checks(level_sets(none)$Test, 2026)
  expect_equal(none$Passed, c(rep(TRUE, 8), FALSE))
  expect_match(none$Found[9], "no FDI between them")

  moved <- level_runs()
  moved[[3]]$results$baseline <- moved[[3]]$results$baseline * 1.001
  expect_false(level_checks(level_sets(moved)$Test, 2026)$Passed[1])
})

test_that("a report on the four levels has their table and checks", {
  skip_without_report_packages()
  blocks <- report_content(level_runs(), "uae", 2026)
  titles <- vapply(Filter(function(b) b$type == "heading", blocks), `[[`, "", "text")
  expect_true("Four levels of the agreement" %in% titles)
  expect_false("Four levels of the agreement" %in%
                 vapply(Filter(function(b) b$type == "heading", report_content(level_runs()[1], "uae", 2026)), `[[`, "", "text"))
})
