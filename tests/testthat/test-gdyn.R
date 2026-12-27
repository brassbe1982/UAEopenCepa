both_models <- function() {
  runs <- list(A = example_run("A"), B = example_run("B", 20))
  runs$B$model <- "GDyn"
  owned <- data.frame(measure = "foreign_owned", year = 2025:2026, region = "uae", item = "", partner = "", baseline = 100, policy = 103)
  runs$B$results <- rbind(runs$B$results, with_change(owned))
  runs
}

test_that("a report on both models names them and gives the limits of each", {
  skip_without_report_packages()
  runs <- both_models()
  blocks <- report_content(runs, "uae", 2026)
  text <- paste(unlist(blocks), collapse = " ")
  expect_match(text, "GTAP-RD and GDyn, computable general equilibrium models")
  expect_match(text, "GTAP-RD is solved in R")
  expect_match(text, "GDyn is solved in R")
  one <- paste(unlist(report_content(runs["A"], "uae", 2026)), collapse = " ")
  expect_false(grepl("GDyn", one))
  file <- withr::local_tempfile(fileext = ".xlsx")
  write_report(runs, file, "uae", 2026)
  expect_true(file.exists(file))
})

test_that("levels are not mixed between models", {
  # Runs that differ in the model only
  base <- agreement_levels(rbind(tariff_schedule("uae", "india", "c_food", start = 2025)),
                           list(sets = list(comm = c("c_food", "c_business"))), 2, 3, 21, phase_in = 2)
  runs <- lapply(1:4, function(k) {
    run <- example_run(paste0("T, S", k))
    run$schedules <- base[[k]]
    run
  })
  names(runs) <- paste0("T, S", 1:4)
  expect_length(level_sets(runs), 1)
  runs[[2]]$model <- "GDyn"
  expect_length(level_sets(runs), 0)
})

test_that("the solver reads variables in levels, equations that are also formulas, and joined sets", {
  file <- withr::local_tempfile(fileext = ".tab")
  writeLines(c(
    "File GDATA # data #;",
    "Set ONE (a,b);",
    "Set TWO (c);",
    "Set REG = ONE union TWO;",
    "Coefficient (all,r,REG) V(r) # value #;",
    "Read V from file GDATA header \"V\";",
    "Variable (all,r,REG) x(r);",
    "Update (all,r,REG) V(r) = x(r);",
    "Variable (levels)(all,r,REG) Q(r);",
    "Formula (initial)(all,r,REG) Q(r) = V(r);",
    "Equation E_Q (all,r,REG) p_Q(r) = 2 * x(r);",
    "Variable (levels) TOTAL;",
    "Formula&Equation E_TOTAL TOTAL = sum{r,REG, Q(r)};"), file)
  m <- tablo_load(tablo_read(file), list(gdata = list(V = c(1, 2, 3))))
  expect_equal(m$sets$reg, c("a", "b", "c"))
  s <- tablo_solve(m, var_index(m, "x"), list(at = var_index(m, "x"), value = c(10, 0, 20)), steps = c(2, 4, 6))
  expect_equal(as.vector(m$data$total), 1.1^2 + 2 + 3 * 1.2^2, tolerance = 1e-5)
  expect_equal(get_result(m, s, "p_total"), 100 * ((1.1^2 + 2 + 3 * 1.2^2) / 6 - 1), tolerance = 1e-5)
})

test_that("levels that move in logarithms stay above zero", {
  file <- withr::local_tempfile(fileext = ".tab")
  writeLines(c("File GDATA # data #;", "Coefficient V # value #;", "Read V from file GDATA header \"V\";",
               "Variable x;", "Variable y;", "Update V = y;", "Equation E_y y = 3 * x;"), file)
  statements <- tablo_read(file)
  solve <- function(value, steps) {
    m <- tablo_load(statements, list(gdata = list(V = 1)))
    s <- tablo_solve(m, var_index(m, "x"), list(at = var_index(m, "x"), value = value), steps = steps, positive = TRUE)
    c(m$data$v, get_result(m, s, "y"))
  }
  expect_equal(solve(-20, c(4, 8, 16)), c(0.8^3, 100 * (0.8^3 - 1)), tolerance = 1e-4)
  expect_gt(solve(-90, c(2, 4))[1], -0.01)
})

# ---- With GTAP's files ------------------------------------------------------------------

test_that("GDyn starts from the same economy as GTAP-RD, follows its baseline, and removes tariffs", {
  folders <- Sys.getenv(c("CEPA_GTAP10", "CEPA_GTAPRD", "CEPA_SSP", "CEPA_GDYN", "CEPA_GDYN_MODEL"))
  skip_if(!all(nzchar(folders)), "Set CEPA_GTAP10, CEPA_GTAPRD, CEPA_SSP, CEPA_GDYN and CEPA_GDYN_MODEL to test GDyn")
  # Seven regions and three sectors, so that the test takes about a minute
  mapping <- read_mapping()
  keep <- c("uae", "india", "saudi", "china", "eu27", "usa")
  mapping$regions$region[!mapping$regions$region %in% keep] <- "restworld"
  mapping$regions$label <- mapping$regions$region
  mapping$sectors$sector <- ifelse(mapping$sectors$sector == "oilgas", "oilgas",
                                   ifelse(paste0("c_", mapping$sectors$sector) %in% services_of(NULL), "services", "goods"))
  mapping$sectors$label <- mapping$sectors$sector
  quiet <- function(...) NULL
  rd <- build_dataset(folders[1], folders[2], folders[3], mapping = mapping, name = "Test", base_year = 2014, years = 2015:2016)
  rd_baseline <- run_baseline(rd, 2015:2016, progress = quiet)
  gdyn <- build_gdyn_dataset(rd, rd_baseline, folders[4], folders[5], mapping)
  expect_equal(gdyn$model, "GDyn")
  expect_equal(unname(as.vector(gdyn$tariff)), unname(as.vector(rd$tariff)), tolerance = 1e-6)

  first <- model_rules(gdyn)$start_levels(tablo_load(gdyn$statements, gdyn$files))
  same <- start_levels(tablo_load(rd$statements, rd$files))
  for (v in c("gdp", "exports", "imports", "consumption", "investment", "tariff_revenue", "trade")) {
    expect_equal(as.vector(first[[v]]), as.vector(same[[v]]), tolerance = 1e-5, label = v)
  }

  # The capital of each region is the same, but its division over activities follows
  # payments before tax in GDyn's data, and after tax in GTAP-RD's
  expect_equal(unname(colSums(first$capital)), unname(colSums(same$capital)), tolerance = 1e-6)
  expect_equal(as.vector(first$capital), as.vector(same$capital), tolerance = 0.01)

  baseline <- run_baseline(gdyn, 2015:2016, progress = quiet)
  gap <- function(v) max(abs(baseline$levels$y2016[[v]] / rd_baseline$levels$y2016[[v]] - 1))
  expect_lt(gap("gdp"), 0.001)
  expect_lt(gap("investment"), 0.03)
  expect_error(run_model(rd, baseline, tariff_schedule("uae", "india", start = 2015), "x"), "another model")

  run <- run_model(gdyn, baseline, tariff_schedule("uae", "india", start = 2016), "Cut", progress = quiet)
  expect_equal(run$model, "GDyn")
  r <- run$results
  expect_true(all(abs(r$percent[r$year == 2015]) < 1e-9, na.rm = TRUE))
  exports <- r[r$measure == "trade" & r$region == "uae" & r$partner == "india" & r$year == 2016 & r$item == "c_goods", ]
  expect_gt(exports$percent, 0)
  expect_true(all(c("foreign_owned", "assets_abroad") %in% r$measure))

  # Asking for the investment that a run already has must change nothing, and a
  # little more investment must raise the capital stock
  cut <- tariff_schedule("uae", "india", start = 2015)
  solved <- function(investment = NULL) {
    simulate(gdyn, 2015L, cut, baseline$productivity, c(2, 4), quiet, investment = investment)$levels$y2015
  }
  free <- solved()
  wanted <- function(size) matrix(size * free$investment[c("uae", "india")], 2, dimnames = list(c("uae", "india"), "y2015"))
  same <- solved(wanted(1))
  expect_equal(same$capital, free$capital, tolerance = 1e-6)
  more <- solved(wanted(1.01))
  expect_equal(more$investment[["uae"]], 1.01 * free$investment[["uae"]], tolerance = 2e-5)
  expect_gt(sum(more$capital[, "uae"]), sum(free$capital[, "uae"]))

  # The equations that are not used to solve the model hold as well
  m <- tablo_load(gdyn$statements, gdyn$files)
  at <- var_index(m, "tms")
  s <- model_rules(gdyn)$solve(m, gdyn, TRUE, NULL, list(at = c(at, var_index(m, "time")), value = c(rep(-1, length(at)), 1)), c(2, 4))
  expect_lt(abs(get_result(m, s, "walraslack")), 0.001)
  expect_lt(max(abs(get_result(m, s, "wtrustslack"))), 0.001)
})
