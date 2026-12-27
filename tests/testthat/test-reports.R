text_of <- function(blocks) unlist(lapply(blocks, function(b) c(b$text, b$caption, unlist(b$data))))

test_that("the report's figures are those of the run", {
  skip_without_report_packages()
  blocks <- report_content(list(A = example_run("A")), "uae", 2026, "Hello\n\nthere")
  all <- text_of(blocks)
  expect_true(all(c("Hello", "there") %in% all))
  expect_match(all, "A: real GDP is 10.00% (USD 100 million) above the baseline", fixed = TRUE, all = FALSE)
  tables <- Filter(function(b) b$type == "table", blocks)
  economy <- Filter(function(b) grepl("Change from the baseline in 2026", b$caption), tables)[[1]]$data
  expect_equal(economy[economy$Measure == "Real GDP", "Change (USD million)"], "+100")
  expect_equal(economy[economy$Measure == "Imports", "Change (%)"], "0.00%")
  sources <- Filter(function(b) grepl("Saved runs", b$caption), tables)[[1]]$data
  expect_equal(sources$Dataset, "Invented data")
})

test_that("a fall and a very small change are described correctly", {
  skip_without_report_packages()
  all <- text_of(report_content(list(example_run("Down", -5), example_run("Same", 0)), "uae", 2026))
  expect_match(all, "Down: real GDP is 5.00% (USD 50 million) below the baseline", fixed = TRUE, all = FALSE)
  expect_match(all, "Same: real GDP is the same as the baseline", fixed = TRUE, all = FALSE)
})

test_that("a change in both directions takes one row", {
  run <- example_run()
  run$schedules <- rbind(tariff_schedule("uae", "india", start = 2025), tariff_schedule("india", "uae", start = 2025),
                         trade_cost_schedule("uae", "india", cut = 2, start = 2025))
  t <- scenario_table(run, FALSE)
  expect_equal(t$Trade, c("United Arab Emirates and india, both ways", "United Arab Emirates to india"))
})

test_that("a long list of changes goes at the end of the report", {
  skip_without_report_packages()
  captions <- function(n) {
    runs <- lapply(paste("Run", seq_len(n)), example_run)
    unlist(lapply(finish_report(report_content(runs, "uae", 2026), runs), `[[`, "caption"))
  }
  many <- captions(16)
  expect_gt(grep("Changes in each scenario", many), grep("Saved runs", many))
  expect_equal(captions(2)[1], "Table 1. Changes in each scenario")
})

test_that("a report has numbered chapters, tables and figures, and a source for each", {
  skip_without_report_packages()
  runs <- list(A = example_run("A"), B = example_run("B", 3))
  blocks <- finish_report(report_content(runs, "uae", 2026), runs)
  type <- vapply(blocks, `[[`, "", "type")
  heads <- vapply(blocks[type == "heading" & vapply(blocks, function(b) isTRUE(b$level == 1), NA)], `[[`, "", "text")
  expect_equal(heads[1:3], c("Executive summary", "1. Introduction", "2. Effect on the economy"))
  expect_match(heads, "^Annex A. ", all = FALSE)
  expect_equal(tail(heads, 1), "References")
  tables <- vapply(blocks[type == "table"], `[[`, "", "caption")
  expect_equal(sub("[.].*", "", tables), paste("Table", seq_along(tables)))
  figures <- vapply(blocks[type == "chart"], `[[`, "", "caption")
  expect_equal(sub("[.].*", "", figures), paste("Figure", seq_along(figures)))
  sourced <- type %in% c("table", "chart") & !vapply(blocks, function(b) isTRUE(grepl("Abbreviations", b$caption)), NA)
  expect_true(all(startsWith(vapply(blocks[sourced], `[[`, "", "note"), "Source: ")))
})

test_that("the cover names who the report is for, and slides leave out the long annexes", {
  skip_without_report_packages()
  file <- withr::local_tempfile(fileext = ".docx")
  write_report(list(A = example_run("A")), file, "uae", 2026, author = "Me", prepared_for = "The minister & team", marking = "Internal")
  words <- officer::docx_summary(officer::read_docx(file))$text
  expect_true(all(c("The minister & team", "Me", "Contents") %in% words))
  slides <- withr::local_tempfile(fileext = ".pptx")
  write_report(list(A = example_run("A")), slides, "uae", 2026)
  words <- officer::pptx_summary(officer::read_pptx(slides))$text
  expect_match(words, "Executive summary", all = FALSE)
  expect_no_match(paste(words, collapse = " "), "Abbreviations")
})

test_that("every file type is written, with the user's text escaped", {
  skip_without_report_packages()
  runs <- list(A = example_run("A"), B = example_run("B", -2))
  for (type in c("docx", "pptx", "xlsx")) {
    file <- withr::local_tempfile(fileext = paste0(".", type))
    write_report(runs, file, "uae", 2026)
    expect_gt(file.size(file), 5000)
  }
  html <- report_html(report_content(runs, "uae", 2026, "<script>x</script>"), list(title = "<b>", author = "", date = "", marking = "Internal <i>"))
  expect_false(grepl("<script>|<b>", html))
  skip_if(is.null(find_browser()), "No browser for PDF")
  if (Sys.info()[["effective_user"]] == "root") withr::local_envvar(CEPA_BROWSER_OPTIONS = "--no-sandbox")
  pdf <- withr::local_tempfile(fileext = ".pdf")
  write_report(runs, pdf, "uae", 2026)
  expect_equal(readChar(pdf, 4), "%PDF")
})

test_that("reports refuse mixed datasets, wrong years and wrong file types", {
  other <- example_run("B", dataset = "Other")
  expect_error(write_report(list(example_run(), other), "x.docx", "uae", 2026), "different datasets")
  expect_error(write_report(list(example_run()), "x.docx", "uae", 2040), "2040")
  expect_error(write_report(list(example_run()), "x.txt", "uae", 2026), "Unknown file type")
})

test_that("a very small effect gives its size, and products that do not change are left out", {
  skip_without_report_packages()
  run <- example_run("Tiny", 0.0006)
  run$results$baseline <- run$results$baseline * 1000
  run$results$change <- run$results$change * 1000
  all <- text_of(report_content(list(run), "uae", 2026))
  expect_match(all, "a change below 0.01% (USD 6 million)", fixed = TRUE, all = FALSE)
  expect_equal(nrow(product_table(example_run("None", 0), "uae", "india", 2026)), 0)
  expect_no_match(paste(text_of(report_content(list(example_run("None", 0)), "uae", 2026)), collapse = " "), "largest rise in exports")
})

test_that("long text continues on another slide", {
  short <- c("One.", "Two.")
  expect_identical(UAEopenCepa:::text_slides(short, 18), list(short))
  long <- rep(strrep("word ", 60), 20)
  slides <- UAEopenCepa:::text_slides(long, 12)
  expect_gt(length(slides), 1)
  expect_identical(unlist(slides, use.names = FALSE), long)
})
