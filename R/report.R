# Reports are built in two steps. report_content() turns saved runs into a list
# of blocks (heading, text, bullets, table, chart). Each file type then draws the
# same blocks, so Word, PowerPoint and PDF always show the same figures.

# A heading of level 2 belongs to the level 1 before it. Only the chapters are
# numbered. `slides = FALSE` leaves a block out of PowerPoint.
heading <- function(text, level = 1, numbered = level == 1) {
  list(type = "heading", text = text, level = level, numbered = numbered)
}
text_block <- function(text) list(type = "text", text = text)
bullets <- function(text) list(type = "bullets", text = text)
table_block <- function(data, caption) list(type = "table", data = data, caption = caption)
chart_block <- function(plot, caption, height = 3.6) list(type = "chart", plot = plot, caption = caption, height = height)

#' Write a report about saved runs
#'
#' Every figure comes from the runs. An annex names the runs, who made
#' them and when, and the data and model behind them.
#' @param runs Named list of one to four runs that use the same dataset, from load_runs()
#' @param file Path to write. The ending sets the type: .docx, .pptx, .pdf or .xlsx.
#'   PDF needs Microsoft Edge or Google Chrome on this computer.
#' @param region Region code the report is about
#' @param year Year for the tables
#' @param title,author Shown on the cover
#' @param introduction Your own opening text. Leave a blank line between paragraphs.
#' @param marking Who may read the report, such as "Internal", shown on every page
#' @param prepared_for Who asked for the report, shown on the cover
#' @details The packages 'officer', 'flextable' and 'ggplot2' are needed for .docx and .pptx,
#'   'htmltools', 'processx' and 'ggplot2' for .pdf, and 'writexl' for .xlsx.
#' @return The path of the file, invisibly
#' @export
#' @examplesIf all(vapply(c("officer", "flextable", "ggplot2"), requireNamespace, NA, quietly = TRUE))
#' \donttest{
#' file <- tempfile(fileext = ".docx")
#' write_report(list(example_result()), file, "alba", 2030, title = "Free trade with Boreal")
#' }
write_report <- function(runs, file, region, year, title = "Impact of the agreement",
                         author = "", introduction = "", marking = "", prepared_for = "") {
  if (!length(runs) || length(runs) > 4) stop("Choose one to four scenarios")
  if (mixed_data(runs)) {
    stop("These scenarios use different datasets, so they cannot be in one report")
  }
  if (!year %in% Reduce(intersect, lapply(runs, `[[`, "years"))) stop("Not every scenario covers ", year)
  names(runs) <- vapply(runs, `[[`, "", "name")
  # With two models in one report, each scenario's name says which one it used
  names(runs) <- series_names(runs)
  runs <- Map(function(run, name) { run$name <- name; run }, runs, names(runs))
  if (!nzchar(trimws(title))) title <- "Impact of the agreement"
  write <- switch(tolower(tools::file_ext(file)), docx = write_word, pptx = write_slides,
                  pdf = write_pdf, xlsx = write_workbook, stop("Unknown file type: ", file))
  needed <- switch(tolower(tools::file_ext(file)), docx = , pptx = c("officer", "flextable", "ggplot2", "htmltools"),
                   pdf = c("ggplot2", "htmltools", "processx"), xlsx = "writexl")
  for (p in needed) need_package(p, "This type of report")
  about <- list(title = title, subtitle = sprintf("Economic impact assessment, %s, %s", display(runs[[1]], region), year),
                author = author, date = format(Sys.Date(), "%d %B %Y"), marking = trimws(paste0(marking, "")),
                details = cover_details(runs, author, prepared_for))
  write(if (identical(write, write_workbook)) runs else finish_report(report_content(runs, region, year, introduction), runs),
        about, file)
  invisible(file)
}

# The table on the cover
cover_details <- function(runs, author, prepared_for) {
  values <- c("Prepared for" = trimws(paste0(prepared_for, "")), "Prepared by" = trimws(paste0(author, "")),
              Date = format(Sys.Date(), "%d %B %Y"), Scenarios = paste(names(runs), collapse = "; "),
              Model = and_list(unique(vapply(runs, method_name, ""))), Data = runs[[1]]$dataset,
              "Run codes" = paste(vapply(runs, run_reference, ""), collapse = ", "),
              "Version" = as.character(utils::packageVersion("UAEopenCepa")))
  values <- values[nzchar(values)]
  data.frame(Item = names(values), Value = unname(values))
}

# Numbers the chapters, annexes, tables and figures, and gives every table and
# figure its source
finish_report <- function(blocks, runs) {
  count <- c(chapter = 0, annex = 0, table = 0, chart = 0)
  add <- function(what) {
    count[[what]] <<- count[[what]] + 1
    count[[what]]
  }
  lapply(blocks, function(b) {
    if (b$type == "heading" && isTRUE(b$annex)) {
      b$text <- paste0("Annex ", LETTERS[add("annex")], ". ", b$text)
    } else if (b$type == "heading" && b$numbered) {
      b$text <- paste0(add("chapter"), ". ", b$text)
    } else if (b$type %in% c("table", "chart")) {
      b$caption <- paste0(if (b$type == "table") "Table " else "Figure ", add(b$type), ". ", b$caption)
      if (is.null(b$note)) b$note <- source_note(runs)
    }
    b
  })
}

annex <- function(text) c(heading(text), annex = TRUE)
not_on_slides <- function(block) c(block, slides = FALSE)

source_note <- function(runs) {
  sprintf("Source: %s results on %s data. Run code%s: %s.", and_list(unique(vapply(runs, model_name, ""))),
          sub(",.*", "", runs[[1]]$dataset), if (length(runs) > 1) "s" else "",
          paste(vapply(runs, run_reference, ""), collapse = ", "))
}

# Blocks about one run name that run as their source
about_run <- function(blocks, run) lapply(blocks, function(b) {
  if (b$type %in% c("table", "chart") && is.null(b$note)) b$note <- source_note(list(run))
  b
})

# ---- Content ---------------------------------------------------------------------

report_content <- function(runs, region, year, introduction = "") {
  first <- runs[[1]]
  place <- display(first, region)
  the_place <- with_the(place)
  rows <- function(run, measure) {
    r <- run$results
    r[r$year == year & r$measure == measure, ]
  }
  value <- function(run, measure, column = "percent") rows(run, measure)[[column]][rows(run, measure)$region == region]
  multiple <- length(runs) > 1
  models <- unique(vapply(runs, model_name, ""))

  # A sentence such as: real GDP is 0.40% (USD 3,382 million) above the baseline
  effect <- function(run, measure) {
    p <- value(run, measure)
    unit <- measure_info(measure)$unit
    size <- if (unit == "Index") "" else sprintf(" (%s %s)", sub(" .*", "", unit),
                                                 paste(format_amount(abs(value(run, measure, "change")), unit), "million"))
    if (is.na(p)) return("not available")
    if (abs(p) < 0.0095) {
      if (unit == "Index" || abs(value(run, measure, "change")) < 0.5) return("the same as the baseline")
      return(paste0("almost the same as the baseline, with a change below 0.01%", size))
    }
    sprintf("%.2f%%%s %s the baseline", abs(p), size, if (p > 0) "above" else "below")
  }
  # A long list of changes goes in an annex, so that the results come first
  changes <- do.call(rbind, lapply(runs, scenario_table, multiple = multiple))
  long <- nrow(changes) > 15
  changes_table <- table_block(changes, "Changes in each scenario")
  changes_table$note <- "Source: settings of the scenarios. The size of a tariff cut is a share of the starting tariff."
  own_words <- trimws(strsplit(introduction, "\n[[:space:]]*\n")[[1]])

  findings <- unlist(lapply(runs, function(run) c(
    sprintf("%s: real GDP is %s, and household consumption is %s.", run$name, effect(run, "gdp"), effect(run, "consumption")),
    sprintf("%sxports are %s, and imports are %s.", if (multiple) paste0(run$name, ": e") else "E",
            effect(run, "exports"), effect(run, "imports")),
    if (length(value(run, "nationals_income"))) sprintf(
      "%seal GDP per person is %s, and the real income of nationals is %s.", if (multiple) paste0(run$name, ": r") else "R",
      effect(run, "gdp_per_person"), effect(run, "nationals_income")),
    responses_sentence(run, region, year, if (multiple) paste0(run$name, ": ") else ""),
    if (!multiple) c(sector_sentence(run, region, year), partner_sentence(run, region, year), range_sentence(run, region, year)))))
  blocks <- c(
    list(
      heading("Executive summary", numbered = FALSE),
      text_block(sprintf("This report assesses the effect of %s on %s in %d, compared with a baseline without %s.",
                         if (multiple) paste(length(runs), "scenarios") else "one scenario", the_place, year,
                         if (multiple) "them" else "it")),
      bullets(findings),
      text_block(paste("The figures show the difference that the scenario makes. They are not a forecast.",
                       "They depend on the data and the assumptions that the report describes under Method and limits.")),
      heading("Introduction")),
    lapply(own_words[nzchar(own_words)], text_block),
    list(
      text_block(sprintf(paste("These results compare %s in %d with a baseline without the agreement. The first",
                               "year of the model is %d. All values are in USD at %d prices, except tariff revenue."),
                         the_place, year, min(first$years), first$base_year)),
      if (length(about_scenarios(runs))) bullets(about_scenarios(runs)),
      if (long) not_on_slides(text_block("An annex lists all the changes in each scenario.")) else changes_table,
      heading("Effect on the economy"),
      table_block(economy_table(runs, region, year),
                  sprintf("Change from the baseline in %d, %s", year, place)),
      text_block(paste(measures_note(runs), assets_note(runs, region, year))),
      chart_block(path_plot(runs, region), sprintf("Real GDP of %s, change from the baseline", the_place)),
      if (NROW(steps <- steps_table(runs, region, year))) table_block(
        steps, sprintf("Change from the baseline over time, %s", place))),
    unlist(lapply(unname(runs), function(run) {
      d <- responses_table(run, region, year)
      if (!is.null(d)) about_run(list(text_block(RESPONSES_NOTE), table_block(
        d, sprintf("Change from the baseline in %d with weaker and stronger responses, %s%s", year, place,
                   if (multiple) paste0(", ", run$name) else ""))), run)
    }), recursive = FALSE))

  for (set in level_sets(runs)) blocks <- c(blocks, level_blocks(set, region, year, the_place))

  # With several scenarios, each has its own section in a chapter
  chapter <- function(title, runs, make) {
    parts <- lapply(runs, function(run) {
      made <- Filter(Negate(is.null), make(run))
      if (length(made)) c(if (multiple) list(heading(run$name, 2)), about_run(made, run))
    })
    parts <- do.call(c, unname(parts))
    if (length(parts)) c(list(heading(title)), parts)
  }
  blocks <- c(blocks, chapter("Effect on sectors", runs, function(run) {
    d <- sector_rows(run, region, year)
    says <- sector_sentence(run, region, year)
    list(
      text_block(if (length(says)) says else "Output barely changes in any sector."),
      chart_block(sector_plot(d), sprintf("Output by sector in %d, %s, change from the baseline", year, place), 4),
      not_on_slides(table_block(sector_table(run, region, year), sprintf("Output and jobs by sector in %d, %s", year, place))))
  }))
  inside <- Filter(function(run) region %in% agreement_regions(run), runs)
  blocks <- c(blocks, chapter("Trade with the partners", inside, function(run) {
    partners <- setdiff(agreement_regions(run), region)
    if (!length(partners)) return(NULL)
    products <- product_table(run, region, partners, year)
    list(
      table_block(partner_table(run, region, partners, year),
                  sprintf("Trade of %s with its partners in %d, change from the baseline", the_place, year)),
      if (nrow(products)) table_block(
        products, sprintf("Products with the largest rise in exports from %s to %s in %d", the_place,
                          if (length(partners) == 1) display(run, partners) else "all partners", year)))
  }))
  blocks <- c(blocks, chapter("Foreign direct investment", Filter(function(run) !is.null(run$fdi), inside),
                              function(run) fdi_blocks(run, region, year, the_place)))
  everyone <- setdiff(unique(unlist(lapply(runs, agreement_regions))), region)
  if (length(everyone)) blocks <- c(blocks, list(
    heading("Effect on the partners"),
    table_block(partner_gdp_table(runs, everyone, year), sprintf("Real GDP in %d, change from the baseline (%%)", year))))

  limits <- unique(unlist(lapply(runs, `[[`, "limits")))
  blocks <- c(blocks, list(
    heading("Method and limits"),
    text_block(sprintf(paste(
      "The results come from %s, %s of world trade that %s year by year.",
      "The baseline follows projections of population and GDP. Each scenario repeats the baseline with its changes.",
      "The difference between the two is the effect of the scenario. It is not a forecast."),
      and_list(models),
      if (length(models) > 1) "computable general equilibrium models" else "a computable general equilibrium model",
      if (length(models) > 1) "move" else "moves")),
    if (length(unique(vapply(runs, method_name, ""))) > 1) text_block(models_note(runs)),
    heading("What adjusts in the economy", 2),
    bullets(closure_lines(runs)),
    heading("Data and model", 2),
    bullets(unique(c(first$note, limits, model_limits(runs)))),
    heading("Foreign direct investment", 2),
    bullets(fdi_notes(runs)),
    annex("Saved runs behind this report"),
    not_on_slides(text_block("Every figure comes from these saved runs. The code identifies a run.")),
    c(table_block(source_table(runs), "Saved runs"), list(note = "Source: the saved runs.")),
    not_on_slides(text_block(paste0("Report made with version ", utils::packageVersion("UAEopenCepa"), " of UAEopenCepa."))),
    if (long) not_on_slides(annex("Details of the scenarios")),
    if (long) not_on_slides(changes_table)), lapply(back_matter(runs), not_on_slides))
  blocks <- Filter(Negate(is.null), blocks)
  c(blocks, lapply(abbreviation_blocks(blocks), not_on_slides), lapply(reference_blocks(runs), not_on_slides))
}

# The largest rise and fall in output, in one or two sentences
sector_sentence <- function(run, region, year) {
  d <- sector_rows(run, region, year)
  top <- d[order(-d$percent), ]
  best <- top[1, ]
  worst <- top[nrow(top), ]
  named <- function(x) sprintf("%s (%s)", x$name, format_percent(x$percent))
  says <- c(if (isTRUE(best$percent >= 0.005)) sprintf("The largest rise in output is in %s.", named(best)),
            if (isTRUE(worst$percent <= -0.005)) sprintf("The largest fall is in %s.", named(worst)))
  if (length(says)) paste(says, collapse = " ")
}

partner_sentence <- function(run, region, year) {
  partners <- setdiff(agreement_regions(run), region)
  if (!region %in% agreement_regions(run) || !length(partners)) return(NULL)
  d <- trade_between(run, year)
  total <- function(from, to) sum(d$change[d$region %in% from & d$partner %in% to])
  sprintf("Exports to %s change by USD %s million, and imports from %s by USD %s million.",
          if (length(partners) == 1) with_the(display(run, partners)) else "the partners", format_change(total(region, partners)),
          if (length(partners) == 1) "there" else "them", format_change(total(partners, region)))
}

#' Tables of one run's results
#'
#' `results_table()` has every result with readable names. `sector_table()` shows output
#' and jobs by sector. `responses_table()` shows a GETAB-D run solved with weaker and stronger
#' responses, or `NULL` for a run without them. `level_table()` shows what each of the four
#' levels of an agreement adds.
#' @param run Result of run_model()
#' @param region Region code
#' @param year One year
#' @return A data frame
#' @name result-tables
#' @export
#' @examples
#' run <- example_result()
#' head(results_table(run))
#' sector_table(run, "alba", 2030)
responses_table <- function(run, region, year) {
  d <- run$range
  d <- d[d$region == region & d$year == year, ]
  if (!NROW(d)) return(NULL)
  data.frame(Measure = measure_info(d$measure)$label, `Weaker responses` = format_percent(d$weaker),
             `This scenario` = format_percent(d$used), `Stronger responses` = format_percent(d$stronger), check.names = FALSE)
}

#' @rdname platform-helpers
#' @export
RESPONSES_NOTE <- paste(
  "Investors, trade and migrant workers respond to prices, wages and returns in GETAB-D. These responses are uncertain. The scenario was solved",
  "again with all of them weaker and all of them stronger: the trade and investment settings by one standard error, and migrants at the ends",
  "of what a published study allows. A result can lie outside these two columns, because other doubts are not in them.")

responses_sentence <- function(run, region, year, start = "") {
  t <- responses_table(run, region, year)
  if (is.null(t)) return(NULL)
  gdp <- t[t$Measure == measure_info("gdp")$label, ]
  sprintf("%s%sith weaker and stronger responses in the model, the change in real GDP is %s and %s.", start,
          if (nzchar(start)) "w" else "W", gdp[[2]], gdp[[4]])
}

range_sentence <- function(run, region, year) {
  t <- range_table(run, region, year)
  if (is.null(t)) return(NULL)
  gdp <- t[t$Measure == measure_info("gdp")$label, ]
  start <- "With other published assumptions about foreign direct investment (FDI), the change in real GDP"
  if (gdp[[2]] == gdp[[4]]) return(sprintf("%s stays at %s.", start, gdp[[2]]))
  sprintf("%s runs from %s to %s.", start, gdp[[2]], gdp[[4]])
}

sector_rows <- function(run, region, year, measure = "output") {
  r <- run$results
  d <- r[r$year == year & r$measure == measure & r$region == region, ]
  d$name <- display(run, d$item)
  d
}

#' @rdname result-tables
#' @export
sector_table <- function(run, region, year) {
  d <- sector_rows(run, region, year)
  d <- d[order(-d$percent), ]
  percent <- function(measure) {
    jobs <- sector_rows(run, region, year, measure)
    format_percent(jobs$percent[match(d$item, jobs$item)])
  }
  out <- data.frame(Sector = d$name, `Share of output (%)` = sprintf("%.1f%%", 100 * d$baseline / sum(d$baseline)),
                    `Output (%)` = format_percent(d$percent), `Jobs (%)` = percent("employment"), check.names = FALSE)
  # Runs from before version 0.18.0 do not split jobs by skill
  if ("jobs_skilled" %in% run$results$measure) {
    out[["Unskilled jobs (%)"]] <- percent("jobs_unskilled")
    out[["Skilled jobs (%)"]] <- percent("jobs_skilled")
  }
  out
}

# The path of the main measures, every five years up to the chosen year
steps_table <- function(runs, region, year) {
  years <- Reduce(intersect, lapply(runs, `[[`, "years"))
  years <- sort(unique(c(years[years %% 5 == 0 & years < year], year)))
  if (length(years) < 2) return(NULL)
  rows <- lapply(runs, function(run) {
    r <- run$results
    measures <- intersect(c("gdp", "consumption", "exports", "imports", "investment"), r$measure)
    if (length(runs) > 1) measures <- "gdp"
    values <- lapply(years, function(y) {
      x <- r[r$year == y & r$region == region & r$partner == "" & r$item == "", ]
      format_percent(x$percent[match(measures, x$measure)])
    })
    names(values) <- years
    data.frame(Measure = if (length(runs) > 1) paste0(run$name, ": real GDP") else measure_info(measures)$label,
               values, check.names = FALSE)
  })
  out <- do.call(rbind, unname(rows))
  # Years before the agreement starts say nothing
  changed <- vapply(out[-1], function(x) any(!x %in% c("0.00%", "n/a")), NA)
  if (sum(changed) < 2) return(NULL)
  out[c(TRUE, changed)]
}

# What the regions and sectors of the model contain
back_matter <- function(runs) {
  run <- runs[[1]]
  map <- read_mapping()
  codes <- mapping_of(run)
  map$regions$region <- unname(codes$regions[map$regions$gtap])
  map$sectors$sector <- unname(codes$sectors[map$sectors$gtap])
  sectors <- run_items(run, "output")
  regions <- unique(unlist(lapply(runs, agreement_regions)))
  contents <- function(table, key, ids, first, second) {
    parts <- split(table$name, table[[key]])[ids]
    out <- data.frame(display(run, ids), vapply(parts, paste, "", collapse = ", "), row.names = NULL)
    names(out) <- c(first, second)
    out
  }
  note <- "Source: the grouping of the GTAP database in UAEopenCepa."
  if (!length(sectors) || !all(sub("^a_", "", sectors) %in% map$sectors$sector) || !all(regions %in% map$regions$region)) return(NULL)
  labels <- contents(map$sectors, "sector", sub("^a_", "", sectors), "Sector", "GTAP sectors in it")
  labels$Sector <- display(run, sectors)
  many <- regions[regions %in% names(which(table(map$regions$region) > 1))]
  Filter(Negate(is.null), list(
    annex("Sectors and groups of countries"),
    c(table_block(labels, "What each sector contains"), list(note = note)),
    if (length(many)) c(table_block(contents(map$regions, "region", many, "Group", "Countries in it"),
                                    "What each group of countries contains"), list(note = note))))
}

run_items <- function(run, measure) unique(run$results$item[run$results$measure == measure])

ABBREVIATIONS <- c(
  CEPA = "Comprehensive Economic Partnership Agreement", FDI = "Foreign direct investment", GDP = "Gross domestic product",
  "GETAB-D" = "Global Economy, Trade, Assets and Bilateral-investment Dynamic model",
  GDyn = "Dynamic GTAP model", GEMPACK = "General Equilibrium Modelling Package", GTAP = "Global Trade Analysis Project",
  "GTAP-RD" = "GTAP recursive dynamic model", IMF = "International Monetary Fund",
  OECD = "Organisation for Economic Co-operation and Development", SSP2 = "Shared Socioeconomic Pathway 2",
  UAE = "United Arab Emirates", UN = "United Nations", USD = "United States dollar")

# Only those that the report uses
abbreviation_blocks <- function(blocks) {
  text <- paste(unlist(lapply(blocks, function(b) c(b$text, b$caption, b$note, unlist(b$data)))), collapse = " ")
  used <- vapply(names(ABBREVIATIONS), function(a) grepl(paste0("(^|[^[:alnum:]-])", a, "($|[^[:alnum:]-])"), text), NA)
  list(annex("Abbreviations"),
       c(table_block(data.frame(Abbreviation = names(ABBREVIATIONS)[used], Meaning = unname(ABBREVIATIONS)[used]), "Abbreviations"),
         list(note = "")))
}

FDI_REFERENCES <- c(
  "Bosworth, B., & Collins, S. (1999). Capital Flows to Developing Economies: Implications for Saving and Investment. Brookings Papers on Economic Activity, 1999(1).",
  "Nicoletti, G., Golub, S., Hajkova, D., Mirza, D., & Yoo, K.-Y. (2003). The Influence of Policies on Trade and Foreign Direct Investment. OECD Economic Studies, 36.")
FDI_DATA_REFERENCES <- c(
  "Federal Competitiveness and Statistics Centre. UAE.Stat: Foreign Direct Investment by Country by Economic Activity, 2007 to 2016.",
  "International Monetary Fund. Direct Investment Positions by Counterpart Economy, 2019 and 2021.")

reference_blocks <- function(runs) {
  linked <- any(vapply(runs, function(run) !is.null(run$link), NA))
  official <- any(vapply(runs, function(run) !is.null(run$fdi_basis), NA))
  first <- runs[[1]]
  model <- if ("GTAP-RD" %in% vapply(runs, model_name, "")) paste(
    "Aguiar, A., Corong, E., & van der Mensbrugghe, D. (2019). The GTAP Recursive Dynamic (GTAP-RD) Model: Version 1.0.",
    "Center for Global Trade Analysis, Purdue University.")
  data <- if (is.null(first$citation)) paste0(first$dataset, ".") else citations(runs)
  list(heading("References", numbered = FALSE),
       bullets(sort(c(sub("^Data: ", "", data), model, if (linked) FDI_REFERENCES, if (official) FDI_DATA_REFERENCES))))
}

# What each level of an agreement adds, and the checks on the four runs
level_blocks <- function(set, region, year, the_place) {
  checks <- level_checks(set, year)
  bad <- sum(!checks$Passed)
  checks$Passed <- ifelse(checks$Passed, "Yes", "No")
  list(
    heading("Four levels of the agreement"),
    text_block(paste("S1 holds the tariff cuts only. S2 adds lower barriers to trade in goods, S3 adds lower barriers to trade",
                     "in services, and S4 adds more investment. The sizes in S2 to S4 are assumptions.")),
    table_block(level_table(set, region, year),
                sprintf("Change from the baseline in %d, %s, and percentage points added by each level", year, the_place)),
    text_block(if (bad) sprintf("%d of the %d checks did not pass. Find out why before you use these results.", bad, nrow(checks)) else
      sprintf("All %d checks passed. They test whether the runs behave as the model should, not whether the assumptions are right.",
              nrow(checks))),
    table_block(checks, sprintf("Checks on the four levels, %d", year)))
}

# The rules of the scenarios. Rules that not every scenario shares name theirs.
closure_lines <- function(runs) {
  lines <- lapply(unname(runs), function(run) run_rules(run))
  shared <- Reduce(intersect, lines)
  c(shared, unlist(Map(function(run, x) {
    own <- setdiff(x, shared)
    if (length(own)) paste0(run$name, ". ", own)
  }, unname(runs), lines)))
}

model_limits <- function(runs) {
  fixed_jobs <- any(vapply(runs, fixed_workforce, NA))
  unique(c(if (fixed_jobs) paste(
    "Total labour supply follows the population projections, so jobs move between sectors but total employment does not change",
    if (all(vapply(runs, fixed_workforce, NA))) "." else " in scenarios with a fixed number of workers.", sep = ""),
    if (any(vapply(runs, function(run) closure_of(run)[["labour"]] != "full", NA))) paste(
      "Where wages are fixed, the model does not say where the extra workers come from, and it leaves out the cost of housing and public",
      "services for them. Real GDP then grows with the workforce, so GDP for each person can fall while GDP rises."),
    unlist(lapply(runs, function(run) MODEL_LIMITS[[model_name(run)]]))))
}

COMMON_LIMITS <- c(
  "Falls in trade costs are assumptions entered by the user. The model does not estimate them.")
MODEL_LIMITS <- list(
  "GTAP-RD" = c(COMMON_LIMITS,
    "GTAP-RD is solved in R. On two small versions of the model, it gave the same results as GEMPACK, the standard software for GTAP models. The full model has not been compared."),
  GDyn = c(COMMON_LIMITS,
    "GDyn is solved in R. On a small version of the model, a tariff cut and a run of one year gave the same percentage changes as GEMPACK, the standard software for GTAP models. The full model has not been compared."),
  "GETAB-D" = c(COMMON_LIMITS, paste(
    "GETAB-D is solved in R. With its own parts switched off, the full model gave the same results as GTAP-RD, and GDyn's main results within 0.02",
    "percentage points.")))

# Where the cuts in each scenario come from
about_scenarios <- function(runs) {
  given <- Filter(function(r) isTRUE(nzchar(r$about)), runs)
  vapply(unname(given), function(r) paste0(r$name, ": ", r$about), "")
}

scenario_table <- function(run, multiple) {
  changes <- split_schedules(run$schedules)
  rows <- lapply(changes, function(s) {
    goods <- unique(s$commodity)
    data.frame(
      Scenario = run$name,
      Change = change_label(s$measure[1], max(s$cut)),
      Trade = "", Products = if (identical(goods, "all")) "All" else paste(display(run, goods), collapse = ", "),
      Years = paste(unique(range(s$year)), collapse = "-"))
  })
  # One row where the same change applies in both directions
  terms <- function(s) paste(s$measure, s$commodity, s$year, signif(s$cut, 10), collapse = " ")
  key <- function(s, from, to) paste(s[[from]][1], s[[to]][1], terms(s))
  forward <- vapply(changes, key, "", "exporter", "importer")
  mirror <- match(vapply(changes, key, "", "importer", "exporter"), forward)
  for (k in seq_along(rows)) {
    ends <- display(run, c(changes[[k]]$exporter[1], changes[[k]]$importer[1]))
    rows[[k]]$Trade <- if (is.na(mirror[k])) paste(ends, collapse = " to ") else
      paste0(paste(ends, collapse = " and "), ", both ways")
  }
  out <- do.call(rbind, rows[is.na(mirror) | mirror > seq_along(rows)])
  if (multiple) out else out[-1]
}

economy_table <- function(runs, region, year) {
  first <- runs[[1]]
  wages <- unique(first$results$item[first$results$measure == "real_wage"])
  # Runs from before version 0.7.0 have no investment figures
  measures <- intersect(REGION_MEASURES, unlist(lapply(runs, function(run) run$results$measure[run$results$region == region])))
  keys <- rbind(data.frame(measure = measures, item = ""),
                if (length(wages)) data.frame(measure = "real_wage", item = wages))
  out <- data.frame(Measure = ifelse(nzchar(keys$item),
                                     paste0("Real wage, ", tolower(display(first, keys$item))),
                                     measure_info(keys$measure)$label))
  for (run in runs) {
    r <- run$results
    r <- r[r$year == year & r$region == region & r$partner == "", ]
    at <- match(paste(keys$measure, keys$item), paste(r$measure, r$item))
    if (length(runs) == 1) {
      usd <- measure_info(keys$measure)$unit != "Index"
      out[["Baseline"]] <- ifelse(usd, format_amount(r$baseline[at], "USD"), format_amount(r$baseline[at], "Index"))
      out[["Change (%)"]] <- ifelse(keys$measure == "trade_balance", "", format_percent(r$percent[at]))
      out[["Change (USD million)"]] <- ifelse(usd, format_change(r$change[at]), "")
    } else {
      out[[run$name]] <- format_effect(keys$measure, r$percent[at], r$change[at])
    }
  }
  out
}

# What two of the measures mean
measures_note <- function(runs) {
  has_welfare <- any(vapply(runs, function(run) "welfare" %in% run$results$measure, NA))
  paste(c(if (has_welfare) "Welfare is the real income of households, government and savings together.",
          if (any(vapply(runs, has_own_fdi, NA))) paste(
            "Real GDP per person counts everyone who lives in the country, migrants included. The real income of nationals leaves out the",
            "wages of migrants, and is an upper limit."),
          "The trade balance is exports minus imports, both at base-year prices."), collapse = " ")
}

# GDyn's baseline can use up most of a country's assets abroad. A small change is
# then a large percentage.
#' @rdname platform-helpers
#' @export
assets_note <- function(runs, region, year) {
  runs <- Filter(function(run) "assets_abroad" %in% run$results$measure, runs)
  # Runs of one model share their baseline
  runs <- runs[!duplicated(vapply(runs, model_name, ""))]
  notes <- vapply(runs, one_assets_note, "", region = region, year = year)
  paste(notes[nzchar(notes)], collapse = " ")
}

one_assets_note <- function(run, region, year) {
  d <- run$results[run$results$measure == "assets_abroad" & run$results$region == region, ]
  first <- d$baseline[which.min(d$year)]
  last <- d$baseline[d$year == year]
  if (!length(last) || last > 0.6 * first) return("")
  sprintf(paste("In %s's baseline, assets held abroad fall from USD %s million in %d to USD %s million in %d.",
                "So a small change in them is a large percentage."),
          model_name(run), format_amount(first, "USD"), min(d$year), format_amount(last, "USD"), as.integer(year))
}

#' @rdname platform-helpers
#' @export
with_the <- function(place) ifelse(grepl("^(United|European Union|Rest|Other)", place), paste("the", place), place)

#' @rdname platform-helpers
#' @export
format_change <- function(x) {
  x[abs(x) < 0.5] <- 0
  ifelse(x == 0, "0", trimws(formatC(x, format = "f", digits = 0, big.mark = ",", flag = "+")))
}

# Sum of trade over products, from one region to another
trade_between <- function(run, year) {
  r <- run$results
  r[r$measure == "trade" & r$year == year, ]
}

partner_table <- function(run, region, partners, year) {
  d <- trade_between(run, year)
  one <- function(from, to) {
    x <- d[d$region == from & d$partner == to, ]
    c(format_change(sum(x$change)), format_percent(100 * sum(x$change) / sum(x$baseline)))
  }
  rows <- t(vapply(partners, function(p) c(one(region, p), one(p, region)), character(4)))
  out <- data.frame(display(run, partners), rows, row.names = NULL)
  names(out) <- c("Partner", "Exports to (USD million)", "Exports to (%)", "Imports from (USD million)", "Imports from (%)")
  out
}

product_table <- function(run, region, partners, year) {
  d <- trade_between(run, year)
  d <- d[d$region == region & d$partner %in% partners, ]
  sums <- rowsum(d[c("baseline", "change")], d$item)
  sums <- utils::head(sums[order(-sums$change), ], 5)
  sums <- sums[sums$change >= 0.5, ]
  data.frame(Product = display(run, rownames(sums)), `Baseline (USD million)` = format_amount(sums$baseline, "USD"),
             `Change (USD million)` = format_change(sums$change),
             `Change (%)` = format_percent(100 * sums$change / sums$baseline), check.names = FALSE)
}

# ---- Foreign direct investment -------------------------------------------------------

#' @rdname platform-helpers
#' @export
fdi_notes <- function(runs) {
  if (any(vapply(runs, function(run) is.null(run$fdi), NA))) return(FDI_MISSING)
  inside <- vapply(runs, has_own_fdi, NA)
  own <- if (any(inside)) c(
    paste("GETAB-D follows FDI between countries inside the model, for all sectors together. Owners invest more where expected returns rise,",
          "and holdings build up slowly, so most of a change comes after ten years or more. Tariff cuts work only through returns."),
    paste("A rise in investment from investment measures is set so that holdings would rise by that much in the long run, with the same",
          "returns and compared with holdings elsewhere. The rise in the results can be smaller."))
  if (all(inside)) return(c(own, if (any(vapply(runs, function(run) !is.null(run$fdi_basis), NA))) FDI_STARTING, fdi_gaps(runs)))
  c(own, linked_fdi_notes(runs[!inside]))
}

# For GTAP-RD and GDyn, where fdi.R follows FDI next to the model
linked_fdi_notes <- function(runs) {
  link <- unique(lapply(runs, `[[`, "link"))
  shown <- function(part, times = 1) vapply(link, function(l) format(times * l[[part]]), "")
  c(sprintf(paste("Foreign direct investment (FDI) follows each sector's capital in the model. Three assumptions add to that:",
                  "it rises by %s%% for each percentage point of the average tariff cut on the investor's goods, it closes %s%%",
                  "of the gap to its new level each year, and each extra dollar of it raises investment in the host by %s cents."),
            shown("tariff"), shown("speed", 100), shown("new_capital", 100)),
    paste("These assumptions come from studies of other countries: the first two from OECD economies (Nicoletti and others,",
          "2003), the third from developing countries (Bosworth and Collins, 1999). They are not estimates for the UAE."),
    if (all(vapply(runs, function(run) is.null(run$fdi_basis), NA))) {
      "These scenarios are from before version 0.15.0. Their starting FDI in the UAE comes from its partners' figures, not from official UAE statistics."
    } else {
      FDI_STARTING
    },
    fdi_gaps(runs),
    if (any(vapply(runs, model_name, "") == "GTAP-RD")) {
      "In GTAP-RD, household consumption still includes the income that foreign owners take home from the extra FDI."
    })
}

# The country pairs in the scenarios that have no starting FDI in the data
fdi_gaps <- function(runs) {
  gaps <- lapply(runs, function(run) {
    pairs <- unique(run$schedules[c("exporter", "importer")])
    known <- paste(run$fdi$investor, run$fdi$host)
    pairs <- pairs[!paste(pairs$exporter, pairs$importer) %in% known, ]
    if (nrow(pairs)) paste("from", with_the(display(run, pairs$exporter)), "in", with_the(display(run, pairs$importer)))
  })
  gaps <- unique(unlist(gaps))
  if (length(gaps)) paste0("There are no figures for FDI ", paste(gaps, collapse = "; "),
                           ". The results show no FDI there, which does not mean that there is none.")
}

#' @rdname platform-helpers
#' @export
FDI_MISSING <- "Scenarios made before version 0.7.0 have no figures for foreign direct investment."

FDI_STARTING <- c(
  paste("Starting FDI in the UAE is the official figure for the end of 2014, by country and activity (Federal Competitiveness",
        "and Statistics Centre). 11% of it has no country in the statistics and is left out here."),
  paste("Starting FDI in other countries, the UAE's included, is the average of 2019 and 2021 from the IMF, at 2014 prices.",
        "Its split by sector is an estimate from company data of the US International Trade Commission. For five countries",
        "where the IMF has no figure, the UAE's is from its economy ministry's dashboard, and is approximate."))

#' @rdname platform-helpers
#' @export
FDI_CAUSES <- c(market = "Growth in the sectors", tariff = "Tariff cuts", measures = "Investment measures", model = "Owners' choices in the model")
#' @rdname platform-helpers
#' @export
causes_in <- function(d) intersect(names(FDI_CAUSES), names(d))
# Causes that play a part. GETAB-D has only one, which is the whole change.
#' @rdname platform-helpers
#' @export
shown_causes <- function(d) {
  causes <- setdiff(causes_in(d), "model")
  causes[colSums(abs(d[causes])) >= 0.5]
}
#' @rdname platform-helpers
#' @export
by_sector <- function(run) !identical(unique(run$fdi$sector), "all")
#' @rdname platform-helpers
#' @export
NO_SECTORS <- "GETAB-D follows FDI by country, not by sector."

# FDI into a region ("host") or held by it ("investor") in one year, grouped by
# partner or sector, in USD million
#' @rdname platform-helpers
#' @export
fdi_totals <- function(run, region, side, year, by = "partner", partners = NULL) {
  d <- run$fdi
  other <- setdiff(c("host", "investor"), side)
  d <- d[d$year == year & d[[side]] == region & (is.null(partners) | d[[other]] %in% partners), ]
  causes <- causes_in(d)
  out <- rowsum(d[c("baseline", causes)], d[[if (by == "partner") other else "sector"]])
  out$change <- rowSums(out[causes])
  out$percent <- 100 * out$change / out$baseline
  out[order(-abs(out$change)), ]
}

# The same figures ready to show. Causes that play no part are left out.
#' @rdname platform-helpers
#' @export
fdi_table <- function(totals, names, first, basis = NULL) {
  causes <- shown_causes(totals)
  out <- data.frame(names, format_amount(totals$baseline, "USD"), format_change(totals$change),
                    format_percent(totals$percent), row.names = NULL)
  names(out) <- c(first, "Baseline", "Change", "Change (%)")
  for (cause in causes) out[[FDI_CAUSES[[cause]]]] <- format_change(totals[[cause]])
  if (!is.null(basis)) out[["Starting figure"]] <- basis
  out
}

# Where the starting figures between a region and its partners come from. NULL
# for runs from before version 0.15.0, which did not record it.
#' @rdname platform-helpers
#' @export
fdi_basis <- function(run, region, side, partners) {
  b <- run$fdi_basis
  if (is.null(b)) return(NULL)
  other <- setdiff(c("host", "investor"), side)
  b <- b[b[[side]] == region, ]
  basis <- b$basis[match(partners, b[[other]])]
  unname(FDI_BASIS[ifelse(is.na(basis), "none", basis)])
}

# The effect on one region with other FDI settings
#' @rdname platform-helpers
#' @export
range_table <- function(run, region, year) {
  d <- run$fdi_range
  d <- d[d$region == region & d$year == year, ]
  if (!NROW(d)) return(NULL)
  # These differences can be small, so they need a third decimal
  show <- function(x) ifelse(abs(x) < 0.0005, "0.000%", sprintf("%+.3f%%", x))
  data.frame(Measure = measure_info(d$measure)$label, `Without FDI effects` = show(d$without),
             `This scenario` = show(d$used), `Highest published estimates` = show(d$upper), check.names = FALSE)
}

fdi_blocks <- function(run, region, year, the_place) {
  partners <- setdiff(agreement_regions(run), region)
  one <- function(side, by, first, caption) {
    if (by == "sector" && !by_sector(run)) return(NULL)
    d <- fdi_totals(run, region, side, year, by, partners)
    d <- utils::head(d[abs(d$change) >= 0.5, ], if (by == "sector") 5 else 20)
    basis <- if (by == "partner") fdi_basis(run, region, side, rownames(d))
    if (nrow(d)) table_block(fdi_table(d, display(run, rownames(d)), first, basis), paste0(caption, ", USD million"))
  }
  range <- range_table(run, region, year)
  Filter(Negate(is.null), list(
    one("host", "partner", "Investor", sprintf("FDI in %s in %d from its partners", the_place, year)),
    one("host", "sector", "Sector", sprintf("Sectors of %s with the largest change in FDI from its partners", the_place)),
    one("investor", "partner", "Host", sprintf("FDI of %s in its partners in %d", the_place, year)),
    one("investor", "sector", "Sector", sprintf("Sectors of the partners with the largest change in FDI from %s", the_place)),
    fdi_income_text(run, region, year, the_place),
    if (!is.null(range)) text_block(paste(
      "The FDI assumptions are uncertain, so the next table shows how much the results depend on them. The upper end uses the",
      "highest estimates in the same studies. It does not cover other doubts, such as those about the starting figures.")),
    if (!is.null(range)) table_block(range, sprintf("Change from the baseline in %d with other FDI assumptions, %s", year, the_place))))
}

fdi_income_text <- function(run, region, year, the_place) {
  r <- run$results
  x <- r$change[r$measure == "fdi_income" & r$region == region & r$year == year]
  if (!length(x) || abs(x) < 0.5) return(NULL)
  text_block(sprintf("On the extra FDI, %s %s USD %s million more income a year than it %s.", the_place,
                     if (x > 0) "receives" else "pays", format_amount(abs(x), "USD"),
                     if (x > 0) "pays to foreign owners" else "receives from abroad"))
}

# All runs share the citation of the data, and GDyn's and GETAB-D's add their own
citations <- function(runs) {
  unique(unlist(strsplit(unique(unlist(lapply(runs, `[[`, "citation"))), " Model: ", fixed = TRUE)))
}

partner_gdp_table <- function(runs, regions, year) {
  out <- data.frame(Economy = display(runs[[1]], regions))
  for (run in runs) {
    r <- run$results
    r <- r[r$year == year & r$measure == "gdp", ]
    out[[run$name]] <- format_percent(r$percent[match(regions, r$region)])
  }
  out
}

# A short code that stays the same for one saved run, to find it again
run_reference <- function(run) {
  toupper(substr(openssl::md5(paste(run$dataset, run$model, format(as.numeric(run$created), digits = 15),
                                    paste(unlist(run$schedules), collapse = " "))), 1, 8))
}

source_table <- function(runs) {
  do.call(rbind, unname(lapply(runs, function(run) data.frame(
    Scenario = run$name, `Made by` = if (is.null(run$user)) "Example" else run$user,
    `Made on, and code` = paste0(format(run$created, "%d %b %Y %H:%M"), ", ", run_reference(run)), Dataset = run$dataset,
    Model = paste0(method_name(run), ", solver ", run$engine_version), check.names = FALSE))))
}

# ---- Charts ------------------------------------------------------------------------

report_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), legend.position = "bottom",
                   legend.direction = "vertical", legend.title = ggplot2::element_blank())
}

path_plot <- function(runs, region) {
  d <- do.call(rbind, lapply(runs, function(run) {
    r <- run$results
    r <- r[r$measure == "gdp" & r$region == region, ]
    data.frame(year = r$year, percent = r$percent, series = run$name)
  }))
  d$series <- factor(d$series, names(runs))
  p <- ggplot2::ggplot(d, ggplot2::aes(.data$year, .data$percent, colour = .data$series)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") + ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::scale_colour_manual(values = CHART_COLOURS) +
    ggplot2::scale_x_continuous(breaks = function(x) unique(round(pretty(x)))) +
    ggplot2::labs(x = NULL, y = "Change from baseline (%)") + report_theme()
  if (length(runs) == 1) p + ggplot2::theme(legend.position = "none") else p
}

sector_plot <- function(d) {
  d$name <- stats::reorder(d$name, d$percent)
  ggplot2::ggplot(d, ggplot2::aes(.data$percent, .data$name, fill = .data$percent < 0)) +
    ggplot2::geom_col(width = 0.7) + ggplot2::geom_vline(xintercept = 0, colour = "grey40") +
    ggplot2::scale_fill_manual(values = c(`FALSE` = CHART_COLOURS[1], `TRUE` = CHART_COLOURS[2]), guide = "none") +
    ggplot2::labs(x = "Change from baseline (%)", y = NULL) + report_theme()
}

chart_file <- function(block, width) {
  file <- tempfile(fileext = ".png")
  ggplot2::ggsave(file, block$plot, width = width, height = block$height, dpi = 200, bg = "white")
  file
}
