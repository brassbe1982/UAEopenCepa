# Draws the blocks of a report in each file type. See report.R for the content.

BRAND <- "#8B6914"
# The UAE government's visual identity guidelines name Arial for computers without
# its own typeface, Univers
FONT <- "Arial"

byline <- function(about) {
  parts <- c(about$author, about$date, about$marking)
  paste(parts[nzchar(parts)], collapse = ", ")
}

office_table <- function(data, width, size) {
  t <- flextable::flextable(data)
  t <- flextable::border_remove(t)
  t <- flextable::font(t, fontname = FONT, part = "all")
  t <- flextable::fontsize(t, size = size, part = "all")
  t <- flextable::padding(t, padding.top = 3, padding.bottom = 3, part = "all")
  t <- flextable::bold(t, part = "header")
  t <- flextable::bg(t, bg = BRAND, part = "header")
  t <- flextable::color(t, color = "white", part = "header")
  t <- flextable::hline(t, border = officer::fp_border(color = "#E3DAC3", width = 0.5), part = "body")
  t <- flextable::align(t, j = which(is_figure(data)), align = "right", part = "all")
  # A short table stays on one page
  if (nrow(data) <= 12) t <- flextable::paginate(t, init = TRUE, hdr_ftr = TRUE)
  t <- flextable::set_table_properties(t, layout = "fixed", opts_word = list(split = FALSE))
  # Column widths follow the text, within limits
  flextable::width(t, width = width * column_shares(data))
}

# Every column first gets room for its longest word. Longer text shares what is
# left of a line, which holds about this many letters.
column_shares <- function(data, letters = 90) {
  need <- vapply(names(data), function(n) {
    text <- as.character(data[[n]])
    c(max(nchar(unlist(strsplit(c(n, text), " "))), 0) + 4, min(max(nchar(text), 0) + 2, 34))
  }, numeric(2))
  wish <- pmax(need[2, ] - need[1, ], 0)
  room <- need[1, ] + wish * min(1, max(0, letters - sum(need[1, ])) / max(sum(wish), 1))
  room / sum(room)
}

# Rows for each slide, so that no table runs off the bottom
slide_pages <- function(data, lines = 22) {
  tall <- row_lines(data)
  page <- 1
  used <- 0
  pages <- integer(nrow(data))
  for (k in seq_along(tall)) {
    if (used > 0 && used + tall[k] > lines) {
      page <- page + 1
      used <- 0
    }
    used <- used + tall[k]
    pages[k] <- page
  }
  split(seq_along(pages), pages)
}

# The height of each row of a table on a slide, in lines of 0.2 inches
row_lines <- function(data, letters = 144) {
  room <- letters * column_shares(data, letters)
  apply(data, 1, function(x) max(ceiling(nchar(x) / room))) + 0.45
}

# Columns that hold numbers written as text, such as +0.40%
is_figure <- function(data) {
  vapply(data, function(x) all(grepl("^([+-]?[0-9.,]+%?|n/a|)$", as.character(x))), NA)
}

write_word <- function(blocks, about, file) {
  width <- 6.3
  doc <- officer::read_docx(template("report.docx"))
  format <- function(size, color = "#222222", bold = FALSE) officer::fp_text(font.size = size, color = color, bold = bold, font.family = FONT)
  small <- format(8.5, "#555555")
  side <- function(text, align) officer::fpar(officer::ftext(text, small), fp_p = officer::fp_par(text.align = align))
  page <- officer::fpar(officer::ftext(if (nzchar(about$marking)) paste0(about$marking, "    Page ") else "Page ", small),
                        officer::run_word_field("PAGE", prop = small), officer::ftext(" of ", small),
                        officer::run_word_field("NUMPAGES", prop = small), fp_p = officer::fp_par(text.align = "right"))
  doc <- officer::body_set_default_section(doc, officer::prop_section(
    page_size = officer::page_size(8.27, 11.69), page_margins = officer::page_mar(1, 1, 0.98, 0.98, gutter = 0),
    header_default = officer::block_list(side(about$title, "left")), footer_default = officer::block_list(page),
    header_first = officer::block_list(side("", "left")), footer_first = officer::block_list(side(about$marking, "left"))))
  # A named style leaves the line height to Word, so that a title of two lines fits
  add <- function(text, format, style = "Normal") {
    doc <<- officer::body_add_fpar(doc, officer::fpar(officer::ftext(text, format)), style = style)
  }
  for (k in 1:6) add("", format(11))
  add(about$title, format(28, BRAND, TRUE))
  add("", format(6))
  add(about$subtitle, format(14, "#555555"))
  for (k in 1:3) add("", format(11))
  doc <- flextable::body_add_flextable(doc, details_table(about$details, width), align = "left")
  doc <- officer::body_add_break(doc)
  add("Contents", format(16, BRAND, TRUE))
  add("", format(6))
  doc <- add_contents(doc, blocks)
  doc <- officer::body_add_break(doc)
  for (b in blocks) {
    if (b$type %in% c("table", "chart")) {
      doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(b$caption, format(10, bold = TRUE)),
                                                       fp_p = officer::fp_par(padding.top = 10, padding.bottom = 4, keep_with_next = TRUE)))
    }
    doc <- switch(
      b$type,
      heading = officer::body_add_par(doc, b$text, style = paste("heading", b$level)),
      text = officer::body_add_fpar(doc, officer::fpar(officer::ftext(b$text, format(10.5)),
                                                       fp_p = officer::fp_par(
                                                         padding.top = 3, padding.bottom = 6, line_spacing = 1.1, keep_with_next = nchar(b$text) < 200))),
      bullets = Reduce(function(d, x) officer::body_add_fpar(d, officer::fpar(
        officer::ftext(paste0("\u2022  ", x), format(10.5)),
        fp_p = officer::fp_par(padding.left = 14, padding.bottom = 4, line_spacing = 1.1))), b$text, doc),
      table = flextable::body_add_flextable(doc, office_table(b$data, width, 9), align = "left"),
      chart = officer::body_add_img(doc, chart_file(b, width), width = width, height = b$height))
    if (b$type %in% c("table", "chart")) {
      doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(b$note, small),
                                                       fp_p = officer::fp_par(padding.top = 3, padding.bottom = 10)))
    }
  }
  print(doc, target = file)
}

template <- function(file) system.file("templates", file, package = "UAEopenCepa", mustWork = TRUE)

# The table on the cover, without a header row
details_table <- function(details, width) {
  t <- flextable::delete_part(flextable::flextable(details), "header")
  t <- flextable::border_remove(t)
  t <- flextable::font(t, fontname = FONT, part = "body")
  t <- flextable::fontsize(t, size = 10, part = "body")
  t <- flextable::bold(t, j = 1)
  t <- flextable::hline(t, border = officer::fp_border(color = "#E3DAC3", width = 0.5))
  t <- flextable::valign(t, valign = "top")
  flextable::width(t, width = width * c(0.27, 0.73))
}

# A table of contents that Word brings up to date when it opens the report. It
# already holds the headings, for programs that do not do this.
add_contents <- function(doc, blocks) {
  heads <- Filter(function(b) b$type == "heading", blocks)
  mark <- function(kind) sprintf('<w:r><w:fldChar w:fldCharType="%s"%s/></w:r>', kind, if (kind == "begin") ' w:dirty="true"' else "")
  for (k in seq_along(heads)) {
    h <- heads[[k]]
    doc <- officer::body_add_xml(doc, paste0(
      '<w:p xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:pPr><w:pStyle w:val="TM', h$level, '"/></w:pPr>',
      if (k == 1) paste0(mark("begin"), '<w:r><w:instrText xml:space="preserve"> TOC \\o "1-2" \\h \\z </w:instrText></w:r>', mark("separate")),
      '<w:r><w:t xml:space="preserve">', htmltools::htmlEscape(h$text), "</w:t></w:r>",
      if (k == length(heads)) mark("end"), "</w:p>"))
  }
  doc
}

# Splits paragraphs over slides, so that no text runs off the bottom. A slide has
# 5.4 inches (389 points) of height for text and 12.3 inches of width.
text_slides <- function(text, size) {
  tall <- ceiling(nchar(text) * size * 0.5 / 860) * size * 1.2 + 6
  if (sum(tall) <= 375) return(list(text))
  split(text, ceiling(cumsum(tall) / (sum(tall) / ceiling(sum(tall) / 330) + 1e-6)))
}

write_slides <- function(blocks, about, file) {
  blocks <- Filter(function(b) !isFALSE(b$slides), blocks)
  deck <- officer::read_pptx(template("slides.pptx"))
  words <- function(x, size, ...) officer::fpar(officer::ftext(x, officer::fp_text(font.size = size, font.family = FONT, ...)),
                                                fp_p = officer::fp_par(padding.bottom = 6))
  deck <- officer::add_slide(deck, "Title Slide", "Office Theme")
  deck <- officer::ph_with(deck, officer::fpar(officer::ftext(about$title, officer::fp_text(
    font.size = 36, bold = TRUE, color = BRAND, font.family = FONT))), officer::ph_location_type("ctrTitle"))
  deck <- officer::ph_with(deck, officer::block_list(words(about$subtitle, 18, color = "#555555"), words(byline(about), 14, color = "#555555")),
                           officer::ph_location_type("subTitle"))
  chapter <- title <- ""
  slide <- function() {
    deck <<- officer::add_slide(deck, "Title Only", "Office Theme")
    deck <<- officer::ph_with(deck, officer::fpar(officer::ftext(title, officer::fp_text(
      font.size = if (nchar(title) > 75) 18 else if (nchar(title) > 58) 22 else 26, bold = TRUE, color = BRAND,
      font.family = FONT))), officer::ph_location_type("title"))
    foot <- function(text, left, width, align) {
      deck <<- officer::ph_with(deck, officer::fpar(officer::ftext(text, officer::fp_text(font.size = 9, color = "#555555", font.family = FONT)),
                                                    fp_p = officer::fp_par(text.align = align)), officer::ph_location(left, 7.05, width, 0.3))
    }
    if (nzchar(about$marking)) foot(about$marking, 0.5, 8, "left")
    foot(as.character(length(deck)), 11.8, 1, "right")
  }
  put <- function(value, top, height, left = 0.5, width = 12.33) {
    deck <<- officer::ph_with(deck, value, officer::ph_location(left, top, width, height))
  }
  pending <- NULL  # text waits for the slide of the block after it
  flush <- function() {
    if (length(pending)) {
      # Smaller type when there is a lot to say
      size <- if (sum(nchar(pending)) > 1100) 14 else if (sum(nchar(pending)) > 600) 16 else 18
      for (part in text_slides(pending, size)) {
        slide()
        put(do.call(officer::block_list, unname(lapply(part, words, size = size))), 1.25, 5.4)
      }
    }
    pending <<- NULL
  }
  low <- Inf  # where the next table can start on the slide, under the one before
  for (b in blocks) {
    if (b$type == "heading") {
      flush()
      low <- Inf
      if (b$level == 1) chapter <- b$text
      title <- if (b$level == 1) b$text else paste0(chapter, ": ", b$text)
    } else if (b$type %in% c("text", "bullets")) {
      if (length(b$text) == 1 && b$type == "text") pending <- c(pending, b$text) else
        pending <- c(pending, paste0("\u2022  ", b$text))
    } else if (b$type == "chart") {
      lead <- if (sum(nchar(pending)) < 200) pending
      if (is.null(lead)) flush() else pending <- NULL
      slide()
      low <- Inf
      put(words(b$caption, 14, color = "#333333"), 1.0, 0.4)
      if (!is.null(lead)) put(words(paste(lead, collapse = " "), 14), 1.4, 0.4)
      put(officer::external_img(chart_file(utils::modifyList(b, list(height = 4.8)), 11.5), 11.5, 4.8), 1.9, 4.8, 0.9, 11.5)
      put(words(b$note, 9, color = "#555555"), 6.72, 0.3)
    } else {
      if (length(pending)) low <- Inf
      flush()
      for (rows in slide_pages(b$data)) {
        data <- b$data[rows, , drop = FALSE]
        # With up to two lines of column names, the caption and the source
        tall <- 0.2 * sum(row_lines(data)) + 0.55
        if (low + tall + 0.75 > 7.05) {
          slide()
          low <- 1.0
        }
        put(words(b$caption, 14, color = "#333333"), low, 0.4)
        put(office_table(data, 12.33, 12), low + 0.42, tall)
        put(words(b$note, 9, color = "#555555"), low + 0.42 + tall, 0.3)
        low <- low + tall + 0.95
      }
    }
  }
  flush()
  print(deck, target = file)
}

report_html <- function(blocks, about) {
  tag <- htmltools::tags
  cells <- function(data) {
    side <- ifelse(is_figure(data), "right", "left")
    line <- function(x, cell) tag$tr(Map(function(v, s) cell(v, style = paste0("text-align:", s)), unname(x), side))
    tag$table(tag$thead(line(names(data), tag$th)),
              tag$tbody(lapply(seq_len(nrow(data)), function(k) line(as.character(unlist(data[k, ])), tag$td))))
  }
  body <- lapply(seq_along(blocks), function(k) {
    b <- blocks[[k]]
    switch(
      b$type,
      heading = (if (b$level == 1) tag$h1 else tag$h2)(id = paste0("h", k), b$text),
      text = tag$p(b$text), bullets = tag$ul(lapply(unname(b$text), tag$li)),
      table = tag$figure(style = if (nrow(b$data) > 12) "break-inside:auto", tag$figcaption(b$caption), cells(b$data), tag$small(b$note)),
      chart = tag$figure(tag$figcaption(b$caption), tag$img(src = paste0(
        "data:image/png;base64,", openssl::base64_encode(readBin(f <- chart_file(b, 6.7), "raw", file.size(f)))), alt = b$caption),
        tag$small(b$note)))
  })
  heads <- Filter(function(k) blocks[[k]]$type == "heading", seq_along(blocks))
  contents <- tag$div(class = "contents", tag$div(class = "head", "Contents"), lapply(heads, function(k) tag$div(
    class = paste0("l", blocks[[k]]$level), tag$a(href = paste0("#h", k), blocks[[k]]$text))))
  cover <- tag$div(class = "cover", tag$div(class = "title", about$title), tag$div(class = "subtitle", about$subtitle),
                   tag$table(lapply(seq_len(NROW(about$details)), function(k) tag$tr(tag$th(about$details$Item[k]), tag$td(about$details$Value[k])))))
  foot <- "font:8pt Arial,sans-serif;color:#555"
  css <- paste0(
    "@page{size:A4;margin:20mm 18mm;@bottom-right{content:'Page ' counter(page) ' of ' counter(pages);", foot, "}",
    if (nzchar(about$marking)) paste0("@bottom-left{content:'", gsub("[^[:alnum:] .,:;()/-]", "", about$marking), "';", foot, "}"), "}",
    "@page:first{@bottom-right{content:''}}",
    "body{font:10.5pt/1.45 Arial,sans-serif;color:#222} a{color:inherit;text-decoration:none}",
    ".cover{break-after:page;padding-top:60mm} .title{font-size:28pt;line-height:1.2;font-weight:700;color:", BRAND, "}",
    ".subtitle{font-size:14pt;color:#555;margin:6pt 0 36pt} .cover th{width:27%;text-align:left;background:none;color:#222;font-size:10pt}",
    ".cover td{font-size:10pt} .contents{break-after:page} .head{font-size:16pt;font-weight:700;color:", BRAND, ";margin-bottom:10pt}",
    ".contents div{margin:4pt 0} .contents .l2{margin-left:14pt;font-size:9.5pt}",
    "h1{font-size:16pt;color:", BRAND, ";margin:20pt 0 6pt;break-after:avoid} h2{font-size:12pt;color:#333;margin:14pt 0 4pt;break-after:avoid}",
    "figure{margin:12pt 0;break-inside:avoid} figcaption{font-weight:600;margin-bottom:4pt;break-after:avoid} small{color:#555;font-size:8.5pt}",
    "img{width:100%} table{border-collapse:collapse;width:100%;font-size:9pt} th{background:", BRAND, ";color:#fff;vertical-align:bottom}",
    "*{-webkit-print-color-adjust:exact} tr{break-inside:avoid} td,th{padding:3pt 5pt} td,.cover th{border-bottom:.5pt solid #e3dac3;vertical-align:top}")
  # htmltools moves <head> out of a page when it writes it, so the page is put together here
  paste0('<!DOCTYPE html><html lang="en"><head><meta charset="utf-8">', tag$title(about$title), "<style>", css, "</style></head>",
         tag$body(cover, contents, body), "</html>")
}

write_pdf <- function(blocks, about, file) {
  browser <- find_browser()
  if (is.null(browser)) {
    stop("PDF needs Microsoft Edge or Google Chrome. You can also save the Word report as PDF in Word.")
  }
  work <- tempfile("report-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  page <- file.path(work, "report.html")
  made <- file.path(work, "report.pdf")
  writeLines(enc2utf8(report_html(blocks, about)), page, useBytes = TRUE)
  extra <- strsplit(Sys.getenv("CEPA_BROWSER_OPTIONS"), " ")[[1]]
  processx::run(browser, c("--headless", "--disable-gpu", "--no-first-run", "--disable-background-networking",
                           "--disable-component-update", "--no-pdf-header-footer", "--print-to-pdf-no-header",
                           paste0("--user-data-dir=", file.path(work, "profile")), extra,
                           paste0("--print-to-pdf=", normalizePath(made, mustWork = FALSE)),
                           paste0("file:///", sub("^/", "", utils::URLencode(normalizePath(page, "/"))))),
                error_on_status = FALSE, timeout = 60)
  if (!file.exists(made)) stop("The browser could not make the PDF. You can save the Word report as PDF in Word.")
  if (!file.copy(made, file, overwrite = TRUE)) stop("The PDF could not be saved: ", file)
}

# Edge comes with Windows. Set CEPA_BROWSER to use another Chrome-based browser.
find_browser <- function() {
  places <- c(Sys.getenv("CEPA_BROWSER"), Sys.which(c("google-chrome", "chromium", "chromium-browser", "microsoft-edge")))
  if (.Platform$OS.type == "windows") {
    roots <- Sys.getenv(c("ProgramFiles(x86)", "ProgramFiles", "LOCALAPPDATA"))
    places <- c(places, file.path(roots, "Microsoft/Edge/Application/msedge.exe"),
                file.path(roots, "Google/Chrome/Application/chrome.exe"))
  } else {
    places <- c(places, "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
                "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge")
  }
  found <- places[nzchar(places) & file.exists(places)]
  if (length(found)) unname(found[1])
}

# Every result, for people who want to do their own analysis
write_workbook <- function(runs, about, file) {
  settings <- do.call(rbind, lapply(runs, function(run) cbind(
    Scenario = run$name, run$schedules[c("measure", "year", "cut")],
    exporter = display(run, run$schedules$exporter), importer = display(run, run$schedules$importer),
    product = ifelse(run$schedules$commodity == "all", "All", display(run, run$schedules$commodity)))))
  notes <- unique(c(runs[[1]]$note, about_scenarios(runs), unlist(lapply(runs, `[[`, "limits")), model_limits(runs), fdi_notes(runs),
                    unlist(lapply(runs, `[[`, "citation"))))
  # The dataset and model are the same for every row, and are on the first sheet
  results <- do.call(rbind, lapply(runs, function(run) results_table(run)[-(2:3)]))
  economy <- results[!nzchar(results$Partner) & !nzchar(results$Item), setdiff(names(results), c("Item", "Partner"))]
  writexl::write_xlsx(list(About = source_table(runs), Notes = data.frame(Notes = notes), Settings = settings,
                           Economy = economy, FDI = fdi_export(runs), `FDI sources` = fdi_sources(runs),
                           `All results` = results), file)
}

fdi_export <- function(runs) {
  rows <- do.call(rbind, unname(lapply(runs, function(run) if (!is.null(run$fdi)) with(run$fdi, data.frame(
    Scenario = run$name, Year = year, Investor = display(run, investor), Host = display(run, host),
    Sector = if (by_sector(run)) display(run, sector) else "All", Baseline = baseline,
    stats::setNames(lapply(names(FDI_CAUSES), function(cause) if (cause %in% causes_in(run$fdi)) run$fdi[[cause]] else NA), FDI_CAUSES),
    check.names = FALSE)))))
  if (is.null(rows)) data.frame(Note = FDI_MISSING) else rows
}

# The starting figure of every pair of regions in the scenarios, and its source
fdi_sources <- function(runs) {
  run <- Find(function(run) !is.null(run$fdi_basis), runs)
  if (is.null(run)) return(data.frame(Note = "Scenarios made before version 0.15.0 do not record the sources of FDI figures."))
  regions <- unique(unlist(lapply(runs, agreement_regions)))
  if (!identical(mapping_of(run)[c("regions", "sectors")], short_mapping(read_mapping()))) {
    # A user's own regions: the figures are sums or shares of those in the table of the standard ones
    p <- run$fdi_basis[run$fdi_basis$host %in% regions | run$fdi_basis$investor %in% regions, ]
    return(data.frame(Investor = display(run, p$investor), Host = display(run, p$host), Source = unname(FDI_BASIS[p$basis])))
  }
  p <- fdi_pairs()
  p <- p[p$host %in% regions | p$investor %in% regions, ]
  data.frame(Investor = display(run, p$investor), Host = display(run, p$host), Source = unname(FDI_BASIS[p$basis]),
             `2014, official, USD million` = p$value_2014, `2019, USD million at current prices` = p$value_2019, `2021, USD million at current prices` = p$value_2021,
             `In the model, USD million at 2014 prices` = p$stock,
             check.names = FALSE)
}

#' @rdname result-tables
#' @export
results_table <- function(run) {
  r <- run$results
  info <- measure_info(r$measure)
  data.frame(
    Scenario = run$name, Dataset = run$dataset, Model = method_name(run), Year = r$year,
    Measure = info$label, Unit = info$unit, Region = display(run, r$region),
    Item = display(run, r$item), Partner = display(run, r$partner),
    Baseline = r$baseline, Agreement = r$policy, Change = r$change, Change_percent = r$percent)
}
