#' Turn a product-level tariff schedule into cuts for the model
#'
#' An agreement's schedule lists thousands of products, each with its own rate
#' for every year. The model has a tariff for each of its sectors. For each
#' sector and year, this works out how much of the duty is gone: one minus the
#' duty due on the sector's imports at that year's rates, as a share of the duty
#' due at the starting rates.
#'
#' Products count by their import value, from `trade`. Within a GTAP sector that
#' has no trade in the table, all products count equally, and GTAP's own trade
#' and tariff for the sector set how much it matters. The figures use the trade
#' from before the agreement, so they do not show trade that high tariffs keep out.
#' @param lines Table with one row per product: `hs` (6 to 12 digits), `base`
#'   (starting rate in percent) and a column for each year of the agreement, `y1`,
#'   `y2` and so on, with the rate in percent. Rows with no `base` are left out.
#'   An optional column `share` says how the trade under one six-digit code
#'   divides over its products, between 0 and 1. Where it is empty, they share
#'   the trade equally.
#' @param trade Table with `hs6` and `value`, the importer's imports from the
#'   exporter, or NULL
#' @param flows Imports and tariffs by GTAP sector, from sector_flows()
#' @param exporter,importer Region codes in the model
#' @param start Calendar year of `y1`
#' @param years Last calendar year to give a cut for is the last of these
#' @return A list: `schedule`, for run_model(), and `sectors`, a table that shows
#'   how much trade, how many products and which starting tariff are behind each cut
#' @export
#' @examples
#' lines <- data.frame(hs = c("100630", "870323", "870899"), base = c(5, 5, 10),
#'                     y1 = c(5, 2.5, 5), y2 = c(5, 0, 0))
#' trade <- data.frame(hs6 = lines$hs, value = c(40, 100, 60))
#' # What sector_flows() reads from GTAP: imports and tariffs by sector
#' flows <- data.frame(gtap = c("pcr", "mvh"), sector = c("c_food", "c_cars"),
#'                     imports = c(50, 200), tariff = c(5, 7))
#' result <- schedule_from_lines(lines, trade, flows, "india", "uae", start = 2022, years = 2022:2030)
#' result$schedule
#' result$sectors
schedule_from_lines <- function(lines, trade = NULL, flows, exporter, importer, start, years) {
  rates <- grep("^y[0-9]+$", names(lines), value = TRUE)
  rates <- rates[order(as.integer(substring(rates, 2)))]
  if (!all(c("hs", "base") %in% names(lines)) || !length(rates)) stop("The table needs the columns hs, base, y1, y2 and so on")
  lines$hs <- clean_hs(lines$hs)
  lines <- lines[!is.na(lines$base), ]
  bad <- which(!is.finite(rowSums(lines[rates])) | rowSums(lines[rates] < 0) > 0 | lines$base < 0)
  if (length(bad)) stop("A rate is missing or negative for the product ", lines$hs[bad[1]])
  if (anyDuplicated(lines$hs)) stop("Listed twice: ", lines$hs[duplicated(lines$hs)][1])
  lines$gtap <- hs_to_gtap(lines$hs)
  hs6 <- substr(lines$hs, 1, 6)

  # An import value is shared equally by the products under the same six digits,
  # unless the table says how it divides
  share <- 1 / as.vector(table(hs6)[hs6])
  if (!is.null(lines$share)) {
    known <- !is.na(lines$share)
    total <- tapply(ifelse(known, lines$share, NA), hs6, sum)
    wrong <- !is.na(total) & abs(total - 1) > 1e-6
    if (any(wrong)) stop("The shares do not add up to 1 for the products under ", names(total)[wrong][1])
    partly <- tapply(known, hs6, function(x) any(x) && !all(x))
    if (any(partly)) stop("Give a share to every product under ", names(partly)[partly][1])
    share[known] <- lines$share[known]
  }
  value <- numeric(nrow(lines))
  if (!is.null(trade)) {
    trade <- tapply(trade$value, substr(clean_hs(trade$hs6), 1, 6), sum)
    found <- trade[hs6]
    value <- ifelse(is.na(found), 0, found) * share
  }
  sector <- as.character(flows$sector[match(lines$gtap, flows$gtap)])
  covered <- tapply(value, lines$gtap, sum)
  no_trade <- covered[lines$gtap] == 0
  size <- table(lines$gtap)[lines$gtap]
  fallback <- flows$imports[match(lines$gtap, flows$gtap)]
  # Scale the trade in the table to GTAP's total, so that both kinds of weight compare
  scale <- if (sum(value) > 0) sum(flows$imports[flows$gtap %in% names(covered)[covered > 0]]) / sum(value) else 1
  weight <- ifelse(no_trade, fallback / size, value * scale)

  duty <- function(rate) tapply(weight * rate, factor(sector, unique(as.character(flows$sector))), sum)
  before <- duty(lines$base)
  before[is.na(before)] <- 0
  last <- length(rates)
  calendar <- seq(start, max(years))
  out <- list()
  for (s in names(before)[before > 0]) {
    cut <- vapply(seq_along(calendar), function(k) 1 - duty(lines[[rates[min(k, last)]]])[[s]] / before[[s]], 0)
    # Rates that rise above the start would be a new barrier, not a cut
    cut <- pmax(0, pmin(1, round(cut, 6)))
    # A cut stays in force until the next one, so only list the years that change
    new <- c(TRUE, diff(cut) != 0)
    out[[s]] <- data.frame(measure = "tariff", exporter = exporter, importer = importer,
                           commodity = s, year = calendar[new], cut = cut[new])
  }
  schedule <- do.call(rbind, unname(out))
  imports <- tapply(weight, factor(sector, names(before)), sum)
  products <- table(factor(sector, names(before)))
  final <- vapply(names(before), function(s) if (s %in% names(out)) utils::tail(out[[s]]$cut, 1) else NA_real_, 0)
  first <- vapply(names(before), function(s) if (s %in% names(out)) out[[s]]$cut[1] else NA_real_, 0)
  list(schedule = schedule, sectors = data.frame(
    sector = names(before), products = as.vector(products), imports = as.vector(imports),
    starting_tariff = as.vector(before / imports), first_cut = first, final_cut = final, row.names = NULL))
}

#' Join the cuts of several countries that are one region in the model
#'
#' Each country's cut counts by the duty that is paid in GTAP on its trade with the
#' other side. A country without an agreement, or without a published schedule, has no
#' schedule but still counts in the total.
#' @param parts A list with, for each country, `schedule` (or NULL), from
#'   schedule_from_lines(), and `flows`, from sector_flows()
#' @param exporter,importer Region codes in the model
#' @return A schedule for run_model()
#' @export
#' @examples
#' cars <- function(imports) data.frame(gtap = "mvh", sector = "c_cars", imports = imports, tariff = 5)
#' # Two countries in one region, and only the first has an agreement
#' parts <- list(list(schedule = tariff_schedule("group", "uae", "c_cars", start = 2026),
#'                    flows = cars(300)),
#'               list(schedule = NULL, flows = cars(100)))
#' join_schedules(parts, "group", "uae")
join_schedules <- function(parts, exporter, importer) {
  duty <- lapply(parts, function(p) tapply(p$flows$imports * p$flows$tariff / 100, as.character(p$flows$sector), sum))
  total <- Reduce(`+`, duty)
  schedules <- lapply(parts, `[[`, "schedule")
  calendar <- sort(unique(unlist(lapply(schedules, `[[`, "year"))))
  # The cut in force in a year is the last one listed up to then
  in_force <- function(schedule, s) {
    own <- schedule[schedule$commodity == s, ]
    vapply(calendar, function(y) if (any(own$year <= y)) own$cut[own$year == max(own$year[own$year <= y])] else 0, 0)
  }
  out <- lapply(names(total)[total > 0], function(s) {
    cut <- Reduce(`+`, Map(function(schedule, d) {
      if (is.null(schedule)) 0 * calendar else in_force(schedule, s) * d[[s]] / total[[s]]
    }, schedules, duty))
    cut <- round(cut, 6)
    new <- c(cut[1] != 0, diff(cut) != 0)
    if (any(new)) data.frame(measure = "tariff", exporter = exporter, importer = importer,
                             commodity = s, year = calendar[new], cut = cut[new])
  })
  do.call(rbind, out)
}

#' Imports and tariffs by GTAP sector for one pair of countries
#' @param database Folder with one year of GTAP 10
#' @param mapping Result of read_mapping()
#' @param exporter,importer GTAP region codes, such as "are" and "ind"
#' @rdname schedule_from_lines
#' @export
sector_flows <- function(database, mapping = read_mapping(), exporter, importer) {
  d <- HARr::read_har(file.path(database, "basedata.har"))
  codes <- mapping$sectors$gtap
  cif <- d$viws[codes, exporter, importer]
  data.frame(gtap = codes, sector = paste0("c_", mapping$sectors$sector), imports = unname(cif),
             tariff = unname(ifelse(cif > 0, 100 * (d$vims[codes, exporter, importer] / cif - 1), 0)))
}

clean_hs <- function(hs) {
  # A spreadsheet drops the zero in front of chapters 1 to 9
  hs <- gsub("[^0-9]", "", format(hs, scientific = FALSE, trim = TRUE))
  hs <- ifelse(nchar(hs) %% 2 == 1, paste0("0", hs), hs)
  if (any(!nchar(hs) %in% c(6, 8, 10, 12))) stop("Not a product code: ", hs[!nchar(hs) %in% c(6, 8, 10, 12)][1])
  hs
}

# The GTAP sector of each product, by the longest code in the table that fits
hs_to_gtap <- function(hs) {
  map <- utils::read.csv(system.file("extdata/hs_to_gtap.csv", package = "UAEopenCepa"), colClasses = "character")
  out <- rep(NA_character_, length(hs))
  for (digits in c(6, 4, 2)) {
    level <- map[nchar(map$hs) == digits, ]
    open <- is.na(out)
    out[open] <- level$gtap[match(substr(hs[open], 1, digits), level$hs)]
  }
  if (anyNA(out)) stop("No sector for the product ", hs[is.na(out)][1])
  out
}
