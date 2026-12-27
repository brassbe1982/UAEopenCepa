# Foreign direct investment (FDI). GTAP-RD has no foreign owners, and GDyn does not
# know which country they are from, so this part follows who owns what next to the
# model. FDI in each sector moves with the
# sector's capital in the model. Tariff cuts and investment measures between two
# countries raise it further, and part of that extra FDI becomes new capital in
# a second solution of the model.

#' How trade agreements change FDI
#'
#' @param tariff Rise in FDI between two countries, in percent, for each
#'   percentage point off the host's average tariff on goods from the investor.
#'   The default follows Nicoletti and others (2003, OECD Economic Studies 36,
#'   table 3). Their estimates for FDI are 0.4 to 0.7 of those for exports, which
#'   they read as about 1% for each point.
#' @param speed Share of the remaining gap that FDI closes each year. The same
#'   paper finds that 37% to 48% of it closes in a year (table 3a).
#' @param new_capital Share of the extra FDI that becomes new capital in the host.
#'   The rest replaces other investment. Bosworth and Collins (1999, Brookings
#'   Papers on Economic Activity, table 4) estimate 0.81. Use 0 to leave the
#'   model's results as they are without FDI.
#' @return A list with the three settings, for run_model(). GETAB-D does not use them, because
#'   it follows investment inside the model.
#' @export
#' @examples
#' fdi_link()
#' # As if tariffs did not matter to investors
#' fdi_link(tariff = 0)
fdi_link <- function(tariff = 0.6, speed = 0.4, new_capital = 0.8) {
  ok <- function(x, high) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0 && x <= high
  if (!ok(tariff, 10)) stop("The rise in FDI for each point of tariff cut must be between 0 and 10 percent")
  if (!ok(speed, 1) || speed == 0) stop("The speed must be above 0 and at most 1")
  if (!ok(new_capital, 1)) stop("The share that becomes new capital must be between 0 and 1")
  list(tariff = tariff, speed = speed, new_capital = new_capital)
}

#' More investment between two countries, for investment chapters
#' @param cut Final rise in FDI, in percent. For `fdi_schedule()`, the exporter is
#'   the investor and the importer is the host.
#' @rdname tariff_schedule
#' @export
fdi_schedule <- function(exporter, importer, commodities = NULL, cut, start, phase_in = 1) {
  if (any(cut < 0 | cut > 500)) stop("The rise in investment must be from 0 to 500 percent")
  schedule("fdi", exporter, importer, commodities, cut, start, phase_in)
}

# The model's year that starts with the stocks in the data. They are for the end
# of 2014 in the UAE. Elsewhere they are the average of the ends of 2019 and 2021.
FDI_YEAR <- 2021
FDI_YEARS <- c(uae = 2015)

# The settings behind the upper end of the range that the reports show: the
# largest published estimates of the studies named above. The lower end is the
# model without any effect of FDI, because high tariffs can also attract
# investors, and FDI that only buys existing firms adds no capital.
FDI_UPPER <- list(tariff = 0.7, speed = 0.48, new_capital = 0.9)
RANGE_MEASURES <- c("gdp", "consumption", "exports", "investment")

# How far the results depend on the FDI settings. `without` and `with` are the
# model's levels before and after extra FDI becomes capital. The upper end is not
# solved again: the effect of the extra capital grows in proportion to it.
fdi_range <- function(dataset, baseline, without, with, schedules, years, link, fdi) {
  upper <- fdi_link(max(link$tariff, FDI_UPPER$tariff), max(link$speed, FDI_UPPER$speed),
                    max(link$new_capital, FDI_UPPER$new_capital))
  high <- upper$new_capital * extra_fdi(fdi_results(dataset, baseline, without, fdi_effects(dataset, schedules, years, upper)))
  used <- link$new_capital * extra_fdi(fdi)
  # Regions without extra FDI of their own feel that of the others
  times <- high / used
  overall <- colSums(high) / colSums(used)
  times[used < 1e-6] <- overall[col(used)[used < 1e-6]]
  times[!is.finite(times)] <- 1
  rows <- lapply(names(with), function(y) do.call(rbind, lapply(RANGE_MEASURES, function(measure) {
    b <- as.vector(baseline[[y]][[measure]])
    percent <- function(x) 100 * (as.vector(x[[y]][[measure]]) / b - 1)
    low <- percent(without)
    data.frame(measure = measure, year = as.integer(sub("y", "", y)), region = dataset$sets$reg,
               without = low, used = percent(with), upper = low + (percent(with) - low) * times[, y])
  })))
  do.call(rbind, rows)
}

# Where the starting figure of each pair of countries comes from
FDI_BASIS <- c(official = "Official UAE statistics", dashboard = "UAE ministry dashboard, approximate", host = "Reported by the host", investor = "Reported by the investor",
               mixed = "Several sources", shared = "Worked out from a larger group", none = "No figure")

fdi_pairs <- function() utils::read.csv(system.file("extdata/fdi_pairs.csv", package = "UAEopenCepa"))

# The starting accounts that this file uses, with the header names of GTAP
# version 7. GDyn's own files have other names, so its dataset holds a copy.
accounts_of <- function(dataset) if (is.null(dataset$accounts)) dataset$files$gtapdata else dataset$accounts

# Starting stocks by activity, investor and host, in USD million at 2014 prices,
# for the regions and sectors of the default mapping. NULL for other datasets.
fdi_stocks <- function(sets) {
  x <- utils::read.csv(system.file("extdata/fdi_stocks.csv", package = "UAEopenCepa"))
  x$sector <- paste0("a_", x$sector)
  known <- all(c(x$host, x$investor) %in% sets$reg) && setequal(x$sector, sets$acts) &&
    identical(sub("^a_", "", sets$acts), sub("^c_", "", sets$comm))
  if (!known) return(NULL)
  out <- array(0, lengths(sets[c("acts", "reg", "reg")]),
               list(sector = sets$acts, investor = sets$reg, host = sets$reg))
  out[as.matrix(x[c("sector", "investor", "host")])] <- x$stock
  out
}

# Points off each host's average tariff on goods from each investor in one year
average_tariff_cut <- function(dataset, schedules, year) {
  imports <- accounts_of(dataset)$vcif
  goods <- apply(dataset$tariff, 1, max) > 0.05
  cut <- dataset$tariff * cut_in_year(schedules, "tariff", year, dataset$sets)
  sums <- function(x) apply(x[goods, , , drop = FALSE], 2:3, sum)
  sums(imports * cut) / pmax(sums(imports), 1e-9)
}

# FDI that comes from the agreement itself, as a share of the stock without it:
# one array for tariff cuts and one for investment measures, by year
fdi_effects <- function(dataset, schedules, years, link) {
  shape <- dimnames(dataset$fdi)
  by_tariff <- matrix(0, length(shape$investor), length(shape$host))
  lapply(stats::setNames(years, paste0("y", years)), function(year) {
    goal <- link$tariff / 100 * average_tariff_cut(dataset, schedules, year)
    by_tariff <<- by_tariff + link$speed * (goal - by_tariff)
    list(tariff = array(rep(by_tariff, each = length(shape$sector)), lengths(shape), shape),
         measures = array(cut_in_year(schedules, "fdi", year, dataset$sets) / 100, lengths(shape), shape))
  })
}

# FDI stocks for every year with and without the agreement, and why they differ
fdi_results <- function(dataset, baseline, policy, effects) {
  years <- names(policy)
  hosts <- dimnames(dataset$fdi)$host
  from <- paste0("y", ifelse(hosts %in% names(FDI_YEARS), FDI_YEARS[hosts], FDI_YEAR))
  from[!from %in% years] <- years[1]
  start <- mapply(function(host, y) baseline[[y]]$capital[, host], hosts, from)
  by_host <- function(x) aperm(array(x, dim(dataset$fdi)[c(1, 3, 2)]), c(1, 3, 2))
  lapply(stats::setNames(years, years), function(y) {
    capital <- baseline[[y]]$capital
    base <- dataset$fdi * by_host(capital / start)
    market <- base * by_host(policy[[y]]$capital / capital)
    tariff <- market * effects[[y]]$tariff
    list(baseline = base, market = market - base, tariff = tariff,
         measures = (market + tariff) * effects[[y]]$measures)
  })
}

# Extra FDI in each host by year, in USD million: a matrix of hosts and years
extra_fdi <- function(fdi) {
  sapply(fdi, function(f) apply(f$tariff + f$measures, 3, sum))
}

# Investment that each host needs to hold `extra` more capital than in the first
# solution. Hosts without extra FDI are left out.
investment_targets <- function(dataset, levels, extra) {
  extra <- extra[rowSums(extra) > 1e-6, , drop = FALSE]
  if (!nrow(extra)) return(NULL)
  d <- accounts_of(dataset)
  wear <- as.vector(d$vdep / d$vkb)[match(rownames(extra), dataset$sets$reg)]
  before <- cbind(0, extra[, -ncol(extra), drop = FALSE])
  now <- sapply(levels, function(l) l$investment[rownames(extra)])
  matrix(now, nrow(extra), dimnames = dimnames(extra)) + extra - (1 - wear) * before
}

# Totals by region as result rows, and the detail for the regions that take part
fdi_rows <- function(dataset, fdi) {
  d <- accounts_of(dataset)
  # Income after wear and tear for each dollar of capital
  returns <- apply(d$evos["capital", , ], 2, sum) / as.vector(d$vkb) - as.vector(d$vdep / d$vkb)
  rows <- lapply(names(fdi), function(y) {
    f <- fdi[[y]]
    after <- f$baseline + f$market + f$tariff + f$measures
    extra <- apply(f$tariff + f$measures, 2:3, sum)
    income <- as.vector(extra %*% returns) - colSums(extra) * returns
    one <- function(measure, before, after) data.frame(
      measure = measure, year = as.integer(sub("y", "", y)), region = dataset$sets$reg, item = "", partner = "",
      baseline = as.vector(before), policy = as.vector(after))
    rbind(one("fdi_in", apply(f$baseline, 3, sum), apply(after, 3, sum)),
          one("fdi_out", apply(f$baseline, 2, sum), apply(after, 2, sum)),
          # GDyn already pays foreign owners inside the model
          if (model_name(dataset) == "GTAP-RD") one("fdi_income", 0, income))
  })
  with_change(do.call(rbind, rows))
}

fdi_detail <- function(fdi, regions) {
  rows <- lapply(names(fdi), function(y) {
    f <- fdi[[y]]
    x <- expand.grid(dimnames(f$baseline), stringsAsFactors = FALSE)
    x <- cbind(year = as.integer(sub("y", "", y)), x, lapply(f, as.vector))
    x[x$baseline > 0 & (x$investor %in% regions | x$host %in% regions), ]
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}
