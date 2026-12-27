#' Tariff cuts by commodity, country pair and year
#'
#' @param exporter,importer Region codes. Use one call for each direction.
#' @param commodities Commodity codes, or NULL for all
#' @param cut Final cut, as a share of the starting tariff (1 removes it)
#' @param start First year of the cut
#' @param phase_in Number of years over which the cut is made in equal parts
#' @return Data frame with one row per commodity and year. `cut` is the total
#'   cut reached in that year, as a share of the starting tariff. For trade costs and
#'   investment, it is in percent.
#' @export
#' @examples
#' # Tariffs on food fall to zero in four equal steps, in both directions
#' cuts <- rbind(tariff_schedule("boreal", "alba", "c_food", start = 2026, phase_in = 4),
#'               tariff_schedule("alba", "boreal", "c_food", start = 2026, phase_in = 4))
#' cuts
#' # Customs procedures that save 2 percent of the value of all goods
#' trade_cost_schedule("boreal", "alba", cut = 2, start = 2026)
#' # Investment measures that raise investment from Boreal in Alba by 20 percent
#' fdi_schedule("boreal", "alba", cut = 20, start = 2026, phase_in = 5)
tariff_schedule <- function(exporter, importer, commodities = NULL, cut = 1, start, phase_in = 1) {
  if (any(cut < 0 | cut > 1)) stop("The cut must be between 0 and 1")
  schedule("tariff", exporter, importer, commodities, cut, start, phase_in)
}

#' Lower trade costs, for non-tariff measures and services barriers
#' @param cut Final fall in trade costs, in percent of the import value
#' @rdname tariff_schedule
#' @export
trade_cost_schedule <- function(exporter, importer, commodities = NULL, cut, start, phase_in = 1) {
  if (any(cut < 0 | cut >= 100)) stop("The fall in trade costs must be from 0 to below 100 percent")
  schedule("trade_cost", exporter, importer, commodities, cut, start, phase_in)
}

schedule <- function(measure, exporter, importer, commodities, cut, start, phase_in) {
  if (phase_in < 1) stop("The phase-in must be at least 1 year")
  out <- expand.grid(commodity = if (is.null(commodities)) "all" else commodities,
                     year = start + seq_len(phase_in) - 1, stringsAsFactors = FALSE)
  data.frame(measure = measure, exporter = exporter, importer = importer, out[1],
             year = out$year, cut = cut * (out$year - start + 1) / phase_in)
}

# What a change does, in words, such as "Tariff cut by 50%"
#' @rdname platform-helpers
#' @export
change_label <- function(measure, cut) {
  ifelse(measure == "tariff", sprintf("Tariff cut by %g%%", round(100 * cut, 1)),
         ifelse(measure == "trade_cost", sprintf("Trade costs down %g%%", cut), sprintf("Investment up %g%%", cut)))
}

# Total cut reached by a year, for every commodity and country pair
cut_in_year <- function(schedules, measure, year, sets) {
  out <- array(0, lengths(sets[c("comm", "reg", "reg")]), list(sets$comm, sets$reg, sets$reg))
  s <- schedules[schedules$measure == measure & schedules$year <= year, ]
  # A cut for one commodity takes priority over a cut for all of them
  for (k in order(s$commodity != "all", s$year)) {
    goods <- if (s$commodity[k] == "all") sets$comm else s$commodity[k]
    out[goods, s$exporter[k], s$importer[k]] <- s$cut[k]
  }
  out
}

# Split a scenario into the changes a user would add one by one: a table for each
# country pair, with the products that have the same cuts
#' @rdname platform-helpers
#' @export
split_schedules <- function(schedules) {
  s <- schedules[order(schedules$year), ]
  product <- interaction(s$measure, s$exporter, s$importer, s$commodity, drop = TRUE)
  path <- tapply(paste(s$year, signif(s$cut, 10)), product, paste, collapse = " ")
  group <- paste(s$measure, s$exporter, s$importer, path[as.character(product)])
  unname(lapply(split(s, factor(group, unique(group))), function(x) {
    rownames(x) <- NULL
    x
  }))
}

#' @rdname platform-helpers
#' @export
check_schedules <- function(schedules, dataset, years) {
  known <- list(exporter = dataset$sets$reg, importer = dataset$sets$reg,
                commodity = c("all", dataset$sets$comm))
  for (column in names(known)) {
    bad <- setdiff(schedules[[column]], known[[column]])
    if (length(bad)) stop("Unknown ", column, ": ", paste(bad, collapse = ", "))
  }
  if (any(schedules$exporter == schedules$importer)) stop("Choose two different regions")
  if (is.null(dataset$fdi) && any(schedules$measure == "fdi")) stop("This dataset has no figures for foreign investment")
  if (any(schedules$year < min(years))) stop("A cut starts before the first simulated year, ", min(years))
  key <- schedules[c("measure", "exporter", "importer", "commodity", "year")]
  if (anyDuplicated(key)) stop("Two cuts cover the same commodity, country pair and year")
}

# Products in tariff cuts that have no tariff in the data, such as services. A
# cut for all products is only named when none of them has a tariff.
#' @rdname platform-helpers
#' @export
without_tariff <- function(dataset, changes) {
  out <- lapply(changes, function(s) {
    if (s$measure[1] != "tariff") return()
    rate <- dataset$tariff[, s$exporter[1], s$importer[1]]
    goods <- unique(s$commodity)
    none <- if (identical(goods, "all")) if (all(rate < 0.05)) "all products" else NULL else
      display(dataset, goods[rate[goods] < 0.05])
    if (length(none)) paste0(paste(none, collapse = ", "), " from ", display(dataset, s$exporter[1]),
                             " to ", display(dataset, s$importer[1]))
  })
  unlist(out)
}
