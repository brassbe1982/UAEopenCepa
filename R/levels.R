# Four levels of one agreement. Each level keeps the changes of the level before
# and adds one kind of change, so the difference between two levels is the effect
# of that kind:
#   S1 tariff cuts, S2 also lower trade costs for goods, S3 also lower trade
#   costs for services, S4 also more investment.

#' @rdname platform-helpers
#' @export
LEVELS <- data.frame(
  id = paste0("S", 1:4),
  label = c("Tariff cuts", "Lower barriers to trade in goods", "Lower barriers to trade in services", "More investment"),
  suffix = c("tariffs only", "plus lower goods barriers", "plus services", "plus investment"))

# The services sectors of a dataset or run. Those from before version 0.19.0 do
# not name them, and all have the standard sectors.
#' @rdname platform-helpers
#' @export
services_of <- function(x) {
  if (is.null(x$services)) paste0("c_", c("utilcons", "tradetour", "transport", "business", "public")) else x$services
}

#' Build the four levels of an agreement, S1 to S4
#'
#' S1 holds only the tariff cuts. S2 adds lower trade costs for goods, S3 lower
#' trade costs for services, and S4 more investment, each between the regions of
#' the tariff cuts and in the same directions. The model does not estimate the
#' last three, so use figures you can defend.
#' @param tariffs Rows from tariff_schedule() or schedule_from_lines()
#' @param dataset The dataset the levels are for
#' @param goods,services Final fall in trade costs, in percent of the import value
#' @param investment Final rise in FDI, in percent
#' @param start,phase_in First year and number of years of the changes in S2 to S4
#' @return Named list of schedules, one for each level
#' @export
#' @examples
#' economy <- example_dataset()
#' cuts <- tariff_schedule("boreal", "alba", c("c_food", "c_manuf"), start = 2026)
#' levels <- agreement_levels(cuts, economy, goods = 1, services = 2, investment = 10)
#' sapply(levels, nrow)
agreement_levels <- function(tariffs, dataset, goods, services, investment, start = min(tariffs$year), phase_in = 5) {
  if (!nrow(tariffs) || any(tariffs$measure != "tariff")) stop("The first level can only hold tariff cuts")
  sizes <- c(goods, services, investment)
  if (anyNA(sizes) || any(sizes <= 0)) stop("Enter a size above 0 for goods, services and investment")
  comm <- dataset$sets$comm
  services_here <- services_of(dataset)
  if (!any(comm %in% services_here)) stop("This dataset has no services sectors")
  pairs <- unique(tariffs[c("exporter", "importer")])
  each <- function(make, commodities, size) {
    do.call(rbind, Map(function(from, to) make(from, to, commodities, size, start, phase_in),
                       pairs$exporter, pairs$importer))
  }
  added <- list(
    tariffs,
    each(trade_cost_schedule, setdiff(comm, services_here), goods),
    each(trade_cost_schedule, intersect(comm, services_here), services),
    each(fdi_schedule, NULL, investment))
  out <- lapply(1:4, function(k) {
    x <- do.call(rbind, added[1:k])
    rownames(x) <- NULL
    x
  })
  setNames(out, LEVELS$id)
}

# What the user assumed in one level, shown with its results
#' @rdname platform-helpers
#' @export
level_about <- function(k, source, goods, services, investment, start, phase_in) {
  added <- c(sprintf("trade costs %g%% lower for goods", goods), sprintf("%g%% lower for services", services),
             sprintf("%g%% more investment between the partners", investment))[seq_len(k - 1)]
  about <- paste0("Level S", k, " of an agreement: the tariff cuts of \"", source, "\"")
  if (k == 1) return(paste0(about, "."))
  paste0(about, ", with ", paste(added, collapse = ", "), ", phased in over ", phase_in,
         if (phase_in == 1) " year" else " years", " from ", start,
         ". These sizes are assumptions, not terms of the agreement.")
}

# The kinds of change in a scenario, in the order of the levels. NULL when it
# holds something that belongs to no single level.
#' @rdname platform-helpers
#' @export
level_parts <- function(schedules, services_here = services_of(NULL)) {
  services <- schedules$commodity %in% services_here
  cost <- schedules$measure == "trade_cost"
  if (any(cost & schedules$commodity == "all")) return(NULL)
  terms <- paste(schedules$measure, schedules$exporter, schedules$importer, schedules$commodity, schedules$year,
                 signif(schedules$cut, 8))
  lapply(list(schedules$measure == "tariff", cost & !services, cost & services, schedules$measure == "fdi"),
         function(k) sort(terms[k]))
}

# Finds the scenarios that are the four levels of one agreement, whatever their
# names. Gives a named list with one entry of four runs for each S4.
#' @rdname platform-helpers
#' @export
level_sets <- function(runs) {
  parts <- lapply(runs, function(run) level_parts(run$schedules, services_of(run)))
  same <- function(run) list(run$dataset, model_name(run), run$years, run$link, closure_of(run))
  find <- function(k, top) {
    wanted <- c(parts[[top]][1:k], rep(list(character()), 4 - k))
    for (j in seq_along(runs)) if (identical(parts[[j]], wanted) && identical(same(runs[[j]]), same(runs[[top]]))) return(j)
    NA
  }
  sets <- list()
  for (top in seq_along(runs)) {
    if (is.null(parts[[top]]) || any(lengths(parts[[top]]) == 0)) next
    at <- vapply(1:4, find, 1, top = top)
    if (anyNA(at)) next
    name <- sub("[, ]*S4\\b.*$", "", runs[[top]]$name)
    if (!nzchar(name) || name %in% names(sets)) name <- runs[[top]]$name
    sets[[name]] <- setNames(runs[at], LEVELS$id)
  }
  sets
}

#' @rdname platform-helpers
#' @export
LEVEL_MEASURES <- c("gdp", "consumption", "welfare", "exports", "imports", "tariff_revenue", "investment", "fdi_in", "fdi_out")

# Change from the baseline in each level, and what each level adds to the one before
#' @rdname platform-helpers
#' @export
level_effects <- function(set, region, measures = LEVEL_MEASURES) {
  do.call(rbind, lapply(measures, function(v) {
    one <- lapply(set, function(run) {
      r <- run$results
      r[r$measure == v & r$region == region & r$item == "", ]
    })
    if (!all(vapply(one, nrow, 1L))) return(NULL)
    percent <- vapply(one, `[[`, numeric(nrow(one[[1]])), "percent")
    percent <- matrix(percent, ncol = 4)
    added <- percent - cbind(0, percent[, 1:3, drop = FALSE])
    data.frame(measure = v, year = rep(one[[1]]$year, 4), level = rep(LEVELS$id, each = nrow(percent)),
               percent = as.vector(percent), added = as.vector(added))
  }))
}

#' @param set Named list of four runs, S1 to S4
#' @rdname result-tables
#' @export
level_table <- function(set, region, year) {
  d <- level_effects(set, region)
  d <- d[d$year == year, ]
  out <- data.frame(Measure = measure_info(unique(d$measure))$label)
  for (k in LEVELS$id) out[[k]] <- format_percent(d$percent[d$level == k])
  for (k in LEVELS$id[-1]) {
    # Percentage points
    out[[paste("Added by", k)]] <- sub("%", "", format_percent(d$added[d$level == k]))
  }
  out
}

#' Check that the four levels of an agreement behave as they should
#'
#' Each check compares figures of the runs with what the model should do. A check
#' that fails is not always an error: trade can move away from a partner, for
#' example. It shows where to look before the results are used.
#' @param set Named list of four runs, S1 to S4
#' @param year Year to look at
#' @return Data frame with one row per check
#' @export
#' @examples
#' \donttest{
#' economy <- example_dataset(years = 2025:2027)
#' quiet <- function(...) NULL
#' baseline <- run_baseline(economy, 2025:2027, progress = quiet)
#' cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026),
#'               tariff_schedule("alba", "boreal", start = 2026))
#' levels <- agreement_levels(cuts, economy, goods = 1, services = 2, investment = 10, phase_in = 1)
#' runs <- lapply(names(levels), function(k) {
#'   run_model(economy, baseline, levels[[k]], paste("Level", k), progress = quiet)
#' })
#' level_checks(setNames(runs, names(levels)))
#' }
level_checks <- function(set, year = max(set$S1$years)) {
  parties <- agreement_regions(set$S1)
  services_here <- services_of(set$S1)
  name <- function(x) paste(display(set$S1, x), collapse = ", ")
  at <- function(run, measure) {
    r <- run$results
    r[r$measure == measure & r$year == year, ]
  }
  region <- function(k, measure) {
    r <- at(set[[k]], measure)
    setNames(r$policy[match(parties, r$region)], parties)
  }
  pairs <- unique(set$S1$schedules[c("exporter", "importer")])
  trade <- function(k, services) {
    r <- at(set[[k]], "trade")
    r <- r[(r$item %in% services_here) == services, ]
    vapply(seq_len(nrow(pairs)), function(p) {
      sum(r$policy[r$region == pairs$exporter[p] & r$partner == pairs$importer[p]])
    }, 0)
  }
  directions <- paste(display(set$S1, pairs$exporter), "to", display(set$S1, pairs$importer))
  base_trade <- {
    r <- at(set$S1, "trade")
    r <- r[!r$item %in% services_here, ]
    vapply(seq_len(nrow(pairs)), function(p) {
      sum(r$baseline[r$region == pairs$exporter[p] & r$partner == pairs$importer[p]])
    }, 0)
  }
  row <- function(level, check, ok, found) data.frame(Level = level, Check = check, Passed = ok, Found = found)
  # Compares two sets of levels and says which ones do not rise
  rises <- function(level, check, before, after, who, unit = "USD million") {
    ok <- after > before
    size <- 100 * (after / before - 1)
    row(level, check, all(ok), if (all(ok)) paste0(who, ": ", sprintf("%+.3g%%", size), collapse = "; ") else
      paste0("Not for ", paste0(who[!ok], " (", sprintf("%+.3g%%", size[!ok]), ")", collapse = ", ")))
  }

  baselines <- lapply(set, function(run) run$results$baseline)
  gap <- max(vapply(baselines[-1], function(b) {
    if (length(b) != length(baselines[[1]])) return(Inf)
    max(abs(b - baselines[[1]]) / pmax(abs(baselines[[1]]), 1))
  }, 0))
  start <- min(vapply(set, function(run) min(run$schedules$year), 0))
  # Totals only: trade flows of a few thousand dollars can move by a rounding error
  early <- unlist(lapply(set, function(run) {
    r <- run$results
    r$percent[r$year < start & r$measure %in% c("gdp", "consumption", "exports", "imports")]
  }))
  early <- if (length(early)) max(abs(early), 0, na.rm = TRUE) else NA

  revenue <- at(set$S1, "tariff_revenue")
  hosts <- unique(set$S1$schedules$importer[set$S1$schedules$cut > 0])
  revenue <- setNames(revenue$change[match(hosts, revenue$region)], hosts)
  parties_named <- display(set$S1, parties)
  fdi <- function(k) {
    f <- set[[k]]$fdi
    f <- f[f$year == year & paste(f$investor, f$host) %in% paste(pairs$exporter, pairs$importer), ]
    sum(f[c("baseline", causes_in(f))])
  }

  rbind(
    row("All", "The four levels start from the same baseline", gap < 1e-6,
        if (gap < 1e-6) "Every baseline figure is the same" else "The baselines differ"),
    if (!is.na(early)) row("All", paste("Nothing changes before", start, "when the first cut starts"), early < 0.001,
                           if (early < 1e-6) "No total changes before then" else
                             sprintf("Largest change in a total before then: %.2g%%%s", early,
                                     if (early < 0.001) ", which is rounding" else "")),
    rises("S1", "Tariff cuts raise trade in goods between the partners", base_trade, trade("S1", FALSE), directions),
    row("S1", "Each importer that cuts tariffs collects less tariff revenue", all(revenue < 0),
        paste0(display(set$S1, hosts), ": ", format_change(revenue), " USD million", collapse = "; ")),
    rises("S2", "Lower barriers for goods raise that trade further", trade("S1", FALSE), trade("S2", FALSE), directions),
    rises("S2", "Real GDP of every partner is higher than in S1", region("S1", "gdp"), region("S2", "gdp"), parties_named),
    rises("S3", "Lower barriers for services raise trade in services", trade("S2", TRUE), trade("S3", TRUE), directions),
    rises("S3", "Real GDP of every partner is higher than in S2", region("S2", "gdp"), region("S3", "gdp"), parties_named),
    if (fdi("S3") > 0) rbind(
      rises("S4", "Investment measures raise FDI between the partners", fdi("S3"), fdi("S4"), "FDI between them"),
      rises("S4", "Real GDP of the partners together is higher than in S3", sum(region("S3", "gdp")), sum(region("S4", "gdp")),
            name(parties))) else
      row("S4", "Investment measures raise FDI between the partners", FALSE,
          "Not possible: the data has no FDI between them, so S4 is the same as S3"))
}
