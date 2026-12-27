#' Run the baseline: growth with no agreement
#'
#' Every scenario is compared with this run. It finds the productivity growth
#' that gives the GDP per person in the dataset's growth projections. Then it
#' runs the model again with that productivity and no agreement, the way every
#' scenario runs, so that the difference between the two holds no rounding error.
#' @param dataset Result of load_dataset()
#' @param years Years to simulate. The first must follow the data's base year.
#' @param steps Steps in each solution pass
#' @param progress Function called with a message after each year
#' @return A list with the yearly `levels` of every measure, the `productivity` that was
#'   found, and the years, for run_model()
#' @export
#' @examples
#' economy <- example_dataset(years = 2025:2027)
#' baseline <- run_baseline(economy, 2025:2027, progress = function(...) NULL)
#' # Real GDP, USD million
#' sapply(baseline$levels, `[[`, "gdp")
run_baseline <- function(dataset, years, steps = c(2, 4), progress = message) {
  check_years(dataset, years)
  memory <- new_memory()
  found <- simulate(dataset, years, NULL, NULL, steps, progress, memory = memory)
  same <- simulate(dataset, years, NULL, found$productivity, steps, progress, memory = memory)
  found$levels <- same$levels
  # For runs with another closure than the standard one
  found$paths <- same$paths
  found
}

#' Run a trade agreement and compare it with the baseline
#'
#' Solves the model year by year with the changes in `schedules`, and compares every measure
#' with the baseline.
#' @param dataset Result of build_dataset(), build_gdyn_dataset(), build_getabd_dataset(),
#'   load_dataset() or example_dataset()
#' @param schedules Rows from tariff_schedule(), trade_cost_schedule() and fdi_schedule()
#' @param baseline Result of run_baseline() for the same dataset
#' @param name Name of the scenario
#' @param about Where the cuts come from, shown with the results
#' @param steps Steps in each solution pass
#' @param progress Function called with a message after each year
#' @param link Result of fdi_link(). The model is solved a second time when part of
#'   the extra FDI becomes new capital.
#' @param closure What stays fixed and what adjusts, from closure_choice()
#' @param range For GETAB-D: also solve the scenario with weaker and stronger responses,
#'   to show how far its results depend on them. Needs a baseline from add_range(), and
#'   takes three times as long. GETAB-D does not use `link`, because it has FDI inside.
#' @return A run, of class `cepa_run`: the settings, and `results` with one row for each measure,
#'   region, year and, where they apply, sector and partner. It has the baseline, the
#'   figure with the agreement (`policy`), the change and the change in percent.
#' @seealso save_run(), write_report(), agreement_levels()
#' @export
#' @examples
#' economy <- example_dataset(years = 2025:2027)
#' quiet <- function(...) NULL
#' baseline <- run_baseline(economy, 2025:2027, progress = quiet)
#' cuts <- rbind(tariff_schedule("boreal", "alba", start = 2026),
#'               tariff_schedule("alba", "boreal", start = 2026))
#' run <- run_model(economy, baseline, cuts, "Free trade with Boreal", progress = quiet)
#' run
run_model <- function(dataset, baseline, schedules, name, about = "", steps = c(2, 4), progress = message,
                      link = fdi_link(), closure = closure_choice(), range = FALSE) {
  years <- baseline$years
  if (!identical(baseline$dataset, dataset$name)) stop("The baseline is for another dataset")
  if (!identical(model_name(baseline), model_name(dataset))) stop("The baseline is for another model")
  check_schedules(schedules, dataset, years)
  check_closure(closure, dataset, baseline)
  start <- max(min(schedules$year), years[1])
  memory <- new_memory()
  rules <- if (!is_standard(closure)) {
    list(closure = closure, paths = baseline$paths, last = last_region(dataset, baseline, schedules))
  }
  before <- NULL
  if (!is.null(rules)) {
    # The baseline again, solved under these rules. It has the same figures but for
    # small approximation errors, which would hide the effect of a small agreement.
    same <- simulate(dataset, years, NULL, baseline$productivity, steps, progress, keep = start, memory = memory, fixed = rules)
    baseline$levels <- same$levels
    before <- same$kept
  }
  first <- simulate(dataset, years, schedules, baseline$productivity, steps, progress, keep = start,
                    resume = before, memory = memory, fixed = rules)
  policy <- first$levels
  fdi <- fdi_range <- responses <- NULL
  inside <- has_own_fdi(dataset)
  if (inside && range && !is.null(baseline$variants)) {
    responses <- getabd_range(dataset, baseline, policy, schedules, steps, progress)
  }
  if (!is.null(dataset$fdi) && !inside) {
    fdi <- fdi_results(dataset, baseline$levels, policy, fdi_effects(dataset, schedules, years, link))
    targets <- investment_targets(dataset, policy, link$new_capital * extra_fdi(fdi))
    # The years before the first change are the same in both solutions
    if (!is.null(targets)) {
      policy <- simulate(dataset, years, schedules, baseline$productivity, steps, progress, targets,
                         resume = first$kept, memory = memory, fixed = rules)$levels
      fdi_range <- fdi_range(dataset, baseline$levels, first$levels, policy, schedules, years, link, fdi)
    }
  }
  parties <- unique(c(schedules$exporter, schedules$importer))
  structure(list(
    name = name, about = about, dataset = dataset$name, note = dataset$note,
    limits = dataset$limits, citation = dataset$citation, base_year = dataset$base_year,
    years = years, schedules = schedules, steps = steps,
    model = model_name(dataset), closure = closure, mapping = dataset$mapping, services = dataset$services,
    country = dataset$country, modules = dataset$modules, groups = dataset$groups, products = dataset$products, engine_version = ENGINE_VERSION, created = Sys.time(),
    labels = dataset$labels, link = if (!is.null(fdi)) link,
    fdi_range = fdi_range,
    range = responses,
    fdi_basis = if (!is.null(fdi) || inside) dataset$fdi_basis,
    fdi = if (inside) getabd_fdi(baseline$levels, policy, parties) else if (!is.null(fdi)) fdi_detail(fdi, parties),
    results = rbind(trade_with(compare_runs(baseline$levels, policy), parties),
                    if (inside) getabd_fdi_rows(baseline$levels, policy) else if (!is.null(fdi)) fdi_rows(dataset, fdi))
  ), class = "cepa_run")
}

ENGINE_VERSION <- "0.9.0"

# The models to choose from. The first is the default. GTAP-RD's dataset and
# baseline are in the platform's model folder, GDyn's in model/gdyn, and GETAB-D's in
# model/getab-d.
#' @rdname platform-helpers
#' @export
MODELS <- c("GTAP-RD", "GDyn", "GETAB-D")

# GETAB-D follows FDI between countries inside the model. For the others, fdi.R does.
#' @rdname platform-helpers
#' @export
has_own_fdi <- function(x) model_name(x) == "GETAB-D"

# The country under study: a named text such as c(uae = "UAE"), with the region's code
# and the short name for texts. Datasets and runs from before version 1.0.0 are for the UAE.
#' @rdname platform-helpers
#' @export
country_of <- function(x) if (is.null(x$country)) c(uae = "UAE") else x$country

check_country <- function(country) {
  if (!is.character(country) || length(country) != 1 || is.null(names(country)) || !nzchar(names(country))) {
    stop("Give the country under study as its region code and its name, such as c(uae = \"UAE\")")
  }
  country
}

# Which of GETAB-D's two extra parts a dataset or run has
modules_of <- function(x) if (is.null(x$modules)) c(people = TRUE, state = TRUE) else x$modules

# Datasets and baselines from before version 0.14.0 do not name their model
#' @rdname platform-helpers
#' @export
model_name <- function(x) if (is.null(x$model)) "GTAP-RD" else x$model

check_years <- function(dataset, years) {
  available <- as.integer(sub("y", "", colnames(dataset$growth$population)))
  if (years[1] != dataset$base_year + 1) stop("The first year must be ", dataset$base_year + 1)
  if (any(diff(years) != 1)) stop("The years must follow each other")
  if (!all(years %in% available)) stop("There are no growth projections for some years")
}

# How many times run_model() solves the model
#' @rdname platform-helpers
#' @export
solutions_needed <- function(dataset, schedules, years, link, closure = closure_choice(), range = FALSE) {
  if (has_own_fdi(dataset)) return(if (range) 1 + length(GETABD_VARIANTS) else 1)
  other <- if (is_standard(closure)) 0 else 1
  if (is.null(dataset$fdi) || link$new_capital == 0) return(1 + other)
  last <- fdi_effects(dataset, schedules, years, link)[[length(years)]]
  if (any(dataset$fdi * (last$tariff + last$measures) > 0)) 2 + other else 1 + other
}

# `investment` fixes investment, in USD million, for the regions in its rows.
# `keep` is a year: the result then holds the state of the model just before it,
# which another call can start from with `resume`. `memory` is the result of
# new_memory(), and saves time when calls for the same dataset share it. `fixed`
# is for another closure: the closure, the baseline's paths for the variables that
# it fixes, and the region that balances the world's saving.
simulate <- function(dataset, years, schedules, productivity, steps, progress, investment = NULL,
                     keep = NULL, resume = NULL, memory = new_memory(), fixed = NULL) {
  policy <- !is.null(productivity)
  rules <- model_rules(dataset)
  files <- dataset$files
  levels <- found <- paths <- list()
  before <- kept <- NULL
  todo <- years
  if (!is.null(resume)) {
    files <- resume$files
    levels <- resume$levels
    found <- resume$found
    before <- resume$before
    todo <- years[years >= resume$year]
    for (year in setdiff(years, todo)) progress(sprintf("%d is the same", year))
  }
  for (year in todo) {
    if (identical(as.numeric(year), as.numeric(keep))) {
      kept <- list(year = year, files = files, levels = levels, found = found, before = before)
    }
    m <- tablo_load(dataset$statements, files, memory)
    y <- paste0("y", year)
    regions <- m$sets$reg
    growth <- rules$growth(m, dataset$growth, y, policy)
    at <- growth$at
    value <- growth$value
    if (policy) {
      at <- c(at, carried_index(rules, m))
      value <- c(value, productivity[[y]])
      if (!is.null(schedules)) {
        cuts <- policy_shocks(m, dataset, schedules, year)
        at <- c(at, cuts$at)
        value <- c(value, cuts$value)
      }
    } else {
      at <- c(at, unlist(lapply(rules$target, function(v) var_index(m, v))))
      value <- c(value, growth$target)
    }
    if (is.null(before)) before <- rules$start_levels(m)
    if (!is.null(investment)) {
      at <- c(at, var_index(m, rules$investment, rownames(investment)))
      value <- c(value, 100 * (investment[, y] / before$investment[rownames(investment)] - 1))
    }
    swaps <- if (!is.null(fixed)) closure_swaps(m, model_name(dataset), fixed$closure, fixed$last, rownames(investment), names(country_of(dataset)))
    if (length(swaps)) {
      out <- unlist(lapply(swaps, `[[`, "out"))
      into <- unlist(lapply(swaps, `[[`, "into"))
      path <- fixed$paths[[y]]
      value <- c(value[!at %in% out], path$value[match(into, path$at)])
      at <- c(at[!at %in% out], into)
    }
    solution <- rules$solve(m, dataset, policy, rownames(investment), list(at = at, value = value), steps, swaps)
    if (policy && is.null(schedules)) paths[[y]] <- closure_paths(m, model_name(dataset), solution, names(country_of(dataset)))
    before <- rules$next_levels(before, m, solution)
    levels[[y]] <- before
    found[[y]] <- solution$x[carried_index(rules, m)]
    files <- rules$next_files(tablo_next_files(m, dataset$statements, files))
    progress(sprintf("%s: %d solved", if (!is.null(investment)) "Agreement with extra FDI" else
      if (policy) "Agreement" else "Baseline", year))
  }
  list(dataset = dataset$name, model = model_name(dataset), years = years, levels = levels,
       productivity = found, paths = paths, kept = kept)
}

# The variables whose path the baseline finds and every scenario repeats
carried_index <- function(rules, m) {
  if (is.null(rules$carried)) unlist(lapply(rules$productivity, function(v) var_index(m, v))) else rules$carried(m)
}

# What simulate() needs to know about each model: which variables the baseline
# finds for the policy runs (productivity) and which ones it fixes instead, how growth enters, how
# one year is solved, and how the results are read. See gdyn.R for GDyn and getabd.R for GETAB-D.
model_rules <- function(dataset) {
  switch(model_name(dataset), "GTAP-RD" = GTAP_RD_RULES, GDyn = GDYN_RULES, "GETAB-D" = GETABD_RULES,
         stop("Unknown model: ", model_name(dataset)))
}

GTAP_RD_RULES <- list(
  productivity = "afelabreg", target = "qgdppcfisher", investment = "qinv",
  growth = function(m, growth, y, policy) {
    regions <- m$sets$reg
    labour <- m$sets$endwl
    list(at = c(var_index(m, "del_unity"), var_index(m, "pop"), var_index(m, "qe", labour, NULL)),
         value = c(1, growth$population[regions, y], growth$labour[labour, regions, y]),
         target = growth$gdp_per_person[regions, y])
  },
  solve = function(m, dataset, policy, invest, shocks, steps, swaps = NULL) {
    tablo_solve(m, model_closure(m, dataset$exogenous, policy, invest, swaps), shocks, steps = steps)
  },
  start_levels = function(m) start_levels(m),
  next_levels = function(before, m, solution) next_levels(before, m, solution),
  next_files = identity
)

# Capital grows with past investment, and land and natural resources follow
# their supply curves. The baseline fixes GDP per person; a policy run fixes
# productivity instead, so GDP can respond. Regions in `invest` have a given
# investment, and the return that investors ask for there adjusts. `more` is from
# closure_swaps().
model_closure <- function(m, exogenous, policy, invest = NULL, more = NULL) {
  swap <- function(out, into) list(out = out, into = into)
  swaps <- list(
    swap(var_index(m, "qe", "capital", NULL), var_index(m, "capadd")),
    swap(var_index(m, "qesf"), var_index(m, "qesfsupply")),
    swap(var_index(m, "qe", m$sets$endws, NULL), var_index(m, "qelsupply", m$sets$endws, NULL)))
  if (length(invest)) {
    swaps <- c(swaps, list(swap(var_index(m, "cgdslack", invest), var_index(m, "qinv", invest))))
  }
  if (!policy) {
    swaps <- c(swaps, list(swap(var_index(m, "afelabreg"), var_index(m, "qgdppcfisher"))))
  }
  tablo_closure(m, exogenous, c(swaps, unname(more)))
}

# The change in each tariff and trade cost needed in one year
policy_shocks <- function(m, dataset, schedules, year) {
  now <- cut_in_year(schedules, "tariff", year, dataset$sets)
  covered <- cut_in_year(transform(schedules, cut = 1), "tariff", year, dataset$sets) > 0
  target <- dataset$tariff * (1 - now)
  current <- tariff_rates(m)
  tariff <- ifelse(covered, 100 * ((100 + target) / (100 + current) - 1), 0)

  cost <- cut_in_year(schedules, "trade_cost", year, dataset$sets)
  cost_before <- cut_in_year(schedules, "trade_cost", year - 1, dataset$sets)
  # A fall in trade costs of x% means more of each shipment arrives
  saving <- 100 * ((100 - cost_before) / (100 - cost) - 1)

  k <- which(abs(tariff) > 1e-9)
  j <- which(abs(saving) > 1e-9)
  own <- if (has_own_fdi(dataset)) getabd_fdi_shocks(m, dataset, schedules, year)
  list(at = c(var_index(m, "tms")[k], var_index(m, "ams")[j], own$at), value = c(tariff[k], saving[j], own$value))
}
