# What stays fixed in a scenario, and what adjusts: the model's closure. Each
# choice below exchanges a variable that is normally fixed for one that is
# normally free. The newly fixed variable follows its path in the baseline, so a
# scenario without any change still gives exactly the baseline.

#' Choose what adjusts in the economy
#'
#' @param investment `"returns"`: investors move to where returns are higher, so
#'   foreign money can pay for investment. `"savings"`: each country's net foreign
#'   saving stays at its baseline share of GDP, so its investment follows its own
#'   saving, and its trade balance hardly moves. Only for GTAP-RD.
#' @param labour `"full"`: the number of workers is as in the baseline, and wages
#'   adjust. `"country"`: real wages in the country under study are as in the
#'   baseline, and the number of workers there adjusts, as with workers from
#'   abroad (`"uae"`, its name in earlier versions, means the same).
#'   `"unskilled"`: the same for unskilled workers in every country, as with
#'   unemployment.
#' @param taxes `"rates"`: tax rates stay as they are, and tariff cuts lower tax
#'   revenue. `"revenue"`: each country keeps its tax revenue at the baseline share
#'   of income, through a tax on household consumption.
#' @return A named vector for run_model(). GETAB-D has its own rules, so use the standard ones there.
#' @export
#' @examples
#' closure_choice()
#' closure_choice(labour = "unskilled", taxes = "revenue")
closure_choice <- function(investment = "returns", labour = "full", taxes = "rates") {
  if (identical(labour, "uae")) labour <- "country"
  chosen <- c(investment = investment, labour = labour, taxes = taxes)
  for (k in names(CLOSURES)) {
    if (!isTRUE(chosen[[k]] %in% names(CLOSURES[[k]]))) stop("Unknown choice for ", k, ": ", chosen[[k]])
  }
  chosen
}

# The choices in words, for a page or a report on one country
#' @rdname platform-helpers
#' @export
closure_rules <- function(country = "UAE") {
  rules <- CLOSURES
  rules$labour[["country"]] <- sub("the country under study", in_text(country), rules$labour[["country"]], fixed = TRUE)
  rules
}

# The name of a country inside a sentence
#' @rdname platform-helpers
#' @export
in_text <- function(country) {
  if (country %in% c("UAE", "UK", "US", "USA", "EU", "Netherlands", "Philippines")) paste("the", country) else country
}

# The first of each is the standard one
CLOSURES <- list(
  investment = c(returns = "Investment follows returns, and foreign money can pay for it",
                 savings = "Investment follows each country's own saving"),
  labour = c(full = "The number of workers is fixed, and wages adjust",
             country = "Wages in the country under study are fixed, and the number of workers there adjusts",
             unskilled = "Unskilled wages are fixed everywhere, and unskilled jobs adjust"),
  taxes = c(rates = "Tax rates are fixed, and revenue falls when tariffs are cut",
            revenue = "A tax on household consumption replaces the lost revenue"))
#' @rdname platform-helpers
#' @export
CLOSURE_TITLES <- c(investment = "Investment", labour = "Labour", taxes = "Public revenue")
# For names of scenarios and series
CLOSURE_SHORT <- c(savings = "own saving pays for investment", country = "%s workforce adjusts",
                   unskilled = "unskilled jobs adjust", revenue = "consumption tax replaces revenue")

# Runs from before version 0.19.0 all have the standard closure. Those up to 0.21.0 have "uae" for the country under study.
#' @rdname platform-helpers
#' @export
closure_of <- function(run) {
  if (is.null(run$closure)) return(closure_choice())
  closure <- run$closure
  closure[closure == "uae"] <- "country"
  closure
}

is_standard <- function(closure) identical(as.character(closure), as.character(closure_choice()))

# "GTAP-RD", or "GTAP-RD, UAE workforce adjusts"
#' @rdname platform-helpers
#' @export
method_name <- function(run) {
  short <- unname(CLOSURE_SHORT[setdiff(closure_of(run), closure_choice())])
  paste(c(model_name(run), sub("%s", country_of(run), short, fixed = TRUE)), collapse = ", ")
}

# The three rules in words, for reports. GETAB-D has its own.
run_rules <- function(run) {
  if (has_own_fdi(run)) getabd_rules_in_words(country_of(run), modules_of(run)) else closure_sentences(closure_of(run), country_of(run))
}
getabd_rules_in_words <- function(country, modules) {
  the <- in_text(country)
  c(paste0("Investment: owners of capital choose between home, direct investment in each other country and a world fund, by expected returns.",
           if (modules[["state"]]) paste0(" ", sub("^t", "T", the), "'s governments save part of their oil income and what their assets earn, and place it abroad.")),
    if (modules[["people"]]) paste0("Labour: the number of migrant workers in ", the, " rises when wages there rise compared with wages at home. Elsewhere, ",
                                    "the number of workers changes only by those who leave or return, and wages adjust.") else
      closure_sentences(closure_choice())[2],
    "Public revenue: Tax rates are fixed, and revenue falls when tariffs are cut.")
}

# Whether the number of workers is given in every country
fixed_workforce <- function(run) {
  closure_of(run)[["labour"]] == "full" && !(has_own_fdi(run) && modules_of(run)[["people"]])
}

closure_sentences <- function(closure, country = "UAE") {
  rules <- closure_rules(country)
  vapply(names(rules), function(k) paste0(CLOSURE_TITLES[[k]], ": ", rules[[k]][[closure[[k]]]], "."), "", USE.NAMES = FALSE)
}

check_closure <- function(closure, dataset, baseline) {
  if (model_name(dataset) == "GDyn" && closure[["investment"]] != "returns") {
    stop("In GDyn, investors own capital abroad, so investment always follows returns. Choose GTAP-RD for the other rule.")
  }
  if (model_name(dataset) == "GETAB-D" && !is_standard(closure)) {
    stop("GETAB-D has its own rules: migrant workers follow wages already. Choose GTAP-RD or GDyn for other rules.")
  }
  if (closure[["labour"]] == "country" && !names(country_of(dataset)) %in% dataset$sets$reg) {
    stop("This dataset has no region for the country under study, ", country_of(dataset))
  }
  if (!is_standard(closure) && is.null(baseline$paths)) {
    stop("This baseline is from before version 0.19.0. Run it again to choose other rules.")
  }
}

# Which variables change places: `out` was fixed and becomes free, `into` becomes
# fixed. `last` is the region whose foreign saving stays free, because the world's
# has to add up to zero. Regions in `invest` have a given investment already.
# `country` is the code of the country under study.
closure_swaps <- function(m, model, closure, last = NULL, invest = NULL, country = "uae") {
  gdyn <- model == "GDyn"
  regions <- m$sets$reg
  workers <- function(skill, r) if (gdyn) {
    list(out = var_index(m, "qo", skill, r), into = var_index(m, "pfactreal", skill, r))
  } else {
    # The real wage is the same in every activity
    list(out = var_index(m, "qe", skill, r), into = var_index(m, "pfactreal", skill, m$sets$acts[1], r))
  }
  Filter(Negate(is.null), list(
    investment = if (closure[["investment"]] == "savings") {
      r <- setdiff(regions, c(last, invest))
      list(out = var_index(m, "cgdslack", r), into = var_index(m, "del_fsavergdp", r))
    },
    labour = switch(closure[["labour"]], country = workers(c("unsklab", "sklab"), country), unskilled = workers("unsklab", regions)),
    taxes = if (closure[["taxes"]] == "revenue") {
      list(out = var_index(m, if (gdyn) "tp" else "tpreg"), into = var_index(m, "del_ttaxr"))
    }))
}

# The baseline's yearly change in every variable that a closure can fix
closure_paths <- function(m, model, solution, country = "uae") {
  if (model == "GETAB-D") return(NULL)
  all <- c(closure_swaps(m, model, closure_choice(if (model == "GDyn") "returns" else "savings", "unskilled", "revenue")),
           if (country %in% m$sets$reg) list(closure_swaps(m, model, closure_choice(labour = "country"), country = country)$labour))
  at <- unique(unlist(lapply(all, `[[`, "into")))
  list(at = at, value = solution$x[at])
}

# The region with the most investment that is not in the agreement
last_region <- function(dataset, baseline, schedules) {
  invest <- baseline$levels[[1]]$investment
  outside <- setdiff(names(invest), c(schedules$exporter, schedules$importer))
  if (!length(outside)) outside <- names(invest)
  names(which.max(invest[outside]))
}
