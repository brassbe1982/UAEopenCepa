# Scenarios brought from an earlier version can rest on an earlier dataset. Its
# regions and starting figures differ, so the comparison and report screens do
# not mix them with newer ones. They offer to run them again instead.

#' @rdname platform-helpers
#' @export
run_dataset <- function(runs) vapply(runs, `[[`, "", "dataset")

#' @rdname platform-helpers
#' @export
mixed_data <- function(runs) length(unique(run_dataset(runs))) > 1

# Datasets that users made with their own regions and sectors
#' @rdname platform-helpers
#' @export
own_grouping <- function(dataset) grepl(", own grouping \"", dataset, fixed = TRUE)

# One sentence for a run on regions and sectors that a user made
#' @rdname platform-helpers
#' @export
grouping_sentence <- function(run) {
  if (own_grouping(run$dataset)) paste0("Regions and sectors: ", sub('^.*own grouping (".*")', "\\1", run$dataset), ".")
}

# Names the model and rules of each scenario when they do not all use the same ones
#' @rdname platform-helpers
#' @export
series_names <- function(runs) {
  models <- vapply(runs, method_name, "")
  if (length(unique(models)) < 2) return(names(runs))
  # Some names already say it
  named <- unname(mapply(grepl, models, names(runs), fixed = TRUE))
  ifelse(named, names(runs), paste0(names(runs), " [", models, "]"))
}

#' @rdname platform-helpers
#' @export
and_list <- function(x) if (length(x) < 2) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

#' @rdname platform-helpers
#' @export
models_note <- function(runs) {
  models <- unique(vapply(runs, model_name, ""))
  methods <- unique(vapply(runs, method_name, ""))
  if (length(methods) < 2) return(paste0("Model: ", methods, "."))
  rules <- unique(lapply(runs, closure_of))
  differ <- if (length(rules) > 1) paste(
    "These scenarios have different rules for what adjusts in the economy, so part of the difference between them comes from the rules.")
  if (length(models) < 2) return(paste0("Model: ", models, ". ", differ))
  many <- length(models) > 2
  paste(c(sprintf("These scenarios use %s models, %s. %s start from the same data and follow the same GDP",
                  if (many) "three" else "two", and_list(models), if (many) "All" else "Both"),
        if (!"GETAB-D" %in% models) "and nearly the same investment",
        "without an agreement, so the difference shows how much the results depend on the choice of model.",
        if ("GETAB-D" %in% models) "GETAB-D does not use the settings for foreign direct investment, because it follows it inside the model.", differ),
        collapse = " ")
}
#' @rdname platform-helpers
#' @export
REGION_MEASURES <- c("gdp", "gdp_per_person", "nationals_income", "consumption", "welfare", "exports", "imports", "trade_balance", "tariff_revenue", "consumer_prices",
                     "investment", "fdi_in", "fdi_out", "foreign_owned", "assets_abroad", "population", "migrant_workers")

#' @rdname platform-helpers
#' @export
measure_info <- function(id) MEASURES[match(id, MEASURES$id), ]

#' @rdname platform-helpers
#' @export
display <- function(run, x) {
  out <- unname(run$labels[x])
  ifelse(is.na(out), x, out)
}

#' @rdname platform-helpers
#' @export
run_regions <- function(run) unique(run$results$region[run$results$measure == "gdp"])

# The regions that take part in the agreement come first
#' @rdname platform-helpers
#' @export
agreement_regions <- function(run) unique(c(run$schedules$exporter, run$schedules$importer))

# Small changes get a third decimal, so that they do not look like no change
format_percent <- function(x) {
  ifelse(is.na(x), "n/a", ifelse(abs(x) < 0.0005, "0.00%", ifelse(abs(x) < 0.0095, sprintf("%+.3f%%", x), sprintf("%+.2f%%", x))))
}

# The change in a measure, in USD million where a percentage says nothing
#' @rdname platform-helpers
#' @export
format_effect <- function(measure, percent, change) {
  ifelse(measure == "trade_balance" & !is.na(change), paste("USD", format_change(change), "million"), format_percent(percent))
}
#' @rdname platform-helpers
#' @export
format_amount <- function(x, unit) {
  digits <- if (unit == "Index") 2 else 0
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

# Gold, red, blue and green that people with colour blindness can tell apart, on
# white and on the dark mode's background
#' @rdname platform-helpers
#' @export
CHART_COLOURS <- c("#B8860B", "#C0392B", "#2A6FC0", "#14A085")
