#' @keywords internal
"_PACKAGE"

#' @rawNamespace import(Matrix, except = c(all.equal, format, head, image, mean, print, summary, tail, toeplitz, unname, update))
#' @importFrom methods as new
#' @importFrom stats setNames
NULL

# ggplot2 gives .data its meaning inside aes()
utils::globalVariables(".data")

#' Small functions that the app 'UAEopenCepApp' shares with the reports
#'
#' They give names, notes and formatted figures for a page or a table. They can change
#' without notice, so use the documented functions in your own scripts.
#' @param baseline,basis,by,change,changes,closure,country,cut,d,dataset,first,goods,id,investment,k,labels,link,mapping,measure,measures,model,name,names,note,partners,percent,phase_in,place,range,region,run,runs,schedules,services,services_here,set,side,source,start,statements,taken,totals,unit,x,year,years Runs, regions,
#'   years and texts, as in the functions for reports
#' @return Texts, formatted numbers, tables or parts of a run, as their names say
#' @name platform-helpers
#' @keywords internal
NULL

#' A run of the invented economy, to try reports and tables
#'
#' Alba and Boreal remove all tariffs between them in three steps from 2026. The run was made
#' with GETAB-D and example_dataset(), and includes the results with weaker and stronger
#' responses.
#' @return A run, as from run_model()
#' @export
#' @examples
#' example_result()
example_result <- function() {
  run <- readRDS(system.file("extdata/example_result.rds", package = "UAEopenCepa", mustWork = TRUE))
  run$results <- with_change(with_balance(run$results))
  run
}

#' @param x A run
#' @param ... Not used
#' @rdname run_model
#' @method print cepa_run
#' @export
print.cepa_run <- function(x, ...) {
  country <- names(country_of(x))
  year <- max(x$years)
  region <- if (country %in% run_regions(x)) country else agreement_regions(x)[1]
  cat(x$name, "\n", method_name(x), ", ", x$dataset, "\n", sep = "")
  if (isTRUE(nzchar(x$note))) cat(x$note, "\n", sep = "")
  cat("\n", display(x, region), " in ", year, ", change from the baseline\n", sep = "")
  d <- x$results
  d <- d[d$region == region & d$year == year & d$item == "" & d$partner == "", ]
  d <- d[match(intersect(REGION_MEASURES, d$measure), d$measure), ]
  print(data.frame(` ` = measure_info(d$measure)$label, change = format_effect(d$measure, d$percent, d$change), check.names = FALSE),
        row.names = FALSE, right = FALSE)
  invisible(x)
}

#' @method print cepa_dataset
#' @export
print.cepa_dataset <- function(x, ...) {
  cat(x$name, "\n", model_name(x), ", ", length(x$sets$reg), " regions, ", length(x$sets$comm), " sectors, data for ", x$base_year, "\n", sep = "")
  if (isTRUE(nzchar(x$note))) cat(x$note, "\n", sep = "")
  invisible(x)
}
