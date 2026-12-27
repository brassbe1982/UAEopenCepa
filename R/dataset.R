#' Load a GTAP-RD model and its data
#'
#' The folder holds the unzipped GTAP-RD files: gtapuv7-rd.tab, sets.har,
#' basedata.har, default.prm, BASE.CLS and BaseScen.har. GTAP data is licensed,
#' so keep this folder outside the package and outside version control.
#' @param folder Path of the folder
#' @param name Name shown with every result
#' @param base_year Year of the data
#' @param note Warning shown with every result, for example about coverage
#' @param labels Named vector of display names for regions, commodities and activities
#' @return A dataset for run_baseline() and run_model(): a list with the model's equations, the
#'   data, the sets, growth rates and tariffs. example_dataset() gives a small one.
#' @seealso build_dataset() for the full GTAP 10 data
#' @export
#' @examples
#' \dontrun{
#' # The folder needs GTAP's files, which their licence keeps out of this package
#' dataset <- load_dataset("gtap-rd", "GTAP-RD's own example", base_year = 2011)
#' }
load_dataset <- function(folder, name, base_year, note = "", labels = character()) {
  read <- function(f) HARr::read_har(file.path(folder, f))
  files <- list(gtapsets = read("sets.har"), gtapdata = read("basedata.har"),
                gtapparm = read("default.prm"))
  scenario <- read("BaseScen.har")
  growth <- list(population = scenario$spop, labour = scenario$slab, gdp_per_person = scenario$sgpc)
  make_dataset(read_model(folder), files, growth, name, base_year, note, labels)
}

# GTAP-RD's equations, and the variables that are fixed in its standard closure
read_model <- function(folder) {
  closure <- sub("!.*", "", readLines(file.path(folder, "BASE.CLS"), warn = FALSE))
  closure <- sub(";.*", "", sub(".*?Exogenous", "", paste(closure, collapse = " ")))
  list(statements = tablo_read(file.path(folder, "gtapuv7-rd.tab")), exogenous = strsplit(trimws(closure), "\\s+")[[1]])
}

make_dataset <- function(model, files, growth, name, base_year, note, labels) {
  m <- tablo_load(model$statements, files)
  structure(list(
    name = name, base_year = base_year, note = note, labels = labels,
    statements = model$statements, files = files, sets = m$sets,
    exogenous = model$exogenous, growth = growth, tariff = tariff_rates(m)
  ), class = "cepa_dataset")
}

# Import tariff rates (%) by commodity, exporter and importer
tariff_rates <- function(m) {
  s <- m$sets
  d <- m$data
  # GDyn uses the names of GTAP version 6, and GETAB-D its own
  comm <- if (is.null(s$comm)) s$trad_comm else s$comm
  before <- if (!is.null(d$xc)) d$xc else if (is.null(d$vcif)) d$viws else d$vcif
  after <- if (!is.null(d$xm)) d$xm else if (is.null(d$vmsb)) d$vims else d$vmsb
  rate <- ifelse(before > 0, 100 * (after / before - 1), 0)
  array(rate, c(length(comm), length(s$reg), length(s$reg)),
        dimnames = list(commodity = comm, exporter = s$reg, importer = s$reg))
}

#' @rdname platform-helpers
#' @export
label <- function(dataset, x) {
  out <- unname(dataset$labels[x])
  ifelse(is.na(out), x, out)
}
