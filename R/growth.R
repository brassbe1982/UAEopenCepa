#' Yearly growth rates from SSP projections, for a baseline
#'
#' Reads the projections in the gtapssp package's data file (iiasa_raw.rda, from
#' github.com/tsimonato/gtapssp). GDP comes from the OECD ENV-Growth model and
#' population from IIASA-WiC. Values between the projected years are filled in
#' with a constant growth rate.
#'
#' Check the result against national statistics before using it. For the UAE, the
#' SSP2 population for 2025 is 9.8 million, but the official figure for 2024 is
#' 11.3 million.
#' @param path Path of iiasa_raw.rda
#' @param regions Named list of country names (as in the file), one entry per model region
#' @param years Years to return growth rates for
#' @param scenario SSP1 to SSP5
#' @return List of matrices (region by year) of growth rates in percent
#' @export
#' @examples
#' \dontrun{
#' growth_from_ssp("iiasa_raw.rda", list(uae = "United Arab Emirates", india = "India"), 2025:2035)
#' }
growth_from_ssp <- function(path, regions, years, scenario = "SSP2") {
  e <- new.env()
  load(path, e)
  d <- e$iiasa_raw$data
  countries <- unlist(regions)
  d <- d[d$region %in% countries & d$scenario %in% c(scenario, "Historical Reference"), ]
  missing <- setdiff(countries, d$region)
  if (length(missing)) stop("Not in the SSP data: ", paste(missing, collapse = ", "))

  working_age <- outer(c("Female", "Male"), paste0(seq(15, 60, 5), "-", seq(19, 64, 5)),
                       function(sex, age) paste0("Population|", sex, "|Age ", age))
  totals <- function(model, variables) {
    x <- d[d$model == model & d$variable %in% variables, ]
    # Projections replace the historical value where both exist
    x <- x[order(x$scenario == "Historical Reference"), ]
    x <- x[!duplicated(x[c("region", "variable", "year")]), ]
    tapply(x$value, list(x$region, x$year), sum)
  }
  population <- totals("IIASA-WiC POP 2023", "Population")
  labour <- totals("IIASA-WiC POP 2023", working_age)
  gdp <- totals("OECD ENV-Growth 2023", "GDP|PPP")

  growth <- function(x) {
    known <- as.numeric(colnames(x))
    needed <- c(years[1] - 1, years)
    if (min(needed) < min(known) || max(needed) > max(known)) stop("The SSP data does not cover all the years")
    out <- t(vapply(regions, function(r) {
      total <- colSums(x[r, , drop = FALSE])
      if (anyNA(total[known >= min(needed) - 5 & known <= max(needed) + 5])) stop("Missing SSP values")
      level <- exp(stats::approx(known, log(total), needed)$y)
      100 * (level[-1] / level[-length(level)] - 1)
    }, numeric(length(years))))
    dimnames(out) <- list(names(regions), paste0("y", years))
    out
  }
  population <- growth(population)
  list(population = population, labour = growth(labour),
       gdp_per_person = 100 * ((100 + growth(gdp)) / (100 + population) - 1))
}
