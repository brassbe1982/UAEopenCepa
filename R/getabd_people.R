# Data for two modules of GETAB-D: migrant workers in the UAE, and foreign assets of its
# governments.
# The sources are in inst/extdata/getabd/README.md. Money is in USD million of 2014, persons in thousands.

DIRHAMS <- 3.6725   # per dollar, the fixed rate

# Migrant workers in the UAE by home region and skill
#
# Residents by nationality, times the average wage of their group, give each region's
# part of the wages. Average wages are taken to be a mix of one skilled and one
# unskilled wage, the same for all migrants. The two wages are set so that skilled
# workers have the share of jobs in the labour force survey and, with nationals, the
# share of all wages in GTAP.
# region_of Function from ISO codes to model regions
# regions The model's regions, in order
# skilled_wages Share of skilled workers in the UAE's labour income (GTAP)
# population Persons by region in 2014, thousands
# sent All money sent home in 2014, USD million
# substitution,origins,response Parameters of (3.1) to (3.3)
read_people <- function(folder, region_of, regions, skilled_wages, population, sent = 29000,
                        national_jobs = 0.045, national_residents = 1085, growth = 2.7,
                        skilled_jobs = c(nationals = 0.676, migrants = 0.337),
                        substitution = 8, origins = 20, response = 10) {
  who <- utils::read.csv(file.path(folder, "uae_residents.csv"))
  wage <- utils::read.csv(file.path(folder, "uae_wages_2008.csv"))
  wage <- stats::setNames(wage$aed_per_month, wage$wage_group)
  who$region <- region_of(who$iso3)
  if (anyNA(who$region)) stop("No region for: ", paste(who$country[is.na(who$region)], collapse = ", "))
  jobs <- (1 - national_jobs) * who$residents / sum(who$residents)
  pay <- wage[who$wage_group]
  bill <- c(nationals = national_jobs * wage[["nationals"]], migrants = sum(jobs * pay))
  mix <- function(low) {
    skilled <- function(high) pmin(pmax((pay - low) / (high - low), 0.02), 0.98)
    high <- stats::uniroot(function(h) sum(jobs * skilled(h)) / sum(jobs) - skilled_jobs[["migrants"]], c(low + 100, 1e5))$root
    s <- skilled(high)
    # Clipped shares: scale, so that each group keeps its average wage
    scale <- pay / (s * high + (1 - s) * low)
    q <- skilled_jobs[["nationals"]]
    list(low = low, high = high, skilled = jobs * s * high * scale, unskilled = jobs * (1 - s) * low * scale,
         national = bill[["nationals"]] * prop.table(c(unsklab = (1 - q) * low, sklab = q * high)))
  }
  share <- function(low) with(mix(low), (sum(skilled) + national[["sklab"]]) / sum(bill))
  lows <- seq(300, 3100, 20)
  low <- lows[which.min(abs(vapply(lows, share, 0) - skilled_wages))]
  x <- mix(low)
  by_region <- function(v) { out <- stats::setNames(rep(0, length(regions)), regions); s <- tapply(v, who$region, sum); out[names(s)] <- s; out }
  wages <- cbind(unsklab = by_region(x$unskilled), sklab = by_region(x$skilled))
  # Money sent home: recorded for three countries, the rest by wages
  known <- utils::read.csv(file.path(folder, "uae_money_sent.csv"))
  known <- known$usd_million[match(who$iso3, known$iso3)]
  paid <- x$skilled + x$unskilled
  rest <- ifelse(is.na(known), paid, 0)
  sent <- by_region(ifelse(is.na(known), (sent - sum(known, na.rm = TRUE)) * rest / sum(rest), known))
  persons <- by_region(who$residents) * (population[["uae"]] - national_residents) / sum(who$residents)
  list(host = "uae", growth = growth,
       nationals = x$national / (colSums(wages) + x$national),
       wage_share = t(t(wages) / colSums(wages)),
       sent = unname(sent), persons = unname(persons), population = as.numeric(population[regions]),
       sign = substitution, sigm = origins, supm = response,
       check = c(skilled_share_reached = share(low), skilled_share_gtap = skilled_wages, wage_unskilled = low, wage_skilled = x$high,
                 average_wage = sum(bill), nationals_part = bill[["nationals"]] / sum(bill)))
}

# The foreign assets of the UAE's governments
#
# Their income from abroad in 2014 is the IMF's figure. `from_oil` is the fall in what they
# placed abroad for each dirham of hydrocarbon revenue lost between 2013 and 2015.
# direct_share Part of the UAE's direct investment abroad that the state holds
# offset Fall in private saving for each dollar that the state saves
# saving Net saving abroad in 2014, USD million. NULL: the IMF's figure
read_state <- function(folder, direct_share = 0.5, from_oil = NULL, from_assets = 1, offset = 1, saving = NULL) {
  x <- utils::read.csv(file.path(folder, "uae_state_finances.csv"))
  at <- function(v, y) x[[v]][x$year == y]
  if (is.null(from_oil)) from_oil <- (at("foreign_assets_acquired", 2013) - at("foreign_assets_acquired", 2015)) /
      (at("hydrocarbon_revenue", 2013) - at("hydrocarbon_revenue", 2015))
  if (is.null(saving)) saving <- 1000 * at("foreign_assets_acquired", 2014) / DIRHAMS
  list(region = "uae", income = 1000 * at("investment_income", 2014) / DIRHAMS, direct_share = direct_share,
       from_oil = from_oil, from_assets = from_assets, offset = offset, saving = saving)
}
