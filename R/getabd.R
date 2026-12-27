# Runs GETAB-D on the platform. It has GTAP-RD's production and trade. It adds what
# neither GTAP-RD nor GDyn has: which country owns capital in which other country, migrant
# workers in the UAE who follow wages and send money home, and the foreign assets of
# the UAE's governments.
#
# FDI is inside this model, so the FDI settings of fdi_link() do not apply to it.

#' Build a GETAB-D dataset next to those of GTAP-RD and GDyn
#'
#' Production, trade, growth rates and FDI stocks come from the GTAP-RD dataset, and what
#' each region owns abroad from the GDyn dataset. GETAB-D also has two parts on the
#' country under study: migrant workers and the foreign assets of its governments.
#' For the United Arab Emirates, their data come with the package, in `extdata/getabd`.
#' For another country, give your own or leave the parts out.
#' @param dataset Result of build_dataset()
#' @param gdyn Result of build_gdyn_dataset() for the same regions and sectors
#' @param people Data on migrant workers. `"package"` uses the package's data for the
#'   UAE and leaves this part out for other countries, and `NULL` always leaves it
#'   out. Otherwise a list with
#'   * `host`: the region code of the country,
#'   * `growth`: growth of the number of nationals, percent a year,
#'   * `nationals`: their share in the wages of unskilled and of skilled workers,
#'   * `wage_share`: matrix of home region by skill with the share of each home
#'     region in the wages of migrants, so that each column adds up to 1,
#'   * `sent`: money sent home by region, USD million,
#'   * `persons`: migrants by home region, and `population` by region, thousands,
#'   * `sign`, `sigm`, `supm`: how easily nationals and migrants, and migrants from
#'     different regions, replace each other, and how strongly the number of migrants
#'     responds to wages.
#' @param state Data on the foreign assets of the country's governments. `"package"`
#'   and `NULL` as for `people`, or a list with
#'   * `region`: the region code,
#'   * `income`: income from foreign assets, and `saving`: net saving abroad, USD million,
#'   * `direct_share`: part of the country's direct investment abroad that the state holds,
#'   * `from_oil`, `from_assets`: the share it saves of a change in income from oil
#'     and from its assets,
#'   * `offset`: the fall in private saving for each dollar that the state saves.
#' @param inflow Net FDI inflow in the base year for regions where it is known, USD
#'   million, as a named vector. `"package"` uses the official figure for the UAE.
#' @param receipts Yearly income from abroad that GTAP's data leave out, USD million, as a
#'   named vector. With state-held assets it is worked out from the recorded saving of the
#'   state. Give the same amount to datasets without them to compare the two fairly.
#' @return A dataset for run_baseline() and run_model()
#' @seealso example_dataset() for a small GETAB-D dataset that needs no GTAP data
#' @export
#' @examples
#' \dontrun{
#' # `dataset` is from build_dataset() and `gdyn` from build_gdyn_dataset()
#' getabd <- build_getabd_dataset(dataset, gdyn)
#' # Without the two parts on one country
#' plain <- build_getabd_dataset(dataset, gdyn, people = NULL, state = NULL, inflow = NULL)
#' }
build_getabd_dataset <- function(dataset, gdyn, people = "package", state = "package", inflow = "package", receipts = NULL) {
  if (!identical(dataset$name, gdyn$name)) stop("The GDyn dataset is for another dataset")
  if (is.null(dataset$fdi)) stop("GETAB-D needs figures for foreign direct investment")
  d <- dataset$files$gtapdata
  sets <- dataset$sets
  mapping <- mapping_of(dataset)
  own <- ownership_from_gdyn(gdyn$files, capital_income(d$evos, sets), apply(dataset$fdi, 2:3, sum))
  own$inflow <- if (from_package(inflow)) c(uae = UAE_FDI_INFLOW)["uae" %in% sets$reg] else inflow
  if (!length(own$inflow)) own$inflow <- NULL
  own$extra <- receipts
  # The package's data are for the United Arab Emirates
  uae <- identical(names(country_of(dataset)), "uae")

  # The state's saving follows income from oil and gas, so these need a sector of their own
  oil <- unname(mapping$sectors["oil"])
  alone <- all(names(mapping$sectors)[mapping$sectors == oil] %in% c("oil", "gas"))
  own$people <- if (!from_package(people)) people else if (uae) uae_people(dataset, mapping)
  own$state <- if (!from_package(state)) state else if (uae) {
    read_state(getabd_inputs(), from_oil = if (!alone) 0)
  }
  make_getabd_dataset(dataset, own, paste0("a_", oil), if (!alone && !is.null(own$state)) paste(
    "Oil and gas share a sector with other products here, so the saving of", in_text(country_of(dataset)),
    "governments does not follow oil income."))
}

from_package <- function(x) identical(x, "package")
getabd_inputs <- function() system.file("extdata/getabd", package = "UAEopenCepa", mustWork = TRUE)

# The UAE's migrant workers, for any regions and sectors
uae_people <- function(dataset, mapping) {
  d <- dataset$files$gtapdata
  sets <- dataset$sets
  countries <- utils::read.csv(system.file("extdata/countries_gtap.csv", package = "UAEopenCepa"))
  region_of <- function(iso3) unname(mapping$regions[countries$gtap[match(iso3, countries$iso3)]])
  paid <- rowSums(array(d$evos, lengths(sets[c("endw", "acts", "reg")]))[, , match("uae", sets$reg)])
  paid <- paid[match(c("unsklab", "sklab"), sets$endw)]
  population <- 1000 * stats::setNames(as.vector(d$pop), sets$reg)
  read_people(getabd_inputs(), region_of, sets$reg, paid[2] / sum(paid), population)
}

# `own` is the result of ownership_from_gdyn() or its like, with the parts on people and state
make_getabd_dataset <- function(dataset, own, oil, limits = NULL) {
  d <- dataset$files$gtapdata
  out <- dataset
  out$model <- "GETAB-D"
  out$statements <- tablo_read(system.file("model/getabd.tab", package = "UAEopenCepa"))
  out$files <- getabd_data(dataset$files, dataset$sets, own, oil, names(country_of(dataset)))
  out$accounts <- d[c("vcif", "evos", "vkb", "vdep")]
  out$exogenous <- GETABD_EXOGENOUS
  out$growth$nationals <- if (is.null(own$people)) 0 else own$people$growth
  out$modules <- c(people = !is.null(own$people), state = !is.null(own$state))
  out$limits <- c(dataset$limits, getabd_limits(country_of(dataset), out$modules), limits)
  out$citation <- paste(dataset$citation, GETABD_CITATION)
  out
}

# Net FDI inflow of the UAE in 2014, USD million: the stock at the end of 2014 less that at
# the end of 2013, Federal Competitiveness and Statistics Centre. Without it, the
# baseline's FDI in the UAE at the end of 2023 is about half too high.
UAE_FDI_INFLOW <- 11077

GETABD_CITATION <- paste(
  "Model: BRASS Digital Lab (2026). GETAB-D: The Global Economy, Trade, Assets and Bilateral-investment Dynamic Model.")
# Shown in every report on a GETAB-D run
getabd_limits <- function(country, modules) {
  the <- in_text(country)
  uae <- names(country) == "uae"
  c(paste("GETAB-D is a new model that has not been reviewed by others. In a test against trade and foreign investment from 2014",
          "to 2023, it did not predict them better than GTAP-RD."),
    if (modules[["people"]]) c(
      paste("In GETAB-D, more migrant workers come to", the, "when wages there rise. GDP can then grow while GDP per person falls,",
            "so read real GDP, GDP per person and the income of nationals together."),
      paste0("The income of nationals in GETAB-D is an upper limit: it counts all of ", the, "'s income apart from migrants' wages ",
             "as income of nationals.")),
    if (uae && all(modules)) c(
      paste("GETAB-D's figures on residents by nationality (2014) and wages by nationality (2008) are not official statistics",
            "of those years, and the saving of the UAE's governments rests on two years of data."),
      paste("GTAP's data leave out much of the UAE's surplus with the rest of the world. GETAB-D adds receipts from abroad, about 15%",
            "of GDP in 2014, so that the recorded saving of the UAE's governments fits.")))
}

# ---- Closure and yearly solution ---------------------------------------------------

# What the baseline finds and every scenario repeats: productivity, and the supply of
# migrants, the population and the state's saving apart from their responses
getabd_carried <- function(m) {
  others <- setdiff(m$sets$reg, m$sets$mhst)
  c(var_index(m, "afelabreg"),
    if (m$data$dmig == 1) c(var_index(m, "popx"), var_index(m, "labx", NULL, others), var_index(m, "migreg"), var_index(m, "mixc")),
    if (m$data$dsta == 1) var_index(m, "sgshift"))
}

GETABD_RULES <- list(
  carried = getabd_carried, target = "qgdpfpc",
  growth = function(m, growth, y, policy) {
    regions <- m$sets$reg
    labour <- m$sets$endwl
    nationals <- var_index(m, "qnw")
    spenders <- regions[m$data$save < 0]
    at <- c(var_index(m, "time"), nationals, if (length(spenders)) var_index(m, "dpsavx", spenders))
    # Overspending fades as in GDyn
    value <- c(1, rep(growth$nationals, length(nationals)), rep(-LESS_OVERSPENDING, length(spenders)))
    # In a scenario, people and workers move, so their numbers are results
    if (!policy || m$data$dmig == 0) {
      at <- c(at, var_index(m, "pop"), var_index(m, "qe", labour, NULL))
      value <- c(value, growth$population[regions, y], growth$labour[labour, regions, y])
    }
    list(at = at, value = value, target = growth$gdp_per_person[regions, y])
  },
  solve = function(m, dataset, policy, invest, shocks, steps, swaps = NULL) {
    if (length(invest)) stop("Investment cannot be given in GETAB-D")
    if (!policy) swaps <- list(list(out = var_index(m, "afelabreg"), into = var_index(m, "qgdpfpc")))
    tablo_solve(m, getabd_closure(m, swaps, policy = policy), shocks, steps = steps)
  },
  start_levels = function(m) getabd_start_levels(m),
  next_levels = function(before, m, solution) getabd_next_levels(before, m, solution),
  next_files = identity
)

# A rise in investment between two countries, from investment measures. Investors see a lower
# cost of investing there. It is set so that, with the same returns, their holdings would
# rise by the given percentage in the long run, compared with their holdings elsewhere.
getabd_fdi_shocks <- function(m, dataset, schedules, year) {
  if (!any(schedules$measure == "fdi")) return(NULL)
  stocks <- dataset$fdi
  rise <- function(year) {
    # The model has one figure for all sectors: the average, by what investors own now
    cut <- cut_in_year(schedules, "fdi", year, dataset$sets)
    total <- apply(stocks, 2:3, sum)
    ifelse(total > 0, apply(stocks * as.vector(cut), 2:3, sum) / total, 0) / 100
  }
  change <- (1 + rise(year)) / (1 + rise(year - 1))
  k <- which(abs(change - 1) > 1e-9)
  list(at = var_index(m, "tinv")[k], value = 100 * (change[k]^(-1 / m$data$th2) - 1))
}

# ---- Results -----------------------------------------------------------------------

# The same measures as start_levels(), who owns what, and the people of the country under study
getabd_start_levels <- function(m) {
  d <- m$data
  s <- m$sets
  by <- function(x, sets, keep) apply(array(x, lengths(s[sets]), dimnames = s[sets]), keep, sum)
  one <- function(...) array(100, lengths(list(...)), dimnames = list(...))
  spent <- by(d$utp, c("comm", "users", "reg"), 2:3)
  hosts <- s$mhst
  measured(m, c(list(
    gdp = by(d$gdp, "reg", 1),
    exports = by(d$xf, c("comm", "reg", "reg"), 2),
    imports = by(d$xc, c("comm", "reg", "reg"), 3),
    consumption = spent["hhld", ],
    welfare = by(d$income, "reg", 1),
    consumer_prices = drop(one(s$reg)),
    real_wage = one(s$endwl, s$reg),
    output = by(d$mks, c("comm", "acts", "reg"), 2:3),
    employment = one(s$acts, s$reg),
    jobs_unskilled = one(s$acts, s$reg),
    jobs_skilled = one(s$acts, s$reg),
    investment = spent["invt", ],
    capital = {
      paid <- by(d$fcs, c("endw", "acts", "reg"), 1:3)["capital", , ]
      sweep(paid, 2, as.vector(d$vk) / colSums(paid), "*")
    },
    trade = array(d$xf, lengths(s[c("comm", "reg", "reg")]), dimnames = s[c("comm", "reg", "reg")]),
    tariff_revenue = by(d$xm - d$xc, c("comm", "reg", "reg"), 3),
    population = drop(one(s$reg)),
    gdp_per_person = drop(one(s$reg)),
    migrant_workers = drop(one(hosts)),
    nationals_income = drop(one(hosts)),
    capital_price = drop(one(s$reg)),
    trust_price = 100),
    getabd_holdings(m, one(s$reg), 100)))
}

# Without data on migrants, there is nothing to say about them or about nationals
measured <- function(m, levels) {
  if (m$data$dmig == 1) levels else levels[setdiff(names(levels), c("migrant_workers", "nationals_income"))]
}

# Who owns capital where, in base-year prices of capital goods. `direct` is investor x host
# and holds what private owners and governments own.
getabd_holdings <- function(m, price, trust_price) {
  d <- m$data
  r <- m$sets$reg
  at <- match(m$sets$stat, r)
  direct <- matrix(d$wdir, length(r), dimnames = list(investor = r, host = r))
  direct[at, ] <- direct[at, ] + d$wstd
  direct <- sweep(direct, 2, as.vector(price) / 100, "/")
  trust <- d$wtro
  trust[at] <- trust[at] + d$wstt
  list(
    direct = direct,
    foreign_owned = stats::setNames(colSums(direct) + d$wtrh / (as.vector(price) / 100), r),
    assets_abroad = stats::setNames(rowSums(direct) + trust / (trust_price / 100), r))
}

getabd_next_levels <- function(before, m, solution) {
  s <- m$sets
  labour <- s$endwl
  change <- function(v) get_result(m, solution, v)
  grow <- function(level, percent) {
    level[] <- level * (1 + as.vector(percent) / 100)
    level
  }
  deflate <- function(value, price) 100 * ((100 + value) / (100 + price) - 1)
  prices <- change("ppriv")
  used <- change("qfe")
  wages <- array(m$data$fcp, lengths(s[c("endw", "acts", "reg")]), dimnames = s[c("endw", "acts", "reg")])[labour, , ]
  parts <- change("qgdpc")
  migrants <- matrix(m$data$mwat, length(labour))
  capital_price <- grow(before$capital_price, change("pinv"))
  trust_price <- before$trust_price * (1 + change("ptrust") / 100)
  migrants_here <- m$data$dmig == 1
  measured(m, c(list(
    gdp = grow(before$gdp, change("qgdpf")),
    exports = grow(before$exports, parts[, "expo"]),
    imports = grow(before$imports, parts[, "impo"]),
    consumption = grow(before$consumption, deflate(change("yp"), prices)),
    welfare = grow(before$welfare, change("yev")),
    consumer_prices = grow(before$consumer_prices, prices),
    real_wage = grow(before$real_wage, deflate(change("pe")[labour, ], rep(prices, each = length(labour)))),
    output = grow(before$output, change("qo")),
    employment = grow(before$employment, apply(wages * used[labour, , ], 2:3, sum) / apply(wages, 2:3, sum)),
    jobs_unskilled = grow(before$jobs_unskilled, used["unsklab", , ]),
    jobs_skilled = grow(before$jobs_skilled, used["sklab", , ]),
    investment = grow(before$investment, change("qinv")),
    capital = grow(before$capital, used["capital", , ]),
    trade = grow(before$trade, change("qxs")),
    tariff_revenue = stats::setNames(colSums(matrix(m$data$xm - m$data$xc, ncol = length(s$reg))), s$reg),
    population = grow(before$population, change("pop")),
    gdp_per_person = grow(before$gdp_per_person, change("qgdpfpc")),
    # Both skills, weighted by their wages
    migrant_workers = if (migrants_here) grow(before$migrant_workers, colSums(migrants * change("qmt")) / colSums(migrants)),
    nationals_income = if (migrants_here) grow(before$nationals_income, change("rnat")),
    capital_price = capital_price,
    trust_price = trust_price),
    getabd_holdings(m, capital_price, trust_price)))
}

# FDI by investor and host for the Investment screen. The model does not follow it by sector.
getabd_fdi <- function(baseline, policy, regions) {
  rows <- lapply(names(policy), function(y) {
    b <- baseline[[y]]$direct
    x <- expand.grid(dimnames(b), stringsAsFactors = FALSE)
    x <- cbind(year = as.integer(sub("y", "", y)), sector = "all", x, baseline = as.vector(b), model = as.vector(policy[[y]]$direct - b))
    x[x$baseline > 0 & (x$investor %in% regions | x$host %in% regions), ]
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

getabd_fdi_rows <- function(baseline, policy) {
  with_change(do.call(rbind, lapply(names(policy), function(y) {
    one <- function(measure, side) data.frame(
      measure = measure, year = as.integer(sub("y", "", y)), region = colnames(baseline[[y]]$direct), item = "", partner = "",
      baseline = unname(side(baseline[[y]]$direct)), policy = unname(side(policy[[y]]$direct)))
    rbind(one("fdi_in", colSums), one("fdi_out", rowSums))
  })))
}

# ---- How far the results depend on the settings ------------------------------------------

# Two other sets of the parameters that matter most. Each moves four of them by one standard
# error in the direction of a weaker or stronger response: GTAP's trade elasticities (0.25,
# in logarithms), and the choice between home and abroad (0.8), among hosts (0.63), and
# how fast returns fall as capital grows (0.35). The response of migrants to wages goes to the ends
# of what fits McKenzie, Theoharides and Yang (2014), 4 and 30 around 10.
GETABD_VARIANTS <- list(
  weaker = list(trade = exp(-0.25), home = exp(-0.8), hosts = exp(-0.63), returns = exp(0.35), migrants = 4),
  stronger = list(trade = exp(0.25), home = exp(0.8), hosts = exp(0.63), returns = exp(-0.35), migrants = 30))
GETABD_RANGE <- c("gdp", "gdp_per_person", "nationals_income", "consumption", "welfare", "exports", "investment")

# `times` multiplies the usual response, but the migrants' response is given itself
getabd_variant <- function(dataset, variant) {
  v <- GETABD_VARIANTS[[variant]]
  with_responses(dataset, c(v[names(v) != "migrants"], migrants = v$migrants / dataset$files$getparm$supm))
}

#' Add what is needed for a range of results to GETAB-D's baseline
#'
#' Solves the baseline again with weaker and with stronger responses. run_model() can then
#' show how far a scenario's results depend on them.
#' @param baseline Result of run_baseline() for `dataset`
#' @param dataset Result of build_getabd_dataset()
#' @param progress Function called with a message after each year
#' @return The baseline, with its two variants
#' @seealso parameter_sets() for a range over many sets of parameters
#' @export
#' @examples
#' \donttest{
#' economy <- example_dataset(years = 2025:2027)
#' quiet <- function(...) NULL
#' baseline <- add_range(run_baseline(economy, 2025:2027, progress = quiet), economy, quiet)
#' cuts <- tariff_schedule("boreal", "alba", start = 2026)
#' run <- run_model(economy, baseline, cuts, "Tariff cuts", progress = quiet, range = TRUE)
#' responses_table(run, "alba", 2027)
#' }
add_range <- function(baseline, dataset, progress = message) {
  if (model_name(dataset) != "GETAB-D") stop("Only GETAB-D has a range")
  baseline$variants <- lapply(stats::setNames(names(GETABD_VARIANTS), names(GETABD_VARIANTS)), function(v) {
    one <- run_baseline(getabd_variant(dataset, v), baseline$years, progress = progress)
    list(productivity = one$productivity, levels = lapply(one$levels, function(l) l[intersect(GETABD_RANGE, names(l))]))
  })
  baseline
}

# The scenario solved with weaker and stronger responses, next to `policy`, the usual one
getabd_range <- function(dataset, baseline, policy, schedules, steps, progress) {
  solved <- lapply(names(baseline$variants), function(v) {
    simulate(getabd_variant(dataset, v), baseline$years, schedules, baseline$variants[[v]]$productivity, steps, progress)$levels
  })
  names(solved) <- names(baseline$variants)
  rows <- lapply(names(policy), function(y) do.call(rbind, lapply(intersect(GETABD_RANGE, names(policy[[y]])), function(measure) {
    percent <- function(x, b) unname(100 * (x[[y]][[measure]] / b[[y]][[measure]] - 1))
    data.frame(measure = measure, year = as.integer(sub("y", "", y)), region = names(policy[[y]][[measure]]),
               weaker = percent(solved$weaker, baseline$variants$weaker$levels), used = percent(policy, baseline$levels),
               stronger = percent(solved$stronger, baseline$variants$stronger$levels))
  })))
  do.call(rbind, rows)
}
