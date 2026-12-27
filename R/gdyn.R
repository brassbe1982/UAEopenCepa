# GDyn, the dynamic GTAP model of Ianchovichina and McDougall (2000), version 3.6.
# It differs from GTAP-RD in who owns capital. Each region's savings buy capital
# at home or shares in a global trust, which owns the foreign part of every
# region's capital. So part of the income from capital goes abroad. Investors
# also adjust slowly to differences in returns, through what they expect.
#
# The model file is GTAP's own (gdyn_v36.tab). This file builds its data, chooses
# what is fixed in each run, and reads the results.

#' Build a GDyn dataset next to a GTAP-RD dataset
#'
#' GTAP's GDyn data for the same base year has the same trade and production as
#' the standard GTAP 10 data. It adds who owns capital, the rates of return and
#' the settings for investors. The regions, sectors, growth rates and foreign
#' investment figures come from the GTAP-RD dataset, so that both models start
#' from the same economy.
#' @param dataset Result of build_dataset()
#' @param baseline The GTAP-RD baseline of `dataset`, from run_baseline(). GDyn's
#'   baseline follows its investment: with GDyn's own settings, investment in the
#'   UAE grows to more than half of GDP.
#' @param database Folder with GTAP's GDyn data (gddat.har, gdpar.har,
#'   gdpextra.har and gdset.har)
#' @param model Folder with gdyn_v36.tab
#' @param mapping The mapping that `dataset` was built with, from read_mapping()
#' @param earlier Folder with the 2011 GTAP 10 data, if `dataset` was built with it
#' @return A dataset for run_baseline() and run_model()
#' @references
#' Ianchovichina, E., and Walmsley, T. L., editors (2012). *Dynamic Modeling and Applications
#' for Global Economic Analysis*. Cambridge University Press. \doi{10.1017/CBO9781139059923}
#' @export
#' @examples
#' \dontrun{
#' # `dataset` is from build_dataset(). The two folders hold files from GTAP.
#' baseline <- run_baseline(dataset, 2015:2035)
#' gdyn <- build_gdyn_dataset(dataset, baseline, "gdyn-data/2014", "gdyn-model")
#' }
build_gdyn_dataset <- function(dataset, baseline, database, model, mapping = read_mapping(), earlier = NULL) {
  read <- function(f) HARr::read_har(file.path(database, f))
  sets <- read("gdset.har")
  data <- read("gddat.har")
  if (!is.null(earlier)) data <- correct_uae_oil(data, HARr::read_har(file.path(earlier, "basedata.har")))
  source <- list(sets = sets, data = data, gdyn = list(parameters = read("gdpar.har"), extra = read("gdpextra.har")))
  gdyn_from_source(source, mapping, dataset, baseline, without_volumes(tablo_read(file.path(model, "gdyn_v36.tab"))))
}

# `source` as from read_source(), and `statements` GDyn's equations
#' @rdname platform-helpers
#' @export
gdyn_from_source <- function(source, mapping, dataset, baseline, statements) {
  maps <- mapping_groups(mapping, source$sets)
  if (!identical(levels(maps$reg), dataset$sets$reg) || !identical(levels(maps$comm), dataset$sets$comm)) {
    stop("The mapping is not the one of the GTAP-RD dataset")
  }
  data <- source$data
  data[names(source$gdyn$data)] <- source$gdyn$data
  files <- group_gdyn(data, source$gdyn$parameters, source$gdyn$extra, source$sets, maps)
  make_gdyn_dataset(dataset, baseline, files, statements)
}

make_gdyn_dataset <- function(dataset, baseline, files, statements) {
  if (!identical(baseline$dataset, dataset$name)) stop("The baseline is for another dataset")
  m <- tablo_load(statements, files)
  tariff <- tariff_rates(m)
  if (max(abs(tariff - dataset$tariff)) > 0.01) stop("The two datasets have different tariffs")
  out <- dataset
  out$model <- "GDyn"
  out$statements <- statements
  out$files <- files
  out$accounts <- dataset$files$gtapdata[c("vcif", "evos", "vkb", "vdep")]
  out$exogenous <- GDYN_EXOGENOUS
  out$growth$investment <- investment_growth(dataset, baseline)
  out$tariff <- tariff
  out$limits <- c(dataset$limits, GDYN_LIMITS)
  out$citation <- paste(dataset$citation, GDYN_CITATION)
  out
}

# Investment growth of the GTAP-RD baseline, percent a year
investment_growth <- function(dataset, baseline) {
  start <- start_levels(tablo_load(dataset$statements, dataset$files))$investment
  level <- cbind(start, sapply(baseline$levels, function(l) l$investment[names(start)]))
  growth <- 100 * (level[, -1] / level[, -ncol(level)] - 1)
  dimnames(growth) <- list(names(start), names(baseline$levels))
  growth
}

GDYN_CITATION <- paste(
  "Model: Ianchovichina, E., & McDougall, R. (2000). Theoretical Structure of Dynamic GTAP.",
  "GTAP Technical Paper 17.")
# Shown in every report on a GDyn run
GDYN_LIMITS <- c(
  paste("GDyn's baseline has the same GDP as GTAP-RD's baseline and nearly the same investment. With GDyn's own settings,",
        "investment in the UAE would grow to more than half of GDP. The same adjustment to investors' expectations is in every scenario."),
  paste("In the 2014 data, households in Egypt, Pakistan, Ukraine, Viet Nam and the United Kingdom spend more than their",
        "income. In GDyn, this overspending falls by 20% a year, because these households would otherwise sell all they own."),
  paste("Natural resources are fixed in GDyn, so the UAE's oil output barely responds to an agreement. In GTAP-RD, it",
        "follows prices."),
  paste("GDyn's figures for assets held abroad come from GTAP's estimates for 2014. They do not include what is known about",
        "the UAE's sovereign wealth funds."))

# The model file ends with equations that only add up trade and production
# volumes for GTAP's own summary tables. Leaving them out changes no result.
without_volumes <- function(statements) {
  Filter(function(s) !grepl("(^|[^a-z_])(p_)?(dq[a-z]+|dtot)\\b", s$text), statements)
}

# ---- Data ------------------------------------------------------------------------

# Which sets each header uses, in order. p = sectors and capital goods.
V6_SETS <- list(
  evfa = "epr", evoa = "er", vfm = "epr",
  vdfa = "cpr", vdfm = "cpr", vifa = "cpr", vifm = "cpr",
  vdga = "cr", vdgm = "cr", viga = "cr", vigm = "cr", vdpa = "cr", vdpm = "cr", vipa = "cr", vipm = "cr",
  vims = "crr", viws = "crr", vxmd = "crr", vxwd = "crr", vst = "mr", vtwr = "mcrr",
  save = "r", vkb = "r", vdep = "r", pop = "r", dpsm = "r", yqhf = "r", yqht = "r", yqtf = "r")

# Follows aggdat.tab, aggpar.tab and aggdext.tab, GTAP's own programs for GDyn
group_gdyn <- function(old, parameters, extra, sets, maps) {
  regions <- maps$reg
  goods <- maps$comm
  endw <- c("land", "unsklab", "sklab", "capital", "natres")
  by <- list(r = regions, c = goods, p = factor(c(as.character(goods), "cgds"), c(levels(goods), "cgds")),
             e = factor(maps$endw, endw), m = droplevels(goods[sets$marg]))
  data <- lapply(stats::setNames(names(V6_SETS), names(V6_SETS)), function(h) {
    group_sum(old[[h]], lapply(strsplit(V6_SETS[[h]], "")[[1]], function(s) by[[s]]))
  })
  data$dpsm <- data$dpsm / as.vector(table(regions))
  # As in group_data(): the model divides by total use
  for (buyer in list(c("vdga", "vdgm", "viga"), c("vdpa", "vdpm", "vipa"))) {
    none <- data[[buyer[1]]] + data[[buyer[3]]] == 0
    data[[buyer[1]]][none] <- data[[buyer[2]]][none] <- 1e-6
  }

  average <- function(value, weight) rowsum(value * weight, regions)[, 1] / rowsum(weight, regions)[, 1]
  capital <- old$vkb
  returns <- old$rrge * capital
  income <- old$yqhf + old$yqtf
  at_home <- old$yqhf / income * capital
  foreign <- old$yqtf / income * capital
  abroad <- old$yqht / sum(old$yqht) * sum(foreign)
  settings <- list(
    rgfx = average(extra$rgfx, returns), lrge = average(extra$lrge, returns), lrrg = average(extra$lrrg, returns),
    lkht = average(extra$lkht, capital),
    rwqh = average(extra$rwqh, at_home + abroad), rwqf = average(extra$rwqf, at_home + foreign))
  data$khat <- average(old$khat, capital)
  data$rrgt <- average(old$rrgt, capital)
  # The expected return that explains the investment in the data
  invested <- colSums(data$vdfa[, "cgds", ] + data$vifa[, "cgds", ])
  data$rrge <- data$rrgt * exp(settings$rgfx / settings$lrrg *
                                 ((invested - data$vdep) / data$vkb - data$khat))
  data$dver <- 5

  sectors <- names(goods)
  by_region <- function(value, weight) {
    groups <- list(goods, regions)
    total <- group_sum(weight, groups)
    ifelse(total > 0, group_sum(value * weight, groups) / total, group_sum(value, groups) / group_sum(value * 0 + 1, groups))
  }
  world <- function(value, weight) {
    rowsum(as.vector(value[sectors]) * weight[sectors], goods)[, 1] / rowsum(weight[sectors], goods)[, 1]
  }
  households <- old$vdpa + old$vipa
  imports <- apply(old$vifa, 1, sum) + rowSums(old$vipa) + rowSums(old$viga)
  all_use <- imports + apply(old$vdfa, 1, sum) + rowSums(old$vdpa) + rowSums(old$vdga)
  inputs <- apply(old$vdfa, 2, sum) + apply(old$vifa, 2, sum)
  list(
    gtapsets = list(h1 = levels(regions), h2 = levels(goods), h6 = endw, h9 = "cgds", hd0 = "capital",
                    marg = levels(by$m)),
    gtapdata = data,
    gtapparm = list(
      subp = by_region(parameters$subp, households), incp = by_region(parameters$incp, households),
      esbd = world(parameters$esbd, all_use), esbm = world(parameters$esbm, imports),
      esbv = c(world(parameters$esbv, apply(old$evfa, 2, sum)), cgds = 1),
      esbt = c(world(parameters$esbt, inputs), cgds = 0),
      # The defaults of GTAP's GDyn aggregation
      etre = stats::setNames(c(-1, -2, -2, -2, -0.001), endw), slug = stats::setNames(c(1, 0, 0, 0, 1), endw)),
    gtapparmk = settings)
}

# ---- Closure and solution ----------------------------------------------------------

# Fixed in every run, together with capital's productivity and the supply of
# land, labour and natural resources. Three things follow from the other
# equations and are left free as checks: walraslack, wtrustslack and dtbal.
GDYN_EXOGENOUS <- c(
  "afereg", "afesec", "ao", "af", "avareg", "avadiff", "ams", "atall", "atd", "atf", "atm", "ats", "au",
  "dppriv", "dpgov", "dpsave", "endwslack", "incomeslack", "profitslack", "tradslack", "pfactwld", "pop",
  "time", "sqk", "sqkworld", "srorge", "sdrort", "sdrorw", "sqcgdsworld", "sdkhat", "swq_f", "swqh", "swqhf",
  "swqht", "empl", "sdtbalworld", "tm", "tms", "tx", "txs", "to", "tp", "tf", "tfd", "tfm", "tgd", "tgm", "tpd", "tpm")

# The baseline fixes GDP and finds productivity. It also fixes how fast each
# region's investment grows (sqcgdsreg), and finds what investors must expect for
# that (srorge). World investment has to equal world saving, so a common part
# (sqcgdsworld) is free, and expectations in one region, `anchor`, stay as they are.
# Policy runs take productivity and expectations from the baseline.
gdyn_closure <- function(m, exogenous, policy) {
  at <- c(unlist(lapply(exogenous, function(v) var_index(m, v))),
          var_index(m, "afe", "capital", NULL, NULL), var_index(m, "qo", setdiff(m$sets$endw_comm, "capital"), NULL))
  if (!policy) {
    anchor <- m$sets$reg[which.max(m$data$vk)]
    at <- c(setdiff(at, c(var_index(m, "afereg"), var_index(m, "sqcgdsworld"),
                      var_index(m, "srorge", setdiff(m$sets$reg, anchor)))),
            var_index(m, "qgdp"), var_index(m, "sqcgdsreg"))
  }
  sort(at)
}

# Solves one year. Regions in `invest` have a given investment, which is a shock
# to qcgds. Capital in GDyn builds up during the year, so it depends on when in the
# year investment changes. Fixing investment would change that timing, and with it
# the capital stock, also when the total stays the same. So what investors expect
# (srorge) is moved instead, until investment is what it should be.
solve_gdyn <- function(m, dataset, policy, invest, shocks, steps, swaps = NULL) {
  closure <- gdyn_closure(m, dataset$exogenous, policy)
  for (s in swaps) closure <- sort(c(setdiff(closure, s$out), s$into))
  # In some regions the assets held abroad become almost nothing within a year,
  # so levels move in logarithms and stay above zero
  solve <- function(shocks) tablo_solve(m, closure, shocks, steps = steps, positive = TRUE)
  if (!length(invest)) return(solve(shocks))

  wanted <- match(var_index(m, "qcgds", invest), shocks$at)
  target <- 1 + shocks$value[wanted] / 100
  shocks <- lapply(shocks, function(x) x[-wanted])
  expect <- match(var_index(m, "srorge", invest), shocks$at)
  given <- 1 + shocks$value[expect] / 100
  start <- m$data
  region <- match(invest, m$sets$reg)
  # How much investment follows expectations, from the investment rule
  response <- as.vector(start$lambrorg / (start$rorgflex * start$ikratio))[region]
  move <- m$memory$expectations
  if (is.null(move)) move <- numeric(length(invest))
  for (round in 1:6) {
    m$data <- start
    shocks$value[expect] <- 100 * (given * exp(move) - 1)
    solution <- solve(shocks)
    gap <- log(target / (1 + get_result(m, solution, "qcgds")[invest] / 100))
    if (max(abs(gap)) < 1e-5) break
    if (round > 1) {
      seen <- (last$gap - gap) / (move - last$move)
      ok <- is.finite(seen) & seen > response / 5 & seen < response * 5
      response[ok] <- seen[ok]
    }
    last <- list(gap = gap, move = move)
    if (round < 6) move <- move + gap / response
  }
  if (max(abs(gap)) > 1e-3) stop("No solution was found with the given investment in ", paste(invest, collapse = ", "))
  # The next year starts from the same change in expectations
  m$memory$expectations <- unname(move)
  solution
}

# In the 2014 data a few regions spend more than their income. If that went on, their
# households would sell all they own: Egypt's would have nothing left in 2033, and
# the model then has no solution. So the overspending, as a share of income, falls
# by this percentage each year, in the baseline and in every scenario.
LESS_OVERSPENDING <- 20

GDYN_RULES <- list(
  productivity = c("afereg", "srorge"), target = c("qgdp", "sqcgdsreg"), investment = "qcgds",
  growth = function(m, growth, y, policy) {
    regions <- m$sets$reg
    labour <- c("unsklab", "sklab")
    population <- growth$population[regions, y]
    spenders <- regions[m$data$save < 0]
    list(at = c(var_index(m, "time"), var_index(m, "pop"), var_index(m, "qo", labour, NULL),
                if (length(spenders)) var_index(m, "dpsave", spenders)),
         value = c(1, population, growth$labour[labour, regions, y], rep(-LESS_OVERSPENDING, length(spenders))),
         target = c(100 * ((1 + growth$gdp_per_person[regions, y] / 100) * (1 + population / 100) - 1),
                    growth$investment[regions, y]))
  },
  solve = function(...) solve_gdyn(...),
  start_levels = function(m) gdyn_start_levels(m),
  next_levels = function(before, m, solution) gdyn_next_levels(before, m, solution),
  # One dollar at least, so that a region without assets abroad can buy some again
  next_files = function(files) {
    files$gtapdata$yqht[] <- pmax(files$gtapdata$yqht, 1e-6)
    files
  }
)

# ---- Results -------------------------------------------------------------------------

# The same measures as start_levels(), and who owns the capital
gdyn_start_levels <- function(m) {
  d <- m$data
  s <- m$sets
  part <- function(x, ...) array(x, lengths(list(...)), list(...))
  goods <- s$trad_comm
  acts <- sub("^c_", "a_", goods)
  labour <- c("unsklab", "sklab")
  regions <- s$reg
  totals <- function(x) stats::setNames(as.vector(x), regions)
  trade <- part(d$vxwd, goods, regions, regions)
  list(
    gdp = totals(d$gdp),
    exports = totals(apply(trade, 2, sum)),
    imports = totals(d$viwregion),
    consumption = totals(colSums(part(d$vdpa + d$vipa, goods, regions))),
    welfare = totals(d$income),
    consumer_prices = totals(rep(100, length(regions))),
    real_wage = part(100, labour, regions),
    output = part(part(d$vom, s$nsav_comm, regions)[goods, ], acts, regions),
    employment = part(100, acts, regions),
    jobs_unskilled = part(100, acts, regions),
    jobs_skilled = part(100, acts, regions),
    investment = totals(d$reginv),
    capital = {
      paid <- part(part(d$vfm, s$endw_comm, s$prod_comm, regions)["capital", goods, ], acts, regions)
      sweep(paid, 2, as.vector(d$vk) / colSums(paid), "*")
    },
    trade = trade,
    tariff_revenue = totals(colSums(matrix(d$vims - d$viws, ncol = length(regions)))),
    foreign_owned = totals(d$wqtfirm),
    assets_abroad = totals(d$wqhtrust)
  )
}

gdyn_next_levels <- function(before, m, solution) {
  s <- m$sets
  goods <- s$trad_comm
  labour <- c("unsklab", "sklab")
  change <- function(v) get_result(m, solution, v)
  grow <- function(level, percent) {
    level[] <- level * (1 + as.vector(percent) / 100)
    level
  }
  deflate <- function(value, price) 100 * ((100 + value) / (100 + price) - 1)
  prices <- change("ppriv")
  used <- change("qfe")
  wages <- array(m$data$evfa, lengths(s[c("endw_comm", "prod_comm", "reg")]),
                 s[c("endw_comm", "prod_comm", "reg")])[labour, goods, ]
  employment <- apply(wages * used[labour, goods, ], 2:3, sum) / apply(wages, 2:3, sum)
  # Ownership is in base-year prices of capital goods, like investment
  owned <- function(level, v, price) grow(level, deflate(change(v), price))
  list(
    gdp = grow(before$gdp, change("qgdp")),
    exports = grow(before$exports, change("qxwreg")),
    imports = grow(before$imports, change("qiwreg")),
    consumption = grow(before$consumption, deflate(change("yp"), prices)),
    welfare = grow(before$welfare, change("yev")),
    consumer_prices = grow(before$consumer_prices, prices),
    real_wage = grow(before$real_wage, deflate(change("ps")[labour, ], rep(prices, each = 2))),
    output = grow(before$output, change("qo")[goods, ]),
    employment = grow(before$employment, employment),
    jobs_unskilled = grow(before$jobs_unskilled, used["unsklab", goods, ]),
    jobs_skilled = grow(before$jobs_skilled, used["sklab", goods, ]),
    investment = grow(before$investment, change("qcgds")),
    capital = grow(before$capital, used["capital", goods, ]),
    trade = grow(before$trade, change("qxs")),
    tariff_revenue = stats::setNames(colSums(matrix(m$data$vims - m$data$viws, ncol = length(s$reg))), s$reg),
    foreign_owned = owned(before$foreign_owned, "wqtf", change("pcgds")),
    assets_abroad = owned(before$assets_abroad, "wqht", change("pqtrust"))
  )
}
