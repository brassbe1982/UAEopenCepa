# Results are levels in USD million at base-year prices, or an index with the
# base year = 100. Each year's percentage changes move the level forward.

start_levels <- function(m) {
  d <- m$data
  s <- m$sets
  by <- function(x, sets, keep) {
    a <- array(x, lengths(s[sets]), dimnames = s[sets])
    apply(a, keep, sum)
  }
  one <- function(...) array(100, lengths(list(...)), dimnames = list(...))
  list(
    gdp = by(d$gdp, "reg", 1),
    exports = by(d$vfob, c("comm", "reg", "reg"), 2),
    imports = by(d$vcif, c("comm", "reg", "reg"), 3),
    consumption = by(d$vpp, c("comm", "reg"), 2),
    welfare = by(d$income, "reg", 1),
    consumer_prices = drop(one(s$reg)),
    real_wage = one(s$endwl, s$reg),
    output = by(d$makes, c("comm", "acts", "reg"), c(2, 3)),
    employment = one(s$acts, s$reg),
    jobs_unskilled = one(s$acts, s$reg),
    jobs_skilled = one(s$acts, s$reg),
    investment = by(d$vdip + d$vmip, c("comm", "reg"), 2),
    capital = capital_by_activity(d, s),
    trade = array(d$vfob, lengths(s[c("comm", "reg", "reg")]), dimnames = s[c("comm", "reg", "reg")]),
    tariff_revenue = by(d$vmsb - d$vcif, c("comm", "reg", "reg"), 3)
  )
}

# The capital stock, divided over activities by what each one pays for capital
capital_by_activity <- function(d, s) {
  paid <- array(d$evos, lengths(s[c("endw", "acts", "reg")]), dimnames = s[c("endw", "acts", "reg")])["capital", , ]
  sweep(paid, 2, as.vector(d$vkb) / colSums(paid), "*")
}

next_levels <- function(before, m, solution) {
  s <- m$sets
  change <- function(v) get_result(m, solution, v)
  grow <- function(level, percent) {
    level[] <- level * (1 + percent / 100)
    level
  }
  deflate <- function(value, price) 100 * ((100 + value) / (100 + price) - 1)
  # Hours worked by both skill groups, weighted by the wage bill
  wages <- array(m$data$evfp, lengths(s[c("endw", "acts", "reg")]), dimnames = s[c("endw", "acts", "reg")])
  wages <- wages[s$endwl, , , drop = FALSE]
  hours <- change("qfe")[s$endwl, , , drop = FALSE]
  employment <- apply(wages * hours, 2:3, sum) / apply(wages, 2:3, sum)

  list(
    gdp = grow(before$gdp, change("qgdp")),
    exports = grow(before$exports, change("qxwreg")),
    imports = grow(before$imports, change("qmwreg")),
    consumption = grow(before$consumption, deflate(change("yp"), change("ppriv"))),
    # Income that buys the year's well-being at the prices of the year before
    welfare = grow(before$welfare, change("yev")),
    consumer_prices = grow(before$consumer_prices, change("ppriv")),
    real_wage = grow(before$real_wage, deflate(change("pe")[s$endwl, ],
                                               rep(change("ppriv"), each = length(s$endwl)))),
    output = grow(before$output, change("qo")),
    employment = grow(before$employment, employment),
    jobs_unskilled = grow(before$jobs_unskilled, hours["unsklab", , ]),
    jobs_skilled = grow(before$jobs_skilled, hours["sklab", , ]),
    investment = grow(before$investment, change("qinv")),
    capital = grow(before$capital, change("qfe")["capital", , ]),
    trade = grow(before$trade, change("qxs")),
    # Revenue is in the year's own prices
    tariff_revenue = colSums(matrix(m$data$vmsb - m$data$vcif, ncol = length(s$reg)))
  )
}

MEASURES <- data.frame(
  id = c("gdp", "consumption", "welfare", "exports", "imports", "trade_balance", "tariff_revenue", "consumer_prices",
         "real_wage", "output", "employment", "jobs_unskilled", "jobs_skilled", "trade", "investment", "capital", "fdi_in", "fdi_out", "fdi_income",
         "foreign_owned", "assets_abroad", "gdp_per_person", "nationals_income", "population", "migrant_workers"),
  label = c("Real GDP", "Household consumption", "Welfare (real income)", "Exports", "Imports", "Trade balance", "Tariff revenue",
            "Consumer prices", "Real wage", "Output", "Employment", "Unskilled jobs", "Skilled jobs", "Bilateral exports", "Investment",
            "Capital", "FDI in the economy", "FDI held abroad", "Net income on extra FDI",
            "Capital owned by foreigners", "Assets held abroad", "Real GDP per person", "Real income of nationals",
            "Population", "Migrant workers"),
  unit = c(rep("USD million", 7), "Index", "Index", "USD million", rep("Index", 3), "USD million", rep("USD million", 7), rep("Index", 4))
)

compare_runs <- function(baseline, policy) {
  rows <- list()
  for (y in names(policy)) for (v in intersect(names(policy[[y]]), MEASURES$id)) {
    b <- baseline[[y]][[v]]
    p <- policy[[y]][[v]]
    # Baselines from before version 0.18.0 have fewer measures
    if (is.null(b)) next
    region <- item <- partner <- ""
    if (v == "trade") {
      n <- dimnames(b)
      g <- expand.grid(item = n[[1]], region = n[[2]], partner = n[[3]], stringsAsFactors = FALSE)
      region <- g$region; item <- g$item; partner <- g$partner
    } else if (length(dim(b)) == 2) {
      g <- expand.grid(item = rownames(b), region = colnames(b), stringsAsFactors = FALSE)
      region <- g$region; item <- g$item
    } else {
      # Some measures are for a few regions only
      region <- if (is.null(names(b))) names(baseline[[y]]$gdp) else names(b)
    }
    rows[[length(rows) + 1]] <- data.frame(
      measure = v, year = as.integer(sub("y", "", y)), region, item, partner,
      baseline = as.vector(b), policy = as.vector(p))
  }
  with_change(with_balance(do.call(rbind, rows)))
}

with_change <- function(out) {
  out$change <- out$policy - out$baseline
  out$percent <- ifelse(out$baseline != 0, 100 * out$change / out$baseline, NA)
  # A balance can be close to zero or change sign, so a percentage says nothing
  out$percent[out$measure == "trade_balance"] <- NA
  out
}

# Exports minus imports, both at base-year prices
with_balance <- function(out) {
  if ("trade_balance" %in% out$measure) return(out)
  sold <- out[out$measure == "exports", ]
  bought <- out[out$measure == "imports", ]
  bought <- bought[match(paste(sold$year, sold$region), paste(bought$year, bought$region)), ]
  balance <- sold
  balance$measure <- rep("trade_balance", nrow(sold))
  balance$baseline <- sold$baseline - bought$baseline
  balance$policy <- sold$policy - bought$policy
  out <- rbind(out, balance)
  row.names(out) <- NULL
  out
}

#' Save a run, and load every saved run in a folder
#'
#' Each run is one file, which holds everything that a report needs. The scenarios that
#' the app 'UAEopenCepApp' saves are the same files.
#' @param run Result of run_model()
#' @param folder Folder that holds the saved runs
#' @return `save_run()` gives the path of the file, invisibly. It stops when a run with this name
#'   is already there. `load_runs()` gives a named list of runs.
#' @export
#' @examples
#' folder <- tempfile("runs-")
#' save_run(example_result(), folder)
#' names(load_runs(folder))
save_run <- function(run, folder) {
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(folder, paste0(run_id(run$name), ".rds"))
  if (file.exists(path)) stop("A run with this name is already saved: ", path)
  # The file gets its final name when it is complete, so nobody reads half of it
  part <- tempfile("run-", folder, ".part")
  # Two steps keep the file small: load_runs() works two columns out again, and
  # figures are kept to about 11 digits
  run$results[c("change", "percent")] <- NULL
  numbers <- c("baseline", "policy")
  run$results[numbers] <- lapply(run$results[numbers], short)
  saveRDS(run, part, compress = "xz")
  if (!file.rename(part, path)) stop("The run could not be saved: ", path)
  invisible(path)
}

# The file name of a scenario. Only letters and digits stay, so a name cannot
# point to another folder.
#' @rdname platform-helpers
#' @export
run_id <- function(name) gsub("[^[:alnum:]]+", "-", tolower(name))

# Rounds to 38 binary digits. The rest of each number is then zeros, which
# take almost no room in a compressed file.
short <- function(x) {
  unit <- 2^(floor(log2(abs(x))) - 37)
  ifelse(is.finite(unit) & unit > 0, round(x / unit) * unit, x)
}

#' @rdname save_run
#' @export
load_runs <- function(folder) {
  files <- list.files(folder, "\\.rds$", full.names = TRUE)
  runs <- lapply(files, function(f) {
    key <- paste(normalizePath(f), file.mtime(f), file.size(f))
    if (is.null(loaded[[key]])) {
      run <- readRDS(f)
      run$results <- with_change(with_balance(run$results))
      loaded[[key]] <- run
    }
    loaded[[key]]
  })
  setNames(runs, vapply(runs, `[[`, "", "name"))
}

# Runs already read from disk
loaded <- new.env()

# Keeps the trade of the agreement's regions with everyone, and leaves out trade
# between two others. With many regions that is most of a run's rows.
trade_with <- function(results, regions) {
  results <- results[results$measure != "trade" | results$region %in% regions | results$partner %in% regions, ]
  row.names(results) <- NULL
  results
}
