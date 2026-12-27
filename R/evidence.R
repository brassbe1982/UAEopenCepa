# Evidence on the model: how strongly trade and investors respond, how wide the results
# are given what is not known about the parameters, and how a model scores against history.

need_package <- function(package, what) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(what, " needs the package ", package, ". Install it with install.packages(\"", package, "\")", call. = FALSE)
  }
}

need_columns <- function(data, columns) {
  missing <- setdiff(columns, names(data))
  if (length(missing)) stop("Missing column: ", missing[1], call. = FALSE)
}

#' Estimate how strongly trade and direct investors respond
#'
#' Both functions fit a gravity equation by Poisson pseudo-maximum likelihood, which
#' keeps the pairs without any trade or investment. They need the package 'fixest'.
#'
#' `estimate_trade_response()` gives the elasticity between suppliers, which is
#' GTAP's `ESUBM`. It compares what importers buy from exporters that pay different
#' duties, with effects for each exporter and importer in each sector.
#'
#' `estimate_investor_response()` uses changes in the host's company tax, which move
#' the part of the return that investors keep. It has effects for each pair, and for
#' each investor in each year. Divided by the net share of the return, the response
#' to taxes becomes the response to returns, which is the model's `TH2`.
#' @param data A data frame. For trade: `exporter`, `importer`, `sector`, `imports`
#'   and `duty` in percent, and any controls. For investment: `host`, `investor`,
#'   `year`, `stock`, `tax` (the host's rate in percent, for the year before) and any controls.
#' @param controls Names of columns to add, such as the logarithm of distance, or the
#'   logarithm of the host's GDP
#' @param net_share Income of capital after tax and depreciation, as a share of income
#'   after tax. The default is the world average in GTAP 10.
#' @return A data frame with the estimate, its standard error (clustered by pair for
#'   trade, by host for investment) and the number of observations. For trade, there is
#'   one row for each sector.
#' @references
#' Santos Silva, J. M. C., and Tenreyro, S. (2006). The Log of Gravity.
#' *Review of Economics and Statistics*, 88(4), 641-658. \doi{10.1162/rest.88.4.641}
#' @export
#' @examplesIf requireNamespace("fixest", quietly = TRUE)
#' # Invented trade with an elasticity of 5
#' set.seed(1)
#' trade <- expand.grid(exporter = letters[1:12], importer = letters[1:12], sector = c("food", "cars"))
#' trade <- trade[trade$exporter != trade$importer, ]
#' trade$duty <- runif(nrow(trade), 0, 20)
#' trade$imports <- 100 * (1 + trade$duty / 100)^-5 * rexp(nrow(trade))
#' estimate_trade_response(trade)
estimate_trade_response <- function(data, controls = character()) {
  need_package("fixest", "The estimate")
  need_columns(data, c("exporter", "importer", "sector", "imports", "duty", controls))
  data$pair_ <- paste(data$exporter, data$importer)
  data$paid_ <- log(1 + data$duty / 100)
  model <- stats::as.formula(paste("imports ~", paste(c("paid_", controls), collapse = " + "), "| exporter + importer"))
  rows <- lapply(sort(unique(as.character(data$sector))), function(s) {
    fit <- fixest::fepois(model, data[data$sector == s, ], cluster = ~pair_, notes = FALSE)
    b <- fixest::coeftable(fit)["paid_", 1:2]
    data.frame(sector = s, elasticity = -b[[1]], se = b[[2]], observations = fit$nobs)
  })
  do.call(rbind, rows)
}

#' @rdname estimate_trade_response
#' @export
estimate_investor_response <- function(data, controls = character(), net_share = 0.633) {
  need_package("fixest", "The estimate")
  need_columns(data, c("host", "investor", "year", "stock", "tax", controls))
  if (net_share <= 0 || net_share > 1) stop("The net share must be above 0 and at most 1")
  data$pair_ <- paste(data$host, data$investor)
  data$kept_ <- log(1 - data$tax / 100)
  model <- stats::as.formula(paste("stock ~", paste(c("kept_", controls), collapse = " + "), "| pair_ + investor^year"))
  fit <- fixest::fepois(model, data, cluster = ~host, notes = FALSE)
  b <- fixest::coeftable(fit)["kept_", 1:2]
  data.frame(response = c("to the part of the return kept after tax", "to returns (TH2)"),
             estimate = b[[1]] / c(1, net_share), se = b[[2]] / c(1, net_share), observations = fit$nobs)
}

# Spread of the logarithm of GETAB-D's main responses. Trade is GTAP's published
# error; owners' choices come from tax rates and FDI; the migrants' response covers
# 4 to 30 around 10.
RESPONSE_SPREAD <- c(trade = 0.25, home = 0.8, hosts = 0.63, returns = 0.35, migrants = 0.5)

#' How wide the results are, given what is not known about the responses
#'
#' GETAB-D's results depend on responses that are only known roughly. These three
#' functions turn that into a range in three steps. `parameter_sets()` chooses sets of
#' parameters that cover their likely values evenly (a Latin hypercube).
#' `solve_sets()` solves the baseline and the scenario for each of them.
#' `result_range()` fits a curved surface through the solved results, and reads many
#' random draws of the parameters from it.
#'
#' The range covers the responses in `spread` only. It says nothing about errors in
#' the data or in the equations, so it is not a confidence interval for what will happen.
#'
#' The five responses are `trade` (all trade elasticities), `home` (owners' choice
#' between home and abroad, `TH1`), `hosts` (their choice among hosts, `TH2` and
#' `TH3`), `returns` (how fast returns fall as capital grows, `RFLX`) and `migrants`
#' (how strongly the number of migrant workers follows wages, `SUPM`).
#' @param n Number of sets. The first is always the usual parameters. A curved surface
#'   for five responses needs 16 or more.
#' @param spread Standard deviation of the logarithm of each response
#' @return `parameter_sets()` gives a matrix with one row for each set. Each number says
#'   how many standard deviations a response is from its usual value.
#' @export
#' @examples
#' set.seed(7)
#' sets <- parameter_sets(12)
#' head(sets, 3)
#' \donttest{
#' economy <- example_dataset(years = 2025:2028)
#' cuts <- tariff_schedule("boreal", "alba", start = 2026)
#' solved <- solve_sets(economy, cuts, 2025:2028, sets, progress = function(...) NULL)
#' result_range(solved, "alba", 2028)
#' }
parameter_sets <- function(n = 20, spread = RESPONSE_SPREAD) {
  check_spread(spread)
  if (n < 2) stop("Choose at least 2 sets")
  # Slightly wider than the normal distribution, so that draws rarely fall outside
  sets <- vapply(spread, function(s) 1.1 * stats::qnorm((sample(n) - 0.5) / n), numeric(n))
  sets[1, ] <- 0
  attr(sets, "spread") <- spread
  sets
}

check_spread <- function(spread) {
  unknown <- setdiff(names(spread), names(RESPONSE_SPREAD))
  if (is.null(names(spread)) || length(unknown)) stop("The responses are ", and_list(names(RESPONSE_SPREAD)))
  if (any(!is.finite(spread) | spread <= 0)) stop("Every spread must be above 0")
}

# The dataset with each response multiplied by a number
with_responses <- function(dataset, times) {
  p <- dataset$files$getparm
  t <- function(name) if (name %in% names(times)) times[[name]] else 1
  for (h in c("esbd", "esbm")) p[[h]] <- p[[h]] * t("trade")
  p$th1 <- p$th1 * t("home")
  p$th2 <- p$th2 * t("hosts")
  p$th3 <- p$th3 * t("hosts")
  p$rflx <- p$rflx * t("returns")
  p$supm <- p$supm * t("migrants")
  dataset$files$getparm <- p
  dataset
}

#' @param dataset A GETAB-D dataset
#' @param schedules The scenario's changes, as for run_model()
#' @param years Years to simulate
#' @param sets Result of `parameter_sets()`
#' @param measures Results to keep, such as `"gdp"`
#' @param cores Number of sets to solve at the same time. Each needs its own memory: about
#'   3.5 GB with 40 regions.
#' @param progress Function called with a message after each set
#' @return `solve_sets()` gives a data frame with the percentage change from the baseline
#'   by set, measure, region and year, with the sets in the attribute `sets`.
#' @rdname parameter_sets
#' @export
solve_sets <- function(dataset, schedules, years, sets, measures = GETABD_RANGE, cores = 1, progress = message) {
  if (!has_own_fdi(dataset)) stop("The responses are those of GETAB-D. Use a dataset from build_getabd_dataset() or example_dataset()")
  spread <- attr(sets, "spread")
  if (is.null(spread)) stop("Make the sets with parameter_sets()")
  # The other processes get the values, and not names that only this one knows
  force(schedules)
  force(years)
  force(measures)
  one <- function(k) {
    changed <- with_responses(dataset, exp(spread * sets[k, ]))
    quiet <- function(...) NULL
    baseline <- run_baseline(changed, years, progress = quiet)
    run <- run_model(changed, baseline, schedules, paste("Set", k), progress = quiet)
    r <- run$results
    r <- r[r$measure %in% measures & r$item == "" & r$partner == "", c("measure", "region", "year", "percent")]
    cbind(set = k, r)
  }
  # A set without a solution is left out, and the others go on
  safely <- function(k) tryCatch(one(k), error = function(e) conditionMessage(e))
  all <- seq_len(nrow(sets))
  if (cores > 1) {
    cluster <- parallel::makeCluster(min(cores, length(all)))
    on.exit(parallel::stopCluster(cluster))
    parallel::clusterCall(cluster, function(paths) .libPaths(paths), .libPaths())
    out <- parallel::parLapplyLB(cluster, all, safely)
    progress(length(all), " sets solved")
  } else {
    out <- lapply(all, function(k) {
      result <- safely(k)
      progress("Set ", k, " of ", length(all), if (is.character(result)) " has no solution" else " solved")
      result
    })
  }
  failed <- vapply(out, is.character, NA)
  if (all(failed)) stop("No set has a solution. The first says: ", out[[1]])
  if (any(failed)) warning(sum(failed), " of ", length(all), " sets have no solution: ", paste(all[failed], collapse = ", "))
  out <- do.call(rbind, out[!failed])
  row.names(out) <- NULL
  attr(out, "sets") <- unclass(sets)
  out
}

#' @param solved Result of `solve_sets()`
#' @param region Region code
#' @param year One year
#' @param draws Number of random draws
#' @param level Share of the draws inside the range
#' @return `result_range()` gives a data frame with one row for each measure: the result
#'   with the usual parameters, the middle, lower and upper ends of the range, the share
#'   of draws above zero, and `surface_error`, how far the surface misses a set that was
#'   left out. When that error is close to the width of the range, solve more sets.
#' @rdname parameter_sets
#' @export
result_range <- function(solved, region, year, draws = 20000, level = 0.95) {
  sets <- attr(solved, "sets")
  if (is.null(sets)) stop("Use the result of solve_sets()")
  d <- solved[solved$region == region & solved$year == year, ]
  if (!nrow(d)) stop("Nothing was solved for ", region, " in ", year)
  names <- colnames(sets)
  drawn <- matrix(stats::rnorm(draws * length(names)), draws, dimnames = list(NULL, names))
  rows <- lapply(unique(d$measure), function(v) {
    own <- d[d$measure == v, ]
    # The square and the products only when there are sets enough to fit them
    terms <- surface_terms(sets[own$set, , drop = FALSE])
    fit <- stats::lm.fit(cbind(1, terms(sets[own$set, , drop = FALSE])), own$percent)
    b <- fit$coefficients
    b[is.na(b)] <- 0
    values <- as.vector(cbind(1, terms(drawn)) %*% b)
    leverage <- rowSums(qr.Q(fit$qr)[, seq_len(fit$rank), drop = FALSE]^2)
    miss <- fit$residuals / pmax(1 - leverage, 1e-6)
    q <- unname(stats::quantile(values, c(0.5, (1 - level) / 2, (1 + level) / 2)))
    data.frame(measure = v, usual = if (1 %in% own$set) own$percent[own$set == 1] else NA, middle = q[1], low = q[2], high = q[3],
               above_zero = mean(values > 0), surface_error = if (fit$df.residual > 0) sqrt(mean(miss^2)) else NA)
  })
  do.call(rbind, rows)
}

# A function that turns parameters into the terms of the surface
surface_terms <- function(sets) {
  n <- nrow(sets)
  k <- ncol(sets)
  if (n < k + 2) stop("Too few solved sets: ", k, " responses need at least ", k + 2)
  squares <- n >= 2 * k + 5
  products <- n >= 1.5 * (1 + 2 * k + k * (k - 1) / 2)
  function(x) cbind(x, if (squares) x^2, if (products && k > 1) {
    pairs <- utils::combn(k, 2)
    x[, pairs[1, ], drop = FALSE] * x[, pairs[2, ], drop = FALSE]
  })
}

#' Score forecasts of trade or investment against what happened
#'
#' Compares forecasts by pair of countries with the actual figures. Each forecast is first
#' scaled to the actual total, so that the score is about the pattern over pairs. The
#' error is the sum of the absolute gaps as a percentage of the actual total. The first
#' forecast is the benchmark for the others: use one without a model, such as shares that
#' stay the same.
#' @param forecasts Named list of matrices, exporter or investor by importer or host
#' @param actual Matrix with what happened
#' @param start Matrix with the starting figures. Pairs with nothing at the start, or
#'   nothing in `actual`, are left out.
#' @param which Logical matrix with the pairs to count
#' @param repeats Number of random samples of importers for the 95% range of the
#'   difference from the benchmark. 0 leaves it out.
#' @return A data frame with one row for each forecast: `error` in percent, and
#'   `low` and `high`, the range of its difference from the benchmark in percentage points.
#'   A range that holds zero means that the data cannot tell the two apart.
#' @export
#' @examples
#' countries <- c("a", "b", "c", "d")
#' start <- matrix(c(0, 5, 3, 8, 2, 0, 4, 4, 6, 1, 0, 2, 3, 7, 5, 0), 4,
#'                 dimnames = list(countries, countries))
#' actual <- start * matrix(c(1, 2, 1, 1, 1, 1, 3, 1, 1, 1, 1, 2, 1, 1, 1, 1), 4)
#' good <- start * matrix(c(1, 1.8, 1, 1, 1, 1, 2.5, 1, 1, 1, 1, 1.5, 1, 1, 1, 1), 4)
#' set.seed(1)
#' score_forecasts(list("Same shares" = start, "A good model" = good), actual, start)
score_forecasts <- function(forecasts, actual, start, which = TRUE, repeats = 1000) {
  if (is.null(names(forecasts)) || !all(nzchar(names(forecasts)))) stop("Name every forecast")
  if (!all(vapply(forecasts, function(f) identical(dim(f), dim(actual)), NA)) || !identical(dim(start), dim(actual))) {
    stop("All tables must have the same size")
  }
  used <- start > 0 & actual > 0 & which
  if (!any(used)) stop("There is no pair to compare")
  error <- function(forecast, weight = 1) {
    w <- array(weight, dim(actual))[used]
    f <- forecast[used] * sum(w * actual[used]) / sum(w * forecast[used])
    100 * sum(w * abs(f - actual[used])) / sum(w * actual[used])
  }
  out <- data.frame(forecast = names(forecasts), error = vapply(forecasts, error, 0), row.names = NULL)
  if (repeats > 0) {
    n <- ncol(actual)
    draws <- vapply(seq_len(repeats), function(k) {
      weight <- rep(tabulate(sample(n, replace = TRUE), n), each = nrow(actual))
      e <- vapply(forecasts, error, 0, weight)
      e - e[[1]]
    }, numeric(length(forecasts)))
    draws <- matrix(draws, length(forecasts))
    ends <- apply(draws, 1, stats::quantile, c(0.025, 0.975), na.rm = TRUE)
    out$low <- ends[1, ]
    out$high <- ends[2, ]
  }
  out
}
