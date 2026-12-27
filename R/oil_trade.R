#' Correct where the UAE's crude oil goes in the GTAP 10 data for 2014
#'
#' GTAP 10 sends almost no UAE crude oil to Japan, India, Korea or Thailand in
#' 2014, which are its largest buyers in the 2011 data and in the importers' own
#' figures. This replaces the UAE's destination shares and keeps its total oil
#' exports. Importers in `tonnes` share the exports by weight, at one price for
#' all. Every other country buys the same part of its oil imports from the UAE as
#' in the 2011 data.
#'
#' Other countries' oil trade then moves by as little as possible (biproportional
#' scaling), so that every country's total oil exports, oil imports, freight,
#' tariff revenue and export tax revenue stay as they were. The accounts
#' therefore still balance.
#' @param data basedata.har for 2014, read with HARr
#' @param earlier basedata.har for 2011, read with HARr
#' @param tonnes Table with the columns gtap and thousand_tonnes. The default is
#'   Table 15 of the United Nations 2014 Energy Statistics Yearbook,
#'   <https://unstats.un.org/unsd/energy/yearbook/2014/t15.pdf>
#' @return `data` with new trade in crude oil
#' @export
#' @examples
#' # The importers' own figures that replace GTAP's
#' read.csv(system.file("extdata/uae_crude_exports_2014.csv", package = "UAEopenCepa"))
#' \dontrun{
#' data <- correct_uae_oil(HARr::read_har("2014/basedata.har"), HARr::read_har("2011/basedata.har"))
#' }
correct_uae_oil <- function(data, earlier, tonnes = utils::read.csv(
                              system.file("extdata/uae_crude_exports_2014.csv", package = "UAEopenCepa"))) {
  before <- earlier$vxwd["oil", , ]
  reliance <- before["are", ] / pmax(colSums(before), 1e-12)
  shares <- reliance * colSums(data$vxwd["oil", , ]) / sum(data$vxwd["oil", "are", ])
  listed <- match(tonnes$gtap, names(shares))
  if (anyNA(listed)) stop("Unknown region: ", tonnes$gtap[is.na(listed)][1])
  shares[listed] <- (1 - sum(shares[-listed])) * tonnes$thousand_tonnes / sum(tonnes$thousand_tonnes)
  redirect_exports(data, "oil", "are", shares)
}

# Give one exporter's sales of one good new destination shares, and rebalance
# the other exporters around it. `data` has GTAP's own header names.
redirect_exports <- function(data, good, exporter, shares) {
  fob <- data$vxwd[good, , ]
  row <- match(exporter, rownames(fob))
  target <- sum(fob[row, ]) * shares[colnames(fob)]
  if (anyNA(target) || abs(sum(shares) - 1) > 1e-6) stop("The shares must cover every region and add up to 1")

  others <- balance_table(fob[-row, ], rowSums(fob)[-row], colSums(fob) - target)
  new <- fob
  new[row, ] <- target
  new[-row, ] <- others

  # Keep the old rate of freight and tax on each route, then scale the rates so
  # that the total each country pays (columns) or collects (rows) does not change
  reprice <- function(value, old_base, new_base, side) {
    average <- if (side == 2) colSums(value) / colSums(old_base) else rowSums(value) / rowSums(old_base)
    average[!is.finite(average)] <- 0
    usual <- if (side == 2) rep(average, each = nrow(value)) else rep(average, ncol(value))
    # A route that was almost empty has no reliable rate of its own
    rate <- ifelse(old_base > 0.05 * new_base, value / old_base, usual)
    rate[!is.finite(rate)] <- 0
    out <- new_base * rate
    total <- if (side == 2) colSums(value) / colSums(out) else rowSums(value) / rowSums(out)
    total[!is.finite(total)] <- 1
    sweep(out, side, total, "*")
  }
  cif <- data$viws[good, , ]
  new_cif <- new
  for (m in dimnames(data$vtwr)[[1]]) {
    freight <- reprice(data$vtwr[m, good, , ], fob, new, 2)
    data$vtwr[m, good, , ] <- freight
    new_cif <- new_cif + freight
  }
  for (kind in dimnames(data$vtss)[[1]]) {
    data$vtss[kind, good, , ] <- reprice(data$vtss[kind, good, , ], cif, new_cif, 2)
  }
  tariff <- reprice(data$vims[good, , ] - cif, cif, new_cif, 2)
  export_tax <- reprice(fob - data$vxmd[good, , ], fob, new, 1)
  for (h in c("tfrv", "adrv")) data[[h]][good, , ] <- reprice(data[[h]][good, , ], cif, new_cif, 2)
  for (h in c("xtrv", "purv", "mfrv", "vrrv")) data[[h]][good, , ] <- reprice(data[[h]][good, , ], fob, new, 1)
  data$vxwd[good, , ] <- new
  data$vxmd[good, , ] <- new - export_tax
  data$viws[good, , ] <- new_cif
  data$vims[good, , ] <- new_cif + tariff
  data
}

# Scale the rows and columns of a table until they add up to the given totals
balance_table <- function(x, rows, columns, tolerance = 1e-9, most = 20000) {
  if (any(columns < 0)) stop("One importer would buy more from this exporter than it imports in total: ",
                             names(columns)[columns < 0][1])
  for (i in seq_len(most)) {
    now <- rowSums(x)
    x <- x * ifelse(now > 0, rows / now, 0)
    now <- colSums(x)
    x <- sweep(x, 2, ifelse(now > 0, columns / now, 0), "*")
    if (max(abs(rowSums(x) - rows)) <= tolerance * sum(rows)) return(x)
  }
  stop("The trade table could not be balanced")
}
