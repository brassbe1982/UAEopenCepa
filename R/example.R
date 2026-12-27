#' A small invented economy, to try the package without GTAP data
#'
#' Three economies with invented figures: Alba, which is the country under study,
#' its partner Boreal, and the rest of the world. They trade in food, oil and gas,
#' manufactures and services. The accounts balance, as those of a real dataset do.
#' The dataset runs with GETAB-D, whose equations come with the package. GTAP-RD
#' and GDyn need GTAP's own model files: see build_dataset().
#'
#' The figures say nothing about any real country.
#' @param people,state Include invented migrant workers, and foreign assets held by
#'   Alba's government
#' @param years Years with growth rates
#' @return A dataset for run_baseline() and run_model()
#' @export
#' @examples
#' economy <- example_dataset()
#' economy$labels
#' # Starting tariffs of Alba on goods from Boreal, percent
#' economy$tariff[, "boreal", "alba"]
example_dataset <- function(people = TRUE, state = TRUE, years = 2025:2040) {
  reg <- c("alba", "boreal", "world")
  goods <- c("food", "oil", "manuf", "services")
  comm <- paste0("c_", goods)
  acts <- paste0("a_", goods)
  labour <- c("unsklab", "sklab")
  endw <- c("land", labour, "capital", "natres")
  sets <- list(reg = reg, comm = comm, acts = acts, marg = "c_services", endw = endw,
               endwm = c(labour, "capital"), endws = "land", endwf = "natres", endwl = labour, endwc = "capital")
  files <- example_accounts(sets)
  y <- paste0("y", years)
  fade <- 0.97^(seq_along(years) - 1)
  path <- function(rates) outer(stats::setNames(rates, reg), stats::setNames(fade, y))
  population <- path(c(1.5, 1, 0.8))
  growth <- list(population = population,
                 labour = aperm(array(population, c(3, length(y), 2), list(reg, y, labour)), c(3, 1, 2)),
                 gdp_per_person = path(c(2, 3.5, 1.8)))
  fdi <- array(0, c(4, 3, 3), list(sector = acts, investor = reg, host = reg))
  parts <- c(0.02, 0.18, 0.35, 0.45)
  fdi[, "boreal", "alba"] <- 12000 * parts
  fdi[, "world", "alba"] <- 60000 * parts
  fdi[, "alba", "boreal"] <- 15000 * parts
  fdi[, "world", "boreal"] <- 150000 * parts
  fdi[, "alba", "world"] <- 70000 * parts
  fdi[, "boreal", "world"] <- 90000 * parts

  d <- files$gtapdata
  dataset <- structure(list(
    name = "Invented economy, 3 regions, 4 sectors", base_year = min(years) - 1,
    note = "All figures are invented. They say nothing about any real country.",
    labels = c(alba = "Alba", boreal = "Boreal", world = "Rest of the world",
               stats::setNames(rep(c("Food", "Oil and gas", "Manufactures", "Services"), 2), c(comm, acts)),
               sklab = "Skilled labour", unsklab = "Unskilled labour"),
    files = files, sets = sets, growth = growth,
    tariff = array(ifelse(d$vcif > 0, 100 * (d$vmsb / d$vcif - 1), 0), dim(d$vcif), list(commodity = comm, exporter = reg, importer = reg)),
    country = c(alba = "Alba"), services = "c_services", fdi = fdi, fdi_basis = NULL,
    mapping = list(regions = stats::setNames(reg, reg), sectors = stats::setNames(goods, goods))), class = "cepa_dataset")
  make_getabd_dataset(dataset, example_ownership(files, sets, fdi, people, state), "a_oil")
}

# Accounts in the layout of GTAP version 7, in USD million. Output, the use of inputs and
# trade are given. Final demand takes the rest, so that every account balances.
example_accounts <- function(sets) {
  reg <- sets$reg
  comm <- sets$comm
  acts <- sets$acts
  k <- length(comm)
  n <- length(reg)
  table <- function(x, ...) array(x, lengths(list(...)), list(...))
  output <- table(c(8, 110, 90, 330, 160, 60, 900, 1200, 9000, 5500, 35000, 95000) * 1000, comm, reg)
  # Inputs for each dollar of output, by commodity and activity
  inputs <- table(c(0.15, 0.03, 0.12, 0.15, 0, 0.03, 0.05, 0.10, 0.03, 0.07, 0.35, 0.18, 0.02, 0.02, 0.10, 0.25), comm, acts)
  # What each factor earns of value added
  factors <- table(c(0.25, 0.35, 0.10, 0.30, 0, 0, 0.05, 0.10, 0.40, 0.45, 0, 0.30, 0.25, 0.45, 0, 0, 0.25, 0.35, 0.40, 0), sets$endw, acts)
  # Exports before freight, by commodity, exporter and importer. The model divides by
  # trade, so no flow is zero.
  fob <- table(1e-6, comm, reg, reg)
  fob[, "alba", "boreal"] <- c(0.3, 14, 9, 3) * 1000
  fob[, "alba", "world"] <- c(0.7, 58, 26, 45) * 1000
  fob[, "boreal", "alba"] <- c(2.5, 1, 17, 5) * 1000
  fob[, "boreal", "world"] <- c(12, 6, 210, 90) * 1000
  fob[, "world", "alba"] <- c(9, 3, 75, 40) * 1000
  fob[, "world", "boreal"] <- c(10, 95, 190, 60) * 1000
  freight <- fob * c(0.06, 0.04, 0.04, 0)
  cif <- fob + freight
  duty <- table(0, comm, reg, reg)
  duty[, , "alba"] <- c(0.05, 0.05, 0.05, 0)
  duty[, , "boreal"] <- c(0.25, 0.05, 0.10, 0)
  duty[, , "world"] <- c(0.08, 0.01, 0.04, 0)
  landed <- cif * (1 + duty)

  # Freight is a service that all regions sell
  shipped <- rowSums(apply(freight, 2:3, sum))
  sold <- output - apply(fob, 1:2, sum)
  carriers <- sum(shipped) * c(0.05, 0.15, 0.80)
  sold["c_services", ] <- sold["c_services", ] - carriers
  bought <- apply(landed, c(1, 3), sum)
  home <- sold / (sold + bought)
  used <- table(as.vector(inputs) * rep(output, each = k), comm, acts, reg)
  final <- sold + bought - apply(used, c(1, 3), sum)
  if (any(final <= 0)) stop("Final demand must be above zero")
  # Investment buys manufactures and services, government mostly services
  invest <- final * c(0.005, 0.005, 0.30, 0.27)
  public <- final * c(0.01, 0.01, 0.02, 0.24)
  private <- final - invest - public
  per_activity <- function(share) as.vector(share[, rep(seq_len(n), each = k)])

  added <- output - apply(used, 2:3, sum)
  paid <- table(0, sets$endw, acts, reg)
  for (r in reg) paid[, , r] <- t(t(factors) * added[, r])
  diagonal <- table(0, comm, acts, reg)
  for (a in seq_len(k)) diagonal[a, a, ] <- output[a, ]
  capital <- colSums(paid["capital", , ]) / c(0.13, 0.15, 0.12)
  worn <- 0.045 * capital
  spent <- colSums(private) + colSums(public)
  income <- apply(paid, 3, sum) + apply(landed - cif, 3, sum) - worn
  data <- list(
    vdfb = used * per_activity(home), vmfb = used * per_activity(1 - home), vdpb = private * home, vmpb = private * (1 - home),
    vdgb = public * home, vmgb = public * (1 - home), vdib = invest * home, vmib = invest * (1 - home),
    evfp = paid, evfb = paid, evos = 0.95 * paid, maks = diagonal, makb = diagonal, vxsb = fob, vfob = fob, vcif = cif, vmsb = landed,
    vst = table(carriers, "c_services", reg), vtwr = array(freight, c(1, dim(freight)), c(list("c_services"), dimnames(freight))),
    save = income - spent, vkb = capital, vdep = worn, pop = stats::setNames(c(10, 60, 7000), reg), dpsm = stats::setNames(rep(1, n), reg))
  for (buyer in c("f", "p", "g", "i")) for (kind in c("d", "m")) {
    data[[paste0("v", kind, buyer, "p")]] <- data[[paste0("v", kind, buyer, "b")]]
  }
  check_accounts(data)
  parameters <- list(
    esbd = table(c(2.4, 5.2, 3.7, 1.9), comm, reg), esbm = table(c(4.8, 10.4, 7.4, 3.8), comm, reg), esbt = table(0, acts, reg),
    esbc = table(0, acts, reg), esbv = table(c(0.25, 0.2, 1.26, 1.4), acts, reg), esbg = table(1, reg), esbs = table(1, "c_services"),
    etrq = table(-0.000001, acts, reg), esbq = table(0, comm, reg), etre = table(rep(c(-1, -2, -2, -2, -0.000001), n), sets$endw, reg),
    subp = table(c(0.7, 0.5, 0.4, 0.35), comm, reg), incp = table(c(0.5, 1, 1, 1.1), comm, reg), rflx = table(10, reg), rdlt = 1,
    esms = table(0.5, c(sets$endwl, "land"), reg), espf = table(0.5, "natres", acts, reg))
  list(gtapdata = data, gtapparm = parameters)
}

# Who owns capital, in the form of ownership_from_gdyn(), and the two parts on one country
example_ownership <- function(files, sets, fdi, people, state) {
  d <- files$gtapdata
  k <- length(sets$reg)
  one <- rep(1, k)
  # Foreigners own as much of each region as its people own abroad, so nobody has net debts
  abroad <- c(0.16, 0.05, 0.004) * d$vkb
  direct <- apply(fdi, 2:3, sum)
  paid <- capital_income(d$evos, sets)
  net <- (paid - d$vdep) / d$vkb
  invested <- colSums(d$vdip + d$vmip)
  own <- list(
    direct = direct,
    data = list(whom = d$vkb - abroad, wtrh = abroad, wtro = abroad, khat = (invested - d$vdep) / d$vkb, rexp = net, rtar = net),
    parameters = list(rgfx = one, lrge = 0.4 * one, lrrg = 0.2 * one, lkht = 0.5 * one, rwqh = one, rwqf = one))
  # Saving holds what the assets abroad earn, less what foreigners earn here
  own$data$save <- d$save + sum(net * abroad) * abroad / sum(abroad) - net * abroad
  if (people) own$people <- list(
    host = sets$reg[1], growth = 1.5, nationals = c(0.15, 0.45), wage_share = cbind(c(0, 0.6, 0.4), c(0, 0.3, 0.7)),
    sent = c(0, 9000, 6000), persons = c(0, 3000, 1500), population = 1000 * as.vector(d$pop), sign = 8, sigm = 20, supm = 10)
  if (state) own$state <- list(region = sets$reg[1], income = 6000, direct_share = 0.4, from_oil = 0.6, from_assets = 1, offset = 1,
                               saving = 9000)
  own
}
