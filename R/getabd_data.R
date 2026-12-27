# GETAB-D, the Global Economy, Trade, Assets and Bilateral-investment Dynamic model of the
# BRASS Digital Lab. Its equations are in inst/model/getabd.tab, written for this project
# from published equations. This file turns the platform's GTAP data into the model's own
# layout and balances who owns capital where. getabd.R runs the model and reads the results.

# How strongly owners react to returns: between home, direct investment and the trust;
# between hosts of direct investment; and the trust between hosts. The first two are
# estimates from tax rates and FDI, and published ones (the report on phase 3).
GETABD_CHOICE <- list(th1 = 0.5, th2 = 1.6, th3 = 3.2)

# ---- Data ------------------------------------------------------------------------

# GETAB-D's data from a data set in the layout of GTAP version 7. `files` are gtapsets,
# gtapdata and gtapparm, as GTAP-RD reads them, and `sets` has GTAP-RD's names.
# `ownership` is the result of ownership_from_gdyn(), with `people` and `state` from
# read_people() and read_state() for the modules on migrants and state-held assets.
# `oil` is the activity whose income feeds the state's saving, and `country` the region whose
# FDI stocks are scaled down last.
getabd_data <- function(files, sets, ownership, oil = "a_oilgas", country = "uae") {
  d <- files$gtapdata
  p <- files$gtapparm
  n <- lengths(sets[c("comm", "acts", "reg", "endw", "marg")])
  by_buyer <- function(firms, house, state, invest) {
    out <- array(0, c(n[["comm"]], n[["acts"]] + 3, n[["reg"]]))
    out[, seq_len(n[["acts"]]), ] <- firms
    out[, n[["acts"]] + 1, ] <- house
    out[, n[["acts"]] + 2, ] <- state
    out[, n[["acts"]] + 3, ] <- invest
    out
  }
  data <- list(
    udb = by_buyer(d$vdfb, d$vdpb, d$vdgb, d$vdib), udp = by_buyer(d$vdfp, d$vdpp, d$vdgp, d$vdip),
    umb = by_buyer(d$vmfb, d$vmpb, d$vmgb, d$vmib), ump = by_buyer(d$vmfp, d$vmpp, d$vmgp, d$vmip),
    fcp = d$evfp, fcb = d$evfb, fcs = d$evos, mks = d$maks, mkb = d$makb,
    xb = d$vxsb, xf = d$vfob, xc = d$vcif, xm = d$vmsb, tr = d$vtwr, ts = d$vst,
    vk = d$vkb, vdep = d$vdep, save = d$save, dpsm = d$dpsm)

  kind <- if (!is.null(sets$endwm)) sets[c("endwm", "endws", "endwf")] else {
    flag <- matrix(p$eflg, n[["endw"]])
    lapply(1:3, function(k) sets$endw[flag[, k] != 0])
  }
  per_factor <- function(mobile, tied) {
    out <- matrix(0, n[["endw"]], n[["reg"]], dimnames = sets[c("endw", "reg")])
    out[setdiff(c(kind[[1]], kind[[2]]), "capital"), ] <- mobile
    if (length(kind[[3]])) out[kind[[3]], ] <- tied
    out
  }
  parameters <- list(
    esbd = p$esbd, esbm = p$esbm, esbt = p$esbt, esbc = p$esbc, esbv = p$esbv, esbg = p$esbg, esbs = p$esbs,
    etrq = p$etrq, esbq = p$esbq, etre = p$etre, subp = p$subp, incp = p$incp, rflx = p$rflx, rdel = p$rdlt,
    # GTAP-RD's supply response of natural resources is by activity; it must not differ between them here
    esup = per_factor(p$esms, if (length(kind[[3]])) same_over_activities(p$espf, n) else 0))

  invested <- colSums(array(data$udp + data$ump, c(n[["comm"]], n[["acts"]] + 3, n[["reg"]]))[, n[["acts"]] + 3, ])
  paid <- capital_income(d$evos, sets)
  if (is.null(ownership$direct)) stop("GETAB-D needs FDI stocks by owner and host")
  # With ownership, saving comes out of an income that includes income from abroad
  data[names(ownership$data)] <- ownership$data
  direct <- bilateral_ownership(ownership, d$vkb, d$vdep, invested, paid, keep = country)
  data[setdiff(names(direct), "state")] <- direct[setdiff(names(direct), "state")]
  parameters[c("th1", "th2", "th3")] <- GETABD_CHOICE
  # The two modules on the people and the state of a region. Without data on them the
  # figures only keep their equations solvable, and the switches are off.
  after_tax <- apply(array(d$evos, n[c("endw", "acts", "reg")], list(sets$endw, sets$acts, sets$reg)), c(1, 3), sum)
  people <- migrant_data(ownership$people, after_tax[sets$endwl, , drop = FALSE], sets)
  data[names(people$data)] <- people$data
  state <- state_data(ownership$state, direct, sets)
  data[names(state$data)] <- state$data
  parameters <- c(parameters, people$parameters, state$parameters)
  list(
    getsets = list(reg = sets$reg, comm = sets$comm, marg = sets$marg, acts = sets$acts, endw = sets$endw,
                   endm = kind[[1]], ends = kind[[2]], endf = kind[[3]], endl = sets$endwl,
                   endc = "capital", mhst = people$host, stat = state$region,
                   oila = oil),
    getdata = data,
    # GETAB-D's switches in getabd.tab. Other values give GTAP-RD's and GDyn's rules.
    getparm = replace(c(parameters, ownership$parameters), c("down", "dlag", "irul", "rdel"), list(1, 1, 2, 1)))
}

# Workers of a region by home region and skill (module 3)
# people Result of read_people() in people_state.R, or NULL
# wages Labour income after tax, skill x region
migrant_data <- function(people, wages, sets) {
  k <- length(sets$reg)
  l <- length(sets$endwl)
  off <- is.null(people)
  if (off) people <- list(host = sets$reg[1], nationals = rep(0.5, l), growth = 0,
                          wage_share = matrix(1 / k, k, l), sent = rep(0, k), persons = rep(0, k), population = rep(1, k),
                          sign = 1, sigm = 1, supm = 1)
  host <- match(people$host, sets$reg)
  total <- wages[, host]
  migrants <- t(t(people$wage_share) * ((1 - people$nationals) * total))
  persons <- people$wage_share * 0
  # Persons of each origin, split between the skills as their wages are
  for (e in seq_len(l)) persons[, e] <- people$persons * migrants[, e] / pmax(rowSums(migrants), 1e-9)
  list(host = people$host, growth = people$growth,
       data = list(mwag = array(migrants, c(k, l, 1)), nwag = matrix(people$nationals * total, l, 1),
                   # What they would earn at home: the average wage there
                   hwag = array(persons / people$population * t(wages), c(k, l, 1)),
                   mpop = array(persons, c(k, l, 1)), tpop = people$population, remt = matrix(people$sent, k, 1)),
       parameters = list(dmig = as.numeric(!off), sign = people$sign, sigm = people$sigm, supm = people$supm))
}

# Foreign assets of a state (module 4), after bilateral_ownership() has placed them
state_data <- function(state, direct, sets) {
  k <- length(sets$reg)
  off <- is.null(state)
  zero <- matrix(0, 1, k)
  if (off) return(list(region = sets$reg[1], parameters = list(dsta = 0, chio = 0, chif = 0, etap = 1),
                       data = list(wstd = zero, wstt = 0, spsd = zero, spst = 0, savg = 0)))
  list(region = state$region, data = direct$state[c("wstd", "wstt", "savg", "spsd", "spst")],
       parameters = list(dsta = 1, chio = state$from_oil, chif = state$from_assets, etap = state$offset))
}

# Holdings and yearly spending by owner and host
#
# Capital in each region and the wealth of each owner stay as they are. Direct
# holdings are the FDI stocks. The trust holds the rest of what GDyn's data give to
# foreigners, or a small amount where FDI is larger than that. Capital owned at home is
# what remains.
#
# FDI stocks are financial figures, and in hubs such as Hong Kong they exceed the
# capital in the country. Stocks are therefore scaled down to at most `most` of the
# host's capital and of the owner's wealth, first those of pairs without `keep`.
#
# A few regions overspend by more than the depreciation on what they own. They receive a
# transfer, paid by the other regions in proportion to their saving, that leaves them
# with gross saving of a quarter of that depreciation.
#
# Spending starts from depreciation on each holding and is scaled until every owner
# spends its gross saving and every host receives its investment (1.14).
# ownership Result of ownership_from_gdyn(), with `direct`: FDI stocks, owner x host
#
# Income from abroad now follows the return in each host, so it differs from GDyn's
# data. Saving takes up the difference, because spending on goods is given.
# capital,depreciation,invested,paid By region, USD million. `paid` is the income
#   of capital after tax
bilateral_ownership <- function(ownership, capital, depreciation, invested, paid, keep = "uae", most = 0.5, least = 0.002) {
  own <- lapply(ownership$data, as.vector)
  fdi <- ownership$direct
  capital <- as.vector(capital)
  diag(fdi) <- 0
  if (any(!is.finite(fdi)) || any(fdi < 0)) stop("FDI stocks must be zero or more")
  wealth <- own$whom + own$wtro
  mine <- rownames(fdi) %in% keep
  scaled_down <- function(x, room, own) {
    for (h in which(colSums(x) > room)) {
      fixed <- if (own[h]) rep(TRUE, length(own)) else own
      x[fixed, h] <- x[fixed, h] * min(1, room[h] / sum(x[fixed, h]))
      others <- sum(x[!fixed, h])
      if (others > 0) x[!fixed, h] <- x[!fixed, h] * max(0, room[h] - sum(x[fixed, h])) / others
    }
    x
  }
  fdi <- scaled_down(fdi, most * capital, mine)
  fdi <- t(scaled_down(t(fdi), most * wealth, mine))
  # Net foreign assets of each region, less those it holds directly, are net claims on the trust
  net <- (wealth - capital) - (rowSums(fdi) - colSums(fdi))
  smallest <- least * capital
  held <- pmax(own$wtrh - colSums(fdi), smallest, smallest - net)
  home <- capital - colSums(fdi) - held
  if (any(home <= 0)) stop("Foreigners own all capital in: ", paste(rownames(fdi)[home <= 0], collapse = ", "))
  rate <- as.vector(depreciation) / capital
  shares <- held + net
  # The data are in single precision, so the two sums differ in the seventh digit
  shares <- shares * sum(held) / sum(shares)
  earned <- (as.vector(paid) - as.vector(depreciation)) / capital
  income <- function(home, held, shares, fdi = 0 * net) {
    earned * home + fdi + sum(earned * held) * shares / sum(shares)
  }
  before <- income(own$whom, own$wtrh, own$wtro)
  # State-held assets (module 4): a claim on the trust, taken from all other claims in
  # proportion, and a part of the region's direct holdings
  k <- length(capital)
  state <- ownership$state
  s <- match(state$region, rownames(fdi))
  state_trust <- 0
  if (length(s)) {
    state_trust <- state$income / (sum(earned * held) / sum(shares))
    state_direct <- 0 * fdi[s, ]
    if (state$direct_share > 0) {
      state_direct <- fdi[s, ] * state$direct_share
      state_trust <- (state$income - sum(state_direct * earned)) / (sum(earned * held) / sum(shares))
    }
    if (state_trust <= 0) stop("The state's direct holdings earn more than its whole income from abroad")
    shares <- shares * (1 - state_trust / sum(shares))
    shares[s] <- shares[s] + state_trust
  }
  save <- own$save + income(home, held, shares, as.vector(fdi %*% earned)) - before
  # Money sent home by migrants (module 3) leaves the income of their host
  if (!is.null(ownership$people)) {
    h <- match(ownership$people$host, rownames(fdi))
    save <- save + ownership$people$sent
    save[h] <- save[h] - sum(ownership$people$sent)
  }
  worn <- rate * home + as.vector(fdi %*% rate) + sum(rate * held) * shares / sum(shares)
  # A region that spends more than its income and all its depreciation has income that
  # GTAP's data leave out, such as what its workers abroad send home
  received <- pmax(0, 0.25 * worn - (save + worn))
  giving <- pmax(save, 0) * (received == 0)
  transfer <- received - sum(received) * giving / sum(giving)
  save <- save + transfer
  # Receipts from abroad that GTAP's data miss, paid by the others in the same way: given,
  # or what the state needs to save its recorded amount while private owners invest at
  # home as in the data and keep their holdings abroad as they are
  per_share <- sum(rate * held) / sum(shares)
  invested <- as.vector(invested)
  extra <- rep(0, k)
  if (length(s)) {
    state_worn <- sum(state_direct * rate) + state_trust * per_share
    into <- rate[s] * sum(fdi[, s])
    if (state$region %in% names(ownership$inflow)) into <- into + ownership$inflow[[state$region]]
    at_home <- invested[s] - into - rate[s] * held[s]
    abroad <- sum((fdi[s, ] - state_direct) * rate) + (shares[s] - state_trust) * per_share
    extra[s] <- at_home + abroad + state_worn + state$saving - save[s] - worn[s]
  }
  if (!is.null(ownership$extra)) {
    to <- match(names(ownership$extra), rownames(fdi))
    if (anyNA(to)) stop("Unknown region in extra: ", paste(names(ownership$extra), collapse = ", "))
    extra[to] <- ownership$extra
  }
  payers <- pmax(save, 0) * (extra == 0) * (received == 0)
  extra <- extra - sum(extra) * payers / sum(payers)
  save <- save + extra
  transfer <- transfer + extra
  gross <- save + worn
  if (abs(sum(gross) / sum(invested) - 1) > 1e-4) stop("World saving and investment differ")
  gross <- gross * sum(invested) / sum(gross)
  # Owners and the trust in rows; hosts and the trust in columns
  known <- match(names(ownership$inflow), rownames(fdi))
  private <- fdi
  mine <- shares
  if (length(s)) {
    private[s, ] <- fdi[s, ] - state_direct
    mine[s] <- shares[s] - state_trust
  }
  flow <- rbind(cbind(private * rep(rate, each = k) + diag(rate * home), mine * per_share),
                if (length(s)) c(state_direct * rate, state_trust * per_share),
                c(rate * held, 0))
  g <- nrow(flow) - 1
  if (length(s)) {
    gross <- c(gross, state$saving + state_worn)
    gross[s] <- gross[s] - gross[k + 1]
    if (gross[k + 1] <= 0 || gross[s] <= at_home) stop("The state's saving does not fit the data of its region")
  }
  # Gross direct investment in a host whose net inflow is known: that inflow and what wears out
  target <- as.vector(ownership$inflow) + rate[known] * colSums(fdi)[known]
  if (any(target >= invested[known])) stop("An inflow of FDI is larger than investment in its host")
  for (i in 1:20000) {
    flow[1:g, ] <- flow[1:g, ] * gross / rowSums(flow[1:g, ])
    flow[, 1:k] <- flow[, 1:k] * rep(invested / colSums(flow[, 1:k]), each = g + 1)
    for (j in seq_along(known)) {
      h <- known[j]
      direct <- setdiff(1:g, h)
      others <- sum(flow[c(h, g + 1), h])
      flow[direct, h] <- flow[direct, h] * target[j] / sum(flow[direct, h])
      flow[c(h, g + 1), h] <- flow[c(h, g + 1), h] * (invested[h] - target[j]) / others
    }
    # The trust spends what it receives
    paid <- sum(flow[1:g, k + 1])
    spent <- sum(flow[g + 1, 1:k])
    flow[g + 1, 1:k] <- flow[g + 1, 1:k] * sqrt(paid / spent)
    flow[1:g, k + 1] <- flow[1:g, k + 1] * sqrt(spent / paid)
    off <- max(abs(rowSums(flow[1:g, ]) / gross - 1), abs(colSums(flow[, 1:k]) / invested - 1),
               abs(sum(flow[1:g, k + 1]) / sum(flow[g + 1, 1:k]) - 1))
    if (off < 1e-12) break
  }
  if (off > 1e-8) stop("Saving and investment by owner could not be balanced")
  spending <- flow[1:k, 1:k]
  spho <- diag(spending)
  diag(spending) <- 0
  list(save = save, ntrf = transfer, whom = home, wtrh = held, wtro = mine, wdir = unname(private),
       spho = spho, spdr = unname(spending), spto = flow[1:k, k + 1], sptr = flow[g + 1, 1:k],
       state = if (length(s)) list(wstd = matrix(state_direct, 1), wstt = state_trust, savg = state$saving, receipts = extra[s],
                                   spsd = matrix(flow[k + 1, 1:k], 1), spst = flow[k + 1, k + 1]))
}

capital_income <- function(evos, sets) {
  colSums(array(evos, lengths(sets[c("endw", "acts", "reg")]))[match("capital", sets$endw), , ])
}

same_over_activities <- function(x, n) {
  x <- array(x, c(length(x) / n[["acts"]] / n[["reg"]], n[["acts"]], n[["reg"]]))
  if (any(abs(x - as.vector(x[, rep(1, n[["acts"]]), ])) > 1e-12)) stop("Supply responses differ between activities")
  matrix(x[, 1, ], dim(x)[1])
}

# Ownership and expectations from the files of a GDyn data set
# paid,capital,depreciation Income of capital after tax, the capital stock
#   and depreciation in the same data
# direct FDI stocks, owner x host, for the rule in which owners choose hosts
ownership_from_gdyn <- function(files, paid, direct = NULL) {
  d <- files$gtapdata
  p <- files$gtapparmk
  net <- paid - d$vdep
  trust <- d$yqtf / net * d$vkb
  list(direct = direct,
       data = list(save = d$save, whom = d$yqhf / net * d$vkb, wtrh = trust, wtro = d$yqht / sum(d$yqht) * sum(trust),
                   khat = d$khat, rexp = d$rrge, rtar = d$rrgt),
       parameters = list(rgfx = p$rgfx, lrge = p$lrge, lrrg = p$lrrg, lkht = p$lkht, rwqh = p$rwqh, rwqf = p$rwqf))
}

GETABD_EXOGENOUS <- c(
  "pop", "time", "pfactwld", "tud", "tum", "tpreg", "tfe", "tinc", "to", "tms", "tm", "txs", "tx",
  "ao", "af", "afeall", "afelabreg", "afereg", "ams", "atall", "kbshift", "qinvshift", "qinvw", "rorshift", "rortshift",
  "wqshift", "psaveshift", "dppriv", "dpgov", "dpsavx", "qeshift", "qfshift", "tinv", "qnw", "mixx", "remshift", "sratio")

# What is fixed in a run
# labour_fixed TRUE: the number of workers is given. FALSE: it follows wages.
# policy TRUE: with module 3, workers move with wages, and population with them;
#   with module 4, the state's saving follows its rule. FALSE: both are given, as in a baseline.
# fixed_factors Other factors whose supply is given, instead of following prices
getabd_closure <- function(m, swaps = list(), fixed_factors = m$sets$endwl, policy = FALSE) {
  given <- intersect(fixed_factors, m$sets$endwg)
  supply <- list(list(out = var_index(m, "qeshift", given, NULL), into = var_index(m, "qe", given, NULL)))
  if (policy && m$data$dmig == 1) {
    others <- setdiff(m$sets$reg, m$sets$mhst)
    supply <- list(list(out = var_index(m, "qeshift", given, NULL),
                        into = c(var_index(m, "labx", given, others), var_index(m, "mixc", given, NULL))),
                   list(out = var_index(m, "pop"), into = var_index(m, "popx")),
                   list(out = var_index(m, "mixx"), into = var_index(m, "migreg")))
  }
  if (policy && m$data$dsta == 1) supply <- c(supply, list(list(out = var_index(m, "sratio"), into = var_index(m, "sgshift"))))
  tablo_closure(m, GETABD_EXOGENOUS, c(supply, swaps))
}

# The world's accounts in the data of a solved year, as shares of what they should equal
getabd_accounts <- function(m) {
  d <- m$data
  s <- lengths(m$sets)
  by_region <- function(x) colSums(matrix(x, ncol = s[["reg"]]))
  largest <- function(a, b) max(abs(a / b - 1))
  used <- by_region(d$udb) + by_region(array(aperm(array(d$xb, s[c("comm", "reg", "reg")]), c(1, 3, 2)))) + by_region(d$ts)
  taxes <- by_region(d$mkb - d$mks) + by_region(d$fcp - d$fcb) + by_region(d$udp - d$udb) + by_region(d$ump - d$umb) +
    by_region(d$xm - d$xc) + by_region(array(aperm(array(d$xf - d$xb, s[c("comm", "reg", "reg")]), c(1, 3, 2))))
  earned <- by_region(d$fcb) - d$vdep + taxes + d$down * (d$nyq - d$nyk) + d$ntrf
  if (d$dmig == 1) {
    sent <- matrix(d$remt, s[["reg"]])
    earned <- earned + rowSums(sent)
    host <- match(m$sets$mhst, m$sets$reg)
    earned[host] <- earned[host] - colSums(sent)
  }
  c(goods = largest(used, by_region(d$mkb)),
    cost = max(abs(d$mksa / (d$vadd + array(d$uspend, s[c("users", "reg")])[seq_len(s[["acts"]]), ]) - 1)),
    imports = largest(by_region(d$umb), by_region(d$xm)),
    transport = largest(sum(d$tr), sum(d$ts)),
    income = largest(earned, d$income),
    saving_investment = largest(sum(d$save), d$netiw),
    capital_owned = largest(d$whom + colSums(matrix(d$wdir, s[["reg"]])) + colSums(matrix(d$wstd, s[["stat"]])) + d$wtrh, d$vk),
    wealth_capital = largest(sum(d$wealth, d$wstd, d$wstt), sum(d$vk)),
    income_from_capital = abs(sum(d$nyq) - sum(d$nyk)) / sum(d$nyk))
}
