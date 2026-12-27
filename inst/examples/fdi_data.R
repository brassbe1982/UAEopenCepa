# Builds inst/extdata/fdi_stocks.csv: foreign direct investment by host, investor
# and sector, before the agreements, in USD million at 2014 prices. Also builds
# fdi_pairs.csv, which gives the source of the figure of every pair of regions,
# and its value at current prices in each year.
# Usage: Rscript fdi_data.R <IMF 2019, csv> <IMF 2021, csv> <MREID, csv>
#                           <dataset.rds> <folder to write in> <UAE, csv>
#
# UAE: official FDI in the UAE by country and activity, 2007 to 2016, as csv from
#   https://releaseeuaestat.fcsc.gov.ae/rest/data/FCSA,DF_FI_COUNTRY,1.4.0/all
#   ?dimensionAtObservation=AllDimensions&format=csvfilewithlabels
# IMF: Direct Investment Positions by Counterpart Economy, indicator
# INWD_D_NETLA_FALL_ALL, as csv from https://api.imf.org/external/sdmx/2.1/data/DIP/
#   ..INWD_D_NETLA_FALL_ALL..A?startPeriod=2021&endPeriod=2021
# MREID: https://www.usitc.gov/data/gravity/mreid.htm

args <- commandArgs(trailingOnly = TRUE)
extdata <- function(f) system.file("extdata", f, package = "UAEopenCepa")
regions <- read.csv(extdata("regions_uae.csv"))
countries <- read.csv(extdata("countries_gtap.csv"))
region_of <- setNames(regions$region[match(countries$gtap, regions$gtap)], countries$iso3)
dataset <- readRDS(args[4])

# ---- Country pairs ---------------------------------------------------------------

# A host's own figure comes first. Where it does not report, as the UAE does not,
# the IMF gives the investor's figure for the same investment.
positions <- function(file) {
  x <- read.csv(file, na.strings = "")[c("COUNTRY", "COUNTERPART_COUNTRY", "DV_TYPE", "OBS_VALUE")]
  names(x) <- c("host", "investor", "source", "value")
  x <- x[!is.na(x$value) & x$value != 0 & x$host %in% names(region_of) & x$investor %in% names(region_of), ]
  x <- x[order(x$source != "O"), ]
  x <- x[!duplicated(x[c("host", "investor")]), ]
  x$value <- x$value / 1e6
  x
}
raw <- list("2019" = positions(args[1]), "2021" = positions(args[2]))
pairs <- aggregate(value ~ host + investor, do.call(rbind, raw), mean)
pairs$value <- pmax(pairs$value, 0)
pairs$host <- region_of[pairs$host]
pairs$investor <- region_of[pairs$investor]
stock <- xtabs(value ~ host + investor, pairs)[dataset$sets$reg, dataset$sets$reg]
diag(stock) <- 0

# 2019 and 2021 to 2014 prices, with the US GDP deflator
stock <- stock * 96.421 / mean(c(103.979, 110.159))

# FDI in the UAE comes from its own statistics for the end of 2014, the year of
# the model's data, in millions of USD. The country "Others" has 11% of the total.
# It is in no region, so it is left out here.
AED <- 3.6725
official <- read.csv(args[6], check.names = FALSE, encoding = "UTF-8", colClasses = c(COUNTRY = "character"))
official <- official[official$TIME_PERIOD == 2014 & official$COUNTRY != "_T" & official$COUNTRY != "999", ]
codes <- ISOcodes::ISO_3166_1
iso3 <- codes$Alpha_3[match(suppressWarnings(as.integer(official$COUNTRY)), as.integer(codes$Numeric))]
iso3[official$COUNTRY == "157"] <- "TWN"
if (anyNA(region_of[iso3])) stop("No region for ", paste(unique(official$Country[is.na(region_of[iso3])]), collapse = ", "))
official$investor <- factor(region_of[iso3], dataset$sets$reg)
official$value <- official$OBS_VALUE / AED / 1e6
uae_by_country <- xtabs(value ~ investor, official[official$ECON_ACTIV == "_T", ])
has_official <- table(official$investor[official$ECON_ACTIV == "_T"]) > 0

# UAE investment abroad where the IMF has no figure: the outward view of the
# foreign investment dashboard of the UAE's economy ministry (December 2026), in
# USD million as published. Malaysia is for 2015, Chile for 2018 and Oman for 2016.
# Qatar (2003 to 2015) and Egypt (2013 to 2021) are sums over several years.
# The dashboard's yearly flows, as for Viet Nam, are not used.
dashboard <- c(malaysia = 2370, chile = 117.9, oman = 2400, qatar = 7900, egypt = 16199)
if (any(stock[names(dashboard), "uae"] > 0)) stop("The IMF now has a figure for a country of the dashboard")
stock[names(dashboard), "uae"] <- dashboard

# ---- Sectors -----------------------------------------------------------------------

# MREID's industries in the model's sectors. An industry that covers several is
# split by the capital each one uses in the host.
industry <- list(
  "11" = "agri", "21" = c("oilgas", "mining"), "22" = "utilcons", "23" = "utilcons",
  "31" = c("food", "textiles"), "32" = c("petchem", "othermfg"), "33" = c("metals", "machinery", "othermfg"),
  "42" = "tradetour", "44" = "tradetour", "45" = "tradetour", "48" = "transport", "49" = "transport",
  "51" = "business", "52" = "business", "53" = "business", "54" = "business", "55" = "business",
  "56" = "business", "61" = "public", "62" = "public", "71" = "tradetour", "72" = "tradetour", "81" = "tradetour")
sectors <- sub("^a_", "", dataset$sets$acts)
capital <- dataset$files$gtapdata$evos["capital", , ]
rownames(capital) <- sectors

m <- read.csv(args[3])
m <- m[m$year %in% 2014:2019 & m$naics2 %in% names(industry) & m$iso3_o %in% names(region_of) &
         m$iso3_d %in% names(region_of), ]
m$host <- region_of[m$iso3_d]
m$investor <- region_of[m$iso3_o]
m <- m[m$host != m$investor, ]
m <- aggregate(cbind(TotalassetsthUSD, extensive) ~ host + investor + naics2, m, sum)

# Shares of the sectors in a set of rows. By assets, except in the UAE, where few
# affiliates publish them, so there it is by the number of affiliates.
by_sector <- function(rows, host) {
  size <- if (host == "uae") rows$extensive else rows$TotalassetsthUSD
  out <- setNames(numeric(length(sectors)), sectors)
  for (k in seq_len(nrow(rows))) {
    to <- industry[[as.character(rows$naics2[k])]]
    out[to] <- out[to] + size[k] * capital[to, host] / sum(capital[to, host])
  }
  out / max(sum(out), 1e-9)
}

# The UAE's activities (ISIC sections) in the model's sectors. One that covers
# several is split by the capital each uses in the UAE, and for manufacturing also
# by the number of foreign affiliates in MREID. The split is the same for every investor.
sections <- list(
  A = "agri", B = c("oilgas", "mining"), C = c("food", "textiles", "othermfg", "petchem", "metals", "machinery"),
  D = "utilcons", E = "utilcons", F = "utilcons", G = "tradetour", H = "transport", I = "tradetour", J = "business",
  K = "business", L = "business", M = "business", N = "business", O = "public", P = "public", Q = "public",
  R = "tradetour", S = "tradetour")
uae_value <- local({
  affiliates <- by_sector(m[m$host == "uae", ], "uae")
  to <- vapply(sections, function(s) {
    size <- if (length(s) > 2) affiliates[s] else capital[s, "uae"]
    out <- setNames(numeric(length(sectors)), sectors)
    out[s] <- size / sum(size)
    out
  }, numeric(length(sectors)))
  cells <- xtabs(value ~ factor(ECON_ACTIV, names(sections)) + investor, official[official$ECON_ACTIV != "_T", ])
  # A few cells are below zero, because affiliates can lend to their owners
  pmax(to %*% cells, 0)
})
stock["uae", ] <- colSums(uae_value)

result <- list()
for (host in rownames(stock)) {
  here <- m[m$host == host, ]
  everyone <- by_sector(here, host)
  shares <- sapply(colnames(stock), function(investor) {
    pair <- here[here$investor == investor, ]
    # Few affiliates say little about an investor, so its shares then lean on
    # those of all investors in the host
    n <- sum(pair$extensive) / 6
    own <- by_sector(pair, host)
    # Some investors have affiliates but publish no assets, so they have no shares
    weight <- if (sum(own) > 0) n / (n + 20) else 0
    weight * own + (1 - weight) * everyone
  })
  value <- sweep(shares, 2, stock[host, ], "*")
  if (host == "uae") value <- uae_value
  result[[host]] <- data.frame(host = host, investor = rep(colnames(stock), each = length(sectors)),
                               sector = sectors, stock = as.vector(value))
}
result <- do.call(rbind, result)
total <- xtabs(stock ~ host + investor, result)[rownames(stock), colnames(stock)]
if (max(abs(total - stock)) > 1e-6 * max(stock)) stop("The sectors do not add up to the country pairs")
result <- result[result$stock >= 0.05, ]
result$stock <- round(result$stock, 1)
write.csv(result, file.path(args[5], "fdi_stocks.csv"), row.names = FALSE, quote = FALSE)

# ---- Where each figure comes from -------------------------------------------------

regions_all <- dataset$sets$reg
sources <- expand.grid(investor = regions_all, host = regions_all, stringsAsFactors = FALSE)[2:1]
sources <- sources[sources$host != sources$investor, ]
at <- as.matrix(sources)
by_year <- lapply(raw, function(x) {
  x$host <- factor(region_of[x$host], regions_all)
  x$investor <- factor(region_of[x$investor], regions_all)
  list(all = xtabs(value ~ host + investor, x), own = xtabs(abs(value) ~ host + investor, x[x$source == "O", ]),
       size = xtabs(abs(value) ~ host + investor, x))
})
sources$value_2019 <- round(by_year[["2019"]]$all[at], 1)
sources$value_2021 <- round(by_year[["2021"]]$all[at], 1)
own <- by_year[["2019"]]$own[at] + by_year[["2021"]]$own[at]
size <- by_year[["2019"]]$size[at] + by_year[["2021"]]$size[at]
sources$basis <- ifelse(size == 0, "none", ifelse(own > 0.9 * size, "host", ifelse(own < 0.1 * size, "investor", "mixed")))
to_uae <- sources$host == "uae"
sources$value_2014 <- NA
sources$value_2014[to_uae] <- round(uae_by_country[sources$investor[to_uae]], 1)
sources$value_2014[to_uae & !has_official[sources$investor]] <- NA
sources$basis[to_uae] <- ifelse(has_official[sources$investor[to_uae]], "official", "none")
sources$basis[sources$investor == "uae" & sources$host %in% names(dashboard)] <- "dashboard"
sources$value_2019[size == 0] <- sources$value_2021[size == 0] <- NA
sources$stock <- round(stock[at], 1)
sources$stock[sources$basis == "none"] <- NA
sources <- sources[c("host", "investor", "basis", "value_2014", "value_2019", "value_2021", "stock")]
write.csv(sources, file.path(args[5], "fdi_pairs.csv"), row.names = FALSE, quote = FALSE, na = "")
