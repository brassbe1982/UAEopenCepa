#' Build a GTAP-RD dataset from the full GTAP 10 data base
#'
#' Groups the 141 regions and 65 sectors into the ones in the mapping, and
#' changes the data to the GTAP version 7 layout that GTAP-RD reads. The method
#' follows GTAP's own programs: GTAPv7-DataConv.tab, aggdat.tab and aggpar.tab
#' (resource 12590) for the data and parameters, bagg.tab for the growth rates.
#'
#' GTAP data must be cited in anything that uses it. Keep it outside the package
#' and outside version control.
#' @param database Folder with one year of GTAP 10: basedata.har, sets.har, default.prm
#' @param model Folder with the GTAP-RD files gtapuv7-rd.tab and BASE.CLS
#' @param projections Path of sspScenV9_2.har, the SSP projections in resource 12590
#' @param mapping Result of read_mapping()
#' @param name,note Name and warning shown with every result
#' @param base_year Year of the data
#' @param years Years to keep growth rates for
#' @param scenario SSP1 to SSP5
#' @param earlier Folder with the 2011 data, to correct where the UAE's oil goes
#'   in 2014. See correct_uae_oil(). Leave it out to use the data as published.
#' @param country The country under study: its region code in the mapping and a short name
#'   for texts. It must be a region of its own.
#' @return `build_dataset()` gives a dataset for run_baseline() and run_model(). Save it with
#'   saveRDS(). `read_source()` and `load_source()` give a list with GTAP's detailed data,
#'   growth and parameters. `save_source()` gives the folder, invisibly.
#' @references
#' Aguiar, A., Chepeliev, M., Corong, E., McDougall, R., and van der Mensbrugghe, D. (2019).
#' The GTAP Data Base: Version 10. *Journal of Global Economic Analysis*, 4(1), 1-27.
#' \doi{10.21642/JGEA.040101AF}
#' @export
#' @examples
#' \dontrun{
#' # These folders hold files from GTAP, under its licence
#' dataset <- build_dataset("gtap10a/2014", "gtap-rd", "sspScenV9_2.har",
#'                          name = "GTAP 10, 2014", base_year = 2014, years = 2015:2035)
#' saveRDS(dataset, "dataset.rds")
#' }
build_dataset <- function(database, model, projections, mapping = read_mapping(), name,
                          base_year, years = base_year + 1:36, note = "", scenario = "SSP2",
                          earlier = NULL, country = c(uae = "UAE")) {
  source <- read_source(database, projections, base_year, years, scenario, earlier)
  dataset_from_source(source, mapping, read_model(model), name, note, country)
}

#' Read GTAP 10 with all its regions and sectors
#'
#' The result holds everything needed to make a dataset for any mapping. Save it
#' in the platform's folder with save_source(), so that users can choose their own
#' regions and sectors. It is GTAP data, so keep it outside version control.
#' @param gdyn Folder with GTAP's GDyn data for the same year, to make datasets
#'   for GDyn too
#' @rdname build_dataset
#' @export
read_source <- function(database, projections, base_year, years = base_year + 1:36, scenario = "SSP2",
                        earlier = NULL, gdyn = NULL) {
  sets <- HARr::read_har(file.path(database, "sets.har"))
  data <- HARr::read_har(file.path(database, "basedata.har"))
  if (!is.null(earlier)) {
    if (base_year != 2014) stop("The oil trade correction is for the 2014 data only")
    data <- correct_uae_oil(data, HARr::read_har(file.path(earlier, "basedata.har")))
  }
  owners <- NULL
  if (!is.null(gdyn)) {
    own <- HARr::read_har(file.path(gdyn, "gddat.har"))
    if (max(abs(own$viws - HARr::read_har(file.path(database, "basedata.har"))$viws)) > 1) {
      stop("The GDyn data is for another year or version of GTAP")
    }
    owners <- list(data = own[c("save", "khat", "yqhf", "yqht", "yqtf", "rrgt", "rrge")],
                   parameters = HARr::read_har(file.path(gdyn, "gdpar.har"))[c("subp", "incp", "esbd", "esbm", "esbv", "esbt")],
                   extra = HARr::read_har(file.path(gdyn, "gdpextra.har")))
  }
  list(base_year = base_year, sets = sets, data = data,
       parameters = HARr::read_har(file.path(database, "default.prm")),
       people = ssp_levels(projections, sets$h1, c(base_year, years), scenario), gdyn = owners)
}

# `model` is a list with the model's statements and what is fixed in it
#' @rdname platform-helpers
#' @export
dataset_from_source <- function(source, mapping, model, name, note = "", country = c(uae = "UAE")) {
  check_country(country)
  if (sum(mapping$regions$region == names(country)) != 1) stop(country, " must be a region of its own in the mapping")
  detail <- gtap_v7_layout(source$data, source$sets$marg)
  maps <- mapping_groups(mapping, source$sets)
  files <- list(gtapsets = grouped_sets(maps, source$sets), gtapdata = group_data(detail, maps),
                gtapparm = group_parameters(detail, source$parameters, maps))
  check_accounts(files$gtapdata)
  labels <- c(maps$labels, sklab = "Skilled labour", unsklab = "Unskilled labour")
  dataset <- make_dataset(model, files, group_growth(source$people, maps$reg), name, source$base_year, note, labels)
  dataset$country <- country
  dataset$limits <- GTAP10_LIMITS[if (names(country) == "uae") 1:3 else 2:3]
  dataset$citation <- GTAP10_CITATION
  dataset$mapping <- short_mapping(mapping)
  dataset$services <- service_groups(mapping$sectors)
  dataset <- c(dataset, regroup_fdi(detail, source, maps))
  class(dataset) <- "cepa_dataset"
  dataset$groups <- group_members(mapping$regions)
  dataset$products <- group_members(mapping$sectors, "sector", "c_")
  dataset
}

# What is in each region or sector that covers more than one
group_members <- function(x, code = "region", prefix = "") {
  if (is.null(x$name)) return(NULL)
  members <- split(x$name, factor(paste0(prefix, x[[code]]), unique(paste0(prefix, x[[code]]))))
  members[lengths(members) > 1]
}

# Shown in every report
GTAP10_LIMITS <- c(
  "The UAE's production structure comes from a 2005 input-output table, scaled to the base year.",
  "Results depend on the base year of the data, which is several years before the agreements.",
  "Growth rates come from projections made in 2020 (SSP2, OECD). They do not include later events.")
GTAP10_CITATION <- paste(
  "Data: Aguiar, A., Chepeliev, M., Corong, E., McDougall, R., & van der Mensbrugghe, D. (2019).",
  "The GTAP Data Base: Version 10. Journal of Global Economic Analysis, 4(1), 1-27.")

#' Read the mapping from GTAP's regions and sectors to the model's
#'
#' The default keeps the UAE and 29 of its partners separate, and puts the
#' smaller partners with an agreement in force in one group. To change the
#' groups, copy the two files from `system.file("extdata", package =
#' "UAEopenCepa")`, edit the last two columns, and pass the new paths.
#' @param regions,sectors Paths of the CSV files. Region and sector codes can
#'   have up to 10 letters and digits.
#' @return A list with two data frames, `regions` and `sectors`: GTAP's code, the model's code
#'   and a label
#' @export
#' @examples
#' mapping <- read_mapping()
#' head(mapping$regions)
#' unique(mapping$sectors$label)
read_mapping <- function(regions = system.file("extdata/regions_uae.csv", package = "UAEopenCepa"),
                         sectors = system.file("extdata/sectors_uae.csv", package = "UAEopenCepa")) {
  read <- function(path, code) {
    x <- utils::read.csv(path, encoding = "UTF-8", colClasses = "character")
    missing <- setdiff(c("gtap", code, "label"), names(x))
    if (length(missing)) stop("Missing column in ", path, ": ", missing[1])
    bad <- x[[code]][!grepl("^[a-z][a-z0-9]{0,9}$", x[[code]])]
    if (length(bad)) stop("Codes need 1 to 10 lower-case letters and digits: ", bad[1])
    if (anyDuplicated(x$gtap)) stop("Listed twice in ", path, ": ", x$gtap[duplicated(x$gtap)][1])
    x
  }
  list(regions = read(regions, "region"), sectors = read(sectors, "sector"))
}

FACTORS <- c(land = "land", tech_aspros = "sklab", clerks = "unsklab", service_shop = "unsklab",
             off_mgr_pros = "sklab", ag_othlowsk = "unsklab", capital = "capital", natlres = "natres")

# Named vectors that give the group of every GTAP region, sector and factor
mapping_groups <- function(mapping, sets) {
  group <- function(x, code, needed, prefix = "") {
    wrong <- c(setdiff(needed, x$gtap), setdiff(x$gtap, needed))
    if (length(wrong)) stop("The mapping and the data have different codes: ", paste(wrong, collapse = ", "))
    order <- unique(x[[code]])
    out <- factor(x[[code]][match(needed, x$gtap)], order, paste0(prefix, order))
    stats::setNames(out, needed)
  }
  labels <- function(x, code, prefix) {
    x <- x[!duplicated(x[[code]]), ]
    stats::setNames(x$label, paste0(prefix, x[[code]]))
  }
  list(
    reg = group(mapping$regions, "region", sets$h1),
    comm = group(mapping$sectors, "sector", sets$h2, "c_"),
    acts = group(mapping$sectors, "sector", sets$h2, "a_"),
    endw = factor(FACTORS[sets$h6], unique(FACTORS)),
    labels = c(labels(mapping$regions, "region", ""), labels(mapping$sectors, "sector", "c_"),
               labels(mapping$sectors, "sector", "a_"))
  )
}

# ---- Version 7 layout ----------------------------------------------------------

# Which sets each header uses, in order. t = tariff type, d = domestic or imported.
V7_SETS <- list(
  evfp = "ear", evfb = "ear", evos = "ear", ftrv = "ear", fbep = "ear",
  vdfp = "car", vdfb = "car", vmfp = "car", vmfb = "car", maks = "car", makb = "car",
  vdpp = "cr", vdpb = "cr", vmpp = "cr", vmpb = "cr", vdgp = "cr", vdgb = "cr", vmgp = "cr", vmgb = "cr",
  vdip = "cr", vdib = "cr", vmip = "cr", vmib = "cr", osep = "cr", isep = "crd", csep = "card",
  vxsb = "crr", vfob = "crr", vcif = "crr", vmsb = "crr", adrv = "crr", tfrv = "crr", purv = "crr",
  mfrv = "crr", vrrv = "crr", xtrv = "crr", vmrt = "tcrr", vst = "mr", vtwr = "mcrr",
  save = "r", vkb = "r", vdep = "r", pop = "r", dpsm = "r")

gtap_v7_layout <- function(old, margins) {
  sectors <- dimnames(old$vdfm)[[2]]
  sectors <- setdiff(sectors, "cgds")
  firms <- function(x) if (!is.null(x)) x[, sectors, , drop = FALSE]
  investment <- function(x) x[, "cgds", ]
  new <- list(
    evfp = firms(old$evfa), evfb = firms(old$vfm), ftrv = firms(old$ftrv), fbep = if (!is.null(old$fbep)) -firms(old$fbep),
    vdfp = firms(old$vdfa), vdfb = firms(old$vdfm), vmfp = firms(old$vifa), vmfb = firms(old$vifm),
    vdpp = old$vdpa, vdpb = old$vdpm, vmpp = old$vipa, vmpb = old$vipm,
    vdgp = old$vdga, vdgb = old$vdgm, vmgp = old$viga, vmgb = old$vigm,
    vdip = investment(old$vdfa), vdib = investment(old$vdfm),
    vmip = investment(old$vifa), vmib = investment(old$vifm),
    osep = if (!is.null(old$osep)) -old$osep,
    isep = if (!is.null(old$isep)) -old$isep[, "cgds", , ], csep = if (!is.null(old$isep)) -old$isep[, sectors, , ],
    vxsb = old$vxmd, vfob = old$vxwd, vcif = old$viws, vmsb = old$vims, vmrt = old$vtss)
  same <- c("adrv", "tfrv", "purv", "mfrv", "vrrv", "xtrv", "vst", "vtwr", "save", "vkb", "vdep", "pop", "dpsm")
  new[same] <- old[same]
  # A saved source leaves out what GTAP-RD never reads
  new <- new[lengths(new) > 0]

  # Factor income after income tax, shared over activities by their use of the factor
  used <- apply(new$evfb, c(1, 3), sum)
  after_tax <- ifelse(used > 0, old$evoa / used, 0)
  new$evos <- sweep(new$evfb, c(1, 3), after_tax, "*")

  # Each activity makes one commodity. Basic price value is sales; supply price value is cost.
  sales <- new$vdpb + new$vdgb + new$vdib + apply(new$vdfb, c(1, 3), sum) + apply(new$vxsb, 1:2, sum)
  sales[margins, ] <- sales[margins, ] + new$vst[margins, ]
  cost <- apply(new$vdfp, 2:3, sum) + apply(new$vmfp, 2:3, sum) + apply(new$evfp, 2:3, sum)
  diagonal <- function(value) {
    out <- array(0, c(length(sectors), dim(value)), c(list(sectors), dimnames(value)))
    out[cbind(rep(seq_along(sectors), ncol(value)), rep(seq_along(sectors), ncol(value)),
              rep(seq_len(ncol(value)), each = length(sectors)))] <- value
    out
  }
  new$makb <- diagonal(sales)
  new$maks <- diagonal(sales - (old$tvom - cost))
  new
}

# ---- Grouping --------------------------------------------------------------------

# Sum an array over groups. `groups` has a factor, or NULL to keep the dimension, per dimension.
group_sum <- function(x, groups) {
  size <- dim(x)
  names <- dimnames(x)
  if (is.null(size)) {
    size <- length(x)
    names <- list(NULL)
  }
  for (k in seq_along(size)) {
    if (is.null(groups[[k]])) next
    others <- seq_along(size)[-k]
    flat <- matrix(aperm(array(x, size), c(k, others)), size[k])
    flat <- rowsum(flat, groups[[k]], reorder = TRUE)
    size[k] <- nrow(flat)
    names[[k]] <- levels(groups[[k]])
    x <- aperm(array(flat, c(size[k], size[others])), order(c(k, others)))
  }
  array(x, size, names)
}

group_data <- function(detail, maps) {
  margins <- dimnames(detail$vst)[[1]]
  by <- list(r = maps$reg, c = maps$comm, a = maps$acts, e = maps$endw, m = droplevels(maps$comm[margins]))
  out <- lapply(stats::setNames(nm = intersect(names(V7_SETS), names(detail))), function(h) {
    sets <- strsplit(V7_SETS[[h]], "")[[1]]
    group_sum(detail[[h]], lapply(sets, function(s) by[[s]]))
  })
  out$dpsm <- out$dpsm / as.vector(table(maps$reg))
  # The model divides by total use, so a good that government or investors never
  # buy (such as crude oil) gets one dollar, which is too small to affect results
  for (buyer in list(c("vdgp", "vdgb", "vmgp"), c("vdip", "vdib", "vmip"))) {
    none <- out[[buyer[1]]] + out[[buyer[3]]] == 0
    out[[buyer[1]]][none] <- out[[buyer[2]]][none] <- 1e-6
  }
  c(out, list(dver = 6))
}

grouped_sets <- function(maps, sets) {
  reg <- levels(maps$reg)
  comm <- levels(maps$comm)
  # The price index of manufactures (MUV) uses the high-income exporters
  rich <- c("aus", "nzl", "jpn", "kor", "usa", "can", "deu", "fra", "ita", "gbr")
  list(
    dver = 6, reg = reg, comm = comm, acts = levels(maps$acts),
    endw = c("land", "unsklab", "sklab", "capital", "natres"), endm = c("unsklab", "sklab", "capital"),
    endl = c("unsklab", "sklab"), endc = "capital", ends = "land", endf = "natres",
    marg = levels(droplevels(maps$comm[sets$marg])), tars = sets$tars,
    rmuv = levels(droplevels(maps$reg[rich])),
    cmuv = levels(droplevels(maps$comm[c("ofd", "tex", "chm", "nmm", "fmp", "ele", "omf")])))
}

group_parameters <- function(detail, old, maps) {
  reg <- levels(maps$reg)
  comm <- levels(maps$comm)
  acts <- levels(maps$acts)
  sectors <- names(maps$comm)
  table <- function(value, ...) array(value, lengths(list(...)), list(...))
  # Average with expenditure weights; the plain average where nothing is spent
  average <- function(value, weight, rows, columns) {
    groups <- list(rows, columns)
    total <- group_sum(weight, groups)
    plain <- group_sum(value, groups) / group_sum(value * 0 + 1, groups)
    ifelse(total > 0, group_sum(weight * value, groups) / total, plain)
  }
  # GTAP's sector elasticities are the same everywhere, so the weights are world totals
  by_sector <- function(value, weight, groups) {
    world <- rowSums(weight)
    value <- as.vector(value[sectors])
    one <- rowsum(value * world, groups)[, 1] / rowsum(world, groups)[, 1]
    table(rep(one, length(reg)), levels(groups), reg)
  }

  households <- detail$vdpp + detail$vmpp
  firms_import <- apply(detail$vmfp, c(1, 3), sum)
  imports <- firms_import + detail$vmpp + detail$vmgp + detail$vmip
  all_use <- imports + apply(detail$vdfp, c(1, 3), sum) + detail$vdpp + detail$vdgp + detail$vdip
  value_added <- apply(detail$evfp, 2:3, sum)
  inputs <- apply(detail$vdfp, 2:3, sum) + apply(detail$vmfp, 2:3, sum)

  endw <- c("land", "unsklab", "sklab", "capital", "natres")
  flag <- table(0, endw, c("mobile", "sluggish", "fixed"))
  flag[cbind(endw, c("sluggish", "mobile", "mobile", "mobile", "fixed"))] <- 1
  list(
    subp = average(old$subp, households, maps$comm, maps$reg),
    incp = average(old$incp, households, maps$comm, maps$reg),
    esbv = by_sector(old$esbv, value_added, maps$acts),
    esbd = by_sector(old$esbd, all_use, maps$comm),
    esbm = by_sector(old$esbm, imports, maps$comm),
    esbt = by_sector(old$esbt, inputs + value_added, maps$acts),
    esbc = table(0, acts, reg), esbi = table(0, reg), esbg = table(1, reg),
    esbs = table(1, levels(droplevels(maps$comm[dimnames(detail$vst)[[1]]]))),
    etrq = table(-0.000001, acts, reg), esbq = table(0, comm, reg),
    # Defaults of GTAP's GTAP-RD aggregation: land moves slowly between crops,
    # and labour, land and natural resource supply respond to real returns
    etre = table(rep(c(-1, -2, -2, -2, -0.000001), length(reg)), endw, reg),
    esms = table(0.5, c("unsklab", "sklab", "land"), reg),
    espf = table(0.5, "natres", acts, reg),
    eflg = flag, rdlt = old$rdlt,
    rflx = group_sum(old$rflx, list(maps$reg)) / as.vector(base::table(maps$reg))
  )
}

#' Check that a dataset's accounts balance
#'
#' Costs must equal sales, imports must equal use of imports, transport services
#' sold must equal those bought, and each region's income must equal its spending
#' and saving. For GETAB-D, what people own must also equal the capital that there is.
#' @param d A dataset, or data in the version 7 layout
#' @param tolerance Largest gap allowed, as a share of the total
#' @return The largest gap in each account, invisibly. Stops if one is too large.
#' @export
#' @examples
#' economy <- example_dataset()
#' signif(check_accounts(economy), 2)
check_accounts <- function(d, tolerance = 1e-4) {
  if (inherits(d, "cepa_dataset")) {
    if (model_name(d) == "GDyn") stop("GDyn's own data have another layout. Check the GTAP-RD dataset that they were made with.")
    if (has_own_fdi(d)) return(large_gaps(getabd_accounts(tablo_load(d$statements, d$files)), tolerance))
    d <- d$files$gtapdata
  }
  gap <- function(a, b) max(abs(a - b) / max(1, abs(b)), abs(a - b) / pmax(abs(b), 1e-3 * max(abs(b))))
  cost <- apply(d$vdfp, 2:3, sum) + apply(d$vmfp, 2:3, sum) + apply(d$evfp, 2:3, sum)
  use <- d$vdpb + d$vdgb + d$vdib + apply(d$vdfb, c(1, 3), sum) + apply(d$vxsb, 1:2, sum)
  use[rownames(d$vst), ] <- use[rownames(d$vst), ] + d$vst
  imported <- d$vmpb + d$vmgb + d$vmib + apply(d$vmfb, c(1, 3), sum)
  bought <- function(x) colSums(x)
  spending <- colSums(d$vdpp + d$vmpp + d$vdgp + d$vmgp + d$vdip + d$vmip)
  trade <- apply(d$vfob, 2, sum) + colSums(d$vst) - apply(d$vcif, 3, sum)
  # Income: factor payments plus every tax, so product by income
  taxes <- colSums(d$vdpp + d$vmpp + d$vdgp + d$vmgp + d$vdip + d$vmip -
                     d$vdpb - d$vmpb - d$vdgb - d$vmgb - d$vdib - d$vmib) +
    apply(d$vdfp + d$vmfp - d$vdfb - d$vmfb, 3, sum) + apply(d$makb - d$maks, 3, sum) +
    apply(d$vfob - d$vxsb, 2, sum) + apply(d$vmsb - d$vcif, 3, sum)
  gaps <- c(
    "costs and sales" = gap(cost, apply(d$maks, 2:3, sum)),
    "supply and use" = gap(apply(d$makb, c(1, 3), sum), use),
    "imports and their use" = gap(imported, apply(d$vmsb, c(1, 3), sum)),
    "import and export values" = gap(d$vcif, d$vfob + apply(d$vtwr, 2:4, sum)),
    "transport services" = gap(rowSums(d$vst), apply(d$vtwr, 1, sum)),
    "GDP by spending and by income" = gap(spending + trade, apply(d$evfp, 3, sum) + taxes))
  large_gaps(gaps, tolerance)
}

# Stops when an account does not balance
large_gaps <- function(gaps, tolerance) {
  large <- !is.finite(gaps) | gaps > tolerance
  if (any(large)) stop("The accounts do not balance: ", paste(sprintf("%s (%.2g)", names(gaps), gaps)[large], collapse = ", "))
  invisible(gaps)
}

# People and GDP by GTAP region in each year, from the SSP projections. The method
# follows GTAP's bagg.tab: population, population aged 15 to 64 for both kinds of
# labour, and the OECD's GDP projection.
ssp_levels <- function(path, regions, years, scenario = "SSP2") {
  ssp <- HARr::read_har(path)
  s <- tolower(scenario)
  country <- tolower(ssp$iso)
  group <- factor(stats::setNames(regions, regions)[ssp$mapr[seq_along(country)]], regions)
  y <- paste0("y", years)
  # A region without projections, such as GTAP's leftover territories, has zeros
  total <- function(level) {
    sums <- rowsum(level[, y], as.character(group))
    out <- matrix(0, length(regions), length(y), dimnames = list(regions, y))
    out[rownames(sums), ] <- sums
    out
  }
  list(population = total(ssp$pop[s, , "ptotl", ]), labour = total(ssp$pop[s, , "p1564", ]),
       gdp = total(ssp$gdps["oecd", s, "gdp", , ]))
}

# Yearly growth in percent for each group of regions
group_growth <- function(people, regions) {
  growth <- lapply(people, function(level) {
    level <- group_sum(level, list(regions[rownames(level)], NULL))
    out <- 100 * (level[, -1, drop = FALSE] / level[, -ncol(level), drop = FALSE] - 1)
    if (any(!is.finite(out))) stop("No growth projections for some regions")
    out
  })
  labour <- growth$labour
  skills <- c("unsklab", "sklab")
  list(population = growth$population,
       labour = aperm(array(labour, c(dim(labour), 2), c(dimnames(labour), list(skills))), c(3, 1, 2)),
       gdp_per_person = 100 * ((100 + growth$gdp) / (100 + growth$population) - 1))
}
