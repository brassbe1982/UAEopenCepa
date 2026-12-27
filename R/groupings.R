# A user's own regions and sectors. GTAP 10 has 141 regions and 65 sectors. A
# grouping says how they are put together, and has its own dataset and baseline.
# The platform comes with one grouping, in model/. Users add others, which are in
# groupings/, one folder each with the same files as model/ and about.rds.

# GTAP's sectors that trade no goods
GTAP_SERVICES <- c("ely", "gdt", "wtr", "cns", "trd", "afs", "otp", "wtp", "atp", "whs", "cmn", "ofi", "ins", "rsa",
                   "obs", "ros", "osg", "edu", "hht", "dwe")

service_groups <- function(sectors) {
  unique(paste0("c_", sectors$sector)[sectors$gtap %in% GTAP_SERVICES])
}

# The part of a mapping that a dataset keeps: the group of every region and sector
short_mapping <- function(mapping) {
  list(regions = stats::setNames(mapping$regions$region, mapping$regions$gtap),
       sectors = stats::setNames(mapping$sectors$sector, mapping$sectors$gtap))
}

# The mapping of a dataset or run. Those from before version 0.19.0 do not name
# theirs. They all have the default one, or one that is no longer in use.
#' @rdname platform-helpers
#' @export
mapping_of <- function(x) if (is.null(x$mapping)) short_mapping(read_mapping()) else x$mapping

# Regions and sectors one run can have. Time grows with the number of trade flows,
# which is regions x regions x sectors.
GROUPING_LIMITS <- list(regions = c(3, 50), sectors = c(3, 40), flows = 28000)

#' Check a user's own regions and sectors
#'
#' The country under study stays a region of its own. Goods and services stay apart, because lower trade costs are
#' entered separately for each.
#' @param mapping Result of read_mapping()
#' @param country Region code of the country under study in the mapping
#' @param gtap GTAP's code of that country
#' @return The mapping, or an error that says what to change
#' @export
#' @examples
#' mapping <- check_grouping(read_mapping())
#' # All services in one sector
#' services <- mapping$sectors$gtap %in% c("trd", "otp", "wtp", "atp", "whs", "cmn", "ofi", "ins",
#'                                             "rsa", "obs")
#' mapping$sectors$sector[services] <- "business"
#' mapping$sectors$label[services] <- "Business services"
#' mapping <- try(check_grouping(mapping))
check_grouping <- function(mapping, country = "uae", gtap = "are") {
  regions <- mapping$regions
  sectors <- mapping$sectors
  own <- regions$region[regions$gtap == gtap]
  if (!identical(own, country) || sum(regions$region == country) > 1) {
    stop(if (gtap == "are") "The United Arab Emirates" else regions$name[regions$gtap == gtap], " must stay a region of its own")
  }
  for (part in list(list(regions, "region"), list(sectors, "sector"))) {
    names <- unique(part[[1]][c(part[[2]], "label")])
    twice <- names$label[duplicated(names$label) | duplicated(names[[1]])]
    if (length(twice)) stop("Two groups have the same name or code: ", twice[1])
    if (any(!nzchar(names$label))) stop("Every group needs a name")
  }
  service <- sectors$gtap %in% GTAP_SERVICES
  both <- intersect(sectors$sector[service], sectors$sector[!service])
  if (length(both)) {
    stop("Put goods and services in different sectors: ", sectors$label[sectors$sector == both[1]][1], " has both")
  }
  if (!any(service) || all(service)) stop("There must be goods and services")
  n <- c(regions = length(unique(regions$region)), sectors = length(unique(sectors$sector)))
  for (k in names(n)) {
    range <- GROUPING_LIMITS[[k]]
    if (n[[k]] < range[1] || n[[k]] > range[2]) {
      stop(sprintf("There are %d %s. Choose between %d and %d.", n[[k]], k, range[1], range[2]))
    }
  }
  if (grouping_flows(n) > GROUPING_LIMITS$flows) {
    stop(sprintf("%d regions and %d sectors together are too many for one run. With %d regions, choose at most %d sectors.",
                 n[["regions"]], n[["sectors"]], n[["regions"]], floor(GROUPING_LIMITS$flows / n[["regions"]]^2)))
  }
  mapping
}

grouping_flows <- function(n) n[["regions"]]^2 * n[["sectors"]]

# A short code for each new group name, for the model's own files
#' @rdname platform-helpers
#' @export
group_codes <- function(labels, taken = character()) {
  plain <- iconv(labels, "UTF-8", "ASCII//TRANSLIT", sub = "")
  code <- substr(gsub("[^a-z0-9]", "", tolower(plain)), 1, 10)
  code <- ifelse(grepl("^[a-z]", code), code, substr(paste0("g", code), 1, 10))
  for (k in seq_along(code)) {
    used <- c(taken, code[seq_len(k - 1)])
    n <- 2
    first <- code[k]
    while (code[k] %in% used) {
      code[k] <- paste0(substr(first, 1, 10 - nchar(n)), n)
      n <- n + 1
    }
  }
  code
}

# ---- Foreign investment ----------------------------------------------------------

# FDI is known for the default regions and sectors. Groups of them add up. Where a
# group is divided, investment in it follows the capital of each part, and
# investment by it follows what each part owns abroad.
regroup_fdi <- function(detail, source, maps) {
  first <- read_mapping()
  codes <- lapply(list(regions = "region", sectors = "sector"), function(x) unique(first[[paste0(x, "s")]][[x]]))
  default <- list(reg = unique(first$regions$region), acts = paste0("a_", unique(first$sectors$sector)),
                  comm = paste0("c_", unique(first$sectors$sector)))
  stock <- fdi_stocks(default)
  gtap <- names(maps$reg)
  goods <- names(maps$acts)
  if (!setequal(first$regions$gtap, gtap) || !setequal(first$sectors$gtap, goods)) return(NULL)
  region <- factor(first$regions$region[match(gtap, first$regions$gtap)], default$reg)
  sector <- factor(paste0("a_", first$sectors$sector[match(goods, first$sectors$gtap)]), default$acts)

  paid <- detail$evos["capital", goods, gtap]
  capital <- sweep(paid, 2, as.vector(detail$vkb[gtap]) / colSums(paid), "*")
  owned <- if (is.null(source$gdyn)) colSums(detail$evfp, dims = 2)[gtap] else source$gdyn$data$yqht[gtap]
  owned <- pmax(as.vector(owned), 1e-6)

  # Share of each default investor in each new one
  part <- owned / as.vector(tapply(owned, region, sum)[region])
  investors <- matrix(0, length(default$reg), nlevels(maps$reg), dimnames = list(default$reg, levels(maps$reg)))
  for (k in seq_along(gtap)) investors[region[k], maps$reg[k]] <- investors[region[k], maps$reg[k]] + part[k]

  new <- lapply(list(maps$acts, maps$reg, maps$reg), levels)
  names(new) <- c("sector", "investor", "host")
  out <- array(0, lengths(new), new)
  by_host <- group_sum(capital, list(sector, region))
  cells <- expand.grid(s = seq_along(goods), h = seq_along(gtap))
  share <- as.vector(capital) / by_host[cbind(as.integer(sector)[cells$s], as.integer(region)[cells$h])]
  from <- (as.integer(region)[cells$h] - 1) * length(default$acts) + as.integer(sector)[cells$s]
  to <- (as.integer(maps$reg)[cells$h] - 1) * nlevels(maps$acts) + as.integer(maps$acts)[cells$s]
  hosts <- Matrix::sparseMatrix(to, from, x = share, dims = c(nlevels(maps$acts) * nlevels(maps$reg), length(by_host)))
  # Rows are sector and host, columns are the investor
  flat <- matrix(aperm(stock, c(1, 3, 2)), length(by_host))
  flat <- as.matrix(hosts %*% flat %*% investors)
  out[] <- aperm(array(flat, lengths(new)[c(1, 3, 2)]), c(1, 3, 2))
  # Investment inside a region is not foreign
  for (r in new$host) out[, r, r] <- 0
  list(fdi = out, fdi_basis = regroup_basis(region, maps$reg))
}

# Where the figures of each new pair come from
regroup_basis <- function(region, group) {
  known <- fdi_pairs()
  known <- stats::setNames(known$basis, paste(known$host, known$investor))
  parts <- lapply(split(region, group), function(x) unique(as.character(x)))
  whole <- vapply(split(seq_along(region), group), function(at) setequal(at, which(region %in% region[at])), NA)
  out <- expand.grid(host = levels(group), investor = levels(group), stringsAsFactors = FALSE)
  out <- out[out$host != out$investor, ]
  out$basis <- mapply(function(host, investor) {
    from <- known[as.vector(outer(parts[[host]], parts[[investor]], paste))]
    from <- unique(from[!is.na(from) & from != "none"])
    if (!length(from)) "none" else if (!whole[[host]] || !whole[[investor]]) "shared" else
      if (length(from) == 1) from else "mixed"
  }, out$host, out$investor)
  row.names(out) <- NULL
  out
}

# ---- The source, with all regions and sectors --------------------------------------

# What the models read. The rest of GTAP 10 only serves other tables.
SOURCE_FLOWS <- c("evoa", "vfm", "evfa", "vdfm", "vifm", "vdfa", "vifa", "vdpa", "vdpm", "vipa", "vipm", "vdga", "vdgm",
                  "viga", "vigm", "tvom", "vxmd", "vxwd", "viws", "vims", "vst", "vtwr", "save", "vkb", "vdep", "pop", "dpsm")

#' @param source Result of read_source()
#' @param folder Folder to save the source in, and to load it from
#' @rdname build_dataset
#' @export
save_source <- function(source, folder) {
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  # GTAP's figures have the precision of four bytes, which take half the room
  flows <- lapply(source$data[SOURCE_FLOWS], function(x) {
    list(dim = if (is.null(dim(x))) length(x) else dim(x), names = if (is.null(dim(x))) list(names(x)) else dimnames(x),
         value = writeBin(as.vector(x, "double"), raw(), size = 4))
  })
  # Two files, so that each one stays small enough to send
  big <- names(flows) %in% c("vxmd", "vxwd", "viws", "vims")
  saveRDS(flows[big], file.path(folder, "flows-1.rds"), compress = "xz")
  saveRDS(flows[!big], file.path(folder, "flows-2.rds"), compress = "xz")
  source$data <- NULL
  saveRDS(source, file.path(folder, "source.rds"), compress = "xz")
  invisible(folder)
}

#' @rdname build_dataset
#' @export
load_source <- function(folder) {
  source <- readRDS(file.path(folder, "source.rds"))
  flows <- c(readRDS(file.path(folder, "flows-1.rds")), readRDS(file.path(folder, "flows-2.rds")))
  source$data <- lapply(flows, function(f) {
    array(readBin(f$value, "double", prod(f$dim), size = 4), f$dim, f$names)
  })
  source
}

# ---- Changes for other regions and sectors --------------------------------------------

#' Convert a scenario's changes to other regions and sectors
#'
#' Each new cut is an average over the GTAP regions and sectors in the group.
#' Tariff cuts count by the duty paid in GTAP, trade costs by trade, and
#' investment by the host's capital and the investor's assets abroad. A country
#' without the change counts as zero.
#' @param schedules Rows from tariff_schedule(), trade_cost_schedule() and fdi_schedule()
#' @param from,to Mappings, as in the `mapping` of a dataset or run
#' @param source Result of load_source()
#' @return Rows for the new regions and sectors. The attribute `averaged` is TRUE when some
#'   cuts had to be averaged. `published_agreements()` gives the names of the agreements.
#' @export
#' @examples
#' published_agreements()
#' # India's and the UAE's tariff cuts, for the package's own regions and sectors
#' mapping <- read_mapping()
#' standard <- list(regions = setNames(mapping$regions$region, mapping$regions$gtap),
#'                  sectors = setNames(mapping$sectors$sector, mapping$sectors$gtap))
#' head(published_cuts("india", standard))
convert_schedules <- function(schedules, from, to, source) {
  regions <- names(to$regions)
  goods <- names(to$sectors)
  from <- list(regions = from$regions[regions], sectors = from$sectors[goods])
  sets <- list(comm = paste0("c_", unique(from$sectors)), reg = unique(unname(from$regions)))
  into <- factor(paste0("c_", to$sectors), paste0("c_", unique(to$sectors)))
  comm <- match(paste0("c_", from$sectors), sets$comm)
  pairs <- unique(schedules[c("measure", "exporter", "importer")])
  averaged <- FALSE
  out <- list()
  for (measure in unique(pairs$measure)) {
    own <- schedules[schedules$measure == measure, ]
    here <- pairs[pairs$measure == measure, ]
    # The new pairs that hold any part of the old ones
    new <- unique(do.call(rbind, lapply(seq_len(nrow(here)), function(k) {
      expand.grid(exporter = unique(to$regions[from$regions == here$exporter[k]]),
                  importer = unique(to$regions[from$regions == here$importer[k]]), stringsAsFactors = FALSE)
    })))
    new <- new[new$exporter != new$importer, ]
    years <- sort(unique(own$year))
    cuts <- lapply(years, function(y) cut_in_year(own, measure, y, sets))
    for (k in seq_len(nrow(new))) {
      e <- regions[to$regions == new$exporter[k]]
      i <- regions[to$regions == new$importer[k]]
      weight <- pair_weights(source, measure, goods, e, i)
      at_e <- match(from$regions[e], sets$reg)
      at_i <- match(from$regions[i], sets$reg)
      path <- sapply(cuts, function(cut) {
        x <- cut[comm, at_e, at_i, drop = FALSE]
        total <- rowsum(rowSums(weight), into)[, 1]
        # Without any weight, every part counts the same
        plain <- tapply(rowMeans(x), into, mean)
        spread <- function(v) length(v) > 1 && diff(range(v)) > 1e-9
        if (any(tapply(seq_along(goods), into, function(g) spread(x[g, , ][weight[g, , ] > 0])))) averaged <<- TRUE
        ifelse(total > 0, rowsum(rowSums(weight * x), into)[, 1] / total, plain)
      })
      path <- matrix(round(path, 6), nlevels(into), dimnames = list(levels(into), NULL))
      # One line for all products, where that is what the change said
      whole <- all(own$commodity[own$exporter %in% from$regions[e] & own$importer %in% from$regions[i]] == "all") &&
        all(apply(path, 2, function(p) diff(range(p)) < 1e-9))
      if (whole) path <- matrix(path[1, ], 1, dimnames = list("all", NULL))
      for (s in rownames(path)) {
        p <- path[s, ]
        changed <- c(p[1] != 0, diff(p) != 0)
        if (any(changed)) out[[length(out) + 1]] <- data.frame(
          measure = measure, exporter = new$exporter[k], importer = new$importer[k], commodity = s,
          year = years[changed], cut = p[changed], row.names = NULL)
      }
    }
  }
  if (!length(out)) stop("Nothing of this scenario is left with these regions: its changes are all inside one region")
  structure(do.call(rbind, out), averaged = averaged)
}

# How much each GTAP sector, exporter and importer counts in an average
pair_weights <- function(source, measure, goods, e, i) {
  d <- source$data
  if (measure == "tariff") return(pmax(d$vims[goods, e, i, drop = FALSE] - d$viws[goods, e, i, drop = FALSE], 0))
  if (measure == "trade_cost") return(d$viws[goods, e, i, drop = FALSE])
  capital <- d$evfa["capital", goods, i]
  assets <- if (is.null(source$gdyn)) rep(1, length(e)) else source$gdyn$data$yqht[e]
  aperm(array(outer(as.vector(capital), pmax(as.vector(assets), 1e-6)), c(length(goods), length(i), length(e))), c(1, 3, 2))
}

agreements_table <- function() {
  utils::read.csv(system.file("extdata/agreements.csv", package = "UAEopenCepa"), encoding = "UTF-8")
}

# The agreements with published tariff cuts, as choices for the user
#' @rdname convert_schedules
#' @export
published_agreements <- function() {
  a <- agreements_table()
  a <- a[!duplicated(a$agreement), ]
  a <- a[order(a$label), ]
  stats::setNames(a$agreement, paste0("UAE-", a$label))
}

#' @details `published_cuts()` gives the tariff cuts of one of the UAE's agreements, worked
#'   out from its published schedules, for any regions and sectors.
#' @param agreement One of the names in `extdata/agreements.csv`, such as "india"
#' @param source Result of load_source(). Not needed for the platform's own regions and sectors.
#' @rdname convert_schedules
#' @export
published_cuts <- function(agreement, to, source = NULL) {
  first <- short_mapping(read_mapping())
  file <- system.file(sprintf("extdata/uae_%s_cuts.csv", agreement), package = "UAEopenCepa")
  if (nzchar(file) && identical(to$regions[names(first$regions)], first$regions) &&
      identical(to$sectors[names(first$sectors)], first$sectors)) return(utils::read.csv(file))
  cuts <- utils::read.csv(system.file("extdata/published_cuts.csv.gz", package = "UAEopenCepa"))
  cuts <- cuts[cuts$agreement == agreement, ]
  if (!nrow(cuts)) stop("No published cuts for ", agreement)
  if (is.null(source)) stop("GTAP's detailed data is needed for these groups. Give it as `source`, from load_source()")
  each <- list(regions = stats::setNames(nm = names(to$regions)), sectors = stats::setNames(nm = names(to$sectors)))
  convert_schedules(data.frame(measure = "tariff", exporter = cuts$exporter, importer = cuts$importer,
                               commodity = paste0("c_", cuts$sector), year = cuts$year, cut = cuts$cut), each, to, source)
}
