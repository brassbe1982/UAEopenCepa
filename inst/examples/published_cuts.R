# Works out every agreement's tariff cuts by GTAP region and GTAP sector, for users
# who choose their own regions and sectors. The platform then puts them together
# for the regions and sectors of a scenario. See published_schedule.R for the
# import tables that it needs, and for the cuts with the platform's own sectors.
# Usage: Rscript published_cuts.R <GTAP 10 2014 folder> <folder with the import tables> <file for the cuts, csv.gz>

library(UAEopenCepa)
args <- commandArgs(trailingOnly = TRUE)
agreements <- read.csv(system.file("extdata/agreements.csv", package = "UAEopenCepa"))

# Every GTAP sector on its own
mapping <- read_mapping()
mapping$sectors$sector <- gsub("[^a-z]", "", mapping$sectors$gtap)
gtap_sector <- setNames(mapping$sectors$gtap, paste0("c_", mapping$sectors$sector))

one_way <- function(a, exporter, importer) {
  name <- function(code) if (code == "are") "uae" else a$country
  lines <- read.csv(gzfile(system.file(sprintf("extdata/uae_%s_products.csv.gz", a$agreement), package = "UAEopenCepa")),
                    colClasses = c(hs = "character"))
  if (a$skip_first_year) lines$y1 <- NULL
  lines <- lines[lines$importer == if (importer == "are") "uae" else a$agreement, ]
  trade <- read.csv(file.path(args[2], sprintf("%s_from_%s.csv", name(importer), name(exporter))), colClasses = c(hs6 = "character"))
  flows <- sector_flows(args[1], mapping, exporter, importer)
  out <- schedule_from_lines(lines, trade, flows, exporter, importer, start = a$start, years = 2015:2035)$schedule
  data.frame(agreement = a$agreement, exporter = exporter, importer = importer, sector = unname(gtap_sector[out$commodity]),
             year = out$year, cut = out$cut)
}
cuts <- do.call(rbind, lapply(seq_len(nrow(agreements)), function(k) {
  a <- agreements[k, ]
  if (is.na(a$start)) return(NULL)
  rbind(one_way(a, "are", a$gtap), one_way(a, a$gtap, "are"))
}))
write.csv(cuts, gzfile(args[3]), row.names = FALSE, quote = FALSE)
