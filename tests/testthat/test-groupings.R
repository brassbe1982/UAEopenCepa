standard <- read_mapping()

test_that("groups get short codes that differ", {
  expect_equal(group_codes(c("Saudi Arabia", "Türkiye", "2 countries")), c("saudiarabi", "turkiye", "g2countrie"))
  expect_equal(group_codes(c("Rest of the Gulf", "Rest of the Gulf states"), "gulf"), c("restoftheg", "restofthe2"))
  expect_equal(group_codes("!!!"), "g")
})

# Four regions and three products, with trade that is easy to follow
invented_source <- function() {
  g <- c("a1", "a2", "s1")
  r <- c("are", "ind", "pak", "usa")
  cif <- array(100, c(3, 4, 4), list(g, r, r))
  cif["a2", , ] <- 300
  duty <- cif
  duty[c("a1", "a2"), , ] <- cif[c("a1", "a2"), , ] * 1.1
  list(data = list(viws = cif, vims = duty, evfa = array(1, c(1, 3, 4), list("capital", g, r))))
}
map <- function(regions, sectors) list(regions = c(are = "uae", ind = regions[1], pak = regions[2], usa = "usa"),
                                       sectors = c(a1 = sectors[1], a2 = sectors[2], s1 = "serv"))

test_that("changes fit other regions and sectors, as averages by duty or trade", {
  source <- invented_source()
  fine <- map(c("india", "pakistan"), c("farm", "food"))
  cuts <- rbind(tariff_schedule("india", "uae", "c_farm", 1, 2025, 2), trade_cost_schedule("india", "uae", c("c_food"), 4, 2025))
  expect_equal(convert_schedules(cuts, fine, fine, source)[names(cuts)], cuts[order(cuts$measure != "tariff"), ], ignore_attr = TRUE)
  # One product of two with a quarter of the duty, and one country of two
  coarse <- convert_schedules(cuts, fine, map(c("asia", "asia"), c("goods", "goods")), source)
  expect_true(attr(coarse, "averaged"))
  expect_equal(coarse$cut[coarse$measure == "tariff"], c(0.5, 1) / 4 / 2)
  expect_equal(coarse$cut[coarse$measure == "trade_cost"], 4 * 3 / 4 / 2)
  # From large to small groups, every part gets the same change, and "all" stays one line
  all <- tariff_schedule("asia", "uae", NULL, 1, 2025)
  split <- convert_schedules(all, map(c("asia", "asia"), c("goods", "goods")), fine, source)
  expect_equal(split$exporter, c("india", "pakistan"))
  expect_equal(split$commodity, c("all", "all"))
  expect_equal(split$cut, c(1, 1))
  expect_false(attr(split, "averaged"))
  inside <- tariff_schedule("india", "pakistan", NULL, 1, 2025)
  expect_error(convert_schedules(inside, fine, map(c("asia", "asia"), c("farm", "food")), source), "inside one region")
})

test_that("the published cuts are there for every agreement", {
  a <- agreements_table()
  cuts <- utils::read.csv(system.file("extdata/published_cuts.csv.gz", package = "UAEopenCepa"))
  expect_setequal(cuts$agreement, a$agreement)
  expect_true(all(c(cuts$exporter, cuts$importer) %in% standard$regions$gtap))
  expect_true(all(cuts$sector %in% standard$sectors$gtap))
  expect_true(all(cuts$cut >= 0 & cuts$cut <= 1))
  expect_equal(published_cuts("india", short_mapping(standard)),
               utils::read.csv(system.file("extdata/uae_india_cuts.csv", package = "UAEopenCepa")))
  expect_error(published_cuts("georgia", short_mapping(standard)), "detailed data is needed")
})

# The tests below need GTAP data. Set CEPA_SOURCE to a folder made by save_source(),
# and CEPA_PLATFORM_MODEL to a platform's model folder.
real_source <- function() {
  folder <- Sys.getenv(c("CEPA_SOURCE", "CEPA_PLATFORM_MODEL"))
  skip_if(!all(nzchar(folder)), "Set CEPA_SOURCE and CEPA_PLATFORM_MODEL to test users' own regions and sectors")
  folder
}

test_that("the standard groups give the standard dataset", {
  folder <- real_source()
  source <- load_source(folder[1])
  first <- readRDS(file.path(folder[2], "dataset.rds"))
  made <- dataset_from_source(source, standard, first[c("statements", "exogenous")], first$name, first$note)
  for (h in intersect(names(made$files$gtapdata), names(first$files$gtapdata))) {
    expect_equal(made$files$gtapdata[[h]], first$files$gtapdata[[h]], tolerance = 1e-6, ignore_attr = TRUE)
  }
  expect_equal(made$growth, first$growth, tolerance = 1e-9, ignore_attr = TRUE)
  expect_equal(made$fdi, first$fdi, tolerance = 1e-9, ignore_attr = TRUE)
  expect_equal(made$services, services_of(NULL))
})
