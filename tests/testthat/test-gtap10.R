gtap10_dataset <- function(...) {
  folders <- Sys.getenv(c("CEPA_GTAP10", "CEPA_GTAPRD", "CEPA_SSP"))
  skip_if(!all(nzchar(folders)), "Set CEPA_GTAP10, CEPA_GTAPRD and CEPA_SSP to test the GTAP 10 dataset")
  build_dataset(folders[1], folders[2], folders[3], name = "Test", base_year = 2014, years = 2015:2016, ...)
}

test_that("group_sum adds up the right cells and keeps totals", {
  x <- array(1:24, 2:4, list(c("a", "b"), c("x", "y", "z"), NULL))
  out <- group_sum(x, list(NULL, factor(c("q", "p", "q"), c("q", "p")), NULL))
  expect_equal(dim(out), c(2, 2, 4))
  expect_equal(out["b", "q", 3], x["b", "x", 3] + x["b", "z", 3])
  expect_equal(out["a", "p", 2], x["a", "y", 2])
  expect_equal(group_sum(c(1, 2, 4), list(factor(c("m", "n", "m")))), array(c(5, 2), 2, list(c("m", "n"))))
})

test_that("the default mapping covers GTAP 10 and keeps the UAE on its own", {
  mapping <- read_mapping()
  expect_equal(nrow(mapping$regions), 141)
  expect_equal(nrow(mapping$sectors), 65)
  expect_equal(mapping$regions$gtap[mapping$regions$region == "uae"], "are")
  expect_equal(lengths(group_members(mapping$regions))[["eu27"]], 27)
  expect_equal(mapping$regions$region[match(c("nzl", "chl", "ukr", "kaz"), mapping$regions$gtap)],
               c("newzealand", "chile", "ukraine", "othereaeu"))
  expect_false("korea" %in% names(group_members(mapping$regions)))
})

test_that("a mapping with a missing region or a bad code is refused", {
  mapping <- read_mapping()
  sets <- list(h1 = mapping$regions$gtap, h2 = mapping$sectors$gtap, h6 = names(FACTORS))
  mapping$regions <- mapping$regions[mapping$regions$gtap != "ind", ]
  expect_error(mapping_groups(mapping, sets), "ind")
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("gtap,region,label", "are,United Arab Emirates,UAE"), bad)
  expect_error(read_mapping(bad), "Codes need")
})

test_that("solve_core gives the same answer as a full solve", {
  set.seed(1)
  n <- 400
  A <- Matrix::rsparsematrix(n, n, 0.01) + Matrix::Diagonal(n, 3)
  b <- rnorm(n)
  A <- as(A, "CsparseMatrix")
  memory <- new.env()
  expect_equal(solve_core(A, b, memory), as.vector(solve(as.matrix(A), b)))

  # A matrix close to the last one is solved with the old factorisation, and one
  # that is far from it with a new one
  first <- memory$factor
  near <- A
  near@x <- near@x * (1 + 0.02 * rnorm(length(near@x)))
  expect_equal(solve_core(near, b, memory), as.vector(solve(as.matrix(near), b)), tolerance = 1e-10)
  expect_identical(memory$factor, first)
  far <- as(Matrix::rsparsematrix(n, n, 0.01) + Matrix::Diagonal(n, -3), "CsparseMatrix")
  expect_equal(solve_core(far, b, memory), as.vector(solve(as.matrix(far), b)), tolerance = 1e-10)
})

test_that("the GTAP 10 dataset balances and keeps the UAE's totals", {
  dataset <- gtap10_dataset()
  d <- dataset$files$gtapdata
  expect_lt(max(check_accounts(d)), 1e-5)
  old <- HARr::read_har(file.path(Sys.getenv("CEPA_GTAP10"), "basedata.har"))
  expect_equal(sum(d$vfob[, "uae", ]), sum(old$vxwd[, "are", ]))
  expect_equal(unname(d$vkb["uae"]), unname(old$vkb["are"]))
  expect_equal(sum(d$evfp), sum(old$evfa[, colnames(old$evfa) != "cgds", ]))
  india <- sum(old$vims[c("i_s", "nfm", "fmp"), "are", "ind"]) / sum(old$viws[c("i_s", "nfm", "fmp"), "are", "ind"])
  expect_equal(dataset$tariff["c_metals", "uae", "india"], 100 * (india - 1))

  d$vdpp["c_food", "uae"] <- d$vdpp["c_food", "uae"] * 1.5
  d$vdfp["c_food", "a_food", "uae"] <- 0
  expect_error(check_accounts(d), "costs and sales")
})

# Three regions that sell one good to each other and within themselves
small_trade <- function() {
  reg <- c("a", "b", "c")
  cube <- function(x) array(x, c(1, 3, 3), list("oil", reg, reg))
  fob <- cube(c(5, 10, 20, 30, 8, 15, 40, 25, 6))
  freight <- fob * 0.05
  tax <- cube(c(0, 1, 2, 3, 0, 1.5, 0, 0, 0))
  tariff <- (fob + freight) * rep(c(0, 0.1, 0.02), each = 3)
  zero <- fob * 0
  split <- function(x, names) aperm(array(c(x, x * 0), c(1, 3, 3, 2), list("oil", reg, reg, names)), c(4, 1, 2, 3))
  list(vxwd = fob, vxmd = fob - tax, viws = fob + freight, vims = fob + freight + tariff,
       vtwr = split(freight, c("sea", "air")), vtss = split(tariff, c("adv", "spe")),
       tfrv = tariff, adrv = zero, xtrv = tax, purv = zero, mfrv = zero, vrrv = zero)
}

test_that("redirected exports leave every country's totals as they were", {
  old <- small_trade()
  new <- redirect_exports(old, "oil", "a", c(a = 0, b = 0.6, c = 0.4))
  expect_equal(new$vxwd["oil", "a", ], c(a = 0, b = 45, c = 30))
  for (h in c("vxwd", "vxmd")) expect_equal(rowSums(new[[h]]["oil", , ]), rowSums(old[[h]]["oil", , ]))
  for (h in c("vxwd", "viws", "vims")) expect_equal(colSums(new[[h]]["oil", , ]), colSums(old[[h]]["oil", , ]))
  expect_equal(new$vims - new$viws, new$tfrv)
  expect_equal(new$vxwd - new$vxmd, new$xtrv)
  expect_equal(new$viws["oil", , ], new$vxwd["oil", , ] + colSums(new$vtwr[, "oil", , ]))
  expect_error(redirect_exports(old, "oil", "a", c(a = 0, b = 0, c = 1)), "imports in total")
})

test_that("the corrected GTAP 10 dataset balances and sends UAE oil to Asia", {
  earlier <- Sys.getenv("CEPA_GTAP10_2011")
  skip_if(!nzchar(earlier), "Set CEPA_GTAP10_2011 to test the oil trade correction")
  dataset <- gtap10_dataset(earlier = earlier)
  d <- dataset$files$gtapdata
  expect_lt(max(check_accounts(d)), 1e-5)
  oil <- d$vfob["c_oilgas", "uae", ]
  expect_gt(oil["india"], 9000)
  expect_lt(oil["china"], 10000)
  expect_equal(sum(oil), sum(gtap10_dataset()$files$gtapdata$vfob["c_oilgas", "uae", ]))
})
