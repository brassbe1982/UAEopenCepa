test_that("every related publication has a DOI", {
  p <- related_publications()
  expect_identical(nrow(p), 8L)
  expect_match(p$doi, "^10\\.[0-9]{4,}/\\S+$")
  expect_false(anyDuplicated(p$doi) > 0)
})
