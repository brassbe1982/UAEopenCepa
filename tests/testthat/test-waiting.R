# In a Shiny app, an argument can say "not ready yet" with an error of its own class. A generic
# of Matrix wraps that error in another one, and the app then shows it as a failure.
test_that("an argument that isn't ready keeps its own error", {
  waiting <- structure(class = c("waiting", "error", "condition"), list(message = "not ready", call = NULL))
  wrapped <- character()
  for (name in getNamespaceExports("UAEopenCepa")) {
    f <- getExportedValue("UAEopenCepa", name)
    if (is.function(f)) for (argument in setdiff(names(formals(f)), "...")) {
      found <- tryCatch({
        eval(as.call(c(list(f), setNames(list(quote(stop(waiting))), argument))))
        NULL
      }, error = identity)
      if (!is.null(found) && grepl("selecting a method", conditionMessage(found))) wrapped <- c(wrapped, paste(name, argument))
    }
  }
  expect_equal(wrapped, character())
})
