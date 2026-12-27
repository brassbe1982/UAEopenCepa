small_dataset <- list(sets = list(reg = c("uae", "india"), comm = c("food", "cars")), labels = c(uae = "UAE"),
                      tariff = array(c(5, 0), c(2, 2, 2), list(c("food", "cars"), c("uae", "india"), c("uae", "india"))))

test_that("a cut in a tariff that is already zero is pointed out", {
  cut <- function(goods) list(tariff_schedule("uae", "india", goods, start = 2020))
  expect_equal(without_tariff(small_dataset, cut(c("food", "cars"))), "cars from UAE to india")
  expect_null(without_tariff(small_dataset, cut(NULL)))
  expect_null(without_tariff(small_dataset, list(trade_cost_schedule("uae", "india", "cars", 2, 2020))))
})
