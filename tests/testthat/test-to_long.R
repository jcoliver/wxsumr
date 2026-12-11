wide <- data.frame(hhid = c("a", "b"),
                   rf_20200101 = c(1, 2),
                   rf_20200102 = c(3, NA),
                   rf_20200103 = c(0, 5))

test_that("to_long returns one row per site per day", {
  result <- to_long(wide)
  expect_equal(nrow(result), 6)
  expect_equal(names(result), c("hhid", "date", "value"))
  expect_equal(result$hhid, rep(c("a", "b"), each = 3))
  expect_equal(result$date,
               rep(as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")), 2))
  expect_equal(result$value, c(1, 3, 0, 2, NA, 5))
})

test_that("to_long parses dates to Date class and keeps value class", {
  result <- to_long(wide)
  expect_s3_class(result$date, "Date")
  expect_type(result$value, "double")

  int_wide <- data.frame(hhid = 1, tmp_20200101 = 10L, tmp_20200102 = 12L)
  expect_type(to_long(int_wide)$value, "integer")
})

test_that("to_long keeps missing measurements", {
  result <- to_long(wide)
  expect_equal(sum(is.na(result$value)), 1)
  expect_true(is.na(result$value[result$hhid == "b" &
                                   result$date == as.Date("2020-01-02")]))
})

test_that("to_long respects keep_cols", {
  multi <- data.frame(region = "north", hhid = "a",
                      rf_20200101 = 1, rf_20200102 = 2)
  result <- to_long(multi, keep_cols = 1:2)
  expect_equal(names(result), c("region", "hhid", "date", "value"))
  expect_equal(nrow(result), 2)
  expect_equal(result$region, c("north", "north"))

  # Site id column need not be first
  reordered <- data.frame(rf_20200101 = 1, hhid = "a", rf_20200102 = 2)
  result <- to_long(reordered, keep_cols = 2)
  expect_equal(names(result), c("hhid", "date", "value"))
  expect_equal(result$value, c(1, 2))
})

test_that("to_long respects date_sep", {
  dotted <- data.frame(hhid = "a", tmp.20200101 = 5, tmp.20200102 = 6)
  result <- to_long(dotted, date_sep = ".")
  expect_equal(result$date, as.Date(c("2020-01-01", "2020-01-02")))
  expect_equal(result$value, c(5, 6))
})

test_that("to_long warns and returns NA for impossible dates", {
  bad <- data.frame(hhid = 1, rf_20200230 = 1, rf_20200301 = 2)
  # Exactly one warning, from to_long itself
  warnings <- character(0)
  result <- withCallingHandlers(
    to_long(bad),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  expect_length(warnings, 1)
  expect_match(warnings, "could not be parsed into dates")
  expect_true(is.na(result$date[1]))
  expect_equal(result$date[2], as.Date("2020-03-01"))
})

test_that("to_long does not warn when all dates parse", {
  expect_no_warning(to_long(wide))
})

test_that("to_long errors when column names lack the separator", {
  no_sep <- data.frame(hhid = 1, rf20200101 = 1)
  expect_error(to_long(no_sep))
})

test_that("to_long works on bundled rain data", {
  small <- rain[1:2, 1:4]
  result <- to_long(small)
  expect_equal(nrow(result), 2 * 3)
  expect_equal(names(result), c(names(rain)[1], "date", "value"))
  expect_equal(unique(result$date),
               as.Date(sub("^rf_", "", names(rain)[2:4]), format = "%Y%m%d"))
})
