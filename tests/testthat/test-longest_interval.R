rain <- c(0, 2, 3, 0, 0, 2, 0, 3, 0, 0, 0)
tmax <- c(-1, 0, 2, 31, 33, 29, 30, 32, 34, 35, 28, 25)

test_that("rainfall examples return documented values", {
  expect_equal(longest_interval(rain, threshold = 1, direction = "less",
                                period = "end"), 3)
  expect_equal(longest_interval(rain, threshold = 1, direction = "less",
                                period = "mid"), 2)
  expect_equal(longest_interval(rain, threshold = 1, direction = "less",
                                period = "start"), 1)
  expect_equal(longest_interval(rain, threshold = 2, direction = "less",
                                inclusive = TRUE, period = "start"), 2)
})

test_that("temperature examples return documented values", {
  expect_equal(longest_interval(tmax, threshold = 30, direction = "greater",
                                period = "mid"), 3)
  expect_equal(longest_interval(tmax, threshold = 30, direction = "greater",
                                inclusive = TRUE, period = "mid"), 4)
  expect_equal(longest_interval(tmax, threshold = 0, direction = "less",
                                inclusive = TRUE, period = "start"), 2)
  expect_equal(longest_interval(tmax, threshold = 0, direction = "less",
                                period = "start"), 1)
})

test_that("direction and inclusive handle values equal to threshold", {
  # Interior runs are bounded by values far from the threshold
  x_less <- c(10, 5, 5, 10, 4, 10)
  expect_equal(longest_interval(x_less, threshold = 5, direction = "less",
                                inclusive = FALSE, period = "mid"), 1)
  expect_equal(longest_interval(x_less, threshold = 5, direction = "less",
                                inclusive = TRUE, period = "mid"), 2)

  x_greater <- c(0, 5, 5, 0, 6, 0)
  expect_equal(longest_interval(x_greater, threshold = 5,
                                direction = "greater", inclusive = FALSE,
                                period = "mid"), 1)
  expect_equal(longest_interval(x_greater, threshold = 5,
                                direction = "greater", inclusive = TRUE,
                                period = "mid"), 2)
})

test_that("direction defaults to less and inclusive defaults to FALSE", {
  x <- c(1, 0, 1, 1, 0, 0, 0, 1, 1)
  expect_equal(longest_interval(x, threshold = 1, period = "mid"), 3)
  expect_equal(longest_interval(x, threshold = 1, period = "mid"),
               longest_interval(x, threshold = 1, direction = "less",
                                inclusive = FALSE, period = "mid"))
})

test_that("period defaults to start", {
  expect_equal(longest_interval(rain, threshold = 1),
               longest_interval(rain, threshold = 1, period = "start"))
})

test_that("start and end return zero when first or last value fails", {
  x <- c(5, 0, 0, 5)
  expect_equal(longest_interval(x, threshold = 1, period = "start"), 0)
  expect_equal(longest_interval(x, threshold = 1, period = "end"), 0)
})

test_that("mid excludes runs at the start and end of x", {
  # Longest runs are at the ends; interior run is only 1
  x <- c(0, 0, 0, 0, 5, 0, 5, 0, 0, 0, 0)
  expect_equal(longest_interval(x, threshold = 1, period = "mid"), 1)
  expect_equal(longest_interval(x, threshold = 1, period = "start"), 4)
  expect_equal(longest_interval(x, threshold = 1, period = "end"), 4)
})

test_that("mid returns zero when there are no interior runs", {
  # Every value meets criterion
  expect_equal(longest_interval(c(0, 0, 0), threshold = 1, period = "mid"), 0)
  # No value meets criterion
  expect_equal(longest_interval(c(5, 5, 5), threshold = 1, period = "mid"), 0)
  # One stretch meeting criterion followed by one stretch that does not
  expect_equal(longest_interval(c(0, 0, 5, 5), threshold = 1,
                                period = "mid"), 0)
  expect_equal(longest_interval(c(5, 5, 0, 0), threshold = 1,
                                period = "mid"), 0)
})

test_that("NA values are handled as documented", {
  x <- c(0, 0, NA, 0)
  # na_rm = TRUE treats NA as not meeting criterion
  expect_equal(longest_interval(x, threshold = 1, period = "start"), 2)
  expect_equal(longest_interval(x, threshold = 1, period = "end"), 1)
  expect_equal(longest_interval(c(5, 0, 0, NA, 0, 5), threshold = 1,
                                period = "mid"), 2)
  # na_rm = FALSE returns NA if any NA present
  expect_true(is.na(longest_interval(x, threshold = 1, period = "start",
                                     na_rm = FALSE)))
  expect_true(is.na(longest_interval(x, threshold = 1, period = "mid",
                                     na_rm = FALSE)))
  # All NA returns NA regardless of na_rm
  expect_true(is.na(longest_interval(c(NA, NA), threshold = 1)))
  expect_true(is.na(longest_interval(c(NA_real_, NA_real_), threshold = 1,
                                     na_rm = FALSE)))
})

test_that("zero-length input returns NA", {
  expect_true(is.na(longest_interval(numeric(0), threshold = 1)))
})

test_that("invalid arguments produce errors", {
  expect_error(longest_interval(rain, threshold = 1, direction = "equal"))
  expect_error(longest_interval(rain, threshold = 1, period = "middle"))
  expect_error(longest_interval(rain, threshold = 1, inclusive = "yes"),
               "inclusive")
  expect_error(longest_interval(rain, threshold = 1, inclusive = NA),
               "inclusive")
  expect_error(longest_interval(rain, threshold = c(1, 2)), "threshold")
  expect_error(longest_interval(rain, threshold = "1"), "threshold")
  expect_error(longest_interval(rain), "threshold")
  expect_error(longest_interval(as.character(rain), threshold = 1), "numeric")
  expect_error(longest_interval(rain, threshold = 1, na_rm = NA), "na_rm")
})

test_that("summarize_rainfall uses longest_interval for dry statistics", {
  wide <- data.frame(hhid = 1, t(rain))
  names(wide)[-1] <- sprintf("rf_202001%02d", seq_along(rain))
  result <- summarize_rainfall(wide, start_month = 1, end_month = 1,
                               start_day = 1, end_day = length(rain),
                               wide = FALSE)
  expect_equal(result$dry, 2)
  expect_equal(result$dry_start, 1)
  expect_equal(result$dry_end, 3)
})
