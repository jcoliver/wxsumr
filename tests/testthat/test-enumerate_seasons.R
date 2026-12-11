# season_year -------------------------------------------------------------------

test_that("season_year assigns observation year for within-year seasons", {
  # Season 1 March through 1 November
  dates <- as.Date(c("2020-02-29", "2020-03-01", "2020-06-15", "2020-11-01",
                     "2020-11-02"))
  expect_equal(season_year(dates, start_month = 3, end_month = 11,
                           start_day = 1, end_day = 1),
               c(NA, 2020, 2020, 2020, NA))
})

test_that("season_year assigns starting year for seasons spanning new year", {
  # Season 30 November through 15 March
  dates <- as.Date(c("1983-12-15", "1984-03-01", "1984-03-15", "1984-03-16",
                     "1984-11-29", "1984-11-30", "1985-03-15"))
  expect_equal(season_year(dates, start_month = 11, end_month = 3,
                           start_day = 30, end_day = 15),
               c(1983, 1983, 1983, NA, NA, 1984, 1984))
})

test_that("season_year treats start and end days as inclusive", {
  dates <- as.Date(c("2020-05-31", "2020-06-01", "2020-06-10", "2020-06-11"))
  # Season entirely within one month
  expect_equal(season_year(dates, start_month = 6, end_month = 6,
                           start_day = 1, end_day = 10),
               c(NA, 2020, 2020, NA))
})

test_that("season_year end_day defaults to start_day and start_day to 15", {
  dates <- as.Date(c("2020-03-14", "2020-03-15", "2020-05-15", "2020-05-16"))
  expect_equal(season_year(dates, start_month = 3, end_month = 5),
               c(NA, 2020, 2020, NA))
  expect_equal(season_year(dates, start_month = 3, end_month = 5,
                           start_day = 14),
               c(2020, 2020, NA, NA))
  expect_equal(season_year(dates, start_month = 3, end_month = 5,
                           start_day = 14, end_day = 16),
               c(2020, 2020, 2020, 2020))
})

test_that("season_year handles multiple years and unsorted dates", {
  dates <- as.Date(c("2022-01-05", "2020-12-20", "2021-12-31", "2021-01-31",
                     "2021-02-01"))
  # Season 1 December through 31 January
  expect_equal(season_year(dates, start_month = 12, end_month = 1,
                           start_day = 1, end_day = 31),
               c(2021, 2020, 2021, 2020, NA))
})

test_that("season_year returns NA for missing dates", {
  dates <- as.Date(c("2020-06-01", NA))
  expect_equal(season_year(dates, start_month = 3, end_month = 11,
                           start_day = 1, end_day = 1),
               c(2020, NA))
})

test_that("season_year handles end days that do not exist in every month/year", {
  # Season 1 March through 31 April is effectively through 30 April
  dates <- as.Date(c("2020-04-15", "2020-05-01"))
  expect_equal(season_year(dates, start_month = 3, end_month = 4,
                           start_day = 1, end_day = 31),
               c(2020, NA))
  # Season 1 December through 29 February, including a non-leap year
  dates <- as.Date(c("2021-12-01", "2022-01-15", "2022-02-28"))
  expect_equal(season_year(dates, start_month = 12, end_month = 2,
                           start_day = 1, end_day = 29),
               c(2021, 2021, 2021))
})

test_that("season_year returns zero-length output for zero-length input", {
  expect_length(season_year(as.Date(character(0)), start_month = 3,
                            end_month = 11), 0)
})

# .season_boundary --------------------------------------------------------------

test_that(".season_boundary builds dates for each year", {
  expect_equal(.season_boundary(years = c(2020, 2021, 2020), month = 3,
                                day = 15),
               as.Date(c("2020-03-15", "2021-03-15", "2020-03-15")))
})

test_that(".season_boundary falls back to last day of month", {
  expect_equal(.season_boundary(years = c(2020, 2021), month = 2, day = 29),
               as.Date(c("2020-02-29", "2021-02-28")))
  expect_equal(.season_boundary(years = 2020, month = 4, day = 31),
               as.Date("2020-04-30"))
  expect_equal(.season_boundary(years = 2020, month = 12, day = 31),
               as.Date("2020-12-31"))
})

test_that(".season_boundary returns NA for missing years", {
  result <- .season_boundary(years = c(2020, NA), month = 6, day = 1)
  expect_s3_class(result, "Date")
  expect_equal(result, as.Date(c("2020-06-01", NA)))
})

test_that("enumerate_seasons keeps rows with impossible boundary days", {
  df <- data.frame(hhid = "a",
                   date = as.Date(c("2021-02-27", "2021-02-28", "2021-03-01")),
                   value = 1:3)
  result <- enumerate_seasons(df, start_month = 1, end_month = 2,
                              start_day = 1, end_day = 29)
  expect_equal(result$value, c(1, 2))
})

test_that("enumerate_seasons drops rows with missing dates", {
  df <- data.frame(hhid = "a", date = as.Date(c("2020-06-01", NA)),
                   value = 1:2)
  result <- enumerate_seasons(df, start_month = 3, end_month = 11,
                              start_day = 1, end_day = 1)
  expect_equal(result$value, 1)
})

# enumerate_seasons -------------------------------------------------------------

long_data <- data.frame(
  hhid = rep(c("a", "b"), each = 6),
  date = rep(as.Date(c("1983-12-15", "1984-03-01", "1984-03-16", "1984-11-29",
                       "1984-11-30", "1985-03-15")), times = 2),
  value = 1:12
)

test_that("enumerate_seasons adds season_year and drops out-of-season rows", {
  result <- enumerate_seasons(long_data, start_month = 11, end_month = 3,
                              start_day = 30, end_day = 15)
  expect_true("season_year" %in% names(result))
  expect_equal(nrow(result), 8)
  expect_equal(result$value, c(1, 2, 5, 6, 7, 8, 11, 12))
  expect_equal(result$season_year, rep(c(1983, 1983, 1984, 1984), times = 2))
  expect_false(anyNA(result$season_year))
})

test_that("enumerate_seasons retains all original columns", {
  result <- enumerate_seasons(long_data, start_month = 11, end_month = 3,
                              start_day = 30, end_day = 15)
  expect_equal(names(result), c(names(long_data), "season_year"))
  expect_s3_class(result$date, "Date")
})

test_that("enumerate_seasons matches season_year", {
  result <- enumerate_seasons(long_data, start_month = 1, end_month = 12,
                              start_day = 1, end_day = 31)
  # Whole-year season keeps every row
  expect_equal(nrow(result), nrow(long_data))
  expect_equal(result$season_year,
               season_year(long_data$date, start_month = 1, end_month = 12,
                           start_day = 1, end_day = 31))
})

test_that("enumerate_seasons returns zero rows when no dates fall in season", {
  result <- enumerate_seasons(long_data, start_month = 6, end_month = 8,
                              start_day = 1, end_day = 31)
  expect_equal(nrow(result), 0)
  expect_true("season_year" %in% names(result))
})

test_that("enumerate_seasons rejects invalid months and days", {
  expect_error(enumerate_seasons(long_data, start_month = 0, end_month = 3),
               "start_month")
  expect_error(enumerate_seasons(long_data, start_month = 13, end_month = 3),
               "start_month")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 0),
               "end_month")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 13),
               "end_month")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 3,
                                 start_day = 0),
               "start day")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 3,
                                 start_day = 32),
               "start day")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 3,
                                 start_day = 1, end_day = 0),
               "end day")
  expect_error(enumerate_seasons(long_data, start_month = 1, end_month = 3,
                                 start_day = 1, end_day = 32),
               "end day")
})
