# Small single-site data set covering 1 - 9 January 2020
make_temp <- function(values) {
  wide <- data.frame(hhid = 1, t(values))
  names(wide)[-1] <- sprintf("tmp_202001%02d", seq_along(values))
  wide
}

# Days >= 30: T T F T T T F T T
temps <- c(31, 30, 25, 32, 33, 30, 20, 30, 35)

summarize_toy <- function(values, ...) {
  summarize_temperature(make_temp(values), start_month = 1, end_month = 1,
                        start_day = 1, end_day = length(values),
                        wide = FALSE, ...)
}

test_that("heat day counts and share use heat_threshold inclusively", {
  result <- summarize_toy(temps, heat_threshold = 30)
  expect_equal(result$heatdays, 7)
  expect_equal(result$pct_heatdays, 7 / 9)

  result <- summarize_toy(temps, heat_threshold = 31)
  expect_equal(result$heatdays, 4)
  expect_equal(result$pct_heatdays, 4 / 9)
})

test_that("heat interval statistics count consecutive heat days", {
  result <- summarize_toy(temps, heat_threshold = 30)
  expect_equal(result$heat_start, 2)
  expect_equal(result$heat, 3)
  expect_equal(result$heat_end, 2)
})

test_that("heat interval statistics include days equal to heat_threshold", {
  # Only days of exactly 30 are heat days at the ends; interior run of 30s
  x <- c(30, 20, 30, 30, 30, 20, 30)
  result <- summarize_toy(x, heat_threshold = 30)
  expect_equal(result$heat_start, 1)
  expect_equal(result$heat, 3)
  expect_equal(result$heat_end, 1)
})

test_that("heat interval statistics are zero when no heat days occur", {
  result <- summarize_toy(c(20, 21, 22, 23), heat_threshold = 30)
  expect_equal(result$heatdays, 0)
  expect_equal(result$pct_heatdays, 0)
  expect_equal(result$heat_start, 0)
  expect_equal(result$heat, 0)
  expect_equal(result$heat_end, 0)
})

test_that("heat statistics match longest_interval with greater/inclusive", {
  result <- summarize_toy(temps, heat_threshold = 32)
  for (p in c("start", "mid", "end")) {
    col <- c(start = "heat_start", mid = "heat", end = "heat_end")[[p]]
    expect_equal(result[[col]],
                 longest_interval(temps, threshold = 32, direction = "greater",
                                  inclusive = TRUE, period = p))
  }
})

test_that("missing days interrupt heat intervals when na_rm = TRUE", {
  x <- c(20, 31, 31, NA, 31, 20, 31)
  result <- summarize_toy(x, heat_threshold = 30)
  expect_equal(result$heat, 2)
  expect_equal(result$heatdays, 4)
  # Share uses all days, including missing, as denominator
  expect_equal(result$pct_heatdays, 4 / 7)
})

test_that("heat outputs appear in wide output", {
  result <- summarize_temperature(make_temp(temps), start_month = 1,
                                  end_month = 1, start_day = 1, end_day = 9,
                                  heat_threshold = 30)
  expect_true(all(c("pct_heatdays_2020", "heat_start_2020", "heat_2020",
                    "heat_end_2020") %in% names(result)))
})

test_that("kdd_base defaults to heat_threshold", {
  default <- summarize_toy(temps, heat_threshold = 30)
  explicit <- summarize_toy(temps, heat_threshold = 30, kdd_base = 30)
  expect_equal(default$kdd, explicit$kdd)
  expect_equal(default$kdd, sum(pmax(temps - 30, 0)))
})

test_that("heat day counts and shares get rolling deviations and z-scores", {
  # Three seasons (1 - 5 January, 2020 - 2022) with 1, 3, and 4 heat days
  yearly <- list("2020" = c(35, 20, 20, 20, 20),
                 "2021" = c(35, 35, 35, 20, 20),
                 "2022" = c(35, 35, 35, 35, 20))
  values <- unlist(yearly, use.names = FALSE)
  wide <- data.frame(hhid = 1, t(values))
  names(wide)[-1] <- unlist(lapply(names(yearly), function(y) {
    sprintf("tmp_%s01%02d", y, 1:5)
  }))

  result <- summarize_temperature(wide, start_month = 1, end_month = 1,
                                  start_day = 1, end_day = 5,
                                  heat_threshold = 30, lr_years = 2,
                                  wide = FALSE)
  result <- result[order(result$season_year), ]

  expect_equal(result$heatdays, c(1, 3, 4))
  # Only the final season has lr_years = 2 preceding seasons
  expect_equal(result$dev_heatdays, c(NA, NA, 4 - mean(c(1, 3))))
  expect_equal(result$z_heatdays,
               c(NA, NA, (4 - mean(c(1, 3))) / sd(c(1, 3))))
  expect_equal(result$dev_pct_heatdays,
               c(NA, NA, 4 / 5 - mean(c(1, 3) / 5)))
  expect_equal(result$z_pct_heatdays,
               c(NA, NA, (4 / 5 - mean(c(1, 3) / 5)) / sd(c(1, 3) / 5)))

  # Wide output keeps only years with sufficient history
  wide_result <- summarize_temperature(wide, start_month = 1, end_month = 1,
                                       start_day = 1, end_day = 5,
                                       heat_threshold = 30, lr_years = 2)
  expect_true(all(c("dev_heatdays_2022", "z_heatdays_2022",
                    "dev_pct_heatdays_2022", "z_pct_heatdays_2022") %in%
                    names(wide_result)))
  expect_false("dev_heatdays_2020" %in% names(wide_result))
})
