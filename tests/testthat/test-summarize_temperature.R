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

# Two sites, nine days: site b is 10 degrees cooler every day
two_sites <- data.frame(hhid = c("a", "b"), rbind(temps, temps - 10),
                        row.names = NULL)
names(two_sites)[-1] <- sprintf("tmp_202001%02d", seq_along(temps))

summarize_two_data <- function(data, ...) {
  summarize_temperature(data, start_month = 1, end_month = 1,
                        start_day = 1, end_day = 9, wide = FALSE, ...)
}

summarize_two <- function(...) {
  summarize_temperature(two_sites, start_month = 1, end_month = 1,
                        start_day = 1, end_day = 9, ...)
}

test_that("basic daily statistics are correct", {
  result <- summarize_two(wide = FALSE)
  result <- result[order(result$hhid), ]
  expect_equal(result$hhid, c("a", "b"))
  expect_equal(result$season_year, c(2020, 2020))
  expect_equal(result$mean, c(mean(temps), mean(temps - 10)))
  expect_equal(result$median, c(30, 20))
  expect_equal(result$sd, rep(sd(temps), 2))
  expect_equal(result$skew,
               rep((mean(temps) - median(temps)) / sd(temps), 2))
  expect_equal(result$max, c(35, 25))
})

test_that("growing degree days are capped between gdd_low and gdd_high", {
  result <- summarize_two(wide = FALSE)
  result <- result[order(result$hhid), ]
  expected <- function(x, low, high) sum(pmin(pmax(x - low, 0), high - low))
  expect_equal(result$gdd, c(expected(temps, 10, 30),
                             expected(temps - 10, 10, 30)))
  expect_equal(result$gdd[1], 165)

  narrow <- summarize_two(wide = FALSE, gdd_low = 25, gdd_high = 31)
  narrow <- narrow[order(narrow$hhid), ]
  expect_equal(narrow$gdd, c(expected(temps, 25, 31),
                             expected(temps - 10, 25, 31)))
})

test_that("killing degree days use kdd_base when provided", {
  result <- summarize_two(wide = FALSE, heat_threshold = 30, kdd_base = 25)
  result <- result[order(result$hhid), ]
  expect_equal(result$kdd, c(sum(pmax(temps - 25, 0)),
                             sum(pmax(temps - 10 - 25, 0))))
  # heat day statistics still use heat_threshold
  expect_equal(result$heatdays, c(7, 0))
})

test_that("temperature bins have one column per bin and shares sum to 1", {
  for (b in c(2, 3, 4, 5)) {
    result <- summarize_two(wide = FALSE, bins = b)
    bin_cols <- grep("^tempbin_", names(result), value = TRUE)
    expect_equal(bin_cols, sprintf("tempbin_%02d", seq_len(b)))
    expect_equal(rowSums(as.data.frame(result[, bin_cols])),
                 rep(1, nrow(result)))
  }
})

test_that("bin summary columns are added per site", {
  result <- summarize_two(bins = 3)
  expect_true(all(c("binmean_01", "binsd_01", "binmean_03", "binsd_03") %in%
                    names(result)))
  expect_false(any(grepl("binmean_.*_2020", names(result))))
})

test_that("wide output has one row per site and year-suffixed columns", {
  result <- summarize_two()
  expect_equal(nrow(result), 2)
  expect_equal(names(result)[1], "hhid")
  expect_true(all(c("mean_2020", "gdd_2020", "kdd_2020", "heatdays_2020",
                    "tempbin_01_2020") %in% names(result)))
  # Not enough history for rolling statistics, so those columns are dropped
  expect_false(any(grepl("^(dev|z)_", names(result))))
})

test_that("seasons spanning the new year are labelled by starting year", {
  dates <- seq(as.Date("2020-12-30"), as.Date("2021-01-02"), by = "day")
  span <- data.frame(hhid = "a", t(c(10, 20, 30, 40)))
  names(span)[-1] <- paste0("tmp_", format(dates, "%Y%m%d"))
  result <- summarize_temperature(span, start_month = 12, end_month = 1,
                                  start_day = 30, end_day = 2, wide = FALSE)
  expect_equal(nrow(result), 1)
  expect_equal(result$season_year, 2020)
  expect_equal(result$mean, 25)
})

test_that("complete_only drops seasons missing their start or end day", {
  missing_end <- two_sites[, 1:8]
  expect_equal(nrow(summarize_two_data(missing_end, complete_only = TRUE)), 0)
  expect_equal(nrow(summarize_two_data(missing_end, complete_only = FALSE)), 2)
})

test_that("id_index and date_sep are honored", {
  dotted <- data.frame(tmp.20200101 = 28, site = "s", tmp.20200102 = 32)
  result <- summarize_temperature(dotted, start_month = 1, end_month = 1,
                                  start_day = 1, end_day = 2, id_index = 2,
                                  date_sep = ".", wide = FALSE)
  expect_equal(names(result)[1:2], c("season_year", "site"))
  expect_equal(result$site, "s")
  expect_equal(result$mean, 30)
  expect_equal(result$heatdays, 1)
})

test_that("missing values are ignored in summary statistics", {
  x <- c(31, NA, 25, 35)
  result <- summarize_toy(x, heat_threshold = 30)
  expect_equal(result$mean, mean(x, na.rm = TRUE))
  expect_equal(result$max, 35)
  expect_equal(result$kdd, 1 + 5)
})

test_that("seasons with only missing values give NA statistics", {
  result <- summarize_toy(c(NA_real_, NA_real_))
  expect_true(is.na(result$mean))
  expect_true(is.na(result$median))
  expect_true(is.na(result$max))
  expect_true(is.na(result$heat))
  expect_true(is.na(result$tempbin_01))
})

test_that("bins = 1 puts all days in a single bin", {
  result <- summarize_two(wide = FALSE, bins = 1)
  expect_equal(result$tempbin_01, c(1, 1))
})

test_that("na_rm = FALSE with missing values returns results", {
  result <- summarize_toy(c(31, NA, 25, 35), na_rm = FALSE)
  expect_equal(nrow(result), 1)
  for (col in c("mean", "median", "max", "gdd", "kdd", "heatdays", "heat",
                sprintf("tempbin_%02d", 1:4))) {
    expect_true(is.na(result[[col]]), label = col)
  }
})

test_that("invalid arguments produce errors", {
  expect_error(summarize_two(gdd_low = 30, gdd_high = 30), "gdd_high")
  expect_error(summarize_two(gdd_low = 30, gdd_high = 10), "gdd_high")
  expect_error(summarize_two(heat_threshold = "30"), "heat_threshold")
  expect_error(summarize_two(heat_threshold = c(30, 31)), "heat_threshold")
  expect_error(summarize_two(kdd_base = c(1, 2)), "kdd_base")
  expect_error(summarize_two(kdd_base = "30"), "kdd_base")
  expect_error(summarize_two(bins = 0), "bins")
  expect_error(summarize_two(bins = 43), "bins")
  expect_error(summarize_two(bins = 2.5), "bins")
})

# .compute_temp_bins ------------------------------------------------------------

test_that(".compute_temp_bins splits values evenly by percentile", {
  result <- .compute_temp_bins(values = 1:8, bins = 4, na_rm = TRUE)
  expect_equal(names(result), sprintf("tempbin_%02d", 1:4))
  expect_equal(unlist(result, use.names = FALSE), rep(0.25, 4))
})

test_that(".compute_temp_bins with one bin puts all values in it", {
  result <- .compute_temp_bins(values = c(5, 1, 3), bins = 1, na_rm = TRUE)
  expect_equal(result, list(tempbin_01 = 1))
})

test_that(".compute_temp_bins drops NA values when na_rm = TRUE", {
  result <- .compute_temp_bins(values = c(1:8, NA), bins = 4, na_rm = TRUE)
  expect_equal(unlist(result, use.names = FALSE), rep(0.25, 4))
})

test_that(".compute_temp_bins returns NA when fewer values than bins", {
  result <- .compute_temp_bins(values = c(1, 2, NA), bins = 4, na_rm = TRUE)
  expect_equal(names(result), sprintf("tempbin_%02d", 1:4))
  expect_true(all(is.na(unlist(result))))
})

test_that(".compute_temp_bins returns NA when NA present and na_rm = FALSE", {
  result <- .compute_temp_bins(values = c(1:8, NA), bins = 4, na_rm = FALSE)
  expect_equal(names(result), sprintf("tempbin_%02d", 1:4))
  expect_true(all(is.na(unlist(result))))
})

test_that("complete_only uses last day of month for impossible end days", {
  # Season 1 April through "31" April, i.e. through 30 April
  dates <- seq(as.Date("2020-04-01"), as.Date("2020-04-30"), by = "day")
  april <- data.frame(hhid = "a", t(rep(c(25, 35), length.out = 30)))
  names(april)[-1] <- paste0("tmp_", format(dates, "%Y%m%d"))
  result <- summarize_temperature(april, start_month = 4, end_month = 4,
                                  start_day = 1, end_day = 31, wide = FALSE)
  expect_equal(nrow(result), 1)
  expect_equal(result$heatdays, 15)

  # Season through 29 February in a non-leap year
  dates <- seq(as.Date("2021-02-01"), as.Date("2021-02-28"), by = "day")
  feb <- data.frame(hhid = "a", t(rep(30, 28)))
  names(feb)[-1] <- paste0("tmp_", format(dates, "%Y%m%d"))
  result <- summarize_temperature(feb, start_month = 2, end_month = 2,
                                  start_day = 1, end_day = 29, wide = FALSE)
  expect_equal(nrow(result), 1)
  expect_equal(result$heatdays, 28)
})

test_that("binmean and binsd summarize bin shares across seasons", {
  yearly <- list("2020" = c(10, 20, 30, 40, 50, 60, 70, 80),
                 "2021" = c(10, 10, 10, 10, 50, 60, 70, 80))
  values <- unlist(yearly, use.names = FALSE)
  wide <- data.frame(hhid = 1, t(values))
  names(wide)[-1] <- unlist(lapply(names(yearly), function(y) {
    sprintf("tmp_%s01%02d", y, 1:8)
  }))

  long <- summarize_temperature(wide, start_month = 1, end_month = 1,
                                start_day = 1, end_day = 8, bins = 2,
                                wide = FALSE)
  expect_equal(long$binmean_01, rep(mean(long$tempbin_01), 2))
  expect_equal(long$binsd_01, rep(sd(long$tempbin_01), 2))
  expect_equal(long$binmean_02, rep(mean(long$tempbin_02), 2))

  wide_result <- summarize_temperature(wide, start_month = 1, end_month = 1,
                                       start_day = 1, end_day = 8, bins = 2)
  expect_equal(wide_result$binmean_01, mean(long$tempbin_01))
  expect_false(any(grepl("^bin(mean|sd)_.*_20", names(wide_result))))
})
