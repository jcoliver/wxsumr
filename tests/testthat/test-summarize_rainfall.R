test_that("complete_only uses last day of month for impossible end days", {
  # Season 1 April through "31" April, i.e. through 30 April
  dates <- seq(as.Date("2020-04-01"), as.Date("2020-04-30"), by = "day")
  april <- data.frame(hhid = "a", t(rep(c(0, 5), length.out = 30)))
  names(april)[-1] <- paste0("rf_", format(dates, "%Y%m%d"))
  result <- summarize_rainfall(april, start_month = 4, end_month = 4,
                               start_day = 1, end_day = 31, wide = FALSE)
  expect_equal(nrow(result), 1)
  expect_equal(result$raindays, 15)
  expect_equal(result$total, 75)
})
