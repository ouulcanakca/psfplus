# Window size chosen on several days, prediction intervals and calendar information

# Hourly data of 70 days (10 weeks, from a Monday). The load of each day depends only on its
# type, and 14 January is a holiday.
calendar_data <- function () {
  days <- seq(as.Date("2026-01-05"), by = "day", length.out = 70)
  holiday <- as.Date("2026-01-14")
  load <- c(weekday = 100, saturday = 70, sunday = 60, holiday = 50)[as.character(day_type(days, holiday))]
  list(x = rep(unname(load), each = 24), dates = rep(days, each = 24), holiday = holiday)
}

test_that("w is chosen with the mean error of the last test cycles", {
  p <- psf(nottem, k = 3)
  expect_equal(nrow(p$residuals), 10)           # half of the 20 cycles
  expect_equal(p$w_errors$w, 1:9)               # w smaller than the 10 cycles of history
  expect_equal(p$w, p$w_errors$w[which.min(p$w_errors$mae)])
  expect_equal(nrow(psf(nottem, k = 3, w_test_days = 1)$residuals), 1)
})

test_that("a single w is used as given and its errors are kept", {
  p <- psf(nottem, k = 3, w = 2)
  expect_equal(p$w, 2)
  expect_null(p$w_errors)
  expect_equal(dim(p$residuals), c(10, 12))
})

test_that("choosing w needs enough cycles", {
  expect_error(psf(rep(1:12, 3), k = 2, cycle = 12), "Not enough cycles to choose the window size")
})

test_that("predict gives nested prediction intervals around the forecast", {
  p <- psf(nottem, k = 3, w = 2)
  pr <- predict(p, n.ahead = 12, level = c(80, 95))
  expect_s3_class(pr, "data.frame")
  expect_named(pr, c("forecast", "lower_80", "upper_80", "lower_95", "upper_95"))
  expect_equal(pr$forecast, predict(p, n.ahead = 12))
  expect_true(all(pr$lower_95 <= pr$lower_80 & pr$lower_80 <= pr$upper_80 & pr$upper_80 <= pr$upper_95))
  expect_error(predict(p, n.ahead = 12, level = 120), "between 0 and 100")
})

test_that("with few neighbors the intervals come from the errors of the test cycles", {
  p <- psf(nottem, k = 3, w = 2)
  pr <- predict(p, n.ahead = 12, level = 80, min_neighbors = Inf)
  err <- apply(p$residuals, 2, quantile, probs = c(0.1, 0.9)) * (p$dmax - p$dmin)
  expect_equal(pr$lower_80, pr$forecast + err[1, ])
  expect_equal(pr$upper_80, pr$forecast + err[2, ])
})

test_that("evaluate reports the coverage of the prediction intervals", {
  ev <- evaluate(nottem, test_days = 3, naive_lag = 1, k = 3, w = 2)
  expect_equal(ev$coverage$level, c(80, 95))
  inside <- mean(ev$actual >= ev$lower[["80"]] & ev$actual <= ev$upper[["80"]]) * 100
  expect_equal(ev$coverage$coverage[1], inside)
  expect_true(all(ev$coverage$width > 0))
  expect_output(print(ev), "Prediction intervals")
  expect_null(evaluate(nottem, test_days = 3, naive_lag = 1, k = 3, w = 2, level = NULL)$coverage)
})

test_that("day_type gives the type of each day", {
  d <- as.Date(c("2026-10-23", "2026-10-24", "2026-10-25", "2026-10-29"))
  expect_equal(as.character(day_type(d)), c("weekday", "saturday", "sunday", "weekday"))
  expect_equal(as.character(day_type(d, tr_holidays$date)), c("weekday", "saturday", "sunday", "holiday"))
  expect_equal(levels(day_type(d)), c("weekday", "saturday", "sunday", "holiday"))
  expect_equal(as.character(day_type(as.POSIXct("2026-10-24 00:30", tz = "Europe/Istanbul"))), "saturday")
})

test_that("tr_holidays has one row per date from 2016 to 2026", {
  expect_equal(anyDuplicated(tr_holidays$date), 0)
  expect_equal(range(format(tr_holidays$date, "%Y")), c("2016", "2026"))
  expect_true(as.Date("2026-05-27") %in% tr_holidays$date)
  expect_true(tr_holidays$half_day[tr_holidays$date == as.Date("2026-10-28")])
  expect_false(as.Date("2016-07-15") %in% tr_holidays$date)
})

test_that("only the neighbors of the same day type are averaged", {
  d <- calendar_data()
  p0 <- psf(d$x, k = 1, w = 1, cycle = 24)
  p1 <- psf(d$x, k = 1, w = 1, cycle = 24, dates = d$dates, holidays = d$holiday)
  expect_equal(p1$last_date, as.Date("2026-03-15"))      # a Sunday, so the next day is a Monday
  expect_equal(predict(p1, n.ahead = 24), rep(100, 24))
  expect_true(all(predict(p0, n.ahead = 24) < 100))
  expect_equal(predict(p1, n.ahead = 48), rep(100, 48))   # Monday and Tuesday
})

test_that("a holiday is forecasted from the past holidays, or from all days if there is none", {
  d <- calendar_data()
  monday <- as.Date("2026-03-16")
  p <- psf(d$x, k = 1, w = 1, cycle = 24, dates = d$dates, holidays = c(d$holiday, monday))
  expect_equal(predict(p, n.ahead = 24), rep(50, 24))
  p_new <- psf(d$x, k = 1, w = 1, cycle = 24, dates = d$dates, holidays = monday)
  p0 <- psf(d$x, k = 1, w = 1, cycle = 24)
  expect_equal(predict(p_new, n.ahead = 24), predict(p0, n.ahead = 24))
  expect_equal(predict(p, n.ahead = 24, new_dates = monday + 1), rep(100, 24))
})

test_that("dates are cut and checked together with the values", {
  d <- calendar_data()
  x <- c(101:105, d$x)
  dates <- c(rep(as.Date("2026-01-04"), 5), d$dates)
  expect_warning(p <- psf(x, k = 1, w = 1, cycle = 24, dates = dates), "Cutting first 5 values")
  expect_equal(length(p$day_types), 70)
  expect_error(psf(d$x, k = 1, w = 1, cycle = 24, dates = d$dates[-1]), "one date per value")
  expect_error(psf(d$x, k = 1, w = 1, cycle = 24, holidays = d$holiday), "together with 'dates'")
})

test_that("evaluate uses the day type of each test day", {
  d <- calendar_data()
  ev <- evaluate(d$x, test_days = 7, naive_lag = 7, k = 1, w = 1, cycle = 24,
                 dates = d$dates, holidays = d$holiday)
  expect_equal(ev$forecast, ev$actual)
})

test_that("plot draws the prediction intervals", {
  p <- psf(nottem, k = 3, w = 2)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot(p, predict(p, n.ahead = 12, level = c(80, 95))))
})
