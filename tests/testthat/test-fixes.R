# Changes with respect to PSF 0.5 (see karsilastirma/ for the behaviour of the original package)

test_that("missing values: the cycle is dropped by default, with a warning", {
  x <- as.numeric(nottem)
  x[5] <- NA
  expect_warning(p <- psf(x, cycle = 12, k = 3, w = 2), "1 missing values in 1 cycles")
  expect_equal(nrow(p$train_data), length(x) / 12 - 1)
  expect_false(anyNA(p$train_data))
  expect_true(all(is.finite(predict(p, n.ahead = 12))))
})

test_that("missing values can be interpolated from the neighbouring values", {
  x <- as.numeric(nottem)
  x[5] <- NA
  expect_warning(p <- psf(x, cycle = 12, k = 3, w = 2, na_action = "interpolate"), "linear interpolation")
  expect_equal(nrow(p$train_data), length(x) / 12)
  filled <- p$train_data[[5]][1] * (p$dmax - p$dmin) + p$dmin
  expect_equal(filled, mean(x[c(4, 6)]))
})

test_that("a series with too few complete cycles stops with an error", {
  x <- as.numeric(nottem)[1:36]
  x[c(2, 14)] <- NA
  expect_error(suppressWarnings(psf(x, cycle = 12)), "Too few complete cycles")
})

test_that("the model does not depend on the random seed of the session", {
  fits <- lapply(1:5, function(i) {
    set.seed(i)
    p <- psf(nottem, seed = NULL)
    c(p$k, p$w, predict(p, n.ahead = 12))
  })
  for (f in fits[-1]) expect_equal(f, fits[[1]])
})

test_that("the random number generator of the session is left untouched", {
  set.seed(42)
  a <- runif(1)
  set.seed(42)
  p <- psf(nottem)
  pred <- predict(p, n.ahead = 12)
  b <- runif(1)
  expect_equal(a, b)
})

test_that("the oldest values are cut when the length is not a multiple of the cycle", {
  y <- c(rep(1, 12), rep(2, 12), rep(3, 6))
  expect_warning(p <- psf(y, k = 2, w = 1, cycle = 12), "Cutting first 6 values")
  expect_equal(nrow(p$train_data), 2)
  expect_equal(p$dmax, 3)
})

test_that("the value column of a data frame is used", {
  tablo <- data.frame(saat = 1:24, tuketim = 100 + 1:24)
  p <- psf(tablo, k = 2, w = 1, cycle = 12, value_col = "tuketim")
  expect_equal(nrow(p$train_data), 2)
  expect_equal(c(p$dmin, p$dmax), c(101, 124))
  expect_warning(p2 <- psf(tablo, k = 2, w = 1, cycle = 12), "using column 'tuketim'")
  expect_equal(p2$train_data, p$train_data)
  expect_error(psf(tablo, cycle = 12, value_col = "yok"), "not found")
})

test_that("the cycle given by the user is used for a ts input", {
  p <- psf(ts(as.numeric(nottem), frequency = 12), cycle = 24, k = 3, w = 2)
  expect_equal(p$cycle, 24)
  expect_equal(psf(nottem, k = 3, w = 2)$cycle, 12)
})

test_that("plot works with the cycle of the model", {
  p <- psf(nottem, k = 3, w = 2)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(plot(p, predict(p, n.ahead = 12)))
})
