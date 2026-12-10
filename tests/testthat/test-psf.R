test_that("psf returns a psfplus object with the series cycle", {
  set.seed(1)
  p <- psf(nottem, k = 3, w = 2)
  expect_s3_class(p, "psfplus")
  expect_false(inherits(p, "psf"))
  expect_equal(p$cycle, 12)
  expect_equal(nrow(p$train_data), length(nottem) / 12)
})

test_that("predict returns n.ahead values on the original scale", {
  set.seed(1)
  p <- psf(nottem, k = 3, w = 2)
  pred <- predict(p, n.ahead = 12)
  expect_length(pred, 12)
  expect_true(all(pred >= min(nottem) & pred <= max(nottem)))
})

test_that("the methods of psfplus are used when PSF is loaded in the same session", {
  skip_if_not_installed("PSF")
  loadNamespace("PSF")
  set.seed(1)
  p <- psf(nottem, k = 3, w = 2)
  pred <- predict(p, n.ahead = 12, level = 80)
  expect_s3_class(pred, "data.frame")
  expect_true(all(c("forecast", "lower_80", "upper_80") %in% names(pred)))
})
