test_that("evaluate returns one row of errors for each test cycle", {
  ev <- evaluate(nottem, test_days = 3, naive_lag = 1, k = 3, w = 2)
  expect_s3_class(ev, "psf_evaluation")
  expect_equal(nrow(ev$by_cycle), 3)
  expect_equal(dim(ev$forecast), c(3, 12))
  expect_equal(ev$train_cycles, length(nottem) / 12 - 3)
  expect_true(all(ev$summary$RMSE >= 0))
  expect_output(print(ev), "Evaluation on the last 3 cycles")
})

test_that("the first test cycle is forecasted from the training cycles only", {
  ev <- evaluate(nottem, test_days = 3, naive_lag = 1, k = 3, w = 2)
  train <- as.numeric(nottem)[1:(12 * ev$train_cycles)]
  p <- psf(train, k = 3, w = 2, cycle = 12)
  expect_equal(ev$forecast[1, ], predict(p, n.ahead = 12))
  expect_equal(ev$actual[1, ], as.numeric(nottem)[12 * ev$train_cycles + 1:12])
})

test_that("the naive forecast repeats the cycle 'naive_lag' cycles before", {
  ev <- evaluate(nottem, test_days = 2, naive_lag = 1, k = 3, w = 2)
  expect_equal(ev$naive[2, ], ev$actual[1, ])
})

test_that("errors are computed as RMSE and MAPE", {
  ev <- evaluate(nottem, test_days = 2, naive_lag = 1, k = 3, w = 2)
  a <- ev$actual
  f <- ev$forecast
  expect_equal(ev$summary$RMSE[1], sqrt(mean((a - f)^2)))
  expect_equal(ev$summary$MAPE[1], mean(abs((a - f) / a)) * 100)
})

test_that("evaluate is reproducible and needs enough cycles", {
  expect_equal(evaluate(nottem, test_days = 2, naive_lag = 1)$forecast,
               evaluate(nottem, test_days = 2, naive_lag = 1)$forecast)
  expect_error(evaluate(nottem, test_days = 19, naive_lag = 7), "Not enough cycles")
})
