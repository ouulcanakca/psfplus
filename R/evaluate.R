#' Evaluate PSF forecasts on the last cycles of a time series
#'
#' Holds out the last \code{test_days} cycles (e.g. days) of the series. The model (K and W)
#' is chosen with the remaining data. Then each held out cycle is forecasted from all the
#' data observed before it, as it would be done day by day in practice. The errors are
#' compared with a naive forecast that repeats the cycle observed \code{naive_lag} cycles
#' before (the same day of the previous week when cycles are days and \code{naive_lag = 7}).
#' The coverage of the prediction intervals is the percentage of observed values inside them.
#' @param data Input univariate time series, in any format accepted by \code{\link{psf}}.
#' @param test_days The number of final cycles to forecast and evaluate.
#' @param naive_lag Lag, in cycles, of the naive benchmark forecast.
#' @param k,w,cycle,nstart,na_action,value_col,w_test_days,dates,holidays Passed to \code{\link{psf}}.
#' @param level Confidence levels (in \%) of the prediction intervals. NULL for no intervals.
#' @param min_neighbors Passed to \code{\link{predict.psfplus}}.
#' @return An object of class 'psf_evaluation' with elements:
#' \item{summary}{Data frame with the RMSE and MAPE (\%) of PSF and of the naive forecast over all test cycles.}
#' \item{coverage}{Data frame with the coverage (\%) and the mean width of the prediction intervals for each level.}
#' \item{by_cycle}{Data frame with the RMSE and MAPE (\%) of both forecasts for each test cycle, and the number of neighbors averaged by PSF.}
#' \item{actual}{Matrix of the observed values, one row per test cycle.}
#' \item{forecast}{Matrix of the PSF forecasts, one row per test cycle.}
#' \item{lower, upper}{Lists with the bounds of the prediction intervals for each level (one matrix per level, named by the level).}
#' \item{naive}{Matrix of the naive forecasts, one row per test cycle.}
#' \item{k, w, cycle}{Parameters of the model fitted on the training cycles.}
#' \item{train_cycles}{Number of cycles used to choose the model.}
#'
#' @export
#' @examples
#' ## 'nottem' is monthly, so one cycle is a year. Evaluate the last 3 years.
#' ev <- evaluate(nottem, test_days = 3, naive_lag = 1)
#' ev
#' ev$by_cycle
evaluate <- function (data, test_days = 28, naive_lag = 7, k = seq(2,10), w = seq(1,10), cycle = NULL,
                      nstart = 100, na_action = c("drop", "interpolate"), value_col = NULL,
                      w_test_days = 28, dates = NULL, holidays = NULL, level = c(80, 95), min_neighbors = 5) {

  na_action = match.arg(na_action)
  if (!is.null(level)) check_level(level)
  if (!is.null(holidays) && is.null(dates))
    stop("'holidays' can only be used together with 'dates'.")

  # Step 1. Prepare the cycles as psf() does and split them into training and test cycles.
  prepared = prepare_cycles(data, cycle, na_action, value_col, dates)
  cycles = prepared$cycles
  cycle = prepared$cycle
  n_train = nrow(cycles) - test_days
  if (test_days < 1 || n_train < max(naive_lag, 2))
    stop("Not enough cycles: at least ", max(naive_lag, 2) + test_days, " complete cycles are needed.")
  types = if (is.null(prepared$dates)) NULL else day_type(prepared$dates, holidays)

  # Step 2. Choose K and W with the training cycles only.
  train_dates = if (is.null(prepared$dates)) NULL else rep(prepared$dates[1:n_train], each = cycle)
  model = psf(as.vector(t(cycles[1:n_train, , drop = FALSE])), k = k, w = w, cycle = cycle,
              nstart = nstart, w_test_days = w_test_days, dates = train_dates, holidays = holidays)
  scale = model$dmax - model$dmin

  # Step 3. Forecast each test cycle from all the cycles observed before it.
  forecast = matrix(NA_real_, test_days, cycle)
  lower = lapply(level, function (L) forecast)
  names(lower) = level
  upper = lower
  neighbors = integer(test_days)
  for (i in seq_len(test_days)) {
    t = n_train + i
    history = (cycles[1:(t - 1), , drop = FALSE] - model$dmin) / scale
    labels = cluster_labels(history, model$k, nstart)
    step = psf_step(history, labels, model$w, types[seq_len(t - 1)], types[t])
    f = colMeans(step$neighbors)
    forecast[i, ] = f * scale + model$dmin
    neighbors[i] = nrow(step$neighbors)
    for (L in as.character(level)) {
      b = step_interval(step$neighbors, f, as.numeric(L), model$residuals, min_neighbors)
      lower[[L]][i, ] = b$lower * scale + model$dmin
      upper[[L]][i, ] = b$upper * scale + model$dmin
    }
  }

  # Step 4. Naive benchmark: the cycle observed 'naive_lag' cycles before.
  test_rows = n_train + seq_len(test_days)
  actual = cycles[test_rows, , drop = FALSE]
  naive = cycles[test_rows - naive_lag, , drop = FALSE]

  # Step 5. Errors for each test cycle and over all of them, and coverage of the intervals.
  if (any(actual == 0))
    warning("Some observed values are zero. They are left out of the MAPE.")
  by_cycle = data.frame(cycle = seq_len(test_days),
                        rmse_psf = row_rmse(actual, forecast), mape_psf = row_mape(actual, forecast),
                        rmse_naive = row_rmse(actual, naive), mape_naive = row_mape(actual, naive),
                        neighbors = neighbors)
  summary = data.frame(method = c("PSF", paste0("Naive (lag ", naive_lag, ")")),
                       RMSE = c(rmse(actual, forecast), rmse(actual, naive)),
                       MAPE = c(mape(actual, forecast), mape(actual, naive)))
  coverage = NULL
  if (length(level) > 0)
    coverage = data.frame(level = level,
                          coverage = vapply(as.character(level), function (L)
                            mean(actual >= lower[[L]] & actual <= upper[[L]]) * 100, numeric(1)),
                          width = vapply(as.character(level), function (L)
                            mean(upper[[L]] - lower[[L]]), numeric(1)),
                          row.names = NULL)

  res = list(summary = summary, coverage = coverage, by_cycle = by_cycle, actual = actual, forecast = forecast,
             lower = lower, upper = upper, naive = naive,
             k = model$k, w = model$w, cycle = cycle, train_cycles = n_train)
  class(res) <- "psf_evaluation"

  return(res)
}

#' Print a PSF evaluation
#'
#' @param x An object of class 'psf_evaluation' returned by \code{\link{evaluate}}.
#' @param \dots Other parameters will be ignored.
#' @return The object, invisibly.
#' @export
print.psf_evaluation <- function (x, ...) {
  cat("Evaluation on the last ", nrow(x$actual), " cycles (cycle = ", x$cycle, ", k = ", x$k, ", w = ", x$w,
      ", trained on ", x$train_cycles, " cycles)\n\n", sep = "")
  print(x$summary, row.names = FALSE, digits = 4)
  if (!is.null(x$coverage)) {
    cat("\nPrediction intervals (coverage in %, mean width):\n")
    print(x$coverage, row.names = FALSE, digits = 4)
  }
  invisible(x)
}

rmse <- function (actual, pred) sqrt(mean((actual - pred)^2))

mape <- function (actual, pred) {
  ok = actual != 0
  mean(abs((actual[ok] - pred[ok]) / actual[ok])) * 100
}

row_rmse <- function (actual, pred) vapply(seq_len(nrow(actual)), function(i) rmse(actual[i, ], pred[i, ]), numeric(1))

row_mape <- function (actual, pred) vapply(seq_len(nrow(actual)), function(i) mape(actual[i, ], pred[i, ]), numeric(1))
