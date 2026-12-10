#' Train a PSF model from an univariate time series using the PSF algorithm
#'
#' Takes an univariate time series as input. Optionally, specific internal parameters of the PSF algorithm can be also specified.
#'
#' The model has the class 'psfplus', not 'psf' as in the PSF package. Because of this,
#' \code{predict()} and \code{plot()} use the methods of psfplus even when PSF is loaded in the
#' same session. When both packages are attached, \code{psf()} refers to the package attached
#' last, so call \code{psfplus::psf()} or \code{PSF::psf()} to choose one.
#' @param data Input univariate time series, in any format (time series (ts), vector, matrix, list, data frame).
#' @param k The number of clusters, or a vector of candidate values to search for the optimum automatically.
#' @param w The window size, or a vector of candidate values to search for the optimum automatically.
#' @param cycle The number of values that conform a cycle in the time series (e.g. 24 hours per day). If NULL, the frequency of a time series (ts) input is used, and 24 otherwise. A value given by the user is always used.
#' @param nstart The number of random starts of k-means (see \code{\link[stats]{kmeans}}). The clustering with the smallest within-cluster sum of squares is kept. Many starts make the clustering, and so the forecasts, stable across runs.
#' @param na_action What to do with missing values. "drop" removes the cycles (e.g. days) that contain missing values and "interpolate" fills them linearly from the neighbouring values. In both cases a warning reports how many values were missing and in which cycles.
#' @param value_col Name or position of the column that holds the series when \code{data} is a data frame. If NULL and the data frame has more than one column, the last numeric column is used with a warning.
#' @param w_test_days The number of last cycles used to choose the window size. Each of them is forecasted from the cycles before it with every candidate value of \code{w}, and the value with the smallest mean absolute error is chosen. PSF 0.5 used only the last cycle (\code{w_test_days = 1}). At most half of the cycles are used. The errors of the chosen window are also kept for the prediction intervals (see \code{\link{predict.psfplus}}).
#' @param dates Date of each value of the series (same length as the series), e.g. the date column of an hourly table. If given, each cycle (day) gets a type with \code{\link{day_type}} and only the neighbors of the same type as the forecasted day are averaged. If there is no neighbor of that type, all the neighbors are used. NULL for no calendar information.
#' @param holidays Dates of the holidays, e.g. \code{tr_holidays$date}. Only used with \code{dates}.
#' @return An object of class 'psfplus' with elements:
#' \item{original_series}{Original time series stored to be used internally to build further plots.}
#' \item{train_data}{Adapted and normalized internal time series used to train the PSF model.}
#' \item{k}{Number of clusters used}
#' \item{w}{Window size used}
#' \item{cycle}{Determined cycle for the input time series.}
#' \item{dmin}{Minimum value of the input time series (used to denormalize internally further predictions).}
#' \item{dmax}{Maximum value of the input time series (used to denormalize internally further predictions).}
#' \item{nstart}{Number of random starts of k-means.}
#' \item{w_errors}{Data frame with the mean absolute error (in the units of the series) of each candidate window size on the test cycles. NULL if a single \code{w} was given.}
#' \item{residuals}{Matrix of the errors (normalized) of the chosen window on the test cycles, one row per test cycle. NULL if the series is too short.}
#' \item{day_types}{Type of each cycle (see \code{\link{day_type}}), or NULL without \code{dates}.}
#' \item{last_date}{Date of the last cycle, or NULL without \code{dates}.}
#' \item{date_step}{Usual number of days between two cycles (1 for daily cycles), or NULL without \code{dates}.}
#' \item{holidays}{Holidays given in \code{holidays}.}
#'
#' @import data.table
#' @importFrom stats is.ts kmeans median
#'
#' @export
#' @examples
#' ## Train a PSF model from the univariate time series 'nottem' (package:datasets).
#' p <- psf(nottem)
#'
#' ## Errors of each window size on the last test cycles.
#' p$w_errors
#'
#' ## Train a PSF model from the univariate time series 'sunspots' (package:datasets).
#' p <- psf(sunspots)
#'
#' ## Missing values: the cycle that contains them is dropped (or interpolated).
#' x <- as.numeric(nottem)
#' x[5] <- NA
#' p <- psf(x, cycle = 12, na_action = "interpolate")
#'
#' ## Calendar information: hourly data of 10 weeks with lower load at weekends.
#' days <- seq(as.Date("2026-01-05"), by = "day", length.out = 70)
#' load <- c(weekday = 100, saturday = 80, sunday = 70, holiday = 60)[as.character(day_type(days))]
#' x <- rep(load, each = 24) + rep(10 * sin(2 * pi * (1:24) / 24), 70)
#' p <- psf(x, cycle = 24, dates = rep(days, each = 24), holidays = tr_holidays$date)
psf <- function (data, k = seq(2,10), w = seq(1,10), cycle = NULL, nstart = 100,
                 na_action = c("drop", "interpolate"), value_col = NULL,
                 w_test_days = 28, dates = NULL, holidays = NULL) {

  na_action = match.arg(na_action)
  if (!is.null(holidays) && is.null(dates))
    stop("'holidays' can only be used together with 'dates'.")

  # Steps 1 to 3. Convert input data, cut it to a multiple of the cycle and handle missing values.
  prepared = prepare_cycles(data, cycle, na_action, value_col, dates)
  dataset = prepared$cycles
  cycle = prepared$cycle
  types = if (is.null(prepared$dates)) NULL else day_type(prepared$dates, holidays)

  # Step 4. Normalize data.
  dmin = min(dataset)
  dmax = max(dataset)
  dataset = as.data.table((dataset - dmin) / (dmax - dmin))

  # Step 5. Find optimal number (K) of clusters (or use the value specified by the user).
  if (length(k) > 1)
    k = optimum_k(dataset, k, nstart)

  # Step 6. Find the window size (W) with the smallest mean error on the last test cycles
  # (or use the value specified by the user). The errors of W are kept for the intervals.
  bt = backtest_w(as.matrix(dataset), k, w, w_test_days, nstart, types)
  w_errors = NULL
  if (length(w) > 1) {
    if (is.null(bt))
      stop("Not enough cycles to choose the window size. Give a single value of w.")
    w_errors = data.frame(w = bt$w, mae = colMeans(bt$errors) * (dmax - dmin))
    w = bt$w[which.min(w_errors$mae)]
  }
  residuals = NULL
  if (!is.null(bt) && w %in% bt$w)
    residuals = matrix(bt$residuals[, , match(w, bt$w)], nrow = bt$days)

  # Step 7. Build the model object to be returned.
  res = list(original_series = prepared$original, train_data = dataset, k = k, w = w, cycle = cycle,
             dmin = dmin, dmax = dmax, nstart = nstart, w_errors = w_errors, residuals = residuals,
             day_types = types,
             last_date = if (is.null(prepared$dates)) NULL else prepared$dates[length(prepared$dates)],
             date_step = if (is.null(prepared$dates)) NULL else as.numeric(median(diff(prepared$dates))),
             holidays = if (is.null(holidays)) NULL else as_date(holidays))

  # Step 8. Assign class "psfplus" to returned object. PSF uses the class "psf", so with a
  # different class the predict() and plot() methods of the two packages do not replace each other.
  class(res) <- "psfplus"

  return(res)

}
