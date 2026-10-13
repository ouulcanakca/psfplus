#' Train a PSF model from an univariate time series using the PSF algorithm
#'
#' Takes an univariate time series as input. Optionally, specific internal parameters of the PSF algorithm can be also specified.
#' @param data Input univariate time series, in any format (time series (ts), vector, matrix, list, data frame).
#' @param k The number of clusters, or a vector of candidate values to search for the optimum automatically.
#' @param w The window size, or a vector of candidate values to search for the optimum automatically.
#' @param cycle The number of values that conform a cycle in the time series (e.g. 24 hours per day). If NULL, the frequency of a time series (ts) input is used, and 24 otherwise. A value given by the user is always used.
#' @param nstart The number of random starts of k-means (see \code{\link[stats]{kmeans}}). Several starts make the clustering, and so the forecasts, stable across runs.
#' @param seed Seed for the random number generator, so that the same data always gives the same model. Use NULL to leave the random number generator untouched. The random number generator state of the session is restored on exit.
#' @param na_action What to do with missing values. "drop" removes the cycles (e.g. days) that contain missing values and "interpolate" fills them linearly from the neighbouring values. In both cases a warning reports how many values were missing and in which cycles.
#' @param value_col Name or position of the column that holds the series when \code{data} is a data frame. If NULL and the data frame has more than one column, the last numeric column is used with a warning.
#' @return An object of class 'psf' with 9 elements:
#' \item{original_series}{Original time series stored to be used internally to build further plots.}
#' \item{train_data}{Adapted and normalized internal time series used to train the PSF model.}
#' \item{k}{Number of clusters used}
#' \item{w}{Window size used}
#' \item{cycle}{Determined cycle for the input time series.}
#' \item{dmin}{Minimum value of the input time series (used to denormalize internally further predictions).}
#' \item{dmax}{Maximum value of the input time series (used to denormalize internally further predictions).}
#' \item{nstart}{Number of random starts of k-means.}
#' \item{seed}{Seed of the random number generator.}
#'
#' @import data.table
#' @importFrom stats is.ts kmeans
#'
#' @export
#' @examples
#' ## Train a PSF model from the univariate time series 'nottem' (package:datasets).
#' p <- psf(nottem)
#'
#' ## Train a PSF model from the univariate time series 'sunspots' (package:datasets).
#' p <- psf(sunspots)
#'
#' ## Missing values: the cycle that contains them is dropped (or interpolated).
#' x <- as.numeric(nottem)
#' x[5] <- NA
#' p <- psf(x, cycle = 12, na_action = "interpolate")
psf <- function (data, k = seq(2,10), w = seq(1,10), cycle = NULL, nstart = 25, seed = 1,
                 na_action = c("drop", "interpolate"), value_col = NULL) {

  na_action = match.arg(na_action)

  # Steps 1 to 3. Convert input data, cut it to a multiple of the cycle and handle missing values.
  prepared = prepare_cycles(data, cycle, na_action, value_col)
  dataset = prepared$cycles
  cycle = prepared$cycle

  # Step 4. Normalize data.
  dmin = min(dataset)
  dmax = max(dataset)
  dataset = as.data.table((dataset - dmin) / (dmax - dmin))

  # Steps 5 and 6. Find optimal number (K) of clusters and window size (W)
  # (or use the values specified by the user).
  run_with_seed(seed, {
    if (length(k) > 1)
      k = optimum_k(dataset, k, nstart)
    if (length(w) > 1)
      w = optimum_w(dataset, k, w, cycle, nstart)
  })

  # Step 7. Build the 'psf' object to be returned.
  res = list(original_series = prepared$original, train_data = dataset, k = k, w = w, cycle = cycle,
             dmin = dmin, dmax = dmax, nstart = nstart, seed = seed)

  # Step 8. Assign class "psf" to returned object.
  class(res) <- "psf"

  return(res)

}
