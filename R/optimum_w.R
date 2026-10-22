# Errors of each candidate window size W on the last 'test_days' cycles.
# Each of these cycles is forecasted from the cycles before it, as in practice.
# PSF 0.5 used only the last cycle, which is test_days = 1.
# The number of test cycles is at most half of the series, so that the first one still has
# enough history, and at least k + 1 cycles are kept for clustering.
backtest_w <- function (cycles, k, w_values, test_days, nstart = 1, types = NULL) {

  # Step 1. Test cycles and candidate windows.
  n = nrow(cycles)
  m = min(test_days, floor(n / 2), n - (k + 1))
  if (m < 1)
    return(NULL)
  first = n - m   # history of the first test cycle
  w_values = w_values[w_values >= 1 & w_values < first]
  if (length(w_values) == 0)
    return(NULL)

  # Step 2. Forecast each test cycle with every W. The clustering does not depend on W,
  # so it is done once for each test cycle.
  errors = matrix(NA_real_, m, length(w_values))
  residuals = array(NA_real_, c(m, ncol(cycles), length(w_values)))
  for (i in seq_len(m)) {
    t = first + i
    history = cycles[1:(t - 1), , drop = FALSE]
    labels = cluster_labels(history, k, nstart)
    for (j in seq_along(w_values)) {
      step = psf_step(history, labels, w_values[j], types[seq_len(t - 1)], types[t])
      residuals[i, , j] = cycles[t, ] - colMeans(step$neighbors)
      errors[i, j] = mean(abs(residuals[i, , j]))
    }
  }

  return(list(w = w_values, errors = errors, residuals = residuals, days = m))
}
