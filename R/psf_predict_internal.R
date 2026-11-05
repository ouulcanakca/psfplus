# k-means with the algorithm of PSF 0.5 (Hartigan-Wong) and more iterations than the default 10,
# the same as stats::kmeans(x, k, nstart = nstart, iter.max = 50).
# The algorithm and the loop over the random starts are written in C (src/kmeans.c), and the starts
# run in parallel. The starting centers are drawn with sample.int() exactly as stats::kmeans() draws
# them, and the start with the smallest within-cluster sum of squares is kept as in stats::kmeans(),
# so the clusters are the same. options(psfplus.use_c = FALSE) uses stats::kmeans() instead.
# On long series, some of the random starts stop at the step limit of the Quick-TRANSfer stage.
# That warning is not shown, because the best of all the starts is kept anyway.
run_kmeans <- function (x, k, nstart) {
  x = as.matrix(x)
  storage.mode(x) = "double"
  m = nrow(x)
  if (!isTRUE(getOption("psfplus.use_c", TRUE)) || k < 2 || k >= m)
    return(run_kmeans_r(x, k, nstart))

  # Starting centers: rows of x for a single start, rows of unique(x) otherwise, as in stats::kmeans().
  cn = x
  idx = NULL
  if (nstart == 1) {
    idx = sample.int(m, k)
    if (any(duplicated(x[idx, , drop = FALSE]))) idx = NULL
  }
  if (is.null(idx)) {
    cn = unique(x)
    if (nrow(cn) < k)
      stop("more cluster centers than distinct data points.")
    idx = vapply(seq_len(nstart), function (s) sample.int(nrow(cn), k), integer(k))
  }
  z = .Call(C_psf_kmeans_hw, x, cn, matrix(as.integer(idx), nrow = k), 50L, kmeans_threads())

  # Errors and warnings of the starts in their order, as stats::kmeans() gives them.
  for (s in seq_along(z$ifaults)) {
    if (z$ifaults[s] == 1L)
      stop("empty cluster: try a better set of initial centers", call. = FALSE)
    if (z$iters[s] > 50L)
      warning("did not converge in 50 iterations", call. = FALSE)
  }
  list(cluster = z$cluster, centers = z$centers, withinss = z$withinss)
}

# The same k-means with stats::kmeans().
run_kmeans_r <- function (x, k, nstart) {
  withCallingHandlers(kmeans(x, k, nstart = nstart, iter.max = 50),
                      warning = function (w)
                        if (grepl("Quick-TRANSfer", conditionMessage(w))) invokeRestart("muffleWarning"))
}

# Number of threads for the k-means starts: getOption("psfplus.threads"), or half of the cores.
kmeans_threads <- function () {
  n = getOption("psfplus.threads")
  if (is.null(n)) {
    cores = parallel::detectCores()
    n = if (is.na(cores)) 1L else max(1L, cores %/% 2L)
  }
  max(1L, as.integer(n))
}

# Cluster labels of the cycles. k-means needs at least k distinct cycles, which a short
# history may not have.
cluster_labels <- function (cycles, k, nstart) {
  k = min(k, nrow(unique(cycles)))
  run_kmeans(cycles, k, nstart)$cluster
}

# Cycles that follow an earlier occurrence of the last 'cw' cluster labels (the neighbors).
following_cycles <- function (labels, cw) {
  n = length(labels)
  if (cw < 1 || n - cw < 1)
    return(integer(0))
  pattern = labels[(n - cw + 1):n]
  found = rep(TRUE, n - cw)
  for (j in seq_len(cw))
    found = found & labels[j:(n - cw + j - 1)] == pattern[j]
  which(found) + cw
}

# One step of the PSF algorithm: the neighbors of the next cycle.
# 'cycles' is the normalized history (one row per cycle) and 'labels' its cluster labels.
# If the pattern of length w is not found, the window is shortened as in PSF 0.5.
# When day types are given, only the neighbors of the same type as the next cycle are kept,
# if there is at least one of them. Otherwise all the neighbors are used.
psf_step <- function (cycles, labels, w, types = NULL, next_type = NULL, fallback = NULL) {

  cw = w
  following = integer(0)
  while (cw > 0) {
    following = following_cycles(labels, cw)
    if (length(following) > 0) break
    cw = cw - 1
  }

  # No pattern for any window size: the last cycle is used as the prediction.
  if (cw == 0) {
    if (is.null(fallback)) fallback = cycles[nrow(cycles), ]
    return(list(neighbors = matrix(fallback, nrow = 1), window = 0, calendar = FALSE))
  }

  calendar = FALSE
  if (!is.null(types) && !is.null(next_type)) {
    same = following[types[following] == next_type]
    if (length(same) > 0) {
      following = same
      calendar = TRUE
    }
  }

  return(list(neighbors = cycles[following, , drop = FALSE], window = cw, calendar = calendar))
}

# Forecast of n.ahead values. Each forecasted cycle is appended to the series before the next one,
# and the series is clustered again, as in PSF 0.5.
psf_predict <- function (dataset, k, w, n.ahead, cycle, nstart = 1, types = NULL, next_types = NULL) {

  temp = as.matrix(dataset)
  last = temp[nrow(temp), ]
  n.ahead.cycles = n.ahead / cycle
  forecast = matrix(NA_real_, n.ahead.cycles, cycle)
  steps = vector("list", n.ahead.cycles)

  for (h in seq_len(n.ahead.cycles)) {

    # Step 1. Dataset clustering.
    labels = cluster_labels(temp, k, nstart)

    # Steps 2 to 4. Find the pattern of the last cycles in the history (neighbors).
    step = psf_step(temp, labels, w, types, next_types[h], fallback = last)
    if (step$window == 0)
      warning("No patterns were found in training for any window size.\nUsing last training as the prediction!")

    # Step 5. Average of the neighbors.
    forecast[h, ] = colMeans(step$neighbors)
    steps[[h]] = step

    # Step 6. Append the prediction to produce the following ones.
    temp = rbind(temp, forecast[h, ])
    if (!is.null(types))
      types = factor(c(as.character(types), as.character(next_types[h])), levels = levels(types))
  }

  return(list(forecast = forecast, steps = steps))
}

# Lower and upper bounds of a prediction interval for one forecasted cycle.
# With enough neighbors, the quantiles of the neighbors at each position (e.g. each hour).
# With fewer neighbors, the forecast plus the quantiles of the errors of the last test days.
step_interval <- function (neighbors, forecast, level, residuals, min_neighbors) {
  a = (1 - level / 100) / 2
  if (nrow(neighbors) >= min_neighbors || is.null(residuals)) {
    lower = apply(neighbors, 2, quantile, probs = a, names = FALSE)
    upper = apply(neighbors, 2, quantile, probs = 1 - a, names = FALSE)
  }
  else {
    lower = forecast + apply(residuals, 2, quantile, probs = a, names = FALSE)
    upper = forecast + apply(residuals, 2, quantile, probs = 1 - a, names = FALSE)
  }
  return(list(lower = lower, upper = upper))
}

check_level <- function (level) {
  if (!is.numeric(level) || any(level <= 0 | level >= 100))
    stop("'level' must be between 0 and 100, e.g. c(80, 95).")
}
