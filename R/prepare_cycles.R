#'
#' @importFrom stats approx frequency is.ts
#'
prepare_cycles <- function (data, cycle, na_action, value_col = NULL) {

  # Step 1. Convert input data to internal format (data.table) and set the cycle.
  series = convert_datatype(data, value_col)
  original = if (is.ts(data)) data else series[, data]
  if (is.null(cycle))
    cycle = if (is.ts(data)) frequency(data) else 24

  # Step 2. Check integrity of data (its size must be multiple of cycle).
  # The oldest values are cut, so that the series still ends with the latest observation.
  fit = nrow(series) %% cycle
  if (fit > 0) {
    warning(paste("Time series length is not multiple of", cycle, ". Cutting first", fit, "values!"), call. = FALSE)
    series = series[(fit + 1):.N]
  }
  if (nrow(series) < 2 * cycle)
    stop("At least two complete cycles are needed.")

  # Step 3. Reshape data according to the cycle of the time series and handle missing values.
  cycles = handle_na(t(matrix(series[, data], nrow = cycle)), na_action)

  return(list(cycles = cycles, cycle = cycle, original = original))
}

handle_na <- function (cycles, na_action) {

  na_rows = which(rowSums(is.na(cycles)) > 0)
  if (length(na_rows) == 0)
    return(cycles)

  shown = paste(na_rows[seq_len(min(10, length(na_rows)))], collapse = ", ")
  if (length(na_rows) > 10) shown = paste0(shown, ", ...")
  found = paste0(sum(is.na(cycles)), " missing values in ", length(na_rows), " cycles (", shown, ")")

  if (na_action == "drop") {
    if (length(na_rows) > nrow(cycles) - 2)
      stop(found, ". Too few complete cycles are left after dropping them.")
    cycles = cycles[-na_rows, , drop = FALSE]
    warning(found, ". These cycles were dropped.", call. = FALSE)
  }
  else {
    x = as.vector(t(cycles))
    known = which(!is.na(x))
    if (length(known) < 2)
      stop(found, ". Not enough values to interpolate.")
    x[-known] = approx(known, x[known], xout = which(is.na(x)), rule = 2)$y
    cycles = t(matrix(x, nrow = ncol(cycles)))
    warning(found, ". They were filled by linear interpolation.", call. = FALSE)
  }

  return(cycles)
}

run_with_seed <- function (seed, code) {
  if (is.null(seed)) code else withr::with_seed(seed, code)
}
