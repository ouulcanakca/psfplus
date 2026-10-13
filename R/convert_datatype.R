convert_datatype <- function(data, value_col = NULL) {
  if (is.data.frame(data)) {

    if (is.null(value_col)) {
      numeric_cols = names(data)[vapply(data, is.numeric, logical(1))]
      if (length(numeric_cols) == 0)
        stop("The data frame has no numeric column.")
      value_col = numeric_cols[length(numeric_cols)]
      if (ncol(data) > 1)
        warning(paste0("Data frame with several columns, using column '", value_col,
                       "' as the series. Set value_col to choose another one."), call. = FALSE)
    }
    else if (is.character(value_col) && !(value_col %in% names(data)))
      stop(paste0("Column '", value_col, "' not found in the data frame."))

    if (!is.numeric(data[[value_col]]))
      stop(paste0("Column '", value_col, "' is not numeric."))
    series = data.table(data = data[[value_col]])
  }

  else if (is.ts(data))
    series = data.table(data = as.numeric(data))

  else if (is.matrix(data)) {

    if (nrow(data) > 1 & ncol(data) == 1)
      series = data.table(data = data[,1])

    else if (nrow(data) == 1 & ncol(data) > 1)
      series = data.table(data = data[1,])

    else {
      warning("Matrix with multiple univariate series, using only the first column!")
      series = data.table(data = data[,1])
    }

  }

  else if (is.list(data))
    series = data.table(data = unlist(data))

  else
    series = data.table(data = as.numeric(data))

  return(series)
}
