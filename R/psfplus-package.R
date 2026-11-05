#' psfplus: Pattern Sequence Based Forecasting with Prediction Intervals and Calendar Information
#'
#' k-means, the slowest step of the algorithm, is run in C (see \code{src/kmeans.c}). The random
#' starts of k-means run in parallel on \code{getOption("psfplus.threads")} threads, half of the
#' cores by default. \code{options(psfplus.use_c = FALSE)} uses \code{\link[stats]{kmeans}} instead.
#' Both give the same clusters.
#'
#' @useDynLib psfplus, .registration = TRUE, .fixes = "C_"
#' @keywords internal
"_PACKAGE"
