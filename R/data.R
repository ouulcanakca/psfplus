#' Public holidays in Turkey, 2016 to 2026
#'
#' National and religious public holidays of Turkey. The eves of the religious holidays and of
#' Republic Day are holidays only in the afternoon and are marked with \code{half_day}.
#' When two holidays fall on the same date they are given in one row.
#'
#' @format A data frame with 184 rows and 3 variables:
#' \describe{
#'   \item{date}{Date of the holiday.}
#'   \item{name}{Name of the holiday.}
#'   \item{half_day}{TRUE for the eves, which are holidays only in the afternoon.}
#' }
#' @source Law 2429 on national and general holidays. Dates of the religious holidays from the
#' calendar of the Presidency of Religious Affairs (Diyanet). See \code{data-raw/tr_holidays.R}.
#' @examples
#' head(tr_holidays)
#'
#' ## Full day holidays only.
#' full <- tr_holidays$date[!tr_holidays$half_day]
"tr_holidays"
