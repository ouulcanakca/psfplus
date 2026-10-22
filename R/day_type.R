#' Type of each day: weekday, Saturday, Sunday or holiday
#'
#' Used by \code{\link{psf}} to match only days of the same type. Holidays have priority, so a
#' holiday that falls on a Saturday is a holiday.
#' @param dates Vector of dates (Date, or POSIXct whose local date is used).
#' @param holidays Vector of holiday dates, e.g. \code{tr_holidays$date}. NULL for no holidays.
#' @return A factor with levels "weekday", "saturday", "sunday" and "holiday". All the levels are
#' kept even if some of them do not appear.
#'
#' @export
#' @examples
#' day_type(as.Date(c("2026-10-23", "2026-10-24", "2026-10-25", "2026-10-29")))
#'
#' ## 29 October is Republic Day in Turkey.
#' day_type(as.Date(c("2026-10-23", "2026-10-24", "2026-10-25", "2026-10-29")),
#'          holidays = tr_holidays$date)
day_type <- function (dates, holidays = NULL) {

  dates = as_date(dates)
  wday = as.POSIXlt(dates)$wday   # 0 is Sunday and 6 is Saturday, in any locale

  type = rep("weekday", length(dates))
  type[wday == 6] = "saturday"
  type[wday == 0] = "sunday"
  if (!is.null(holidays))
    type[dates %in% as_date(holidays)] = "holiday"

  factor(type, levels = c("weekday", "saturday", "sunday", "holiday"))
}

# Local date of Date, POSIXct or character values.
as_date <- function (x) {
  if (inherits(x, "POSIXt"))
    x = format(x, "%Y-%m-%d")
  as.Date(x)
}
