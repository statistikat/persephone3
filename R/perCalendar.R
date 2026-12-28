#' Define a trading-day calendar without Java
#'
#' Build a national calendar or a single holiday in the same R format used by
#' `rjd3toolkit`. Calendars can be saved and passed to [td_context()], [perTd()],
#' [genTd()] or the `td` argument of [perX13()] and [perTramo()].
#'
#' @param days List of holidays from `perHoliday()` or `rjd3toolkit`. Character
#'   entries use the notation of [genTd()].
#' @param mean_correction Apply the long-run holiday correction to calendar
#'   contrasts. Raw weekday counts always use observed dates.
#' @param event A named calendar event, fixed date (`"12-25"`) or Easter
#'   relation (`"easter+1"`). See [genTd()] for aliases. `"JULIANEASTER"`
#'   selects Orthodox Easter.
#' @param month,day Month and day of a recurring fixed date.
#' @param week,dayofweek Occurrence and weekday within `month`. Use 1 for the
#'   first occurrence, 2 for the second, and -1 for the last. Weekdays run
#'   from Monday (1) through Sunday (7).
#' @param date A single date as a `Date` or `"YYYY-MM-DD"` string.
#' @param offset Day shift from the named event, or from Easter Sunday when
#'   `event` is omitted.
#' @param julian Use Julian Easter in the Gregorian civil calendar.
#' @param weight Nonnegative holiday weight. Use 0.5 for a half-day.
#' @param validity Optional list with `start` (inclusive) and/or `end`
#'   (exclusive) dates for a recurring holiday.
#' @return `perCalendar()` returns a `JD3_CALENDAR`. `perHoliday()` returns
#'   a `JD3_HOLIDAY` describing one holiday rule.
#' @examples
#' cal <- perCalendar(list("01-01", "EasterMonday",
#'   perHoliday(month = 12, day = 24, weight = 0.5),
#'   perHoliday(month = 5, week = -1, dayofweek = 1),
#'   perHoliday(date = "1953-06-02")))
#' head(td_context(AirPassengers, calendar = cal)$td)
#' @export
perCalendar <- function(days = list(), mean_correction = TRUE) {
  if (!is.logical(mean_correction) || length(mean_correction) != 1L || is.na(mean_correction))
    stop("mean_correction must be TRUE or FALSE.", call. = FALSE)
  if (inherits(days, "JD3_HOLIDAY")) days <- list(days)
  if (!is.list(days) && !is.character(days))
    stop("days must be a list of holidays.", call. = FALSE)
  days <- lapply(days, function(h) {
    if (is.character(h)) return(perHoliday(h))
    if (!inherits(h, "JD3_HOLIDAY")) stop("Invalid holiday in days.", call. = FALSE)
    h
  })
  structure(list(days = days, mean_correction = mean_correction),
            class = c("JD3_CALENDAR", "JD3_CALENDARDEFINITION"))
}

calendar_integer <- function(x, lo, hi, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x != trunc(x) || x < lo || x > hi)
    stop(name, " must be an integer from ", lo, " to ", hi, ".", call. = FALSE)
  as.integer(x)
}

calendar_date <- function(x) {
  if (inherits(x, "Date")) x <- format(x, "%Y-%m-%d")
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) ||
      is.na(as.Date(x, format = "%Y-%m-%d")))
    stop("Holiday dates must use YYYY-MM-DD.", call. = FALSE)
  x
}

#' @rdname perCalendar
#' @export
perHoliday <- function(event = NULL, month = NULL, day = NULL, week = NULL,
                       dayofweek = NULL, date = NULL, offset = 0, julian = FALSE,
                       weight = 1, validity = NULL) {
  if (!is.numeric(weight) || length(weight) != 1L || !is.finite(weight) || weight < 0)
    stop("weight must be finite and nonnegative.", call. = FALSE)
  if (!is.logical(julian) || length(julian) != 1L || is.na(julian))
    stop("julian must be TRUE or FALSE.", call. = FALSE)
  offset_given <- !missing(offset)
  offset <- calendar_integer(offset, -366, 366, "offset")
  if (!is.null(validity)) {
    if (!is.list(validity) || !length(validity) || is.null(names(validity)) ||
        any(!names(validity) %in% c("start", "end")) || anyDuplicated(names(validity)))
      stop("validity needs a start or end date.", call. = FALSE)
    validity <- lapply(validity, function(d) if (!is.null(d)) calendar_date(d))
    if (!is.null(validity$start) && !is.null(validity$end) && validity$start >= validity$end)
      stop("validity end must follow start.", call. = FALSE)
  }
  recurring <- function(kind, ...) {
    structure(list(..., weight = weight, validity = validity),
              class = c(kind, "JD3_HOLIDAY"))
  }
  has_month <- !is.null(month) || !is.null(day) || !is.null(week) || !is.null(dayofweek)
  if (has_month || !is.null(date)) {
    if (!is.null(event) || julian || offset != 0L || (has_month && !is.null(date)))
      stop("Specify one holiday rule at a time.", call. = FALSE)
    if (!is.null(date)) {
      if (!is.null(validity)) stop("A single date cannot have a validity period.", call. = FALSE)
      return(structure(list(date = calendar_date(date), weight = weight),
                       class = c("JD3_SINGLEDAY", "JD3_HOLIDAY")))
    }
    month <- calendar_integer(month, 1, 12, "month")
    if (!is.null(day)) {
      if (!is.null(week) || !is.null(dayofweek))
        stop("Specify a day or a weekday occurrence.", call. = FALSE)
      day <- calendar_integer(day, 1, 31, "day")
      calendar_date(sprintf("2000-%02d-%02d", month, day))
      return(recurring("JD3_FIXEDDAY", month = month, day = day))
    }
    return(recurring("JD3_FIXEDWEEKDAY", month = month,
      week = calendar_integer(week, -1, 5, "week"),
      dayofweek = calendar_integer(dayofweek, 1, 7, "dayofweek")))
  }
  if (!is.null(event)) {
    if (!is.character(event) || length(event) != 1L || is.na(event))
      stop("event must be a holiday name or date.", call. = FALSE)
    key <- toupper(event)
    if (key == "JULIANEASTER" || !is.null(p3_specialdays[[key]]) &&
        !is.na(p3_specialdays[[key]])) {
      if (!julian) return(recurring("JD3_SPECIALDAY", event = key, offset = offset))
      if (key == "JULIANEASTER") key <- "EASTER"
      event <- p3_specialdays[[key]]
    } else if (event %in% names(calendar_aliases)) {
      event <- calendar_aliases[[event]]
    }
    if (grepl("^[0-9]{2}-[0-9]{2}$", event) && !julian && offset == 0L) {
      return(perHoliday(month = as.integer(substr(event, 1, 2)),
        day = as.integer(substr(event, 4, 5)), weight = weight, validity = validity))
    }
    if (!grepl("^easter([+-][0-9]+)?$", event, ignore.case = TRUE))
      stop("Unsupported holiday definition: ", event, call. = FALSE)
    offset <- calendar_integer(offset + genTd_easter_off(event), -366, 366, "offset")
  } else if (!offset_given && !julian) {
    stop("Supply an event, date, recurring rule or Easter offset.", call. = FALSE)
  }
  recurring("JD3_EASTERDAY", offset = offset, julian = julian)
}

# Julian computus followed by the Gregorian civil-date shift for March/April.
calendar_easter <- function(years, julian) {
  if (!julian) return(as.Date(timeDate::Easter(year = years)))
  d <- (19L * (years %% 19L) + 15L) %% 30L
  e <- (2L * (years %% 4L) + 4L * (years %% 7L) - d + 34L) %% 7L
  as.Date(sprintf("%04d-03-22", years)) + d + e + years %/% 100L - years %/% 400L - 2L
}

calendar_weekday <- function(dates) as.integer((as.numeric(dates) + 3) %% 7 + 1)

# Accept serialized toolkit holidays too. Keep validity bounds available for
# both the observed date and the long-run correction of its reporting period.
calendar_entry <- function(h, years) {
  if (!inherits(h, "JD3_HOLIDAY")) stop("Invalid national-calendar holiday.", call. = FALSE)
  weight <- h$weight %||% 1
  if (!is.numeric(weight) || length(weight) != 1L || !is.finite(weight) || weight < 0)
    stop("Holiday weight must be finite and nonnegative.", call. = FALSE)
  entry <- list(weight = weight, validity = h$validity)
  if (inherits(h, "JD3_SPECIALDAY")) {
    key <- toupper(h$event)
    def <- if (key == "JULIANEASTER") "easter" else p3_specialdays[[key]]
    if (is.null(def) || is.na(def)) stop("Unsupported holiday definition: ", key, call. = FALSE)
    offset <- calendar_integer(h$offset %||% 0, -366, 366, "offset")
    if (startsWith(def, "easter")) {
      h <- perHoliday(offset = genTd_easter_off(def) + offset, julian = key == "JULIANEASTER")
    } else {
      # Prespecified dates are shifted on a non-leap calendar.
      shifted <- as.Date(paste0("2001-", def)) + offset
      h <- perHoliday(format(shifted, "%m-%d"))
      # JDemetra+ 3.9.0 uses the unit-weight fixed event for centering
      # and the supplied event weight for the actual occurrence.
      entry$mean_weight <- 1
    }
  }
  if (inherits(h, "JD3_FIXEDDAY")) {
    entry$kind <- "fixed"
    entry$month <- as.integer(h$month)
    entry$definition <- sprintf("%02d-%02d", h$month, h$day)
    dates <- as.Date(paste0(years, "-", entry$definition), format = "%Y-%m-%d")
  } else if (inherits(h, "JD3_FIXEDWEEKDAY")) {
    entry$kind <- "weekday"
    entry$month <- calendar_integer(h$month, 1, 12, "month")
    wd <- calendar_integer(h$dayofweek, 1, 7, "dayofweek")
    first <- as.Date(sprintf("%04d-%02d-01", years, entry$month))
    if (h$week < 0) {
      last <- if (entry$month == 12L) first + 30L else as.Date(format(first + 31, "%Y-%m-01")) - 1L
      dates <- last - (calendar_weekday(last) - wd) %% 7
    } else {
      dates <- first + (wd - calendar_weekday(first)) %% 7 + 7 * max(0, h$week - 1)
    }
  } else if (inherits(h, "JD3_SINGLEDAY")) {
    entry$kind <- "single"
    dates <- as.Date(calendar_date(h$date))
  } else if (inherits(h, "JD3_EASTERDAY")) {
    entry$kind <- "easter"
    entry$julian <- isTRUE(h$julian)
    entry$offset <- calendar_integer(h$offset, -366, 366, "offset")
    dates <- calendar_easter(years, entry$julian) + entry$offset
  } else stop("Unknown holiday type.", call. = FALSE)
  dates <- dates[!is.na(dates)]
  if (!is.null(entry$validity$start)) dates <- dates[dates >= as.Date(entry$validity$start)]
  if (!is.null(entry$validity$end)) dates <- dates[dates < as.Date(entry$validity$end)]
  entry$dates <- dates
  entry
}
