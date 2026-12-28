# Trading-day inputs have one row per reporting period. A partial first year
# need not start in January and forecasts can cross a calendar boundary.
calendar_period <- function(dates, frequency) {
  as.integer(format(dates, "%Y")) * frequency +
    (as.integer(format(dates, "%m")) - 1L) %/% (12L %/% frequency)
}

calendar_counts <- function(period, frequency) {
  width <- 12L %/% frequency
  first <- function(p) {
    as.Date(sprintf("%04d-%02d-01", p %/% frequency, p %% frequency * width + 1L),
            format = "%Y-%m-%d")
  }
  begin <- first(period)
  days <- as.integer(first(period + 1L) - begin)
  # The period following December 9999 falls outside R's four-digit parser.
  days[is.na(days)] <- as.integer(as.Date("9999-12-31") - begin[is.na(days)]) + 1L
  raw <- matrix(rep(days %/% 7L, times = 7L), ncol = 7L)
  for (k in 0:5) {
    rows <- which(days %% 7L > k)
    positions <- cbind(rows, (calendar_weekday(begin[rows]) + k - 1L) %% 7L + 1L)
    raw[positions] <- raw[positions] + 1
  }
  raw
}

# One occurrence on a date with coincident holidays, at the largest weight.
calendar_dates <- function(entries) {
  dates <- unlist(lapply(entries, function(h) as.numeric(h$dates)), use.names = FALSE)
  if (!length(dates)) return(list(dates = as.Date(character()), weights = numeric()))
  weights <- unlist(lapply(entries, function(h) rep(h$weight, length(h$dates))), use.names = FALSE)
  by_date <- tapply(weights, dates, max)
  list(dates = as.Date(as.numeric(names(by_date)), origin = "1970-01-01"),
       weights = as.numeric(by_date))
}

# The reference trading-day correction uses a 29.53059-day lunation and
# a non-leap calendar for its mean, independently of genTd's distribution.
calendar_easter_mean <- function(h, frequency) {
  if (h$julian) {
    # Two 532-year Julian cycles converted to Gregorian dates.
    years <- 1583:2646
    index <- as.integer(calendar_easter(years, TRUE) - as.Date(paste0(years, "-04-01")))
    p <- tabulate(index + 1L, nbins = 43L) / length(years)
    first <- 90L
  } else {
    p <- c(1:6, rep(7, 22), 7:1 + 0.53059) / (7 * 29.53059)
    first <- 80L
  }
  # Sum by period in chronological order, as in JDemetra+ 3.9.0.
  year_day <- first + h$offset + seq_along(p) - 1L
  boundaries <- cumsum(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31))
  where <- findInterval(year_day, boundaries) %/% (12L %/% frequency) + 1L
  mass <- numeric(frequency)
  for (k in which(year_day >= 0L & year_day < 365L))
    mass[where[k]] <- mass[where[k]] + p[k]
  mass * h$weight
}

calendar_correction <- function(calendar, periods, frequency, center) {
  if (inherits(calendar, "JD3_CHAINEDCALENDAR")) {
    after <- periods >= calendar_period(as.Date(calendar$break_date), frequency)
    correction <- calendar_correction(calendar$calendar1, periods, frequency, center)
    correction[after, ] <- calendar_correction(calendar$calendar2, periods, frequency, center)[after, ]
    return(correction)
  }
  if (inherits(calendar, "JD3_WEIGHTEDCALENDAR")) {
    if (!length(calendar$calendars) || length(calendar$calendars) != length(calendar$weights) ||
        any(!is.finite(calendar$weights))) stop("Invalid calendar weights.", call. = FALSE)
    return(Reduce(`+`, Map(function(cal, weight) {
      weight * calendar_correction(cal, periods, frequency, center)
    }, calendar$calendars, calendar$weights)))
  }
  if (!inherits(calendar, "JD3_CALENDAR"))
    stop("Supply the calendar definitions, including any component calendars.", call. = FALSE)

  first <- periods[1]
  last <- periods[length(periods)]
  years <- seq.int(first %/% frequency, last %/% frequency)
  # Match the order of the calendar protobuf fields for floating-point sums.
  types <- c("JD3_FIXEDDAY", "JD3_FIXEDWEEKDAY", "JD3_EASTERDAY",
             "JD3_SPECIALDAY", "JD3_SINGLEDAY")
  index <- order(match(vapply(calendar$days, function(h) class(h)[1L], ""), types))
  entries <- lapply(calendar$days[index], calendar_entry, years = years)
  holidays <- means <- matrix(0, nrow = length(periods), ncol = 7L)
  # Apply larger weights as increments in rule order, including for
  # coincident holidays. This also preserves rounding for fractional days.
  seen <- numeric(length(years) * 366L)
  origin <- as.Date(sprintf("%04d-01-01", years[1]))
  for (h in entries) {
    row <- calendar_period(h$dates, frequency) - first + 1L
    wd <- calendar_weekday(h$dates)
    i <- which(row > 0L & row <= length(periods) & wd < 7L)
    pos <- as.integer(h$dates[i] - origin) + 1L
    delta <- pmax(0, h$weight - seen[pos])
    cells <- cbind(row[i], wd[i])
    holidays[cells] <- holidays[cells] + delta
    seen[pos] <- pmax(seen[pos], h$weight)
  }

  # CalendarCorrector subtracts each recurring rule's mean separately,
  # including on dates that could collide. A one-off holiday has no mean.
  if (center && isTRUE(calendar$mean_correction)) {
    for (h in entries) {
      if (h$kind == "single") next
      active <- rep(TRUE, length(periods))
      if (!is.null(h$validity$start))
        active <- periods >= calendar_period(as.Date(h$validity$start), frequency)
      if (!is.null(h$validity$end))
        active <- active & periods < calendar_period(as.Date(h$validity$end), frequency)
      if (h$kind == "easter") {
        day <- (h$offset + 6L) %% 7L + 1L
        if (day == 7L) next
        mean <- calendar_easter_mean(h, frequency)
        means[active, day] <- means[active, day] + mean[periods[active] %% frequency + 1L]
      } else {
        rows <- active & periods %% frequency == (h$month - 1L) %/% (12L %/% frequency)
        means[rows, ] <- means[rows, ] + (h$mean_weight %||% h$weight) / 7
      }
    }
  }
  change <- means - holidays
  change[, 7L] <- 0
  for (day in 1:6) change[, 7L] <- change[, 7L] - change[, day]
  change
}

national_td_matrix <- function(series, calendar, groups, contrasts) {
  if (length(groups) != 7L || !is.numeric(groups) || any(!is.finite(groups)) ||
      any(groups < 0 | groups > 6) ||
      !identical(sort(unique(as.numeric(groups))), as.numeric(seq.int(0, max(groups)))))
    stop("groups must assign each weekday a consecutive group starting at zero.", call. = FALSE)
  if (!is.logical(contrasts) || length(contrasts) != 1L || is.na(contrasts))
    stop("contrasts must be TRUE or FALSE.", call. = FALSE)
  frequency <- stats::frequency(series)
  if (!frequency %in% c(1, 2, 3, 4, 6, 12))
    stop("Calendar frequency must divide 12.", call. = FALSE)
  first <- stats::start(series)
  periods <- first[1] * frequency + first[2] - 2L + seq_len(NROW(series))
  counts <- calendar_counts(periods, frequency) +
    calendar_correction(calendar, periods, frequency, contrasts)
  ids <- seq.int(0L, max(groups))
  grouped <- matrix(0, nrow(counts), length(ids), dimnames = list(NULL, paste0("group_", ids)))
  for (day in 1:7) {
    group <- groups[day] + 1L
    grouped[, group] <- grouped[, group] + counts[, day]
  }
  if (contrasts) {
    if (length(ids) < 2L) stop("Trading-day contrasts require at least two groups.", call. = FALSE)
    sizes <- tabulate(groups + 1L)
    grouped <- grouped[, -1L, drop = FALSE] - outer(grouped[, 1L], sizes[-1L] / sizes[1L])
    near <- abs(grouped - round(grouped)) < 1e-9
    grouped[near] <- round(grouped[near])
  }
  stats::ts(grouped, start = first, frequency = frequency)
}
