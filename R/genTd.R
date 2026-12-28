#' Generation of trading-day regressors
#'
#' Generate calendar counts and trading-day contrasts with weighted holidays.
#' A holiday transfers its weight from its weekday to Sunday. Holidays on Sunday
#' have no effect. Coincident holidays use the largest weight, so duplicate
#' declarations do not count the same day twice.
#'
#' @param freq Output frequency, either 12 (monthly) or 4 (quarterly).
#' @param firstYear,lastYear First and last Gregorian years, integers from 1583
#'   through 9999, with `firstYear <= lastYear`.
#' @param hd A [perCalendar()] calendar, a vector of holiday names or a list
#'   of names or [perHoliday()] rules. Existing `JD3_HOLIDAY` and
#'   `JD3_CALENDAR` objects are accepted without loading Java.
#'   Use fixed dates (`"mm-dd"`), Easter-relative dates (`"easter"`,
#'   `"easter+39"`, `"easter-2"`), or the named aliases listed below. Easter
#'   offsets must be integers between -80 and 250, keeping every possible date
#'   in the same calendar year. `character()` gives a calendar without holidays.
#' @param weight Numeric nonnegative finite vector with one value per holiday.
#'   Zero ignores a holiday, one transfers a full day, and fractional values
#'   transfer part of a day. Values above one remain supported as legacy scaling
#'   weights. These weights multiply any weights stored in the holiday rules.
#'   Coincident definitions use their largest effective weight.
#' @param adjustEaster Either `"exact"` or `"approximate"`, selecting the packaged
#'   Easter-date probability distribution used for centering.
#' @details
#' Supported fixed-date aliases are `NewYearsDay`, `SolemnityOfMary`, `Epiphany`,
#' `Annunciation`, `LaborDay`, `AssumptionOfMary`, `BirthOfVirginMary`,
#' `AllSaints`, `AllSouls`, `ChristmasEve`, `ChristmasDay`, `BoxingDay`, and
#' `NewYearsEve`. Easter-relative aliases are `Easter`, `EasterSunday`,
#' `EasterMonday`, `GoodFriday`, `AshWednesday`, `PalmSunday`, `Ascension`,
#' `Pentecost`, `PentecostMonday`, `TrinitySunday`, and `CorpusChristi`.
#' Other names from `timeDate::listHolidays()` are not implicitly evaluated.
#'
#' The centering correction uses a uniform weekday convention for fixed dates
#' and the selected probability distribution over March 22 through April 25 for
#' Easter-relative dates. Fixed-date occurrence counts (including February 29)
#' are averaged over the requested years. Easter probabilities are shifted on
#' each year's calendar and averaged over those years. Only the additional
#' holiday weight beyond an overlapping fixed holiday is included in the Easter
#' correction. Weekday rules and Julian Easter use the distribution of
#' observed dates. A one-off holiday counts once in the fixed-date average.
#'
#' The first result contains raw weekday counts. The second and third
#' contain holiday-adjusted contrasts. Quarterly values sum three months.
#' For JDemetra+ long-run centering and grouped regressors, use
#' [td_context()] with the `calendar` argument. Only that calculation uses
#' the calendar's `mean_correction` flag.
#' @return An unnamed list of three multivariate `ts` objects:
#'   1. Seven raw weekday counts, Monday through Sunday, before holidays.
#'   2. Six holiday-adjusted, uncentered contrasts: Monday through Saturday
#'      minus the adjusted Sunday count.
#'   3. The six centered contrasts followed by `lpYear`, which is 0.75 for leap
#'      February, -0.25 for other Februaries, and zero otherwise.
#' @examples
#' calendar <- genTd(firstYear = 2020, lastYear = 2021,
#'   hd = c("NewYearsDay", "easter+1", "12-24"), weight = c(1, 1, 0.5))
#' calendar[[3]][, 1:6]
#' @export
genTd <- function(freq = 12, firstYear = 1960, lastYear = 2099, hd,
                  weight = rep(1, length(hd)), adjustEaster = "exact") {
  scalar_integer <- function(x) is.numeric(x) && !is.complex(x) && length(x) == 1L &&
    !is.na(x) && is.finite(x) && x == floor(x)
  if (!scalar_integer(freq) || !freq %in% c(4, 12)) {
    stop("freq must be 4 or 12.", call. = FALSE)
  }
  if (!scalar_integer(firstYear) || !scalar_integer(lastYear) ||
      firstYear < 1583 || lastYear > 9999 || firstYear > lastYear) {
    stop("firstYear and lastYear must be ordered integer years from 1583 to 9999.", call. = FALSE)
  }
  if (!is.character(adjustEaster) || length(adjustEaster) != 1L ||
      is.na(adjustEaster) || !adjustEaster %in% c("exact", "approximate")) {
    stop("adjustEaster must be 'exact' or 'approximate'.", call. = FALSE)
  }
  if (missing(hd)) stop("hd must contain holiday definitions.", call. = FALSE)
  if (inherits(hd, "JD3_CALENDARDEFINITION")) {
    if (!inherits(hd, "JD3_CALENDAR"))
      stop("genTd requires a national calendar. Use td_context for combined calendars.", call. = FALSE)
    hd <- hd$days
  } else if (inherits(hd, "JD3_HOLIDAY")) {
    hd <- list(hd)
  }
  if (!(is.list(hd) || is.character(hd)) || !is.null(dim(hd)))
    stop("hd must contain scalar, nonmissing holiday definitions.", call. = FALSE)
  if (missing(weight)) weight <- rep(1, length(hd))
  if (!is.numeric(weight) || is.complex(weight) || !is.null(dim(weight)) ||
      length(weight) != length(hd) || any(!is.finite(weight)) || any(weight < 0))
    stop("weight must contain one finite nonnegative number per holiday.", call. = FALSE)

  years <- seq.int(firstYear, lastYear)
  month <- rep(seq_len(12), times = length(years))
  periods <- firstYear * 12 + seq_along(month) - 1
  raw <- calendar_counts(periods, 12L)
  storage.mode(raw) <- "double"
  leap <- rowSums(raw) == 29
  entries <- lapply(seq_along(hd), function(i) {
    h <- hd[[i]]
    if (!inherits(h, "JD3_HOLIDAY")) h <- genTd_character(h)
    e <- calendar_entry(h, years)
    e$weight <- e$weight * weight[i]
    e
  })
  entries <- Filter(function(e) e$weight > 0, entries)
  adjusted <- raw
  observed <- calendar_dates(entries)
  rows <- calendar_period(observed$dates, 12L) - firstYear * 12L + 1L
  wd <- calendar_weekday(observed$dates)
  for (i in which(rows >= 1L & rows <= nrow(raw) & wd != 7L)) {
    adjusted[rows[i], wd[i]] <- adjusted[rows[i], wd[i]] - observed$weights[i]
    adjusted[rows[i], 7L] <- adjusted[rows[i], 7L] + observed$weights[i]
  }
  centering <- genTd_center(entries, years, adjustEaster)
  contrasts <- adjusted[, 1:6, drop = FALSE] - adjusted[, 7L]
  centered <- contrasts + centering[month, , drop = FALSE]
  leap_regressor <- ifelse(month == 2L, ifelse(leap, 0.75, -0.25), 0)
  day_names <- c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
  make_series <- function(values, labels) {
    result <- stats::ts(values, start = c(firstYear, 1L), frequency = 12)
    colnames(result) <- labels
    if (freq == 4) result <- stats::aggregate(result, nfrequency = 4, FUN = sum)
    result
  }
  list(make_series(raw, day_names), make_series(contrasts, day_names[1:6]),
       make_series(cbind(centered, leap_regressor), c(day_names[1:6], "lpYear")))
}

# Preserve the original string grammar and reject non-date expressions
# before constructing the same dated rules used for calendar objects.
genTd_character <- function(hd) {
  if (!is.character(hd) || length(hd) != 1L || is.na(hd) || !nzchar(hd)) {
    stop("hd must contain scalar, nonmissing character holiday definitions.", call. = FALSE)
  }
  if (grepl("^easter[+-][0-9]+$", hd)) {
    offset <- suppressWarnings(as.numeric(sub("^easter", "", hd)))
    if (!is.finite(offset) || offset < -80 || offset > 250)
      stop("Easter offsets must be integers between -80 and 250.", call. = FALSE)
  } else if (grepl("^[0-9]{2}-[0-9]{2}$", hd)) {
    check <- as.Date(paste0("2000-", hd), format = "%Y-%m-%d")
    if (is.na(check) || format(check, "%m-%d") != hd)
      stop("Fixed holidays must be valid mm-dd dates (02-29 is allowed).", call. = FALSE)
  } else if (!hd %in% names(calendar_aliases) && !toupper(hd) %in% names(p3_specialdays)) {
    stop("Unsupported holiday definition: ", hd,
         ". Use mm-dd, an Easter offset, or a documented named alias.", call. = FALSE)
  }
  perHoliday(hd)
}

# genTd centers over the supplied years and uses the packaged Easter
# distribution. td_context(calendar = ...) follows the JD+ calendar rule.
genTd_center <- function(entries, years, adjustEaster) {
  result <- matrix(0, 12L, 6L)
  if (!length(entries)) return(result)
  n <- length(years)
  by_kind <- split(entries, vapply(entries, function(e) e$kind, ""))
  fixed_days <- c(by_kind$fixed, by_kind$single)
  fixed <- calendar_dates(fixed_days)
  if (length(fixed$dates)) {
    sample <- as.integer(format(fixed$dates, "%Y")) %in% years
    by_day <- tapply(fixed$weights[sample], format(fixed$dates[sample], "%m-%d"), sum)
    for (i in seq_along(by_day)) {
      month <- as.integer(substr(names(by_day)[i], 1, 2))
      result[month, ] <- result[month, ] + by_day[i] / n
    }
  }
  # For other dated rules use the empirical distribution of observed dates.
  moving <- by_kind$easter
  julian <- vapply(moving, function(e) e$julian, logical(1))
  dated <- c(by_kind$weekday, moving[julian])
  irregular <- calendar_dates(dated)
  if (length(irregular$dates)) {
    wd <- calendar_weekday(irregular$dates)
    months <- as.integer(format(irregular$dates, "%m"))
    overlap <- fixed$weights[match(irregular$dates, fixed$dates)]
    overlap[is.na(overlap)] <- 0
    in_range <- as.integer(format(irregular$dates, "%Y")) %in% years
    for (i in which(wd != 7L & in_range)) {
      w <- max(0, irregular$weights[i] - overlap[i]) / n
      m <- months[i]
      result[m, ] <- result[m, ] + w
      result[m, wd[i]] <- result[m, wd[i]] + w
    }
  }
  other <- calendar_dates(c(fixed_days, dated))
  moving <- moving[!julian]
  if (!length(moving)) return(result)
  distributions <- new.env(parent = emptyenv())
  distribution_name <- paste0("eaDist_", if (adjustEaster == "exact") "exact" else "approx")
  utils::data(list = distribution_name, package = "persephone3", envir = distributions)
  probability <- distributions[[distribution_name]]
  if (!is.numeric(probability) || length(probability) != 35L ||
      any(!is.finite(probability) | probability < 0) || abs(sum(probability) - 1) > 1e-10)
    stop("Invalid packaged Easter probability distribution.", call. = FALSE)
  earliest <- as.numeric(as.Date(paste0(years, "-03-22")))
  groups <- split(moving, vapply(moving, function(e) paste0("easter", e$offset), ""))
  for (group in groups) {
    offset <- group[[1L]]$offset
    day <- (offset + 6L) %% 7L + 1L
    if (day == 7L) next
    possible <- as.Date(rep(earliest, each = 35L) + rep(0:34 + offset, times = n),
                        origin = "1970-01-01")
    # Apply each rule's validity to the dates in the long-run distribution.
    weights <- numeric(length(possible))
    for (h in group) {
      take <- rep(TRUE, length(possible))
      if (!is.null(h$validity$start)) take <- possible >= as.Date(h$validity$start)
      if (!is.null(h$validity$end)) take <- take & possible < as.Date(h$validity$end)
      weights[take] <- pmax(weights[take], h$weight)
    }
    overlap <- other$weights[match(possible, other$dates)]
    overlap[is.na(overlap)] <- 0
    masses <- rep(probability, times = n) * pmax(weights - overlap, 0) / n
    by_month <- tapply(masses, as.integer(format(possible, "%m")), sum)
    m <- as.integer(names(by_month))
    result[m, ] <- result[m, , drop = FALSE] + as.numeric(by_month)
    result[m, day] <- result[m, day] + as.numeric(by_month)
  }
  result
}

# the offset of an "easter", "easter+N" or "easter-N" relation
genTd_easter_off <- function(x) {
  off <- substr(x, 7, nchar(x))
  if (off == "") 0L else as.integer(off)
}

calendar_aliases <- c(NewYearsDay = "01-01", SolemnityOfMary = "01-01", Epiphany = "01-06",
    Annunciation = "03-25", LaborDay = "05-01", AssumptionOfMary = "08-15",
    BirthOfVirginMary = "09-08", AllSaints = "11-01", AllSouls = "11-02",
    ChristmasEve = "12-24", ChristmasDay = "12-25", BoxingDay = "12-26",
    NewYearsEve = "12-31", Easter = "easter", EasterSunday = "easter",
    EasterMonday = "easter+1", GoodFriday = "easter-2", AshWednesday = "easter-46",
    PalmSunday = "easter-7", Ascension = "easter+39", Pentecost = "easter+49",
    PentecostMonday = "easter+50", TrinitySunday = "easter+56", CorpusChristi = "easter+60")
