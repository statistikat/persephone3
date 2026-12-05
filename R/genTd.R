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
#' @param hd Character vector or list of scalar character holiday definitions.
#'   Use fixed dates (`"mm-dd"`), Easter-relative dates (`"easter"`,
#'   `"easter+39"`, `"easter-2"`), or the named aliases listed below. Easter
#'   offsets must be integers between -80 and 250, keeping every possible date
#'   in the same calendar year. `character()` gives a calendar without holidays.
#' @param weight Numeric nonnegative finite vector with one value per holiday.
#'   Zero ignores a holiday, one transfers a full day, and fractional values
#'   transfer part of a day. Values above one remain supported as legacy scaling
#'   weights. Coincident definitions use their maximum, not their sum.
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
#' correction. All corrections use the supplied weights.
#'
#' The first result deliberately retains the historical implementation's raw
#' weekday counts. Holiday-adjusted contrasts, rather than adjusted counts,
#' are returned in the second and third results. No working-day regressor is
#' returned. Quarterly values are sums of the three corresponding months.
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
  # Route dated, weighted holiday objects through the same count and
  # centering code as their character equivalents whenever they span every year.
  if (!missing(hd) && (inherits(hd, "JD3_CALENDARDEFINITION") ||
      (is.list(hd) && any(vapply(hd, is.object, logical(1)))))) {
    entries <- genTd_holidays(hd, if (missing(weight)) NULL else weight, firstYear, lastYear)
    definitions <- vapply(entries, function(e) {
      if (e$kind == "easter" && length(genTd_valid(as.Date(timeDate::Easter(firstYear:lastYear)) +
          e$offset, e$validity)) == lastYear - firstYear + 1L) return(sprintf("easter%+d", e$offset))
      if (e$kind == "fixed" && length(e$dates) == lastYear - firstYear + 1L &&
          length(unique(format(e$dates, "%m-%d"))) == 1L) return(format(e$dates[1], "%m-%d"))
      NA_character_
    }, character(1))
    if (anyNA(definitions)) return(genTd_calendar_objects(freq, firstYear, lastYear, hd,
      if (missing(weight)) NULL else weight, adjustEaster))
    hd <- definitions
    weight <- vapply(entries, function(e) e$w, numeric(1))
  }
  if (missing(hd) || !(is.character(hd) || is.list(hd)) || !is.null(dim(hd)) ||
      !all(vapply(as.list(hd), function(x) is.character(x) && length(x) == 1L &&
                  !is.na(x) && nzchar(x), logical(1)))) {
    stop("hd must contain scalar, nonmissing character holiday definitions.", call. = FALSE)
  }
  hd <- unlist(hd, use.names = FALSE)
  if (is.null(hd)) hd <- character()
  if (!is.numeric(weight) || is.complex(weight) || !is.null(dim(weight)) || length(weight) != length(hd) ||
      any(!is.finite(weight)) || any(weight < 0)) {
    stop("weight must contain one finite nonnegative number per holiday.", call. = FALSE)
  }
  aliases <- c(NewYearsDay = "01-01", SolemnityOfMary = "01-01", Epiphany = "01-06",
    Annunciation = "03-25", LaborDay = "05-01", AssumptionOfMary = "08-15",
    BirthOfVirginMary = "09-08", AllSaints = "11-01", AllSouls = "11-02",
    ChristmasEve = "12-24", ChristmasDay = "12-25", BoxingDay = "12-26",
    NewYearsEve = "12-31", Easter = "easter", EasterSunday = "easter",
    EasterMonday = "easter+1", GoodFriday = "easter-2", AshWednesday = "easter-46",
    PalmSunday = "easter-7", Ascension = "easter+39", Pentecost = "easter+49",
    PentecostMonday = "easter+50", TrinitySunday = "easter+56", CorpusChristi = "easter+60")
  named <- hd %in% names(aliases)
  hd[named] <- unname(aliases[hd[named]])
  special <- match(toupper(hd), names(p3_specialdays))
  is_julian_sunday <- toupper(hd) == "JULIANEASTER"
  hd[is_julian_sunday] <- "easter"
  known <- !is.na(special) & !is.na(unlist(p3_specialdays)[special])
  hd[known] <- unlist(p3_specialdays, use.names = FALSE)[special[known]]
  is_easter <- grepl("^easter([+-][0-9]+)?$", hd)
  is_fixed <- grepl("^[0-9]{2}-[0-9]{2}$", hd)
  if (any(!is_easter & !is_fixed)) {
    stop("Unsupported holiday definition: ", paste(hd[!is_easter & !is_fixed], collapse = ", "),
         ". Use mm-dd, an Easter offset, or a documented named alias.", call. = FALSE)
  }
  fixed_check <- if (any(is_fixed)) as.Date(paste0("2000-", hd[is_fixed]), format = "%Y-%m-%d") else as.Date(character())
  if (anyNA(fixed_check) || any(format(fixed_check, "%m-%d") != hd[is_fixed])) {
    stop("Fixed holidays must be valid mm-dd dates (02-29 is allowed).", call. = FALSE)
  }
  offsets <- sub("^easter", "", hd[is_easter])
  offsets[offsets == ""] <- "0"
  offsets <- suppressWarnings(as.numeric(offsets))
  if (any(!is.finite(offsets)) || any(offsets < -80 | offsets > 250)) {
    stop("Easter offsets must be integers between -80 and 250.", call. = FALSE)
  }
  # Canonicalize aliases and offsets before taking maximum duplicate weights.
  if (any(is_easter)) hd[is_easter] <- paste0("easter", offsets)
  unique_weights <- if (length(hd)) tapply(weight, hd, max) else setNames(numeric(), character())
  unique_weights <- unique_weights[unique_weights > 0]
  fixed <- unique_weights[!startsWith(names(unique_weights), "easter")]
  moving <- unique_weights[startsWith(names(unique_weights), "easter")]
  moving_offsets <- as.numeric(sub("^easter", "", names(moving)))

  years <- seq.int(firstYear, lastYear)
  nyears <- length(years)
  month <- rep(seq_len(12), times = nyears)
  year <- rep(years, each = 12L)
  first <- as.Date(sprintf("%04d-%02d-01", year, month))
  leap <- function(y) y %% 4 == 0 & (y %% 100 != 0 | y %% 400 == 0)
  days <- rep(c(31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31), times = nyears)
  days[month == 2 & leap(year)] <- 29
  weekday <- function(date) as.integer((as.numeric(date) + 3) %% 7 + 1)
  raw <- matrix(rep(days %/% 7, times = 7L), ncol = 7L)
  for (k in 0:5) {
    rows <- which(days %% 7 > k)
    columns <- (weekday(first[rows]) + k - 1L) %% 7L + 1L
    raw[cbind(rows, columns)] <- raw[cbind(rows, columns)] + 1
  }
  adjusted <- raw
  centering <- matrix(0, nrow = 12L, ncol = 6L)
  holiday_dates <- numeric()
  holiday_weights <- numeric()
  for (i in seq_along(fixed)) {
    dates <- as.Date(paste0(years, "-", names(fixed)[i]), format = "%Y-%m-%d")
    dates <- dates[!is.na(dates)]
    holiday_dates <- c(holiday_dates, as.numeric(dates))
    holiday_weights <- c(holiday_weights, rep(fixed[i], length(dates)))
    m <- as.integer(substr(names(fixed)[i], 1L, 2L))
    centering[m, ] <- centering[m, ] + unname(fixed[i]) * length(dates) / nyears
  }
  if (length(moving)) {
    easter <- as.Date(timeDate::Easter(year = years))
    distributions <- new.env(parent = emptyenv())
    distribution_name <- paste0("eaDist_", if (adjustEaster == "exact") "exact" else "approx")
    utils::data(list = distribution_name, package = "persephone3", envir = distributions)
    probability <- distributions[[distribution_name]]
    if (!is.numeric(probability) || length(probability) != 35L ||
        any(!is.finite(probability) | probability < 0) || abs(sum(probability) - 1) > 1e-10) {
      stop("Invalid packaged Easter probability distribution.", call. = FALSE)
    }
    earliest <- as.numeric(as.Date(paste0(years, "-03-22")))
    for (i in seq_along(moving)) {
      offset <- moving_offsets[i]
      holiday_dates <- c(holiday_dates, as.numeric(easter + offset))
      holiday_weights <- c(holiday_weights, rep(moving[i], nyears))
      wd <- (offset + 6L) %% 7L + 1L
      if (wd == 7L) next
      possible <- as.Date(rep(earliest, each = 35L) + rep(0:34 + offset, times = nyears),
                          origin = "1970-01-01")
      overlap <- unname(fixed[format(possible, "%m-%d")])
      overlap[is.na(overlap)] <- 0
      increment <- pmax(unname(moving[i]) - overlap, 0)
      masses <- rep(probability, times = nyears) * increment / nyears
      by_month <- tapply(masses, as.integer(format(possible, "%m")), sum)
      m <- as.integer(names(by_month))
      centering[m, ] <- centering[m, , drop = FALSE] + as.numeric(by_month)
      centering[m, wd] <- centering[m, wd] + as.numeric(by_month)
    }
  }
  if (length(holiday_dates)) {
    by_date <- tapply(holiday_weights, holiday_dates, max)
    dates <- as.Date(as.numeric(names(by_date)), origin = "1970-01-01")
    rows <- (as.integer(format(dates, "%Y")) - firstYear) * 12L + as.integer(format(dates, "%m"))
    wd <- weekday(dates)
    for (i in which(wd != 7L)) {
      adjusted[rows[i], wd[i]] <- adjusted[rows[i], wd[i]] - by_date[i]
      adjusted[rows[i], 7L] <- adjusted[rows[i], 7L] + by_date[i]
    }
  }
  contrasts <- adjusted[, 1:6, drop = FALSE] - adjusted[, 7L]
  centered <- contrasts + centering[month, , drop = FALSE]
  leap_regressor <- ifelse(month == 2L, ifelse(leap(year), 0.75, -0.25), 0)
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

#' @importFrom timeDate Easter
#' @importFrom utils data
#' @importFrom zoo as.yearmon as.Date
genTd_calendar_objects <- function(
  freq = 12,
  firstYear = 1960,
  lastYear = 2099,
  hd,
  weight = NULL,
  adjustEaster = "exact"
) {
  y <- ts(frequency = 12, start = c(firstYear, 1), end = c(lastYear, 12))
  dNam <- weekdays(as.Date("2020-02-16") + 1:7, abbreviate = TRUE)
  stopifnot(adjustEaster %in% c("exact", "approximate"))
  eaDist_exact <- eaDist_approx <- NULL
  if (adjustEaster == "exact") {
    data("eaDist_exact", envir = as.environment(-1), package = "persephone3")
    eaDist <- eaDist_exact
  } else {
    data("eaDist_approx", envir = as.environment(-1), package = "persephone3")
    eaDist <- eaDist_approx
  }

  entries <- genTd_holidays(hd, weight, firstYear, lastYear)
  isEaster <- vapply(
    entries, function(e) identical(e$kind, "easter"), logical(1)
  )
  isFixed <- vapply(
    entries, function(e) identical(e$kind, "fixed"), logical(1)
  )
  isGeneric <- vapply(
    entries, function(e) identical(e$kind, "generic"), logical(1)
  )
  easterIdx <- which(isEaster)

  eMeans <- list()
  for (ii in seq_along(easterIdx)) {
    off <- sprintf("%+d", entries[[easterIdx[ii]]]$offset)
    start <- paste("as.Date(\"2285-03-22\")", off)
    start <- eval(parse(text = start))
    end <- paste("as.Date(\"2038-04-25\")", off)
    end <- eval(parse(text = end))
    start00 <- as.Date(paste0("2019-", substr(start, 6, 10)))
    end00 <- as.Date(paste0("2019-", substr(end, 6, 10)))
    ll <- seq(start00, end00, by = "day")
    nD <- table(substr(ll, 6, 7))
    j0 <- 1
    ww <- NULL
    for (jj in 1:length(nD)) {
      ww0 <- sum(eaDist[j0:cumsum(nD)[jj]])
      j0 <- cumsum(nD)[jj] + 1
      ww <- cbind(ww, ww0)
    }
    eMeans[[ii]] <- data.frame(
      rel = as.numeric(ww),
      mon = names(nD),
      dd = weekdays(start),
      stringsAsFactors = TRUE
    )
  }
  # the dates of every holiday within firstYear to lastYear
  dat <- lapply(entries, function(e) {
    d <- if (identical(e$kind, "easter")) {
      as.Date(Easter(year = seq.int(firstYear, lastYear))) + e$offset
    } else {
      e$dates
    }
    genTd_valid(d, e$validity)
  })
  wts <- vapply(entries, function(e) e$w, numeric(1))
  # the "generic" holidays get their own correction below and are not part
  # of the fixed-holiday mean
  if (any(isFixed)) {
    datNE <- data.frame(
      dat = do.call(c, dat[isFixed]),
      weight = rep(wts[isFixed], lengths(dat[isFixed])),
      stringsAsFactors = TRUE
    )
    datNE <- unique(datNE)
    datNE$mon <- as.numeric(substr(datNE$dat, 6, 7))
    aMeans <- stats::aggregate(datNE[, 2], list(mon = datNE$mon), sum)
  }

  # Elimination of redundant dates (e.g. 1st of May 2008 is both, Labour Day and Ascension )
  dat <- data.frame(
    dat = do.call(c, dat) %||% as.Date(character(0)),
    weight = rep(wts, lengths(dat)),
    stringsAsFactors = TRUE
  )
  dat <- unique(dat)
  colnames(dat) <- c("dat", "weight")

  dd <- matrix(nrow = length(y), ncol = 7, dimnames = c(list(NULL, dNam)))
  td <- matrix(
    nrow = length(y),
    ncol = 6,
    dimnames = c(list(NULL, c(dNam[1:6])))
  )
  dd0 <- matrix(
    rep(0, 7),
    nrow = length(y),
    ncol = 7,
    dimnames = c(list(NULL, dNam))
  )
  for (ii in seq_along(y)) {
    ti <- time(y)[ii]
    fti <- floor(ti)
    si <- round(12 * (ti - fti)) + 1
    d0 <- as.Date(as.yearmon(paste(c(fti, si), collapse = "-")), frac = 0)
    dN <- as.Date(as.yearmon(paste(c(fti, si), collapse = "-")), frac = 1)
    rT <- seq(from = d0, to = dN, by = "day")
    days <- weekdays(rT, abbreviate = TRUE)
    dd[ii, ] <- as.vector(table(factor(days, levels = dNam)))
    moDays <- data.frame(dat = rT, days, stringsAsFactors = TRUE)
    moDays0 <- merge(moDays, dat, by = "dat", all.x = TRUE)
    if (any(!is.na(moDays0$weight))) {
      moDays1 <- stats::aggregate(. ~ days, data = moDays0, FUN = "sum")
      moDays1$days <- as.numeric(factor(moDays1$days, levels = dNam))
      dd0[ii, moDays1$days] <- moDays1$weight
      dd0[ii, 7] <- -sum(dd0[ii, 1:6])
      dd0[ii, ] <- dd[ii, ] - dd0[ii, ]
    } else {
      dd0[ii, ] <- dd[ii, ]
    }
    td[ii, 1:6] <- c(
      dd0[ii, 1] - dd0[ii, 7],
      dd0[ii, 2] - dd0[ii, 7],
      dd0[ii, 3] - dd0[ii, 7],
      dd0[ii, 4] - dd0[ii, 7],
      dd0[ii, 5] - dd0[ii, 7],
      dd0[ii, 6] - dd0[ii, 7]
    )
  }

  ltermM <- matrix(0, nrow = 12, ncol = 6)
  colnames(ltermM) <- dNam[1:6]
  if (exists("aMeans")) {
    ltermM[aMeans[, 1], 1:6] <- aMeans[, 2] / (lastYear - firstYear + 1)
  }
  for (ii in seq_along(eMeans)) {
    # a holiday that always falls on a sunday does not change the trading
    # day pattern (and ltermM has no sunday column)
    em <- droplevels(
      eMeans[[ii]][
        substr(eMeans[[ii]][, 3], 1, 3) != substr(dNam[7], 1, 3), ,
        drop = FALSE
      ]
    )
    if (nrow(em) == 0) {
      next
    }
    row <- as.numeric(levels(em[, 2]))
    col <- rep(
      which(dNam %in% substr(em[, 3], 1, 3)),
      nrow(em)
    )
    val <- em[, 1]
    ltermM[row, col] <- ltermM[row, col] + 2 * val
    ltermM[row, -col] <- ltermM[row, -col] + val
  }
  # holidays that follow neither an exact date nor an easter relation (e.g.
  # the julian easter) get the same correction from the observed
  # distribution of their dates over the months and weekdays of the year
  for (e in entries[isGeneric]) {
    if (length(e$dates) == 0) {
      next
    }
    tab <- table(
      format(e$dates, "%m"), substr(weekdays(e$dates), 1, 3)
    )
    cells <- which(tab > 0, arr.ind = TRUE)
    for (cc in seq_len(nrow(cells))) {
      col <- match(colnames(tab)[cells[cc, 2]], substr(dNam, 1, 3))
      if (col == 7) {
        next
      }
      row <- as.integer(rownames(tab)[cells[cc, 1]])
      val <- tab[cells[cc, 1], cells[cc, 2]] / (lastYear - firstYear + 1) *
        e$w
      ltermM[row, col] <- ltermM[row, col] + 2 * val
      ltermM[row, -col] <- ltermM[row, -col] + val
    }
  }
  ltermMAll <- do.call(
    rbind,
    replicate((lastYear - firstYear + 1), ltermM, simplify = FALSE)
  )
  td1 <- td + ltermMAll

  lpY <- rowSums(dd)
  lpYear <- sapply(lpY, function(x) {
    ifelse(x == 28, -0.25, ifelse(x == 29, 0.75, 0))
  })
  td1 <- cbind(td1, lpYear)
  td1 <- ts(
    matrix(td1, nrow = nrow(td1), ncol = ncol(td1)),
    start = c(firstYear, 1),
    frequency = 12
  )
  colnames(td1) <- c(
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "lpYear"
  )
  td <- ts(
    matrix(td, nrow = nrow(td), ncol = ncol(td)),
    start = c(firstYear, 1),
    frequency = 12
  )
  colnames(td) <- c(
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday"
  )
  dd <- ts(
    matrix(dd, nrow = nrow(dd), ncol = ncol(dd)),
    start = c(firstYear, 1),
    frequency = 12
  )
  colnames(dd) <- c(
    "Monday",
    "Tuesday",
    "Wednesday",
    "Thursday",
    "Friday",
    "Saturday",
    "Sunday"
  )
  if (freq == 4) {
    td1 <- aggregate.ts(td1, nfrequency = 4)
    td <- aggregate.ts(td, nfrequency = 4)
    dd <- aggregate.ts(dd, nfrequency = 4)
  }

  return(list(dd, td, td1))
}

# --------------------- internals of the hd argument -----------------------

# normalizes the hd argument of genTd() into holiday entries: kind "fixed"
# (holidays with an explicit date vector, e.g. the "mm-dd" notation,
# fixed_day() and calendar events falling on the same date every year),
# kind "easter" (an offset in days from easter sunday, e.g. the "easter+39"
# notation, easter_day() and the easter based special days) or kind
# "generic" (all other dates); hd may be a national_calendar() itself, whose
# holidays are then used; the effective weight of an entry is weight[i]
# times the weight of the holiday object
genTd_holidays <- function(hd, weight, firstYear, lastYear) {
  if (inherits(hd, "JD3_CALENDARDEFINITION")) {
    # the mean_correction of the calendar belongs to the estimation and is
    # ignored here (it is the default of national_calendar(), hence no
    # warning); the @details of genTd() say so
    hd <- hd$days
  }
  hd <- as.list(hd)
  weight <- weight %||% rep(1, length(hd))
  if (!is.numeric(weight) || length(weight) != length(hd)) {
    stop(
      "'weight' must be a numeric vector with one element per holiday ",
      "of 'hd'",
      call. = FALSE
    )
  }
  unname(Map(
    function(h, w) genTd_entry(h, w, firstYear, lastYear), hd, weight
  ))
}

genTd_entry <- function(h, w, firstYear, lastYear) {
  if (is.character(h)) {
    return(genTd_str_entry(h, w, firstYear, lastYear))
  }
  if (!inherits(h, "JD3_HOLIDAY")) {
    stop(
      "every holiday of 'hd' must be a string or an rjd3toolkit holiday ",
      "(special_day(), fixed_day(), easter_day())",
      call. = FALSE
    )
  }
  if (inherits(h, "JD3_SPECIALDAY")) {
    name <- toupper(h$event %||% "")
    return(genTd_event(
      genTd_event_def(name), as.integer(h$offset %||% 0L),
      w * (h$weight %||% 1), name, firstYear, lastYear, h$validity
    ))
  }
  if (inherits(h, "JD3_FIXEDDAY")) {
    dates <- genTd_year_dates(
      sprintf("%02d-%02d", h$month, h$day), firstYear, lastYear
    )
    return(
      list(
        kind = "fixed", dates = genTd_valid(dates, h$validity),
        w = w * (h$weight %||% 1)
      )
    )
  }
  if (inherits(h, "JD3_EASTERDAY") && !isTRUE(h$julian)) {
    return(
      list(
        kind = "easter", offset = as.integer(h$offset),
        w = w * (h$weight %||% 1), validity = h$validity
      )
    )
  }
  genTd_resolved(h, w, firstYear, lastYear)
}

# a holiday of the hd character notation: an exact date, an easter relation
# or the name of one of the pre-specified rjd3toolkit special days
genTd_str_entry <- function(x, w, firstYear, lastYear) {
  if (grepl("^easter([+-][0-9]+)?$", x, ignore.case = TRUE)) {
    return(
      list(
        kind = "easter", offset = genTd_easter_off(x), w = w,
        validity = NULL
      )
    )
  }
  name <- toupper(x)
  def <- genTd_event_def(name)
  if (!is.na(def)) {
    return(genTd_event(def, 0L, w, name, firstYear, lastYear))
  }
  ok <- tryCatch(
    !is.na(as.Date(paste0("2004-", x), format = "%Y-%m-%d")),
    error = function(e) FALSE, warning = function(w) FALSE
  )
  if (ok) {
    return(
      list(
        kind = "fixed", dates = genTd_year_dates(x, firstYear, lastYear),
        w = w
      )
    )
  }
  # everything else is handed to rjd3toolkit, which knows the events it
  # implements; if it fails, genTd_resolved() reports the known names
  genTd_resolved(rjd3toolkit::special_day(name), w, firstYear, lastYear)
}

# the documented definition of a pre-specified special day, NA for the
# events that follow neither an exact date nor an easter relation
genTd_event_def <- function(name) {
  if (name %in% names(p3_specialdays)) {
    p3_specialdays[[name]]
  } else {
    NA_character_
  }
}

# the entry of a pre-specified special day: an exact date or an easter
# relation, both shifted by the offset of the holiday object (an exact date
# may leave its month or year that way); events without a definition are
# resolved through rjd3toolkit
genTd_event <- function(
  def, off, w, name, firstYear, lastYear, validity = NULL
) {
  if (is.na(def)) {
    return(genTd_resolved(
      rjd3toolkit::special_day(
        name, offset = off, weight = 1, validity = validity
      ),
      w, firstYear, lastYear
    ))
  }
  if (grepl("^easter", def)) {
    return(
      list(
        kind = "easter", offset = genTd_easter_off(def) + off,
        w = w, validity = validity
      )
    )
  }
  list(
    kind = "fixed", w = w,
    dates = genTd_valid(
      genTd_year_dates(def, firstYear, lastYear) + off, validity
    )
  )
}

# dates and kind of a holiday that rjd3toolkit resolves: a holiday falling
# on the same date every year becomes "fixed", one with a constant offset to
# easter sunday becomes "easter", everything else stays "generic"; the
# validity period is applied here (rjd3toolkit::holidays() ignores it)
genTd_resolved <- function(h, w, firstYear, lastYear) {
  start <- as.Date(sprintf("%04d-01-01", firstYear))
  hol <- tryCatch(
    rjd3toolkit::holidays(
      calendar = rjd3toolkit::national_calendar(list(h)),
      start = format(start),
      length = as.integer(
        as.Date(sprintf("%04d-12-31", lastYear)) - start
      ) + 1L,
      type = "All"
    ),
    error = function(e) NULL
  )
  if (is.null(hol)) {
    stop(
      "could not resolve the holiday '",
      h$event %||% substr(class(h)[1], 5, 100), "' with rjd3toolkit for ",
      firstYear, "..", lastYear, "; known special days are: ",
      paste(names(p3_specialdays), collapse = ", "),
      call. = FALSE
    )
  }
  dates <- genTd_valid(
    as.Date(rownames(hol)[which(hol[, 1] != 0)]), h$validity
  )
  if (length(dates) == 0) {
    return(list(kind = "fixed", dates = dates, w = w * (h$weight %||% 1)))
  }
  if (all(format(dates, "%m-%d") == format(dates[1], "%m-%d"))) {
    return(list(kind = "fixed", dates = dates, w = w * (h$weight %||% 1)))
  }
  ea <- as.Date(Easter(year = seq.int(firstYear, lastYear)))
  off <- unclass(dates - ea[as.integer(format(dates, "%Y")) - firstYear + 1L])
  if (length(unique(off)) == 1L) {
    return(
      list(
        kind = "easter", offset = as.integer(off[1]),
        w = w * (h$weight %||% 1), validity = h$validity
      )
    )
  }
  list(kind = "generic", dates = dates, w = w * (h$weight %||% 1))
}

# the offset of an "easter", "easter+N" or "easter-N" relation
genTd_easter_off <- function(x) {
  off <- substr(x, 7, nchar(x))
  if (off == "") 0L else as.integer(off)
}

# the dates of a holiday that falls on the same day of month every year
genTd_year_dates <- function(x, firstYear, lastYear) {
  as.Date(paste0(seq.int(firstYear, lastYear), "-", x))
}

# drops the dates outside the validity period of a holiday object
genTd_valid <- function(dates, validity) {
  if (is.null(validity)) {
    return(dates)
  }
  keep <- !is.na(dates)
  if (!is.null(validity$start)) {
    keep <- keep & dates >= as.Date(validity$start)
  }
  if (!is.null(validity$end)) {
    keep <- keep & dates <= as.Date(validity$end)
  }
  dates[keep]
}
