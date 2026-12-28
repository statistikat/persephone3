# Translate the public JD3 argument names to the native X-13 request.
# Calendar effects with test = None remain in the design for every pass.
native_x13_controls <- function(ctrl, spec, changes) {
  choice <- function(value, values) {
    selected <- match.arg(toupper(value), toupper(values))
    values[match(selected, toupper(values))]
  }
  stock_calendar <- spec$template %in% c("rsa2c", "rsa4", "rsa5c")
  flag <- function(x) {
    if (!identical(x, FALSE) && !identical(x, TRUE)) stop("Expected TRUE or FALSE.", call. = FALSE)
    x
  }
  whole <- function(x, from, to) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x != floor(x) || x < from || x > to)
      stop("Expected a whole number between ", from, " and ", to, ".", call. = FALSE)
    as.integer(x)
  }
  if ("arima.coef" %in% names(changes) || "arima.coef.type" %in% names(changes)) {
    orders <- ctrl$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    count <- sum(orders[c("p", "q", "bp", "bq")])
    values <- changes[["arima.coef"]] %||% ctrl$fixed_coefficients
    state <- toupper(changes[["arima.coef.type"]] %||% "Undefined")
    state[is.na(state)] <- "UNDEFINED"
    if (!is.character(state) || !length(state) %in% c(1L, count) ||
        !all(state %in% c("UNDEFINED", "INITIAL", "FIXED")))
      stop("Use Fixed, Initial or Undefined for each coefficient.", call. = FALSE)
    if (any(state == "FIXED")) {
      if (!is.numeric(values) || length(values) != count || !is.null(dim(values)) ||
          any(!is.finite(values[rep_len(state, count) == "FIXED"])))
        stop("Supply ARIMA coefficients in phi, theta, bphi, btheta order.", call. = FALSE)
      values[rep_len(state, count) != "FIXED"] <- NA_real_
      ctrl$orders <- orders
      ctrl$fixed_coefficients <- as.numeric(values)
    } else ctrl$fixed_coefficients <- NULL
  }
  if (!any(c("arima.coef", "arima.coef.type") %in% names(changes)) &&
      any(c("arima", "arima.p", "arima.q", "arima.bp", "arima.bq") %in% names(changes)))
    ctrl$fixed_coefficients <- NULL
  automatic <- paste0("automdl.", c("cancel", "ub1", "ub2", "reducecv", "ljungboxlimit",
    "balanced", "mixed", "checkmu", "tsig", "acceptdefault", "ubfinal"))
  for (key in intersect(automatic, names(changes))) {
    field <- sub("^automdl[.]", "", key)
    value <- changes[[key]]
    if (field %in% c("balanced", "mixed", "checkmu", "acceptdefault")) flag(value)
    else if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
             value <= 0 || (field %in% c("cancel", "reducecv", "ljungboxlimit") && value >= 1))
      stop("Invalid ", key, ".", call. = FALSE)
    ctrl$automodel[[field]] <- value
  }
  td <- c("td.option", "td.leapyear", "td.autoadjust", "td.test", "td.stocktd",
          "td.automatic", "td.pftd")
  if ("td.automatic" %in% names(changes)) {
    selection <- choice(changes$td.automatic, c("Unused", "Aic", "Bic", "WaldTest"))
    ctrl$calendar_test <- if (selection != "Unused") selection
  }
  # pftd is a TRAMO setting. The X13 setter leaves ptest1 and ptest2 unchanged.
  if ("td.pftd" %in% names(changes) && (!is.numeric(changes$td.pftd) ||
      length(changes$td.pftd) != 1L || !is.finite(changes$td.pftd) ||
      changes$td.pftd < 0 || changes$td.pftd > 1)) stop("Invalid td.pftd.", call. = FALSE)
  if (any(td %in% names(changes))) {
    groups <- c(WorkingDays = 0L, TD2c = 1L, TD3 = 3L, TD3c = 4L, TD4 = 5L, TradingDays = 8L)
    enabled <- isTRUE(ctrl$retain_trading_days) || (ctrl$trading_days %||% stock_calendar)
    if ("td.option" %in% names(changes)) {
      option <- choice(changes$td.option, c("None", names(groups)))
      enabled <- option != "None"
      if (enabled) ctrl$td_clustering <- groups[[option]]
    }
    if ("td.stocktd" %in% names(changes)) {
      ctrl$stock_day <- whole(changes$td.stocktd, 1, 31)
      enabled <- TRUE
    } else if ("td.option" %in% names(changes)) ctrl$stock_day <- NULL
    test <- if (isTRUE(ctrl$retain_trading_days)) FALSE else ctrl$trading_days %||% stock_calendar
    if ("td.test" %in% names(changes)) test <- choice(changes$td.test, c("None", "Remove", "Add")) != "None"
    ctrl$trading_days <- enabled && test
    ctrl$retain_trading_days <- enabled && !test
    ctrl$td_leap_year <- ctrl$td_leap_year %||% stock_calendar
    ctrl$td_auto_adjust <- ctrl$td_auto_adjust %||% stock_calendar
    if ("td.leapyear" %in% names(changes)) {
      lp <- choice(changes$td.leapyear, c("None", "LeapYear", "LengthOfPeriod"))
      ctrl$td_leap_year <- lp != "None"
      ctrl$td_length_of_period <- lp == "LengthOfPeriod"
    }
    if ("td.autoadjust" %in% names(changes)) ctrl$td_auto_adjust <- flag(changes$td.autoadjust)
    if (!is.null(ctrl$stock_day)) ctrl$td_leap_year <- ctrl$td_auto_adjust <- FALSE
  }
  if ("transform.outliers" %in% names(changes)) ctrl$robust_transform <- flag(changes$transform.outliers)
  if ("transform.adjust" %in% names(changes)) {
    lp <- c("None", "LeapYear", "LengthOfPeriod")
    ctrl$period_adjustment <- match(choice(changes$transform.adjust, lp), lp) - 1L
  }
  if ("easter.julian" %in% names(changes)) ctrl$julian_easter <- flag(changes$easter.julian)
  easter <- c("easter.enabled", "easter.duration", "easter.test")
  if (any(easter %in% names(changes))) {
    active <- (ctrl[["easter"]] %||% stock_calendar) || isTRUE(ctrl$easter_duration > 0)
    if ("easter.enabled" %in% names(changes)) active <- flag(changes$easter.enabled)
    test <- if (isTRUE(ctrl$easter_duration > 0)) "None" else if (stock_calendar) "Add" else "None"
    if (!is.null(ctrl$easter_test_duration)) test <- "Remove"
    if ("easter.test" %in% names(changes)) test <- choice(changes$easter.test, c("None", "Add", "Remove"))
    duration <- changes$easter.duration %||% ctrl$easter_duration %||% 8L
    if (!length(changes$easter.duration) && duration == 0L) duration <- 8L
    duration <- whole(duration, 1, 28)
    ctrl$easter <- active && test != "None"
    ctrl$easter_duration <- if (active && test != "Add") duration else 0L
    ctrl$easter_test_duration <- if (active && test == "Remove") duration
  }
  coefficient_fields <- c("td.coef", "td.leapyear.coef", "easter.coef")
  for (key in intersect(coefficient_fields, names(changes))) {
    value <- changes[[key]]
    state <- toupper(changes[[paste0(key, ".type")]] %||% "Fixed")
    state[is.na(state)] <- "FIXED"
    size <- if (key == "td.coef") c(1L, 2L, 3L, 6L) else 1L
    n <- max(length(value), length(state))
    if (!n %in% size || !is.numeric(value) || !is.null(dim(value)) ||
        !length(value) %in% c(1L, n) || !length(state) %in% c(1L, n) ||
        !all(state %in% c("FIXED", "ESTIMATED", "UNDEFINED")))
      stop("Invalid ", key, " values or coefficient types.", call. = FALSE)
    value <- rep_len(value, n)
    fixed <- rep_len(state, n) == "FIXED"
    if (any(!is.finite(value[fixed]))) stop("Supply finite fixed coefficients for ", key, ".", call. = FALSE)
    value[!fixed] <- NA_real_
    ctrl[[switch(key, td.coef = "fixed_td", td.leapyear.coef = "fixed_lp", easter.coef = "fixed_easter")]] <-
      if (any(fixed)) as.numeric(value)
  }
  if ("x11.seasonal.filter" %in% names(changes)) {
    v <- tolower(changes$x11.seasonal.filter)
    if (!length(v) %in% c(1L, spec$frequency) ||
        !all(v %in% c("msr", "x11default", "stable", "s3x1", "s3x3", "s3x5", "s3x9", "s3x15")))
      stop("Supply one X-11 seasonal filter or one per period.", call. = FALSE)
    ctrl$seasonal <- rep_len(v, spec$frequency)
  }
  if ("x11.henderson.filter" %in% names(changes)) {
    n <- whole(changes$x11.henderson.filter, 0, 101)
    if (n != 0 && (n < 3 || n %% 2 == 0)) stop("Expected an odd Henderson filter length.", call. = FALSE)
    ctrl$trend_length <- n
  }
  if ("x11.mode" %in% names(changes)) {
    modes <- c(Undefined = "undefined", Additive = "additive", Multiplicative = "multiplicative",
               LogAdditive = "log_additive", PseudoAdditive = "pseudo_additive")
    ctrl$mode <- modes[[match.arg(changes$x11.mode, names(modes))]]
  }
  if ("x11.lsigma" %in% names(changes)) ctrl$lower_sigma <- changes$x11.lsigma
  if ("x11.usigma" %in% names(changes)) ctrl$upper_sigma <- changes$x11.usigma
  if ("x11.seasonal.comp" %in% names(changes))
    ctrl$seasonal_component <- flag(changes$x11.seasonal.comp)
  if ("x11.exclude.forecast" %in% names(changes))
    ctrl$exclude_forecasts <- flag(changes$x11.exclude.forecast)
  if ("x11.bias" %in% names(changes))
    ctrl$bias <- match.arg(tolower(changes$x11.bias), c("ratio", "smooth", "legacy"))
  if ("x11.calendar.sigma" %in% names(changes)) {
    ctrl$calendar_sigma <- match.arg(tolower(changes$x11.calendar.sigma),
                                    c("none", "all", "signif", "select"))
    if (ctrl$calendar_sigma != "select") ctrl$sigma_groups <- NULL
  }
  if ("x11.sigma.vector" %in% names(changes)) {
    groups <- changes$x11.sigma.vector
    if (!is.numeric(groups) || !is.null(dim(groups)) || length(groups) != spec$frequency ||
        !all(groups %in% 1:2))
      stop("Expected group 1 or 2 for each calendar period in x11.sigma.vector.", call. = FALSE)
    ctrl$calendar_sigma <- "select"
    ctrl$sigma_groups <- as.integer(groups)
  }
  if (identical(ctrl$calendar_sigma, "select") && is.null(ctrl$sigma_groups))
    stop("x11.calendar.sigma = 'Select' requires x11.sigma.vector.", call. = FALSE)
  lo <- ctrl$lower_sigma %||% 1.5
  hi <- ctrl$upper_sigma %||% 2.5
  if (!is.numeric(lo) || !is.numeric(hi) || length(lo) != 1L || length(hi) != 1L ||
      !is.finite(lo) || !is.finite(hi) || lo <= 0.5 || hi <= lo)
    stop("Expected increasing X-11 sigma limits above 0.5.", call. = FALSE)
  used <- c(coefficient_fields, paste0(coefficient_fields, ".type"), automatic, td, easter, "easter.julian", "transform.adjust", "arima.coef", "arima.coef.type",
            "transform.outliers", "x11.seasonal.filter", "x11.henderson.filter", "x11.mode", "x11.lsigma", "x11.usigma",
            "x11.seasonal.comp", "x11.exclude.forecast", "x11.calendar.sigma", "x11.sigma.vector", "x11.bias")
  list(ctrl = ctrl, used = used)
}

native_horizon_names <- function(method, changes) {
  block <- if (method == "x13") "x11." else "seats."
  aliases <- stats::setNames(c("forecast", "backcast"), paste0(block, c("fcasts", "bcasts")))
  for (key in intersect(names(aliases), names(changes))) {
    if (aliases[[key]] %in% names(changes)) stop("Duplicate horizon for ", key, ".", call. = FALSE)
    names(changes)[names(changes) == key] <- aliases[[key]]
  }
  changes
}


# X13SpecDecoder configures the differencing and ARMA modules separately.
# JD3 stores the unit-root limits as reciprocals of the module thresholds.
native_x13_auto_options <- function(args, options) {
  for (field in names(options)) {
    value <- options[[field]]
    if (field %in% c("ub1", "ub2")) args$automodel[[field]] <- 1 / value
    if (field %in% c("cancel", "balanced", "mixed")) args$automodel[[field]] <- value
    if (field == "reducecv") args$ami$reduce_va <- value
    if (field == "ljungboxlimit") args$ami$ljung_box_limit <- value
    # In 3.9.0 the other setters are serialized but the kernel decoder
    # retains its defaults for the mean test, airline acceptance and cascade.
  }
  args
}
