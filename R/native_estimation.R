# Keep dates in saved specifications. Convert to one-based positions only
# when the estimation sample is known (including after a time-series update).
native_outlier_types <- function(spec) {
  spec$control$outlier_types %||% if (spec$template == "rsa0") character() else c("AO", "LS", "TC")
}

native_period_span <- function(changes, current, block) {
  span <- current %||% list(type = "ALL", n0 = 0L, n1 = 0L)
  type <- paste0(block, if (block == "setout") ".span.type" else ".type")
  if (type %in% names(changes))
    span$type <- toupper(match.arg(changes[[type]],
      c("All", "From", "To", "Between", "First", "Last", "Excluding")))
  for (key in c("d0", "d1", "n0", "n1")) {
    name <- paste0(block, ".", key)
    if (!name %in% names(changes)) next
    v <- changes[[name]]
    if (startsWith(key, "d")) {
      v <- as.character(outlier_date(v))
    } else if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v != trunc(v) || abs(v) > .Machine$integer.max)
      stop(name, " must be a whole number.", call. = FALSE)
    span[[key]] <- v
  }
  if ((span$type %in% c("FROM", "BETWEEN") && is.null(span$d0)) ||
      (span$type %in% c("TO", "BETWEEN") && is.null(span$d1)) ||
      (span$type == "BETWEEN" && span$d0 >= span$d1))
    stop("Supply the required dates in increasing order for the ", block, " span.", call. = FALSE)
  span
}

native_manual_outliers <- function(current, changes, frequency, allowed) {
  dates <- function(v) {
    value <- as.Date(vapply(seq_along(v), function(i) as.numeric(outlier_date(v[i])), numeric(1)),
                     origin = "1970-01-01")
    outlier_period_dates(outlier_period_index(value, frequency), frequency)
  }
  if (length(current) && any(startsWith(names(changes), "remout."))) {
    remove <- rep(TRUE, nrow(current))
    if (length(changes$remout.type)) remove <- remove & current$type %in% changes$remout.type
    if (length(changes$remout.date)) remove <- remove & current$date %in% dates(changes$remout.date)
    if (length(changes$remout.name)) remove <- remove & current$name %in% changes$remout.name
    current <- current[!remove, , drop = FALSE]
  }
  if ("outliers" %in% names(changes) && !is.null(changes$outliers)) {
    if (any(startsWith(names(changes), "addout."))) stop("Use either outliers or addout.", call. = FALSE)
    x <- changes$outliers
    if (!is.character(x) || anyNA(x) || !all(grepl("^[A-Z]{2}[0-9]{4}[.][0-9]{1,2}$", x)))
      stop("Use outlier labels such as AO2009.2.", call. = FALSE)
    period <- as.integer(sub("^.*[.]", "", x))
    if (any(period < 1L | period > frequency)) stop("Invalid outlier period.", call. = FALSE)
    changes$addout.type <- substr(x, 1, 2)
    changes$addout.date <- outlier_period_dates(as.integer(substr(x, 3, 6)) * frequency + period - 1L, frequency)
  }
  if (any(startsWith(names(changes), "addout."))) {
    type <- changes$addout.type
    date <- dates(changes$addout.date)
    if (!is.character(type) || !length(type) || !all(type %in% allowed) ||
        !length(date) || !length(type) %in% c(1L, length(date)))
      stop("Supply matching outlier types and dates.", call. = FALSE)
    name <- changes$addout.name %||% sprintf("%s (%s)", type, date)
    if (!is.character(name) || anyNA(name) || !length(name) %in% c(1L, length(date)))
      stop("Supply one name per outlier.", call. = FALSE)
    coefficient <- changes[["addout.coef"]] %||% 0
    if (!is.numeric(coefficient) || any(!is.finite(coefficient)) ||
        !length(coefficient) %in% c(1L, length(date)))
      stop("Supply one finite coefficient per outlier, using zero for estimation.", call. = FALSE)
    added <- data.frame(type = type, date = date, name = name)
    if (any(coefficient != 0) || !is.null(current$coefficient)) {
      if (length(current) && is.null(current$coefficient)) current$coefficient <- numeric(nrow(current))
      added$coefficient <- coefficient
    }
    current <- rbind(current, added)
    current <- current[!duplicated(current[c("type", "date")]), , drop = FALSE]
  }
  if (length(current) && nrow(current) > 0) {
    rownames(current) <- NULL
    current
  }
}

native_estimation_update <- function(spec, changes) {
  # JD3 setters use scalar NA to leave optional arguments unchanged.
  optional <- intersect(names(changes), c("transform.adjust", "transform.fun",
    "td.option", "td.leapyear", "td.test", "easter.test", "easter.enabled",
    "arima.p", "arima.d", "arima.q", "arima.bp", "arima.bd", "arima.bq"))
  for (key in optional) {
    value <- changes[[key]]
    if (is.atomic(value) && length(value) == 1L && is.na(value) && !is.nan(value))
      changes[[key]] <- NULL
  }
  changes <- native_horizon_names(spec$method, changes)
  update <- native_benchmark_update(spec, changes)
  spec <- update$spec
  changes <- update$changes
  ctrl <- spec$control %||% list()
  keys <- paste0("arima.", c("p", "d", "q", "bp", "bd", "bq"))
  flag <- function(v, name) {
    if (!identical(v, FALSE) && !identical(v, TRUE)) stop(name, " must be TRUE or FALSE.", call. = FALSE)
    v
  }
  for (block in c("basic", "estimate")) {
    fields <- intersect(paste0(block, ".", c("type", "n0", "n1", "d0", "d1")), names(changes))
    if (length(fields)) {
      ctrl[[block]] <- native_period_span(changes, ctrl[[block]], block)
      changes[fields] <- NULL
    }
  }
  for (key in intersect(c("basic.preliminary.check", "basic.preprocessing", "estimate.exact.ml"), names(changes))) {
    ctrl[[key]] <- flag(changes[[key]], key)
    changes[[key]] <- NULL
  }
  specified <- intersect(keys, names(changes))
  if ("arima" %in% names(changes) && length(specified))
    stop("Supply either arima or the individual orders, not both.", call. = FALSE)
  if (!is.null(changes[["arima"]])) ctrl$orders <- parse_arima_orders(changes[["arima"]])
  if (length(specified)) {
    orders <- ctrl$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    for (key in specified) {
      n <- changes[[key]]
      if (!is.numeric(n) || length(n) != 1L || !is.finite(n)) stop("Invalid ", key, ".", call. = FALSE)
      orders[[sub("^arima[.]", "", key)]] <- n
    }
    ctrl$orders <- parse_arima_orders(orders)
  }
  if ("automdl.enabled" %in% names(changes)) {
    if (flag(changes$automdl.enabled, "automdl.enabled")) {
      if ("arima" %in% names(changes))
        warning("automdl.enabled = TRUE overrides the specified ARIMA orders.", call. = FALSE)
      if (spec$template %in% c("rsa0", "rsa1", "rsa2", "rsa2c")) {
        # Use the automatic variant with the same calendar. Retain the
        # source template's transformation, outlier and forecast settings.
        if (spec$template == "rsa0") {
          ctrl$transform <- ctrl$transform %||% "none"
          ctrl$outlier_types <- ctrl$outlier_types %||% character()
        }
        next_template <- if (spec$template %in% c("rsa2", "rsa2c")) "rsa4" else "rsa3"
        automatic <- backend_native_default_spec(spec$method, next_template, spec$frequency)
        for (field in c("forecast", "backcast")) automatic[[field]] <- spec[[field]]
        for (key in c("default_forecast_window", "benchmarking"))
          attr(automatic, key) <- attr(spec, key, exact = TRUE)
        spec <- automatic
      }
      ctrl$orders <- ctrl$fixed_coefficients <- ctrl$fixed_parameters <- ctrl$initial_parameters <- NULL
    } else ctrl$orders <- ctrl$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
  }
  if (any(c("arima.mean", "arima.mean.type") %in% names(changes))) {
    # set_arima() creates a mean for any supplied starting value. FALSE
    # and zero both start estimation at zero unless the coefficient is fixed.
    value <- changes[["arima.mean"]]
    state <- match.arg(toupper(changes[["arima.mean.type"]] %||% "UNDEFINED"),
                       c("UNDEFINED", "INITIAL", "FIXED"))
    if (!is.null(value) && (!(is.numeric(value) || is.logical(value)) || length(value) != 1L ||
        !is.finite(value))) stop("arima.mean must be a finite number or logical value.", call. = FALSE)
    if (state == "FIXED" && is.null(value))
      stop("A fixed mean requires arima.mean.", call. = FALSE)
    ctrl$mean <- !is.null(value) && state != "FIXED"
    ctrl$fixed_mean <- if (state == "FIXED") as.numeric(value)
  } else if (length(specified) || "arima" %in% names(changes)) {
    ctrl$mean <- ctrl$fixed_mean <- NULL
  }
  if ("transform.fun" %in% names(changes))
    ctrl$transform <- match.arg(tolower(changes$transform.fun), c("auto", "log", "none"))
  types <- c("AO", "LS", "TC", "SO")
  if ("setout.outliers.type" %in% names(changes)) {
    value <- changes$setout.outliers.type
    if (is.character(value)) value <- toupper(value)
    if (!is.character(value) || !all(value %in% types)) stop("Invalid outlier types.", call. = FALSE)
    ctrl$outlier_types <- intersect(types, value)
  }
  spans <- paste0("setout.", c("span.type", "d0", "d1", "n0", "n1"))
  if (any(spans %in% names(changes))) ctrl$span <- native_period_span(changes, ctrl$span, "setout")
  manual <- c("outliers", "addout.coef", "addout.type", "addout.date", "addout.name", "remout.type", "remout.date", "remout.name")
  if (any(manual %in% names(changes))) ctrl[["outliers"]] <- native_manual_outliers(ctrl[["outliers"]], changes,
                                                                              spec$frequency, types)
  scalars <- c(setout.critical.value = "critical_value", setout.tc.rate = "tcrate")
  if (spec$method == "x13") {
    # JD3 serializes both legacy outlier fields. Its X13SpecDecoder uses
    # the module defaults for them and reads only types, span, critical
    # values, TC rate and iteration limit.
    if ("setout.method" %in% names(changes)) {
      ctrl$outlier_method <- match.arg(toupper(changes$setout.method), c("ADDONE", "ADDALL"))
      changes$setout.method <- NULL
    }
    if ("setout.lsrun" %in% names(changes)) {
      runs <- changes$setout.lsrun
      if (!is.numeric(runs) || length(runs) != 1L || !is.finite(runs) || runs < 0 ||
          runs != trunc(runs) || runs > .Machine$integer.max) stop("Invalid setout.lsrun.", call. = FALSE)
      ctrl$lsrun <- as.integer(runs)
      changes$setout.lsrun <- NULL
    }
    scalars <- c(scalars, transform.aicdiff = "aicc", estimate.tol = "precision", setout.maxiter = "max_round")
    extra <- native_x13_controls(ctrl, spec, changes)
  } else extra <- native_tramo_controls(ctrl, spec, changes)
  ctrl <- extra$ctrl
  for (key in intersect(names(scalars), names(changes))) {
    v <- changes[[key]]
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) ||
        (key == "setout.critical.value" && v < 0) || (key == "setout.tc.rate" && (v <= 0 || v >= 1)) ||
        (key == "estimate.tol" && v <= 0) || (key == "setout.maxiter" && (v < 1 || v != trunc(v))))
      stop("Invalid ", key, ".", call. = FALSE)
    ctrl[[scalars[[key]]]] <- v
  }
  used <- c(keys, "arima", "arima.mean", "arima.mean.type", "automdl.enabled", "transform.fun",
            "setout.outliers.type", spans, manual, names(scalars), extra$used)
  spec$control <- if (length(ctrl)) ctrl
  list(spec = spec, changes = changes[setdiff(names(changes), used)])
}

# JD3 removes leading and trailing missing observations before applying a
# basic span. Keep gaps inside the observed range for model-based estimation
# and leave the R6 object's original series untouched.
trim_unobserved_ends <- function(ts) {
  if (!length(ts) || !anyNA(ts[c(1L, length(ts))])) return(ts)
  observed <- which(!is.na(ts))
  if (!length(observed)) stop("The time series contains no observations.", call. = FALSE)
  limits <- as.numeric(stats::time(ts))[range(observed)]
  stats::window(ts, start = limits[1L], end = limits[2L])
}

# "basic" changes the domain of the result. "estimate" restricts likelihood
# estimation only. Keep both in calendar coordinates across revisions.
native_sample <- function(ts, spec) {
  ts <- trim_unobserved_ends(ts)
  basic <- spec$control[["basic"]]
  if (is.null(basic) || basic$type == "ALL") return(ts)
  periods <- outlier_estimation_periods(ts, list(basic = list(span = basic)))
  if (!length(periods)) stop("The basic span contains no observations.", call. = FALSE)
  f <- stats::frequency(ts)
  stats::window(ts, start = min(periods) / f, end = max(periods) / f)
}

native_fit_control <- function(spec, ts) {
  ctrl <- spec$control
  if (is.null(ctrl)) return(NULL)
  allowed <- c("basic", "estimate", "basic.preprocessing", "basic.preliminary.check", "estimate.exact.ml",
               "orders", "transform", "mean", "fixed_mean", "outlier_types", "outliers", "span", "critical_value", "tcrate",
               if (spec$method == "x13") c("aicc", "precision", "max_round", "outlier_method", "lsrun", "easter", "easter_duration",
                 "easter_test_duration", "trading_days", "retain_trading_days", "td_clustering", "td_leap_year",
                 "calendar_test", "td_auto_adjust", "td_length_of_period", "period_adjustment", "julian_easter", "seasonal", "mode", "trend_length", "lower_sigma", "upper_sigma",
                 "robust_transform", "seasonal_component", "exclude_forecasts", "calendar_sigma", "sigma_groups", "bias",
                 "fixed_td", "fixed_lp", "fixed_easter", "fixed_coefficients", "stock_day", "automodel") else native_tramo_keys())
  if (!is.list(ctrl) || is.null(names(ctrl)) || anyDuplicated(names(ctrl)) ||
      length(setdiff(names(ctrl), allowed))) stop("Invalid native estimation controls.", call. = FALSE)
  if (spec$method == "x13") ctrl[c("automodel", "outlier_method", "lsrun")] <- NULL
  if (!is.null(ctrl$orders) && any(parse_arima_orders(ctrl$orders) > 16))
    stop("ARIMA orders cannot exceed 16.", call. = FALSE)
  if (length(ctrl$fixed_coefficients) &&
      length(ctrl$fixed_coefficients) != sum(ctrl$orders[c("p", "q", "bp", "bq")]))
    stop("Fixed coefficient count does not match the ARIMA orders.", call. = FALSE)
  periods <- round(as.numeric(stats::time(ts)) * spec$frequency)
  if (spec$method == "x13" && identical(ctrl[["basic.preprocessing"]], FALSE))
    return(c(list(preprocessing = FALSE), ctrl[intersect(names(ctrl),
      c("seasonal", "mode", "trend_length", "lower_sigma", "upper_sigma", "seasonal_component",
        "exclude_forecasts", "calendar_sigma", "sigma_groups", "bias"))]))
  estimate <- ctrl[["estimate"]]
  # Outer padding was removed before basic selection. If a selected
  # boundary falls inside a gap, retain its date and estimate its value.
  if (length(ctrl[["basic"]]) && ctrl[["basic"]]$type != "ALL" &&
      anyNA(ts[c(1L, length(ts))])) ctrl$allow_endpoint_gaps <- TRUE
  # The JD3 TRAMO decoder uses the outlier module's own ML flag. The
  # estimate.exact.ml switch is serialized independently of that choice.
  ctrl[c("basic", "estimate", "estimate.exact.ml", "basic.preliminary.check", "basic.preprocessing")] <- NULL
  if (length(estimate) && estimate$type != "ALL") {
    selected <- outlier_estimation_periods(ts, list(estimate = list(span = estimate)))
    if (!length(selected)) stop("The estimation span contains no observations.", call. = FALSE)
    if (anyNA(ts) && !all(periods[is.na(ts)] %in% selected))
      stop("The estimation span must include all missing observations.", call. = FALSE)
    if (length(selected) != length(periods)) ctrl$estimation <- range(match(selected, periods))
  }
  if (length(ctrl$span)) {
    allowed <- outlier_estimation_periods(ts, list(estimate = list(span = ctrl$span)))
    ctrl$detection <- if (length(allowed)) range(match(allowed, periods)) else integer()
    ctrl$span <- NULL
  }
  if (length(ctrl[["outliers"]])) {
    position <- match(outlier_period_index(ctrl[["outliers"]]$date, spec$frequency), periods)
    if (anyNA(position)) stop("Specified outliers must lie within the observed series.", call. = FALSE)
    terms <- data.frame(type = ctrl[["outliers"]]$type, position = position)
    terms$coefficient <- ctrl[["outliers"]]$coefficient
    ctrl[["outliers"]] <- terms
  }
  if (length(ctrl)) ctrl
}
