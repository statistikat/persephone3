# Public TRAMO/SEATS setters use the same argument names as rjd3. Keep
# overrides sparse so each untouched field inherits its template default.
native_tramo_keys <- function() {
  c("calendar", "seats", "fixed_parameters", "initial_parameters", "precision", "unit_root_limit", "fct",
    "ml_outliers", "robust_transform", "ami_compare", "accept_airline", "pcr", "tsig", "reduce_va", "cancel", "ub1", "ub2")
}

native_tramo_controls <- function(ctrl, spec, changes) {
  choice <- function(value, values) {
    selected <- match.arg(toupper(value), toupper(values))
    values[match(selected, toupper(values))]
  }
  flag <- function(value, key) {
    if (!identical(value, FALSE) && !identical(value, TRUE))
      stop(key, " must be TRUE or FALSE.", call. = FALSE)
    value
  }
  number <- function(key, lo, hi) {
    x <- changes[[key]]
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < lo || x > hi)
      stop("Invalid ", key, ".", call. = FALSE)
    x
  }
  arima <- c("arima.coef", "arima.coef.type")
  if (any(arima %in% names(changes))) {
    orders <- ctrl$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    count <- sum(orders[c("p", "q", "bp", "bq")])
    state <- toupper(changes[["arima.coef.type"]] %||% "Undefined")
    if (!length(state) %in% c(1L, count) || !all(state %in% c("UNDEFINED", "FIXED", "INITIAL")))
      stop("Specify Fixed, Initial or Undefined for each ARIMA coefficient.", call. = FALSE)
    values <- changes[["arima.coef"]]
    ctrl$initial_parameters <- NULL
    if (any(state == "FIXED")) {
      fixed <- rep_len(state, count) == "FIXED"
      if (!is.numeric(values) || !is.null(dim(values)) || length(values) != count ||
          any(!is.finite(values[fixed])))
        stop("Supply ARIMA coefficients in phi, theta, bphi, btheta order.", call. = FALSE)
      initial <- rep_len(state, count) == "INITIAL"
      if (any(initial)) {
        if (any(!is.finite(values[initial]))) stop("Use finite starting coefficients.", call. = FALSE)
        seed <- rep(c(-0.1, -0.2, -0.1, -0.2), orders[c("p", "q", "bp", "bq")])
        seed[initial] <- values[initial]
        ctrl$initial_parameters <- seed
      }
      values[!fixed] <- NA_real_
      ctrl$orders <- orders
      ctrl$fixed_parameters <- as.numeric(values)
    } else ctrl$fixed_parameters <- NULL
  } else if (any(c("arima", "arima.p", "arima.q", "arima.bp", "arima.bq",
                   "automdl.enabled") %in% names(changes))) ctrl$fixed_parameters <- ctrl$initial_parameters <- NULL

  td <- c("td.option", "td.leapyear", "td.test", "td.automatic", "td.pftd", "td.autoadjust",
          "transform.adjust", "td.stocktd", "td.coef", "td.coef.type",
          "td.leapyear.coef", "td.leapyear.coef.type")
  easter <- c("easter.enabled", "easter.type", "easter.duration", "easter.julian", "easter.test",
              "easter.coef", "easter.coef.type")
  if (any(c(td, easter) %in% names(changes))) {
    cal <- ctrl$calendar %||% list()
    if ("td.option" %in% names(changes))
      cal$td <- choice(changes$td.option, c("None", "WorkingDays", "TradingDays", "TD2c", "TD3", "TD3c", "TD4"))
    if ("td.leapyear" %in% names(changes)) {
      lp <- choice(changes$td.leapyear, c("None", "LeapYear", "LengthOfPeriod"))
      # The TRAMO setter reserves LengthOfPeriod for transform.adjust.
      if (lp != "LengthOfPeriod") cal$lp <- lp
    }
    if ("td.autoadjust" %in% names(changes))
      cal$auto_adjust <- flag(changes$td.autoadjust, "td.autoadjust")
    if ("transform.adjust" %in% names(changes))
      cal$adjust <- choice(changes$transform.adjust, c("None", "LeapYear", "LengthOfPeriod"))
    if ("td.test" %in% names(changes))
      cal$test <- choice(changes$td.test, c("None", "Joint_F", "Separate_T"))
    if ("td.automatic" %in% names(changes)) {
      selection <- choice(changes$td.automatic, c("Unused", "FTest", "Aic", "Bic"))
      cal$automatic <- selection != "Unused"
      cal$criterion <- if (cal$automatic) selection
    }
    if ("td.stocktd" %in% names(changes)) {
      day <- number("td.stocktd", 1, 31)
      if (day != trunc(day)) stop("Stock day must be an integer.", call. = FALSE)
      cal$stock_day <- as.integer(day)
    }
    if ("td.pftd" %in% names(changes)) cal$ptest <- number("td.pftd", 0, 1)
    if ("easter.enabled" %in% names(changes))
      cal$easter <- if (flag(changes$easter.enabled, "easter.enabled")) "Standard" else "Unused"
    if ("easter.type" %in% names(changes))
      cal$easter <- choice(changes$easter.type, c("Unused", "Standard", "IncludeEaster", "IncludeEasterMonday"))
    if ("easter.duration" %in% names(changes)) {
      days <- number("easter.duration", 1, 25)
      if (days != trunc(days)) stop("Easter duration must be a whole number.", call. = FALSE)
      cal$duration <- as.integer(days)
    }
    if ("easter.julian" %in% names(changes)) cal$julian <- flag(changes$easter.julian, "easter.julian")
    if ("easter.test" %in% names(changes))
      cal$easter_test <- if (is.logical(changes$easter.test)) flag(changes$easter.test, "easter.test") else
        choice(changes$easter.test, c("Add", "Remove", "None")) != "None"
    for (name in c("td", "td.leapyear", "easter")) {
      key <- paste0(name, ".coef")
      if (!key %in% names(changes)) next
      value <- changes[[key]]
      state <- toupper(changes[[paste0(key, ".type")]] %||% "Fixed")
      state[is.na(state)] <- "FIXED"
      size <- if (name == "td") c(1L, 2L, 3L, 6L) else 1L
      n <- max(length(value), length(state))
      if (!n %in% size || !is.numeric(value) || !is.null(dim(value)) ||
          !length(value) %in% c(1L, n) || !length(state) %in% c(1L, n) ||
          !all(state %in% c("FIXED", "ESTIMATED")))
        stop("Invalid ", key, " values or coefficient types.", call. = FALSE)
      value <- rep_len(value, n)
      fixed <- rep_len(state, n) == "FIXED"
      if (any(!is.finite(value[fixed]))) stop("Supply finite fixed coefficients for ", key, ".", call. = FALSE)
      value[!fixed] <- NA_real_
      cal[[switch(name, td = "fixed_td", td.leapyear = "fixed_lp", easter = "fixed_easter")]] <-
        if (any(fixed)) as.numeric(value)
    }
    ctrl$calendar <- cal
  }
  seats <- c("seats.ma.boundary", "seats.trend.boundary", "seats.seas.boundary",
             "seats.seas.boundary.unique", "seats.seas.tolerance", "seats.bias",
             "seats.approximation", "seats.algorithm")
  for (key in intersect(seats, names(changes))) {
    option <- gsub(".", "_", sub("^seats[.]", "", key), fixed = TRUE)
    ctrl$seats[[option]] <- switch(option,
      algorithm = choice(changes[[key]], c("Burman", "KalmanSmoother")),
      approximation = choice(changes[[key]], c("Legacy", "None", "Noisy")),
      bias = flag(changes[[key]], key),
      seas_tolerance = number(key, 0, 10),
      number(key, 0, 1))
  }
  scalars <- c(estimate.tol = "precision", estimate.unit.root.limit = "unit_root_limit",
               transform.fct = "fct", transform.outliers = "robust_transform",
               setout.eml.est = "ml_outliers", automdl.acceptdefault = "accept_airline", automdl.amicompare = "ami_compare",
               automdl.cancel = "cancel", automdl.ub1 = "ub1", automdl.ub2 = "ub2",
               automdl.reducecv = "reduce_va", automdl.ljungboxlimit = "pcr", automdl.tsig = "tsig")
  for (key in intersect(names(scalars), names(changes))) {
    option <- scalars[[key]]
    ctrl[[option]] <- switch(option,
      ml_outliers = , robust_transform = , ami_compare = , accept_airline = flag(changes[[key]], key),
      precision = number(key, .Machine$double.xmin, 1),
      fct = , tsig = number(key, 0, Inf),
      number(key, 0, 1))
  }
  # The shared rjd3 setters also accept these X-13 fields. They have no
  # corresponding TRAMO setting in the JD3 model.
  other <- c("transform.aicdiff", "automdl.ubfinal", "automdl.checkmu", "automdl.mixed",
             "automdl.balanced", "setout.maxiter", "setout.lsrun", "setout.method")
  list(ctrl = ctrl, used = c(arima, td, easter, seats, names(scalars), other))
}
