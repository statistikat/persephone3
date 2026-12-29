#' Rebuild a saved seasonal adjustment for the native backend
#'
#' Convert a saved Persephone series, batch or hierarchy without loading
#' Java. The source object and its results stay unchanged. The new object
#' uses the saved input series and specification. With `run = TRUE`, the
#' native engine estimates the models again. Classic hierarchies retain
#' the direct or indirect choice recorded at each level.
#'
#' @param x A Persephone object, its single-series `$specification` snapshot,
#'   or a JDemetra+ 3 X-13 or TRAMO-SEATS specification.
#' @param run Run the adjustment after conversion. Use `FALSE` to inspect
#'   or update the converted models first.
#' @param ts Input series for a detached specification. A saved Persephone
#'   object already contains its input.
#' @param context Saved modelling context for a detached specification with
#'   external variables or a named calendar.
#' @details
#' The conversion checks the saved settings against the JDemetra+ templates.
#' It carries over fixed ARIMA orders, transformation, supported outlier and
#' estimation settings, horizons, regression variables and Cholette
#' benchmarking settings. Unsupported
#' settings stop conversion and identify the affected field or component.
#' Fixed ARIMA orders still allow re-estimation of coefficients.
#'
#' Saved ramps and intervention sequences retain their dates and fixed
#' coefficients. The rjd3toolkit 3.9.0 specification writer omits intervention
#' decay settings. Conversion warns if they are nonzero and uses zero decay
#' to reproduce that fit. To apply decay, set \code{interventions} explicitly
#' on the native object.
#'
#' A named calendar retained in the context can generate future regressors.
#' Older objects that retain only dated columns keep their original span.
#' To add future dates to these, supply extended regressors with
#' `$updateParams(td = ...)` before running the new object.
#'
#' @return A new native Persephone object of the corresponding type.
#' @examples
#' model <- perX13(AirPassengers, template = "rsa3", backend = "native")
#' rebuilt <- asNative(model$specification, ts = AirPassengers, run = FALSE)
#' rebuilt$backend
#' @export
asNative <- function(x, run = TRUE, ts = NULL, context = NULL) {
  if (!is.logical(run) || length(run) != 1L || is.na(run))
    stop("run must be TRUE or FALSE.", call. = FALSE)
  if (inherits(x, "persephone")) {
    if (!is.null(ts) || !is.null(context))
      stop("Use ts and context only with a detached specification.", call. = FALSE)
    result <- native_rebuild_node(x)
  } else {
    if (!stats::is.ts(ts) || NCOL(ts) != 1L)
      stop("A detached specification requires a single input series in ts.", call. = FALSE)
    template <- NULL
    if (inherits(x, "persephone_spec")) {
      if (!identical(x$schema_version, 1L) || x$frequency != stats::frequency(ts))
        stop("Invalid specification version or frequency for this series.", call. = FALSE)
      template <- x$template
      method <- x$method
      x <- x$parameters
    } else if (inherits(x, "JD3_X13_SPEC")) method <- "x13"
    else if (inherits(x, "JD3_TRAMOSEATS_SPEC")) method <- "tramoseats"
    else stop("Supply a Persephone object or a saved single-series specification.", call. = FALSE)
    result <- native_rebuild_single(ts, method, template, x, context)
  }
  if (run) result$run()
  result
}

# Use saved state, without executing methods from the original R6 version.
# The oldest objects predate the backend and template active bindings.
native_rebuild_node <- function(x) {
  state <- x$.__enclos_env__$private
  method <- state$method %||% x$method
  template <- state$template_internal %||% state$template
  requested <- attr(state$userdefined, "requested", exact = TRUE) %||%
    setdiff(state$userdefined, userdefined_default)
  if (inherits(x, "persephoneSingle"))
    return(native_rebuild_single(state$ts_internal, method, template,
                                 state$params_internal, state$context_internal, requested))
  if (!inherits(x, c("multipleTimeSeries", "hierarchicalTimeSeries")))
    stop("Unsupported saved Persephone object.", call. = FALSE)
  children <- x$components
  for (id in names(children)) {
    children[[id]] <- tryCatch(native_rebuild_node(children[[id]]), error = function(e)
      stop("Cannot convert component '", id, "'. ", conditionMessage(e), call. = FALSE))
  }
  if (!inherits(x, "hierarchicalTimeSeries"))
    return(perBatch(list = children, method = method, template = template %||% "rsa3",
                    backend = "native"))
  adjustment <- state$adjustment %||% "both"
  if (!is.null(x$groups))
    return(perHts(list = children, method = method, template = template %||% "rsa3",
                  groups = x$groups, weights = state$group_weights %||% x$weights,
                  cl_weights = x$cl_weights, ref_year = x$ref_year, adjustment = adjustment,
                  iterate = FALSE, backend = "native"))
  direct <- native_rebuild_single(state$ts_internal, method, template,
                                  state$params_internal, state$context_internal, requested)
  out <- perHts(list = children, method = method, template = direct$params$template,
                spec = direct$params, context = direct$context, userdefined = requested,
                aggregate_name = state$aggregate_label, weights = x$weights,
                adjustment = adjustment, iterate = FALSE, backend = "native")
  if (!isTRUE(all.equal(out$ts, state$ts_internal)))
    stop("The saved aggregate no longer matches its input series and weights.", call. = FALSE)
  # In "both" mode the choice is independent of the fitting mode. Older
  # objects without a recorded choice keep the constructor's default.
  if (identical(adjustment, "both") && !is.null(x$indirect))
    out$indirect <- x$indirect
  out
}

native_rebuild_single <- function(ts, method, template, spec, context, requested = NULL) {
  method <- backend_method(method)
  constructor <- if (method == "x13") perX13 else perTramo
  if (inherits(spec, "persephone_native_spec"))
    return(constructor(ts, template = spec$template, spec = spec, context = context,
                       backend = "native", userdefined = requested))
  if (is.null(spec) && !is.null(template) && is.null(context))
    return(constructor(ts, template = template, backend = "native", userdefined = requested))
  block <- if (method == "x13") "regarima" else "tramo"
  if (!is.list(spec) || !block %in% names(spec))
    stop("The saved specification does not match ", method, ".", call. = FALSE)
  # Remove JD3 dispatch classes before inspecting a saved R list.
  plain <- function(x) if (is.list(x) && is.null(dim(x))) lapply(unclass(x), plain) else x
  spec <- plain(spec)
  core <- spec[[block]]
  template <- native_jd_template(core, method, template)
  ref <- native_jd_reference(method, template)
  base <- ref[[block]]
  options <- list()
  check <- spec
  if (!identical(spec$benchmarking, ref$benchmarking) && length(spec$benchmarking)) {
    b <- spec$benchmarking
    if (!is.list(b) || !setequal(names(b), names(ref$benchmarking)))
      native_jd_unsupported("benchmarking")
    options <- list(benchmarking.enabled = b$enabled, benchmarking.forecast = b$forecast,
                    benchmarking.target = sub("^TARGET_", "", b$target),
                    benchmarking.bias = sub("^BIAS_", "", b$bias),
                    benchmarking.lambda = b$lambda, benchmarking.rho = b$rho)
    check$benchmarking <- ref$benchmarking
  }
  decomp <- if (method == "x13") "x11" else "seats"
  for (key in c("nfcasts", "nbcasts")) {
    value <- spec[[decomp]][[key]]
    if (!is.null(value) && value != ref[[decomp]][[key]]) {
      options[[if (key == "nfcasts") "forecast" else "backcast"]] <- value
      check[[decomp]][[key]] <- ref[[decomp]][[key]]
    }
  }
  for (part in c("basic", "estimate")) {
    span <- core[[part]]$span
    if (identical(span, base[[part]]$span)) next
    type <- c("All", "From", "To", "Between", "First", "Last", "Excluding")
    options[[paste0(part, ".type")]] <- type[match(span$type, toupper(type))]
    for (field in c("d0", "d1", "n0", "n1"))
      options[[paste0(part, ".", field)]] <- span[[field]]
    core[[part]]$span <- base[[part]]$span
  }
  if (!identical(core$basic$preliminaryCheck, base$basic$preliminaryCheck)) {
    options$basic.preliminary.check <- core$basic$preliminaryCheck
    core$basic$preliminaryCheck <- base$basic$preliminaryCheck
  }
  if (method == "x13" && !identical(core$basic$preprocessing, base$basic$preprocessing)) {
    options$basic.preprocessing <- core$basic$preprocessing
    core$basic$preprocessing <- base$basic$preprocessing
  }
  if (method == "tramoseats" && !identical(core$estimate$ml, base$estimate$ml)) {
    options$estimate.exact.ml <- core$estimate$ml
    core$estimate$ml <- base$estimate$ml
  }
  if (!identical(core$transform$fn, base$transform$fn)) {
    options$transform.fun <- switch(core$transform$fn, LEVEL = "none", LOG = "log",
                                    AUTO = "auto", native_jd_unsupported("transform.fn"))
    core$transform$fn <- base$transform$fn
  }
  if (method == "x13") {
    if (!identical(core$transform$adjust, base$transform$adjust)) {
      options$transform.adjust <- switch(core$transform$adjust, NONE = "None",
        LEAPYEAR = "LeapYear", LENGTHOFPERIOD = "LengthOfPeriod",
        native_jd_unsupported("transform.adjust"))
      core$transform$adjust <- base$transform$adjust
    }
    automodel <- c(cancel = "cancel", ub1 = "ub1", ub2 = "ub2", mixed = "mixed", balanced = "balanced",
      predcv = "reducecv", ljungbox = "ljungboxlimit", ubfinal = "ubfinal", tsig = "tsig",
      acceptdef = "acceptdefault", checkmu = "checkmu")
    for (field in names(automodel)) {
      value <- core$automodel[[field]]
      if (is.null(value) || identical(value, base$automodel[[field]])) next
      options[[paste0("automdl.", automodel[[field]])]] <- value
      core$automodel[[field]] <- base$automodel[[field]]
    }
    if (core$transform$aicdiff != base$transform$aicdiff)
      options$transform.aicdiff <- core$transform$aicdiff
    if (!identical(core$transform$outliers, base$transform$outliers)) {
      options$transform.outliers <- core$transform$outliers
      core$transform$outliers <- base$transform$outliers
    }
    if (core$estimate$tol != base$estimate$tol) options$estimate.tol <- core$estimate$tol
    core$transform$aicdiff <- base$transform$aicdiff
    core$estimate$tol <- base$estimate$tol
    fields <- c(henderson = "x11.henderson.filter", lsig = "x11.lsigma", usig = "x11.usigma",
                sfilters = "x11.seasonal.filter", mode = "x11.mode", seasonal = "x11.seasonal.comp",
                excludefcasts = "x11.exclude.forecast", sigma = "x11.calendar.sigma",
                vsigmas = "x11.sigma.vector", bias = "x11.bias")
    for (key in names(fields)) {
      value <- spec$x11[[key]]
      if (identical(value, ref$x11[[key]])) next
      options[[fields[[key]]]] <- switch(key,
        sfilters = sub("^FILTER_", "", value),
        mode = switch(value, ADDITIVE = "Additive", MULTIPLICATIVE = "Multiplicative",
                      PSEUDOADDITIVE = "PseudoAdditive", LOGADDITIVE = "LogAdditive",
                      native_jd_unsupported("x11.mode")),
        value)
      check$x11[[key]] <- ref$x11[[key]]
    }
  } else {
    fields <- c(xl = "seats.ma.boundary", rmod = "seats.trend.boundary",
                sbound = "seats.seas.boundary", sboundatpi = "seats.seas.boundary.unique",
                epsphi = "seats.seas.tolerance", bias = "seats.bias",
                approximation = "seats.approximation", algorithm = "seats.algorithm")
    for (key in names(fields)) {
      value <- spec$seats[[key]]
      if (identical(value, ref$seats[[key]])) next
      options[[fields[[key]]]] <- switch(key,
        approximation = switch(value, APP_NONE = "None", APP_LEGACY = "Legacy", APP_NOISY = "Noisy",
                               native_jd_unsupported("seats.approximation")),
        algorithm = switch(value, ALG_BURMAN = "Burman", ALG_KALMANSMOOTHER = "KalmanSmoother",
                           native_jd_unsupported("seats.algorithm")),
        value)
      check$seats[[key]] <- ref$seats[[key]]
    }
    if (!identical(core$transform$adjust, base$transform$adjust)) {
      options$transform.adjust <- switch(core$transform$adjust, NONE = "None",
        LEAPYEAR = "LeapYear", LENGTHOFPERIOD = "LengthOfPeriod",
        native_jd_unsupported("transform.adjust"))
      core$transform$adjust <- base$transform$adjust
    }
    # set_transform() can write this X-13-only value into an R TRAMO
    # snapshot. The TRAMO decoder uses fct, irrespective of aicdiff.
    core$transform$aicdiff <- NULL
    blocks <- list(estimate = c(tol = "estimate.tol", ubp = "estimate.unit.root.limit"),
      transform = c(fct = "transform.fct", outliers = "transform.outliers"),
      automodel = c(acceptdef = "automdl.acceptdefault", amicompare = "automdl.amicompare", cancel = "automdl.cancel",
                    ub1 = "automdl.ub1", ub2 = "automdl.ub2", pc = "automdl.reducecv",
                    pcr = "automdl.ljungboxlimit", tsig = "automdl.tsig"))
    for (part in names(blocks)) {
      for (key in names(blocks[[part]])) {
        value <- core[[part]][[key]]
        if (identical(value, base[[part]][[key]])) next
        options[[blocks[[part]][[key]]]] <- value
        core[[part]][[key]] <- base[[part]][[key]]
      }
    }
  }
  calendar <- native_jd_calendar_options(core$regression, base$regression, method)
  core$regression <- calendar$regression
  options <- c(options, calendar$options)
  if (!identical(core$arima, base$arima) ||
      !identical(core$automodel$enabled, base$automodel$enabled)) {
    if (!identical(core$automodel$enabled, FALSE)) native_jd_unsupported("automodel.enabled")
    a <- core$arima
    # JD3 setters remove a zero-order polynomial rather than storing NULL.
    if (length(setdiff(names(a), names(base$arima))) ||
        !all(c("period", "d", "bd") %in% names(a)) || !a$period %in% c(0, stats::frequency(ts)))
      native_jd_unsupported("arima")
    polynomials <- list(a$phi, a$theta, a$bphi, a$btheta)
    count <- vapply(polynomials, function(m) {
      if (is.null(m)) return(0L)
      if (!is.matrix(m) || nrow(m) != 2L) native_jd_unsupported("arima coefficients")
      ncol(m)
    }, integer(1))
    options$arima <- c(count[1], a$d, count[2], count[3], a$bd, count[4])
    if (sum(count)) {
      coefficients <- do.call(cbind, polynomials)
      type <- unlist(coefficients[2, ], use.names = FALSE)
      value <- unlist(coefficients[1, ], use.names = FALSE)
      fixed <- type == "FIXED"
      # The JD3 processors estimate all free coefficients, including
      # nonzero Initial values, from the model's own starting point.
      if (!all(type %in% c("UNDEFINED", "ESTIMATED", "INITIAL", "FIXED")) ||
          !all(is.finite(value))) native_jd_unsupported("arima coefficients")
      if (any(fixed)) {
        options$arima.coef <- value
        options$arima.coef.type <- ifelse(fixed, "Fixed", ifelse(type == "INITIAL", "Initial", "Undefined"))
      }
    }
    core$arima <- base$arima
    core$automodel$enabled <- base$automodel$enabled
  }
  mean <- core$regression$mean
  if (!identical(mean, base$regression$mean) || (!is.null(mean) && !is.null(options[["arima"]]))) {
    if (!is.null(mean) && (!setequal(names(mean), c("value", "type")) ||
        !mean$type %in% c("UNDEFINED", "INITIAL", "FIXED"))) native_jd_unsupported("regression.mean")
    if (!is.null(mean)) {
      options$arima.mean <- mean$value
      if (mean$type == "FIXED") options$arima.mean.type <- "Fixed"
    } else if (is.null(options[["arima"]])) options$arima <- c(0, 1, 1, 0, 1, 1)
    core$regression["mean"] <- base$regression["mean"]
  }
  options <- c(options, native_jd_outliers(core, base, method))
  core$outlier <- base$outlier
  core$regression["outliers"] <- list(NULL)
  regressors <- native_jd_regressors(core$regression, base$regression, context, ts, method)
  options <- c(options, regressors$options, native_jd_events(core$regression))
  core$regression$td <- regressors$td
  core$regression[c("users", "ramps", "interventions")] <- list(NULL)
  check[[block]] <- core
  # Only fields explicitly translated above may differ from the template.
  extra <- native_jd_diff(check, ref)
  if (length(extra)) native_jd_unsupported(extra)
  constructor(ts, template = template, backend = "native", speclist = options,
              context = regressors$context, userdefined = requested)
}

native_jd_unsupported <- function(fields) {
  stop("Unsupported saved JDemetra+ settings in ", paste(fields, collapse = ", "), ".",
       call. = FALSE)
}

native_jd_diff <- function(x, y, path = "") {
  if (identical(x, y)) return(character())
  if (is.list(x) && is.list(y) && !is.null(names(x)) && !is.null(names(y))) {
    return(unlist(lapply(union(names(x), names(y)), function(key) {
      where <- if (!nzchar(path)) key else paste(path, key, sep = ".")
      if (!key %in% names(y)) return(where)
      native_jd_diff(x[[key]], y[[key]], where)
    }), use.names = FALSE))
  }
  if (!isTRUE(all.equal(x, y, tolerance = 1e-14))) path else character()
}

native_jd_coefficients <- function(m, field) {
  if (is.null(m)) return(invisible(NULL))
  if (!is.matrix(m) || nrow(m) != 2L || !all(unlist(m[2, ]) %in% c("UNDEFINED", "ESTIMATED")) ||
      !all(unlist(m[1, ]) == 0)) native_jd_unsupported(paste0(field, " coefficients"))
}

# The JD3 setters use zero for a free regression coefficient. A fixed
# nonzero coefficient is serialized as a parameter record in the snapshot.
native_jd_fixed <- function(x) {
  if (is.null(x$coef)) return(0)
  coef <- x$coef
  if (!identical(coef$type, "FIXED") || !is.numeric(coef$value) ||
      length(coef$value) != 1L || !is.finite(coef$value) || coef$value == 0)
    native_jd_unsupported(paste("coefficient for", x$name))
  coef$value
}

native_jd_calendar_options <- function(reg, ref, method) {
  opts <- list()
  td <- reg$td
  if (!length(td$users) && !nzchar(td$holidays) && length(native_jd_diff(td, ref$td))) {
    opts$td.option <- switch(td$td, TD_NONE = "None", TD2 = "WorkingDays", TD2C = "TD2c",
      TD3 = "TD3", TD3C = "TD3c", TD4 = "TD4", TD7 = "TradingDays",
      native_jd_unsupported("regression.td.td"))
    opts$td.leapyear <- switch(td$lp, NONE = "None", LEAPYEAR = "LeapYear",
      LENGTHOFPERIOD = "LengthOfPeriod",
      native_jd_unsupported("regression.td.lp"))
    opts$td.test <- switch(td$test, TEST_NO = , NO = "None", ADD = "Add", REMOVE = "Remove",
      TEST_JOINT_F = "Joint_F", TEST_SEPARATE_T = "Separate_T",
      native_jd_unsupported("regression.td.test"))
    keys <- c("td", "lp", "test")
    if (isTRUE(td$w > 0L)) {
      opts$td.stocktd <- td$w
      keys <- c(keys, "w")
    }
    if (method == "x13" && td$auto != ref$td$auto) {
      opts$td.automatic <- switch(td$auto, AUTO_NO = "Unused", AUTO_AIC = "Aic",
        AUTO_BIC = "Bic", AUTO_WALD = "WaldTest", native_jd_unsupported("regression.td.auto"))
      keys <- c(keys, "auto")
    }
    opts$td.autoadjust <- td$autoadjust
    keys <- c(keys, "autoadjust")
    if (method == "tramoseats") {
      opts$td.automatic <- switch(td$auto, AUTO_FTEST = "FTest", AUTO_NO = "Unused",
        AUTO_AIC = "Aic", AUTO_BIC = "Bic",
        native_jd_unsupported("regression.td.auto"))
      opts$td.pftd <- td$ptest
      keys <- c(keys, "auto", "ptest")
    }
    if (length(td$tdcoefficients)) {
      opts$td.coef <- as.numeric(td$tdcoefficients[1L, ])
      opts$td.coef.type <- as.character(td$tdcoefficients[2L, ])
      keys <- c(keys, "tdcoefficients")
    }
    if (length(td$lpcoefficient)) {
      opts$td.leapyear.coef <- td$lpcoefficient$value
      opts$td.leapyear.coef.type <- td$lpcoefficient$type
      keys <- c(keys, "lpcoefficient")
    }
    reg$td[keys] <- ref$td[keys]
  }
  ea <- reg$easter
  if (length(native_jd_diff(ea, ref$easter))) {
    opts$easter.duration <- ea$duration
    keys <- c("type", "duration", "test")
    if (method == "x13") {
      opts$easter.julian <- ea$type == "JULIAN"
      opts$easter.enabled <- switch(ea$type, JULIAN = , STANDARD = TRUE, UNUSED = FALSE,
                                   native_jd_unsupported("regression.easter.type"))
      opts$easter.test <- switch(ea$test, ADD = "Add", REMOVE = "Remove",
        NO = "None", native_jd_unsupported("regression.easter.test"))
    } else {
      opts$easter.type <- switch(ea$type, STANDARD = "Standard", UNUSED = "Unused",
        INCLUDEEASTER = "IncludeEaster", INCLUDEEASTERMONDAY = "IncludeEasterMonday",
        native_jd_unsupported("regression.easter.type"))
      opts$easter.test <- if (ea$test) "Add" else "None"
      opts$easter.julian <- ea$julian
      keys <- c(keys, "julian")
    }
    if (length(ea$coefficient)) {
      opts$easter.coef <- ea$coefficient$value
      opts$easter.coef.type <- ea$coefficient$type
      keys <- c(keys, "coefficient")
    }
    reg$easter[keys] <- ref$easter[keys]
  }
  list(regression = reg, options = opts)
}

native_jd_outliers <- function(core, base, method) {
  x <- core$outlier
  default <- base$outlier
  opts <- list()
  if (!identical(x$span, default$span)) {
    if (!setequal(names(x$span), names(default$span))) native_jd_unsupported("outlier.span")
    opts$setout.span.type <- switch(x$span$type, ALL = "All", FROM = "From", TO = "To",
      BETWEEN = "Between", FIRST = "First", LAST = "Last", EXCLUDING = "Excluding",
      native_jd_unsupported("outlier.span.type"))
    for (name in c("d0", "d1", "n0", "n1"))
      opts[[paste0("setout.", name)]] <- x$span[[name]]
    x$span <- default$span
  }
  if (method == "x13") {
    if (!identical(x$outliers, default$outliers)) {
      if (!all(vapply(x$outliers, function(item)
        setequal(names(item), c("type", "va")) && item$va == x$defva, logical(1))))
        native_jd_unsupported("outlier.outliers")
      opts$setout.outliers.type <- vapply(x$outliers, function(item) item$type, "")
      x$outliers <- default$outliers
    }
    keys <- c(defva = "setout.critical.value", monthlytcrate = "setout.tc.rate",
              maxiter = "setout.maxiter", method = "setout.method", lsrun = "setout.lsrun")
  } else {
    types <- c("ao", "ls", "tc", "so")
    if (!identical(x[c("enabled", types)], default[c("enabled", types)])) {
      opts$setout.outliers.type <- if (isTRUE(x$enabled)) toupper(types[unlist(x[types])]) else character()
      x[c("enabled", types)] <- default[c("enabled", types)]
    }
    keys <- c(va = "setout.critical.value", tcrate = "setout.tc.rate", ml = "setout.eml.est")
  }
  for (key in names(keys)) {
    if (x[[key]] != default[[key]]) opts[[keys[[key]]]] <- x[[key]]
    x[[key]] <- default[[key]]
  }
  extra <- native_jd_diff(x, default, "outlier")
  if (length(extra)) native_jd_unsupported(extra)
  manual <- core$regression$outliers
  if (length(manual)) {
    if (!all(vapply(manual, function(o) setequal(names(o), c("name", "pos", "code", "coef")),
                    logical(1)))) native_jd_unsupported("regression.outliers")
    opts$addout.date <- vapply(manual, function(o) as.character(o$pos), "")
    opts$addout.type <- vapply(manual, function(o) o$code, "")
    opts$addout.name <- vapply(manual, function(o) o$name, "")
    coefficients <- vapply(manual, native_jd_fixed, numeric(1), USE.NAMES = FALSE)
    if (any(coefficients != 0)) opts$addout.coef <- coefficients
  }
  opts
}

native_jd_events <- function(reg) {
  options <- list()
  if (length(reg$ramps)) {
    ramps <- reg$ramps
    for (r in ramps) {
      if (!is.list(r) || !setequal(names(r), c("name", "start", "end", "coef")) ||
          length(r$start) != 1L || length(r$end) != 1L)
        native_jd_unsupported("regression.ramps")
    }
    options$addramp.start <- vapply(ramps, function(r) native_event_date(r$start), "", USE.NAMES = FALSE)
    options$addramp.end <- vapply(ramps, function(r) native_event_date(r$end), "", USE.NAMES = FALSE)
    options$addramp.name <- vapply(ramps, function(r) native_event_name(r$name), "", USE.NAMES = FALSE)
    options$addramp.coef <- vapply(ramps, native_jd_fixed, numeric(1), USE.NAMES = FALSE)
  }
  if (length(reg$interventions)) {
    options$interventions <- lapply(reg$interventions, function(iv) {
      if (!is.list(iv)) native_jd_unsupported("regression.interventions")
      iv$coef <- native_jd_fixed(iv)
      # rjd3toolkit 3.9.0 writes sequences, coefficient and metadata to
      # the intervention message. Both decay fields retain their zero defaults.
      if (native_event_number(iv$delta %||% 0, "delta") != 0 ||
          native_event_number(iv$seasonaldelta %||% 0, "seasonaldelta") != 0) {
        warning("Reproducing the rjd3toolkit 3.9 fit of intervention '", iv$name,
                "' using zero decay. Supply interventions explicitly to apply decay.", call. = FALSE)
        iv$delta <- iv$seasonaldelta <- 0
      }
      iv
    })
  }
  options
}

# Keep the dated columns, including any forecast rows. Resolve variables by
# their stored IDs rather than by their display names or position in the list.
native_jd_regressors <- function(reg, ref, ctx, ts, method) {
  td <- reg$td
  options <- list()
  context <- structure(list(td = list(), user = list()), class = "persephone_native_regressors")
  variable <- function(id) native_context_variable(ctx, id)
  if (length(reg$users)) {
    for (v in reg$users) {
      if (!setequal(names(v), c("id", "name", "lag", "coef", "regeffect")) ||
          v$lag < 0 || v$lag != trunc(v$lag) ||
          v$name %in% names(context$user)) native_jd_unsupported("regression.users")
      values <- variable(v$id)
      context$user[[v$name]] <- if (v$lag) stats::lag(values, -v$lag) else values
    }
    coefficients <- vapply(reg$users, native_jd_fixed, numeric(1), USE.NAMES = FALSE)
    effects <- vapply(reg$users, function(v) v$regeffect, "", USE.NAMES = FALSE)
    if (any(coefficients != 0)) options$user.coef <- coefficients
    if (any(effects != "Undefined")) options$user.regeffect <- effects
  }
  if (length(td$users) || nzchar(td$holidays)) {
    native_jd_coefficients(td$tdcoefficients, "regression.td")
    context$test <- switch(td$test, TEST_NO = , NO = "None", ADD = "Add", REMOVE = "Remove",
      TEST_JOINT_F = "Joint_F", TEST_SEPARATE_T = "Separate_T",
      native_jd_unsupported("regression.td.test"))
    check_td_test(context$test, method)
    if (length(td$users)) {
      if (nzchar(td$holidays) || td$td != "TD_NONE") native_jd_unsupported("regression.td")
      labels <- sub("^[^.]+[.]", "", td$users)
      if (anyDuplicated(labels)) native_jd_unsupported("duplicated regression.td.users")
      context$td <- stats::setNames(lapply(td$users, variable), labels)
    } else {
      cal <- native_jd_calendar(td$holidays, ctx$calendars)
      groups <- switch(td$td, TD7 = c(1:6, 0), TD2 = c(1, 1, 1, 1, 1, 0, 0),
        TD2C = c(1, 1, 1, 1, 1, 1, 0), TD3 = c(1, 1, 1, 1, 1, 2, 0),
        TD3C = c(1, 1, 1, 1, 2, 2, 0), TD4 = c(1, 1, 1, 1, 2, 3, 0),
        native_jd_unsupported("regression.td.td"))
      design <- td_context(ts, calendar = cal, groups = groups, method = method, test = context$test)
      context$calendar_design <- attr(design, "calendar_design")
      context$td <- stats::setNames(lapply(seq_len(NCOL(design$td)), function(i) design$td[, i]),
                                   colnames(design$td))
    }
    fields <- c("td", "users", "test", "tdcoefficients", "holidays")
    td[fields] <- ref$td[fields]
  }
  if (!length(context$td) && !length(context$user)) context <- NULL
  list(td = td, context = context, options = options)
}

native_jd_calendar <- function(cal, definitions, path = character()) {
  if (is.character(cal)) {
    if (cal %in% path) stop("Circular saved calendar definition '", cal, "'.", call. = FALSE)
    if (is.null(definitions[[cal]])) stop("Missing saved calendar '", cal, "'.", call. = FALSE)
    path <- c(path, cal)
    cal <- definitions[[cal]]
  }
  if (inherits(cal, "JD3_CHAINEDCALENDAR")) {
    cal$calendar1 <- native_jd_calendar(cal$calendar1, definitions, path)
    cal$calendar2 <- native_jd_calendar(cal$calendar2, definitions, path)
  } else if (inherits(cal, "JD3_WEIGHTEDCALENDAR")) {
    cal$calendars <- lapply(cal$calendars, native_jd_calendar, definitions, path)
  }
  cal
}

# Older objects can lack a template name. Recover the template family from
# the saved modules, then check every setting against its known JD3 defaults.
native_jd_template <- function(core, method, hint) {
  td <- core$regression$td
  auto <- isTRUE(core$automodel$enabled)
  family <- if (method == "x13") c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c") else
    c("rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull")
  external <- length(td$users) || nzchar(td$holidays)
  if (length(hint) == 1L && hint %in% family) {
    base <- native_jd_reference(method, hint)[[1L]]
    if ((!auto || base$automodel$enabled) && td$auto == base$regression$td$auto &&
        (core$regression$easter$type == base$regression$easter$type ||
         (td$lp == base$regression$td$lp && (external || td$td == base$regression$td$td))))
      return(hint)
  }
  if (td$auto == "AUTO_FTEST" && method == "tramoseats") return("rsafull")
  if (td$td == "TD7" && !external) return(if (method == "x13") "rsa5c" else "rsa5")
  if (td$lp == "LEAPYEAR") return(if (auto) "rsa4" else family[3L])
  if (auto) return("rsa3")
  detect <- if (method == "x13") length(core$outlier$outliers) > 0 else isTRUE(core$outlier$enabled)
  if (detect) "rsa1" else "rsa0"
}

# Plain R values from the JDemetra+ 3.9 specification snapshots. Keeping
# these defaults explicit makes new or modified fields fail closed instead
# of silently resetting them when the Java packages are absent.
native_jd_reference <- function(method, template) {
  x13 <- method == "x13"
  full <- template == "rsafull"
  calendar <- template %in% c("rsa2", "rsa2c", "rsa4", "rsa5", "rsa5c", "rsafull")
  grouped <- template %in% c("rsa5c", "rsa5", "rsafull")
  automatic <- template %in% c("rsa3", "rsa4", "rsa5", "rsa5c", "rsafull")
  detect <- template != "rsa0"
  span <- list(type = "ALL", d0 = NULL, d1 = NULL, n0 = 0L, n1 = 0L)
  basic <- list(span = span, preliminaryCheck = TRUE, frequency = 0L)
  transform <- list(fn = if (detect) "AUTO" else "LEVEL", adjust = "NONE", outliers = FALSE)
  coefficient <- matrix(list(0, "UNDEFINED"), nrow = 2L, dimnames = list(c("value", "type"), NULL))
  arima <- list(period = 0L, d = 1L, bd = 1L, phi = NULL, theta = coefficient,
                bphi = NULL, btheta = coefficient)
  td <- list(td = if (grouped) "TD7" else if (calendar) "TD2" else "TD_NONE",
             lp = if (calendar) "LEAPYEAR" else "NONE", holidays = "", users = character(),
             w = 0L, auto = if (full) "AUTO_FTEST" else "AUTO_NO", autoadjust = x13 && calendar,
             tdcoefficients = NULL, lpcoefficient = NULL)
  easter <- list(type = if (full) "INCLUDEEASTER" else if (calendar) "STANDARD" else "UNUSED",
                 duration = if (x13) 8L else 6L, coefficient = NULL)
  estimate <- list(span = span, tol = 1e-7)
  if (x13) {
    basic$preprocessing <- TRUE
    transform$aicdiff <- -2
    outlier <- list(outliers = if (detect) lapply(c("AO", "LS", "TC"), function(type)
      list(type = type, va = 0)) else list(), span = span, defva = 0, method = "ADDONE",
      monthlytcrate = 0.7, maxiter = 30L, lsrun = 0L)
    model <- list(enabled = automatic, ljungbox = 0.95, tsig = 1, predcv = 0.14286,
      ubfinal = 1.05, ub1 = 1 / 0.97, ub2 = 1 / 0.88, cancel = 0.1, fct = 1 / 0.9875,
      acceptdef = FALSE, mixed = TRUE, balanced = FALSE)
    td$test <- if (calendar) "REMOVE" else "NO"
    td$ptest1 <- td$ptest2 <- 0
    easter$test <- if (calendar) "ADD" else "NO"
    decomposition <- list(mode = "UNKNOWN", seasonal = TRUE, henderson = 0L, sfilters = "FILTER_MSR",
      lsig = 1.5, usig = 2.5, nfcasts = -1L, nbcasts = 0L, sigma = "NONE", vsigmas = integer(),
      excludefcasts = FALSE, bias = "RATIO")
  } else {
    transform$fct <- 0.95
    outlier <- list(enabled = detect, span = span, ao = detect, ls = detect, tc = detect,
                    so = FALSE, va = 0, tcrate = 0.7, ml = FALSE)
    model <- list(enabled = automatic, acceptdef = FALSE, cancel = 0.05, ub1 = 0.97, ub2 = 0.91,
                  pcr = 0.95, pc = 0.12, tsig = 1, amicompare = FALSE)
    td$test <- if (calendar && !full) "TEST_SEPARATE_T" else "TEST_NO"
    td$ptest <- if (full) 0.01 else 0
    easter$julian <- FALSE
    easter$test <- calendar
    estimate$ml <- TRUE
    estimate$ubp <- 0.96
    decomposition <- list(xl = 0.95, approximation = "APP_LEGACY", epsphi = 2, rmod = 0.5,
      sbound = 0.8, sboundatpi = 0.8, bias = TRUE, nfcasts = -2L, nbcasts = 0L, algorithm = "ALG_BURMAN")
  }
  regression <- list(mean = if (!x13 && !(calendar && automatic)) list(value = 0, type = "UNDEFINED"),
                     check_mean = FALSE, td = td, easter = easter, outliers = NULL, users = NULL,
                     interventions = NULL, ramps = NULL)
  core <- list(basic = basic, transform = transform, outlier = outlier, arima = arima,
               automodel = model, regression = regression, estimate = estimate)
  benchmarking <- list(enabled = FALSE, target = "TARGET_CALENDARADJUSTED", lambda = 1, rho = 1,
                       bias = "BIAS_NONE", forecast = FALSE)
  if (x13) list(regarima = core, x11 = decomposition, benchmarking = benchmarking)
  else list(tramo = core, seats = decomposition, benchmarking = benchmarking)
}
