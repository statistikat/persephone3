# The native and reference constructors accept the same dated regression inputs.
# Keep the entire supplied span in the context for forecast restoration.
prepare_external_regressors <- function(ts, method, backend, td, user, context, changes) {
  td_obj <- resolve_td_input(ts, td, method)
  users <- if (!is.null(user)) user_context(ts, user)
  test <- changes[["td.test"]] %||% td_obj$speclist$td.test
  if (!is.null(test)) check_td_test(test, method)
  if (backend == "rjd3") {
    check_user_td_combination(method, td, user)
    context <- context_add(context, td_obj$context$variables)
    context <- context_add(context, users$variables)
    return(list(context = context, changes = utils::modifyList(td_obj$speclist %||% list(), changes),
                vars = users$vars))
  }
  if (is.null(td) && is.null(user) && is.null(changes[["arima"]]) && !inherits(context, "persephone_native_regressors"))
    return(list(context = context, changes = changes))
  if (is.null(context))
    context <- structure(list(td = list(), user = list()), class = "persephone_native_regressors")
  if (!inherits(context, "persephone_native_regressors") &&
      is.list(context) && all(c("calendars", "variables") %in% names(context))) {
    context <- structure(c(context, list(td = list(), user = list())), class = "persephone_native_regressors")
  }
  if (!inherits(context, "persephone_native_regressors"))
    stop("Supply native regression variables through td or user.", call. = FALSE)
  if (!is.null(td_obj)) {
    context$calendar_design <- attr(td_obj, "calendar_design", exact = TRUE)
    td_matrix <- td_obj$td
    check_regressor_span(ts, td_matrix, "'td'", "extend the trading-day regressors")
    context$td <- setNames(lapply(seq_len(NCOL(td_matrix)), function(i) td_matrix[, i]),
                           colnames(td_matrix))
  }
  if (!is.null(users)) {
    for (v in users$vars) context$user[[v$label]] <- users$variables[[v$name]][, 1L]
  }
  if (anyDuplicated(c(names(context$td), names(context$user))))
    stop("Trading-day and user regressor names must be distinct.", call. = FALSE)
  if (!is.null(test)) context$test <- test
  if (!is.null(changes$td.option) && !identical(changes$td.option, "UserDefined"))
    stop("External trading days require td.option = 'UserDefined'.", call. = FALSE)
  changes[["td.test"]] <- changes[["td.option"]] <- NULL
  keys <- paste0("arima.", c("p", "d", "q", "bp", "bd", "bq"))
  if ("arima" %in% names(changes) && any(keys %in% names(changes)))
    stop("Supply either arima or the individual orders, not both.", call. = FALSE)
  if (!is.null(changes[["arima"]])) context$control$orders <- parse_arima_orders(changes[["arima"]])
  if (any(keys %in% names(changes))) {
    orders <- context$control$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    specified <- intersect(keys, names(changes))
    orders[sub("^arima[.]", "", specified)] <- unlist(changes[specified])
    context$control$orders <- parse_arima_orders(orders)
  }
  if ("automdl.enabled" %in% names(changes)) {
    if (isTRUE(changes$automdl.enabled)) context$control$orders <- NULL
    else if (identical(changes$automdl.enabled, FALSE))
      context$control$orders <- context$control$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    else stop("automdl.enabled must be TRUE or FALSE.", call. = FALSE)
  }
  if ("transform.fun" %in% names(changes))
    context$control$transform <- match.arg(tolower(changes$transform.fun), c("auto", "log", "none"))
  if (!is.null(changes$easter.enabled)) {
    if (!is.logical(changes$easter.enabled) || length(changes$easter.enabled) != 1L || is.na(changes$easter.enabled))
      stop("easter.enabled must be TRUE or FALSE.", call. = FALSE)
    context$control$easter <- changes$easter.enabled
    changes[["easter.enabled"]] <- NULL
  }
  changes <- changes[setdiff(names(changes), c(keys, "arima", "automdl.enabled", "transform.fun"))]
  rkalos::prepare_inputs(ts, regressors = c(context$td, context$user))
  list(context = context, changes = changes)
}

# Estimate the design on the transformation and SARIMA covariance selected by Kalos.
native_external_gls <- function(ts, columns, model) {
  coef <- model$coefficients
  d <- model$d %||% model$orders[["d"]]
  bd <- model$bd %||% model$orders[["bd"]]
  f <- frequency(ts)
  design <- rkalos::prepare_inputs(ts, regressors = columns)$regressors
  x <- design
  if (isTRUE(model$mean %||% model$mean_correction)) {
    drift <- rep(1, length(ts) - d - bd * f)
    for (i in seq_len(d)) drift <- stats::diffinv(drift)
    for (i in seq_len(bd)) drift <- stats::diffinv(drift, lag = f)
    x <- cbind(x, drift)
  }
  outliers <- model$variables %||% model$outliers
  for (i in seq_along(outliers$position)) {
    lag <- seq_along(ts) - outliers$position[i]
    column <- if (length(outliers$columns)) outliers$columns[[i]] else
      switch(outliers$type[i], AO = as.numeric(lag == 0), LS = as.numeric(lag >= 0),
             TC = ifelse(lag >= 0, 0.7 ^ pmax(lag, 0), 0))
    if (length(column) == length(ts)) x <- cbind(x, column)
  }
  # stats::arima uses the compiled Kalman likelihood. Holding the Kalos
  # ARMA coefficients fixed makes this the conditional GLS step.
  ar <- -(coef$ar %||% model$phi %||% numeric())
  sar <- -(coef$sar %||% model$bphi %||% numeric())
  ma <- coef$ma %||% model$theta %||% numeric()
  sma <- coef$sma %||% model$btheta %||% numeric()
  arma <- c(ar, ma, sar, sma)
  y <- if (isTRUE(model$log)) log(ts) else ts
  differentiated <- x
  if (d) differentiated <- diff(differentiated, differences = d)
  if (bd) differentiated <- diff(differentiated, lag = f, differences = bd)
  if (qr(differentiated)$rank < ncol(x))
    stop("External regressors are not jointly estimable.", call. = FALSE)
  fit <- stats::arima(y, order = c(length(ar), d, length(ma)),
    seasonal = list(order = c(length(sar), bd, length(sma)), period = f),
    xreg = x, include.mean = FALSE, transform.pars = FALSE, method = "ML",
    fixed = c(arma, rep(NA_real_, ncol(x))))
  if (fit$code != 0L) stop("Conditional regression estimation did not converge.", call. = FALSE)
  idx <- seq_along(columns)
  beta <- setNames(fit$coef[length(arma) + idx], names(columns))
  df <- fit$nobs - length(fit$coef)
  if (df <= 0) stop("Insufficient degrees of freedom for external regression.", call. = FALSE)
  covariance <- fit$var.coef[idx, idx, drop = FALSE] * fit$nobs / df
  dimnames(covariance) <- list(names(columns), names(columns))
  list(beta = beta, covariance = covariance, df = df, effect = drop(design %*% beta))
}

# Calendar profiles used by the stock Kalos Easter detectors. In each year
# the days before Easter are allocated between March and April.
native_easter_design <- function(series, spec, method, duration) {
  f <- frequency(series)
  count <- function(n) if (n < 0L) -n * f else n
  first <- floor(tsp(series)[1] - count(spec$backcast) / f + 1e-8)
  last <- floor(tsp(series)[2] + count(spec$forecast) / f + 1e-8)
  years <- seq.int(first, last)
  easter <- as.Date(timeDate::Easter(years))
  april <- as.Date(sprintf("%04d-04-01", years))
  march_share <- pmin(1, pmax(0, 1 - as.numeric(easter - april) / duration))
  # Precomputed March means for the X-13 detector's 1, 8 and 15 day candidates.
  center <- if (method == "x13") c("1" = .266, "8" = .382, "15" = .4973333)[as.character(duration)] else .5
  monthly <- matrix(0, 12L, length(years))
  monthly[3L, ] <- march_share - center
  monthly[4L, ] <- -monthly[3L, ]
  values <- ts(as.vector(monthly), start = first, frequency = 12L)
  if (f == 4L) stats::aggregate(values, nfrequency = 4L, FUN = sum) else values
}

# Compare the nested TD designs at the fitted SARIMA covariance. The Wald
# quadratic is the increase in residual sum of squares when the block is
# removed. Count the innovation variance in both AICc penalties.
native_td_aicc_keep <- function(external, model, series) {
  d <- model$d %||% model$orders[["d"]]
  bd <- model$bd %||% model$orders[["bd"]]
  n <- length(series) - d - frequency(series) * bd
  k <- n - external$df
  q <- external$joint$df1
  penalty <- function(p) if (n <= p + 1L) Inf else 2 * p * n / (n - p - 1L)
  gain <- n * log1p(q * external$joint$value / (external$df + 1L))
  isTRUE(gain > penalty(k) - penalty(k - q))
}

# Estimate the external coefficients conditional on the native model using its
# differenced SARIMA covariance. Repeat the native preprocessing/selection on
# the corrected input so its transformation, outliers and ARMA orders can adapt.
native_external_fit <- function(ts, spec, context, userdefined, method) {
  if (!is.null(context$calendar_design)) {
    f <- frequency(ts)
    nperiods <- function(n) if (n < 0L) -n * f else n
    domain <- window(ts, start = tsp(ts)[1] - nperiods(spec$backcast) / f,
                     end = tsp(ts)[2] + nperiods(spec$forecast) / f, extend = TRUE)
    expanded <- do.call(td_context, c(list(ts = domain, method = method), context$calendar_design))$td
    context$td <- setNames(lapply(seq_len(NCOL(expanded)), function(i) expanded[, i]), colnames(expanded))
  }
  columns <- c(context$td, context$user)
  td_names <- names(context$td)
  # A supplied trading-day design replaces the template weekday design.
  # Stock presets with inseparable calendar selection use the corresponding
  # no-calendar preset (fixed airline or automatic ARIMA identification).
  pilot_spec <- spec
  if (length(td_names)) {
    if (spec$template %in% c("rsa2c", "rsa2")) pilot_spec$template <- "rsa1"
    if (method == "tramoseats" && spec$template %in% c("rsa4", "rsa5", "rsafull"))
      pilot_spec$template <- "rsa3"
  }
  plain_fit <- function(y) {
    if (length(td_names) && method == "x13" && spec$template %in% c("rsa4", "rsa5c")) {
      if (!all(userdefined %in% userdefined_default)) stop("Unsupported native output descriptor.", call. = FALSE)
      return(backend_native_auto_fit(y, spec, external_td = TRUE))
    }
    backend_fit(y, pilot_spec, NULL, userdefined, method, "native")
  }
  # For presets with bundled calendar detection, carry the selected Easter
  # profile into the replacement design, separately from the weekday test.
  easter_name <- NULL
  fixed_controls <- length(context$control) > 0L
  if (!identical(spec$template, pilot_spec$template) || isTRUE(context$control$easter) ||
      (fixed_controls && spec$template %in% c("rsa4", "rsa5c"))) {
    duration <- 0L
    if (!identical(context$control$easter, FALSE)) {
      stock <- backend_fit(ts, spec, NULL, userdefined, method, "native")
      calendar <- stock$model$calendar
      duration <- if (method == "x13") calendar$easter_duration %||% 0L else if (isTRUE(calendar$easter)) 6L else 0L
      if (isTRUE(context$control$easter) && !duration) duration <- if (method == "x13") 8L else 6L
    }
    if (duration > 0L) {
      easter_name <- tail(make.unique(c(names(columns), "Easter")), 1L)
      columns[[easter_name]] <- native_easter_design(ts, spec, method, duration)
    }
  }
  fit <- plain_fit(ts)
  if (identical(spec$template, "restricted"))
    stop("Use an estimated template to estimate external regression coefficients.", call. = FALSE)
  fit_with <- function(columns, fit) {
    if (length(context$control))
      return(native_regarima_fit(ts, spec, method, columns, td_names, context$control, fit))
    previous <- rep(0, length(columns))
    for (iteration in seq_len(30L)) {
      model <- fit$model
      use_log <- isTRUE(model$log)
      regression <- native_external_gls(ts, columns, model)
      beta <- regression$beta
      effect <- regression$effect
      adjusted <- if (use_log) ts / exp(effect) else ts - effect
      fit <- plain_fit(adjusted)
      if (identical(use_log, isTRUE(fit$model$log)) &&
          max(abs(beta - previous) / (1 + abs(beta))) < 1e-6) break
      if (iteration == 30L)
        return(native_regarima_fit(ts, spec, method, columns, td_names, list(), fit))
      previous <- beta
    }
    covariance <- regression$covariance
    fit$external_regression <- native_external_record(beta, covariance, regression$df - 1L,
      columns, td_names, adjusted, use_log)
    fit
  }
  fit <- fit_with(columns, fit)
  external <- fit$external_regression
  if (length(td_names) && !"None" %in% context$test) {
    drop_td <- if (method == "x13") {
      if (native_td_aicc_keep(external, fit$model, ts)) character() else td_names
    } else if ("Separate_T" %in% context$test) {
      with(external$table, name[type == "TD" & pvalue >= 0.05])
    } else if (external$joint$pvalue >= 0.05) td_names else character()
    if (length(drop_td)) {
      columns[drop_td] <- NULL
      if (length(drop_td) == length(td_names))
        warning("None of the requested trading-day regressors survived the estimation.", call. = FALSE)
      fit <- if (length(columns)) fit_with(columns, fit) else if (length(context$control)) fit_with(list(), fit) else plain_fit(ts)
    }
  }
  if (is.null(fit$external_regression)) return(fit)
  if (length(easter_name)) {
    table <- fit$external_regression$table
    table$type[table$name == easter_name] <- "EASTER"
    fit$external_regression$table <- table
  }
  native_restore_external(fit, ts)
}

native_restore_external <- function(output, ts) {
  external <- output$external_regression
  table <- external$table
  # A regressor need only cover the observed span. Forecasts depending on
  # unavailable future values are missing on those dates.
  restore <- function(series, types) {
    if (!length(series)) return(series)
    idx <- which(table$type %in% types)
    effect <- numeric(length(series))
    for (i in idx) {
      x <- external$columns[[table$name[i]]]
      values <- stats::window(x, start = start(series), end = end(series), extend = TRUE)
      effect <- effect + as.numeric(values) * table$value[i]
    }
    if (external$log) series * exp(effect) else series + effect
  }
  # Preserve the linearized fit in the X-11 passes and the stochastic
  # SEATS tables. Restore deterministic effects only on final series.
  output$series <- ts
  output$finalSA <- restore(output$finalSA, "USER")
  output$finalIrregular <- restore(output$finalIrregular, "USER")
  output$model$external_regression <- table
  output$diagnostics$td_regression <- external$joint
  if (external$log && length(output$series_forecast_stdev))
    output$series_forecast_stdev <- restore(output$series_forecast_stdev, c("TD", "EASTER", "USER"))
  if (inherits(output, "native_tramoseats_fit")) {
    output$finalSeasonal <- restore(output$finalSeasonal, c("TD", "EASTER"))
    for (i in seq_len(nrow(output$merged))) {
      component <- output$merged$component[i]
      types <- switch(component, Series = c("TD", "EASTER", "USER"), Seasonal = c("TD", "EASTER"),
        SeasonallyAdjusted = "USER", Irregular = "USER")
      if (length(types)) output$merged$values[[i]] <- restore(output$merged$values[[i]], types)
    }
    output$calendar_effect <- restore(output$calendar_effect %||% (ts * 0 + as.integer(external$log)), c("TD", "EASTER"))
    future <- which(output$merged$component == "Series" & output$merged$information == "Forecast")
    if (length(future)) {
      dates <- output$merged$values[[future]]
      neutral <- stats::ts(rep(as.integer(external$log), length(dates)), start = start(dates), frequency = frequency(ts))
      output$calendar_effect_forecast <- restore(output$calendar_effect_forecast %||% neutral, c("TD", "EASTER"))
    }
  } else {
    tables <- output$finals$tables
    for (name in intersect(c("d16", "d16a", "d16b", "d18", "d18a", "d18b"), names(tables)))
      tables[[name]] <- restore(tables[[name]], c("TD", "EASTER"))
    for (name in intersect(c("d11final", "d11a", "d11b", "d13final"), names(tables)))
      tables[[name]] <- restore(tables[[name]], "USER")
    output$finals$tables <- tables
    output$preadjustment$tables$a1 <- ts
    for (name in intersect(c("a1a", "a1b"), names(output$preadjustment$tables)))
      output$preadjustment$tables[[name]] <- restore(output$preadjustment$tables[[name]], c("TD", "EASTER", "USER"))
    if (identical(output$irregular_forecast$status, "available") && length(tables$d12a)) {
      future <- tables$d12a
      future[] <- output$irregular_forecast$values
      output$irregular_forecast$values <- as.numeric(restore(future, "USER"))
    }
  }
  output
}

native_external_record <- function(beta, covariance, df, columns, td_names, adjusted, use_log) {
  se <- sqrt(diag(covariance))
  t <- beta / se
  table <- data.frame(name = names(beta), type = ifelse(names(beta) %in% td_names, "TD", "USER"),
    value = unname(beta), stde = unname(se), t = unname(t), pvalue = 2 * stats::pt(-abs(t), df),
    row.names = NULL)
  td <- intersect(td_names, names(beta))
  joint <- NULL
  if (length(td)) {
    value <- drop(crossprod(beta[td], solve(covariance[td, td, drop = FALSE], beta[td]))) / length(td)
    joint <- data.frame(group = "Trading days", value = value, df1 = length(td), df2 = df,
                        pvalue = stats::pf(value, length(td), df, lower.tail = FALSE))
  }
  list(table = table, covariance = covariance, df = df, joint = joint,
    columns = columns, adjusted_input = adjusted, log = use_log)
}
