# RSA0 and RSA1 fit the airline orders. RSA3 identifies the orders. RSAfull also selects calendar regressors.
validate_native_tramo_spec <- function(spec, ts) {
  if (!inherits(spec, "persephone_native_tramo_spec") || !identical(spec$method, "tramoseats") ||
      length(spec$template) != 1L || !spec$template %in% c("rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull") || !spec$frequency %in% c(4L, 12L) ||
      anyDuplicated(names(spec)) ||
      !setequal(setdiff(names(spec), "control"), c("method", "template", "frequency", "backcast", "forecast")))
    stop("Invalid native TRAMO-SEATS specification.", call. = FALSE)
  control <- native_fit_control(spec, ts)
  minimum <- if (spec$template == "rsa0") 18L else if (spec$frequency == 4L) 22L else 24L
  gaps <- (isTRUE(control$allow_endpoint_gaps) || all(is.finite(ts[c(1L, length(ts))]))) &&
    !any(is.infinite(ts))
  if (stats::frequency(ts) != spec$frequency || (!gaps && !all(is.finite(ts))) || length(ts) < minimum)
    stop(toupper(spec$template), " requires at least ", minimum, " complete finite ", if (spec$frequency == 4L) "quarterly" else "monthly", " observations.", call. = FALSE)
  counts <- vapply(c("backcast", "forecast"), function(key) {
    x <- spec[[key]]
    if (!is.numeric(x) || is.object(x) || !is.null(dim(x)) || length(x) != 1L ||
        !is.finite(x) || x != trunc(x) || abs(x) > .Machine$integer.max)
      stop(key, " must be a whole number in the supported index range.", call. = FALSE)
    if (x < 0) -as.double(x) * spec$frequency else as.double(x)
  }, numeric(1))
  if (length(ts) + sum(counts) > .Machine$integer.max)
    stop("Extended TRAMO series exceeds the supported index range.", call. = FALSE)
  invisible(spec)
}

backend_native_tramo_fit <- function(ts, spec, context, userdefined, batch = FALSE) {
  validate_native_tramo_spec(spec, ts)
  if (!is.null(context))
    backend_native_refusal("seasonal-adjustment fitting", "tramoseats", "tramo_seats_fit.templates",
                           paste0(toupper(spec$template), " accepts no external context; "))
  args <- list(series = ts, template = spec$template, forecast = spec$forecast, backcast = spec$backcast)
  args$control <- native_fit_control(spec, ts)
  native_submit_fit("tramoseats", args, rkalos::native_tramoseats_fit, function(fit) {
    if (!identical(fit$status, "ok"))
      stop("Native TRAMO-SEATS ", toupper(spec$template), " refused this fit: ", fit$status, ". No Java fallback was used.",
           call. = FALSE)
    fit
  }, batch)
}

normalize_native_tramo_result <- function(fit, spec, ts) {
  if (inherits(spec, "persephone_spec")) spec <- spec$parameters
  validate_native_tramo_spec(spec, ts)
  multiplicative <- identical(fit$mode, "multiplicative")
  neutral_calendar <- function(series) replace(series, seq_along(series), as.numeric(multiplicative))
  stock_calendar <- !is.null(fit$external_regression) || !is.null(fit$model$calendar) ||
    !is.null(spec$control$calendar) || spec$template %in% c("rsa2", "rsa4", "rsa5", "rsafull")
  components <- list(y = fit$series, t = fit$finalTrend, sa = fit$finalSA,
                     s = fit$finalSeasonal, i = fit$finalIrregular, cal = if (stock_calendar) fit$calendar_effect else neutral_calendar(fit$series))
  fields <- c(y = "Series", t = "Trend", sa = "SeasonallyAdjusted", s = "Seasonal", i = "Irregular")
  rows <- function(table, information, optional = character()) {
    table <- table[table$information == information, , drop = FALSE]
    if (!nrow(table)) return(list())
    index <- match(fields, table$component)
    present <- !is.na(index)
    if (anyDuplicated(table$component) || any(!names(fields)[!present] %in% optional))
      stop("Incomplete TRAMO-SEATS component rows.")
    stats::setNames(as.list(table$values[index[present]]), names(fields)[present])
  }
  # Burman can forecast a component without returning its uncertainty.
  # For example, a deterministic trend can have a nonzero mean but no
  # stochastic variance. The merged point forecasts are still required.
  optional <- c("t", "sa", "s", "i")
  conditional <- rows(fit$final, "StdevForecast", optional = optional)
  errors <- conditional
  reason <- list()
  for (key in setdiff(optional, names(conditional))) {
    reason[[key]] <- "SEATS did not return forecast standard errors for this component."
  }
  if (!"Seasonal" %in% fit$final$component)
    reason$s <- "The fitted SEATS model has no stochastic seasonal component."
  if (identical(fit$series_forecast_stdev_status, "available")) {
    errors$y <- fit$series_forecast_stdev
  } else {
    errors$y <- NULL
    reason$y <- paste("TRAMO forecast uncertainty:", fit$series_forecast_stdev_status %||% "unavailable")
  }
  points <- rows(fit$merged, "Forecast")
  if (length(points)) points$cal <- if (stock_calendar) fit$calendar_effect_forecast else neutral_calendar(points$y)
  default_window <- isTRUE(attr(spec, "default_forecast_window", exact = TRUE))
  if (default_window) {
    # The Java cal_f and y_ef descriptors cover one year by default.
    first_year <- function(value) {
      if (length(value) <= spec$frequency) return(value)
      stats::window(value, end = stats::time(value)[spec$frequency])
    }
    points$cal <- first_year(points$cal)
    errors$y <- first_year(errors$y)
  }
  forecasts <- new_forecast_contract(points, errors, observed = ts,
    mode = if (multiplicative) "Multiplicative" else "Additive", error_reasons = reason)
  availability <- data.frame(
    field = c(names(components), paste0(names(components), "_f"), "y_ef"),
    state = c(vapply(components, forecast_state, character(1)),
              if (is.null(forecasts)) rep("not_provided", 6L) else forecasts$availability$points,
              if (is.null(forecasts)) "not_provided" else forecasts$availability$standard_errors[1L]),
    stringsAsFactors = FALSE, row.names = NULL)
  model <- fit$model
  model$coefficients <- list(ma = model$theta, sma = model$btheta)
  if (length(model$phi)) model$coefficients$ar <- model$phi
  if (length(model$bphi)) model$coefficients$sar <- model$bphi
  fingerprint <- native_text_fingerprint(paste(c("tramoseats", spec$template, stats::start(ts),
                                                  spec$backcast, spec$forecast,
                                                  if (default_window) "default",
                                                  if (length(spec$control)) native_auto_canonical_text(spec$template, spec$control)), collapse = "/"))
  # Effective-horizon echo (m28-p3echo, rkalos >= 0.1.0.9040): the SEATS kernel
  # states on every TRAMO-path fit, as integer month counts, what it actually
  # ran (defaults 0/24; a negative request horizon is already converted
  # upstream; the fail-closed 0/0 error rows never reach this envelope -- the
  # status wall in backend_native_tramo_fit refuses them, and R-side refusals
  # throw with no envelope). Pure pass-through under the automatic envelope's
  # names -- never recomputed from the request. This retires the M12 'that
  # lane echoes nothing' line for the native lane (rkalos ledger DOWNSTREAM
  # POINTER site 2).
  structure(list(schema_version = 1L, method = "tramoseats", backend = "native",
                 specification = spec, status = list(code = "success", convergence = "not_reported"),
                 domain = backend_domain(ts), components = components, forecasts = forecasts,
                 diagnostics = c(list(residuals = fit$residuals), fit$diagnostics), availability = availability,
                 model = model, likelihood = fit$likelihood,
                 seats_forecast_standard_errors = conditional,
                 provenance = c(list(template = spec$template, mode_effective = fit$mode,
                                   core_commit = rkalos::core_version()$commit,
                                   request_fingerprint = fingerprint),
                                fit[c("effective_backcast", "effective_forecast")]),
                 raw = fit),
            class = "persephone_native_tramo_fit")
}
