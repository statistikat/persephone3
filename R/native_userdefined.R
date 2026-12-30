#' Request native model outputs
#'
#' Supply a character vector of JDemetra+ output names to `userdefined` in
#' [perX13()], [perTramo()], [perBatch()] or [perHts()]. After running the
#' model, read the named list in `$output$user_defined`. Explicit requests
#' come first, followed by available Persephone defaults. Duplicate names
#' appear once. With no explicit requests a native fit keeps its original
#' output structure. Use `$updateParams(userdefined = NULL)` to clear the
#' requests before refitting.
#'
#' @details
#' The native backend supports these groups of outputs, depending on the fit.
#'
#' * Observed components `y`, `t`, `sa`, `s`, `i`, `cal`, their forecasts
#'   with suffix `_f` and original-series forecast errors `y_ef`. Use e.g.
#'   `cal_f(12)`, `y_f(6)` or `y_ef(-1)` within the fitted horizon. Negative
#'   counts specify years. For TRAMO-SEATS, `y_f` reports the merged series
#'   and `y_f(n)` the preprocessing forecast, which can differ.
#' * Frequency (`period`), span, transformation (`log`, `adjust`, `mode`),
#'   six ARIMA orders (`arima.p` through `arima.bq`), estimated ARIMA terms
#'   such as `arima.theta(1)`, `regression.ml.pcovar`, `regression.ml.pscore`,
#'   and likelihood statistics
#'   including `likelihood.aic`, regression counts, and fitted coefficients
#'   such as `regression.outlier(1)`. The `(*)` form returns the first matching
#'   coefficient, as in the reference accessor.
#' * X-13 preadjustment, B, C, D and final tables, `decomposition.x11-all`,
#'   filter lengths, moving seasonality ratios and M statistics. SEATS
#'   supplies linear components such as `decomposition.t_lin` and their
#'   estimation errors and forecasts. Both methods provide decomposition
#'   components such as `decomposition.s_cmp`.
#' * With `benchmarking.enabled = TRUE`, `benchmarking.original` is the
#'   adjusted series including its forecasts, `benchmarking.target` is the
#'   series supplying the annual totals, and `benchmarking.result` is the
#'   adjusted series after Cholette benchmarking.
#' * Residual distributions, runs and autocorrelation tests such as
#'   `residuals.kurtosis`, `residuals.nruns`, `residuals.lb2`, seasonal
#'   diagnostics such as `diagnostics.seas-lin-friedman`,
#'   `diagnostics.seas-sa-kw` and `diagnostics.seas-i-combined3`, spectral
#'   peaks, residual trading-day tests and `quality.summary`.
#'
#' A known empty output, such as a coefficient for an absent regressor,
#' has value `NULL`. An unsupported explicit request raises an error naming
#' the descriptor. The native backend never switches to Java.
#'
#' @examples
#' fit <- perX13(AirPassengers, "rsa0", backend = "native",
#'               userdefined = c("decomposition.d8", "likelihood.aicc"))
#' fit$run()
#' fit$output$user_defined$likelihood.aicc
#' @name native_userdefined
NULL

# The default vector is a private dependency of the reference backend. Keep
# native fits lean (and compatible with saved signatures) unless a caller
# explicitly requests outputs, even if they are also in the default vector.
backend_userdefined <- function(userdefined, backend) {
  validate_update_context(NULL, userdefined)
  keys <- union(userdefined, userdefined_default)
  if (backend == "native" && length(userdefined))
    attr(keys, "requested") <- unique(unname(userdefined))
  keys
}

# One projection for scalar, batch and external-regressor fits. Project from
# the same dated components and model as $result. A present NULL represents a
# known empty JD+ slot. A missing key is unsupported and must never pass for
# an empty result when the caller has explicitly requested it.
native_userdefined <- function(fit, method, spec, ts, keys, context = NULL) {
  requested <- attr(keys, "requested", exact = TRUE) %||% keys
  result <- normalize_backend_result(fit, method, "native", spec, ts, sampled = TRUE)
  x <- list(ts = ts, output = fit, result = result, method = method)
  mode <- switch(result$provenance$mode_effective,
    multiplicative = "Multiplicative", additive = "Additive",
    log_additive = "LogAdditive", pseudo_additive = "PseudoAdditive", NULL)
  if (method == "x13" && identical(spec$control$basic.preprocessing, FALSE) &&
      (is.null(spec$control$mode) || identical(spec$control$mode, "undefined"))) mode <- "Undefined"
  dictionary <- c(result$components, list(mode = mode),
    native_output_forecasts(x, requested),
    if (method == "x13") native_output_x11(x, requested, mode) else native_output_seats(x),
    native_output_model(x))
  extra_tests <- any(startsWith(requested, "diagnostics.") | startsWith(requested, "residuals."))
  dictionary <- c(dictionary, native_output_diagnostics(x, if (extra_tests) dictionary))
  if (any(requested %in% c("yc", "ylin", "l", "det", "ycal", "seasonal")))
    dictionary <- c(dictionary, native_output_levels(x, dictionary))
  if (any(grepl("^(arima\\.b?(phi|theta)|regression\\.ml\\.p(cov|corr|score))", requested)))
    dictionary <- c(dictionary, native_output_arma(x))
  if (any(startsWith(requested, "benchmarking.")))
    dictionary <- c(dictionary, native_benchmark_outputs(x, spec, context))
  missing <- setdiff(requested, names(dictionary))
  if (length(missing))
    backend_native_refusal("seasonal-adjustment fitting", method, "userdefined",
      paste0("output unavailable for this native fit: ", paste(missing, collapse = ", "), ". "))
  fit$user_defined <- structure(dictionary[intersect(keys, names(dictionary))], class = "user_defined")
  fit
}

native_output_levels <- function(x, fields) {
  seasonal <- as.numeric(length(fields$decomposition.s_cmp) > 0L &&
    !identical(x$result$specification$control$seasonal_component, FALSE))
  model <- x$result$model
  if (is.null(model)) return(list(seasonal = seasonal))
  logscale <- isTRUE(model$log)
  remove <- function(y, effect) if (logscale) y / effect else y - effect
  values <- list(yc = fields$y, seasonal = seasonal)
  if (length(fields$cal)) values$ycal <- remove(fields$y, fields$cal)
  clean <- fields$decomposition.y_cmp
  if (length(clean)) {
    values$det <- remove(fields$y, clean)
    linear <- if (logscale) log(clean) else clean
    # Keep the original ties for rank tests. A second GLS solve or a round
    # trip through exp and log can split observations by a few ulps.
    level <- x$output$likelihood$arma$level
    if (length(level) == length(linear)) linear[] <- level
    # The decomposition keeps the mean. Preprocessing removes it, after
    # integrating a column of ones over the model's differencing orders.
    if (isTRUE(model$mean_correction %||% model[["mean"]])) {
      if (!length(model$mean_coefficient)) return(values)
      order <- model$orders %||% model
      lags <- c(rep(1L, order[["d"]]), rep(stats::frequency(x$ts), order[["bd"]]))
      drift <- rep(1, length(linear) - sum(lags))
      for (lag in lags) drift <- stats::diffinv(drift, lag = lag)
      linear <- linear - model$mean_coefficient * drift
    }
    values$l <- linear
    values$ylin <- if (logscale) exp(linear) else linear
  }
  values
}

native_output_forecasts <- function(x, requested) {
  raw <- x$output
  points <- x$result$forecasts$points
  period <- stats::frequency(x$ts)
  full <- list(y_f = points$y, cal_f = raw$calendar_effect_forecast %||% points$cal,
               y_ef = raw$series_forecast_stdev %||% x$result$forecasts$standard_errors$y)
  if (x$method == "tramoseats" && length(points$y) && is.null(raw$calendar_effect_forecast) &&
      is.null(raw$external_regression) && x$result$specification$template %in% c("rsa0", "rsa1", "rsa3"))
    full$cal_f <- 0 * points$y + as.integer(isTRUE(raw$model$log))
  if (x$method == "tramoseats" && any(startsWith(requested, "y_f(")) && length(points$y))
    full$y_f <- native_preprocessing_forecast(x)
  prefix <- function(v, n) {
    if (length(v) && n > 0) stats::window(v, end = stats::time(v)[min(length(v), n)])
  }
  values <- list(y_f = points$y, t_f = points$t, sa_f = points$sa, s_f = points$s, i_f = points$i,
                 cal_f = prefix(full$cal_f, period), y_ef = prefix(full$y_ef, period))
  for (key in grep("^(cal_f|y_f|y_ef)\\(-?[0-9]+\\)$", requested, value = TRUE)) {
    n <- as.numeric(sub("^.*\\((-?[0-9]+)\\)$", "\\1", key))
    if (n < 0) n <- -n * period
    v <- full[[sub("\\(.*", "", key)]]
    if (n <= length(v)) values[key] <- list(prefix(v, n))
  }
  values
}

# JD+ y_f is the merged SEATS forecast. The indexed y_f(n) is the
# preprocessing forecast, even when SEATS modified the stochastic model.
# Forecast the stationary part at the original parameters, integrate back
# to levels and restore the same dated regression effects as the merge.
native_preprocessing_forecast <- function(x) {
  raw <- x$output
  model <- raw$model
  series <- function(rows, kind) {
    idx <- which(rows$component == "Series" & rows$information == kind)
    if (length(idx)) rows$values[[idx]]
  }
  merged <- x$result$forecasts$points$y
  stochastic <- series(raw$final, "Forecast")
  y <- as.numeric(series(raw$initial, "Value"))
  if (!length(y) || !length(stochastic)) return(NULL)
  period <- stats::frequency(x$ts)
  history <- list()
  for (lag in c(rep(1L, model$orders[["d"]]), rep(period, model$orders[["bd"]]))) {
    history[[length(history) + 1L]] <- tail(y, lag)
    y <- diff(y, lag = lag)
  }
  mean <- if (isTRUE(model$mean_correction)) model$mean_coefficient else 0
  objective <- rkalos::arma_objective_setup(stats::ts(y - mean, frequency = period),
    ar = -model$phi, seasonal_ar = -model$bphi, ma = model$theta, seasonal_ma = model$btheta,
    forecast_horizon = length(merged))
  forecast <- rkalos::arma_forecasts(objective)
  if (!isTRUE(forecast$point_available)) return(NULL)
  predicted <- as.numeric(forecast$points_transformed$forecast) + mean
  for (start in rev(history))
    predicted <- tail(stats::diffinv(predicted, lag = length(start), xi = start), length(merged))
  if (isTRUE(model$log)) exp(predicted) * (merged / stochastic) else predicted + (merged - stochastic)
}

native_output_x11 <- function(x, requested, mode) {
  fit <- x$output
  seasonal <- !identical(x$result$specification$control$seasonal_component, FALSE)
  # The JD+ dictionary's x11-all matrix has these 38 columns in order.
  ids <- list(b = c(1:11, 13, 17, 20), c = c(1:2, 4:7, 9:11, 13, 17, 20),
              d = c(1:2, 4:13))
  tables <- list()
  for (stage in names(ids)) {
    rows <- fit$selection[[stage]]$tables
    for (name in paste0(stage, ids[[stage]])) {
      v <- rows[[toupper(name)]]
      if (!stats::is.ts(v)) next
      # DummyFilter returns the length of the cropped SI input, starting
      # at the first period of the untrimmed series.
      if (!seasonal && name %in% c("b5", "c5", "d5")) {
        last <- length(v) - stats::frequency(x$ts)
        v <- stats::window(v, end = stats::time(v)[last])
      }
      if (identical(mode, "LogAdditive") && !name %in% c("b17", "c17"))
        v <- if (name %in% paste0("d", 10:13)) fit$results[[name]] else exp(v)
      if (stats::is.ts(v)) tables[[name]] <- v
    }
  }
  values <- list(mode = mode)
  if ("decomposition.x11-all" %in% requested && length(tables) == sum(lengths(ids))) {
    n <- length(tables$b1)
    values[["x11-all"]] <- vapply(tables, function(row) {
      y <- rep(NaN, n)
      offset <- round((stats::tsp(row)[1L] - stats::tsp(tables$b1)[1L]) * stats::frequency(x$ts))
      y[offset + seq_along(row)] <- row
      y
    }, numeric(n), USE.NAMES = FALSE)
  }
  observed <- function(row) stats::window(row, start = stats::start(x$ts), end = stats::end(x$ts))
  if (!is.null(tables$b1)) {
    values$y_cmp <- observed(tables$b1)
    # head() and tail() drop the time index on older R versions.
    dates <- stats::time(tables$b1)
    values["y_cmp_f"] <- list(if (fit$effective_forecast > 0)
      stats::window(tables$b1, start = dates[length(dates) - fit$effective_forecast + 1L]))
    values["y_cmp_b"] <- list(if (fit$effective_backcast > 0)
      stats::window(tables$b1, end = dates[fit$effective_backcast]))
  }
  if (!is.null(tables$d10)) values$s_cmp <- observed(tables$d10)
  if (!is.null(tables$d11)) values$sa_cmp <- observed(tables$d11)
  if (!is.null(tables$d12)) values$t_cmp <- observed(tables$d12)
  # X-11 supplies D13 including extensions for i_cmp.
  values$i_cmp <- tables$d13
  d <- fit$selection$d
  if (length(d$seas_filter)) {
    values[["seasonal-filters"]] <- unique(paste0("S3X", d$seas_filter))
    values[["trend-filter"]] <- as.numeric(d$final_henderson_length)
    values[["d7-trend-filter"]] <- as.numeric(d$d7_henderson_length)
    values$icratio <- fit$selection$stages$final$ic_ratio
    values[["d9-global-msr"]] <- d$global_msr
    values[["d9-msr"]] <- d$msr_table$msr
    values[["d9-msr-table"]] <- rbind(d$msr_table$mean_irregular_evolutions,
      d$msr_table$mean_seasonal_evolutions, d$msr_table$msr, deparse.level = 0)
    if (!seasonal) values[c("seasonal-filters", "d9-global-msr", "d9-msr", "d9-msr-table")] <- list(NULL)
  }
  prefix <- function(z, name) if (length(z)) stats::setNames(z, paste0(name, ".", names(z)))
  pre <- fit$preadjustment$tables
  pre$out <- NULL
  final <- fit$finals$tables
  if (length(final)) names(final) <- sub("final$", "", names(final))
  stats <- fit$x11_mstats
  if (identical(stats$status, "available")) {
    stats <- stats[c(paste0("m", 1:11), "q", "qm2")]
    names(stats)[names(stats) == "qm2"] <- "q-m2"
  } else stats <- NULL
  c(prefix(c(values, tables), "decomposition"), prefix(pre, "preadjustment"),
    prefix(final, "finals"), prefix(stats, "m-statistics"))
}

native_output_seats <- function(x) {
  fit <- x$output
  components <- c(Series = "y", SeasonallyAdjusted = "sa", Trend = "t",
                  Seasonal = "s", Irregular = "i")
  kinds <- c(Value = "", Forecast = "_f", Backcast = "_b", Stdev = "_e",
             StdevForecast = "_ef", StdevBackcast = "_eb")
  # SEATS has separate model-scale (initial) and level (final) components.
  # The merged rows already include the restored regression effects.
  rows <- function(frame, suffix) {
    component <- unname(components[frame$component])
    kind <- unname(kinds[frame$information])
    keep <- !is.na(component) & !is.na(kind)
    if (suffix == "_cmp") keep <- keep & (kind == "" | (component == "y" & kind %in% c("_f", "_b")))
    key <- paste0("decomposition.", component, suffix, kind)
    stats::setNames(as.list(frame$values[keep]), key[keep])
  }
  values <- c(rows(fit$initial, "_lin"), rows(fit$final, "_cmp"),
    list(decomposition.mode = NULL, decomposition.d6 = NULL, decomposition.d7 = NULL,
         decomposition.d9 = NULL, decomposition.d13 = NULL, "m-statistics.q" = NULL,
         "m-statistics.q-m2" = NULL))
  values[lengths(values) == 0L] <- list(NULL)
  values
}

native_output_model <- function(x) {
  ts <- x$ts
  fit <- x$output
  model <- x$result$model
  f <- stats::frequency(ts)
  n <- length(ts)
  stamp <- function(at) {
    sprintf("%04d-%02d-01T00:00:00/P%dM", at[1L], 1 + (at[2L] - 1) * (12 / f), 12 / f)
  }
  span <- list(start = stamp(stats::start(ts)), end = stamp(stats::end(ts)),
               n = as.numeric(n), missing = as.numeric(sum(is.na(ts))))
  values <- c(list(period = as.numeric(f)), stats::setNames(span, paste0("span.", names(span))))
  if (is.null(model)) return(values)
  orders <- model$orders %||% model
  for (order in c("p", "d", "q", "bp", "bd", "bq"))
    values[[paste0("arima.", order)]] <- as.numeric(orders[[order]])
  values$log <- as.numeric(model$log)
  values$regression.ml.parameters <- unlist(model$coefficients[c("ar", "sar", "ma", "sma")],
                                            use.names = FALSE)
  leap <- isTRUE(model$selected_calendar$leap_adjust) ||
    (x$method == "x13" && isTRUE(model$log) && isTRUE(model$calendar$working_days))
  values$adjust <- if (leap) "LeapYear" else "None"
  values$regression.mean <- as.numeric(model$mean_correction %||% model[["mean"]])
  values <- c(values, stats::setNames(span, paste0("regression.espan.", names(span))))
  # The likelihood counts an additional parameter for the innovation
  # variance. The residual and regression diagnostics use different df.
  # A separate external design may be fitted around a stock model. Its
  # inner likelihood does not describe the complete regression.
  ll <- if (is.null(fit$external_regression)) fit$likelihood
  if (length(ll$effective) && length(ll$estimated)) {
    m <- ll$effective
    k <- ll$estimated
    values$likelihood.nparams <- k
    values$likelihood.nobs <- as.numeric(n)
    values$likelihood.neffectiveobs <- m
    values$likelihood.df <- m - k
    values$likelihood.ll <- ll$log_likelihood
    values$likelihood.ssqerr <- ll$ssq
    if (length(ll$log_likelihood)) values$likelihood.bic2 <- (-2 * ll$log_likelihood + k * log(m)) / m
    if (length(ll$ssq)) values$likelihood.bicc <- log(ll$ssq / m) + (k - 1) * log(m) / m
    aicc <- model$aicc
    adjusted <- ll$adjusted_log_likelihood
    correction <- 2 * k * (k + 1) / (m - k - 1)
    if (!is.null(aicc)) adjusted <- (2 * k + correction - aicc) / 2
    if (length(adjusted)) {
      values$likelihood.adjustedll <- adjusted
      values$likelihood.aic <- 2 * (k - adjusted)
      values$likelihood.aicc <- values$likelihood.aic + correction
      values$likelihood.bic <- -2 * adjusted + k * log(m)
      values$likelihood.hannanquinn <- -2 * adjusted + 2 * k * log(log(m))
    }
    values$residuals.dfc <- m - k + 1
    values$residuals.df <- values$residuals.dfc + sum(unlist(orders[c("p", "bp", "q", "bq")]))
    if (length(ll$ssq)) values$residuals.ser_ml <- sqrt(ll$ssq / m)
  }
  c(values, native_output_regression(x))
}

native_arma_estimates <- function(x) {
  if (is.null(x$output$likelihood$arma)) return(NULL)
  info <- rkalos::fitted_arma_information(x$output)
  if (is.null(info)) return(NULL)
  groups <- x$result$model$coefficients[c("ar", "sar", "ma", "sma")]
  beta <- unlist(groups, use.names = FALSE)
  if (length(beta) != nrow(info$covariance)) return(NULL)
  prefixes <- c("ar.ar.", "ar.ar.b", "ar.ma.", "ar.ma.b")
  labels <- unlist(Map(function(prefix, n) {
    if (n) paste0(prefix, seq_len(n))
  }, prefixes, lengths(groups)), use.names = FALSE)
  se <- sqrt(pmax(diag(info$covariance), 0))
  se[se == 0] <- NA_real_
  t <- beta / se
  ll <- x$output$likelihood
  df <- ll$effective - ll$estimated
  table <- data.frame(coef = beta, stderr = se, t = t,
                      p = 2 * stats::pt(abs(t), df, lower.tail = FALSE), row.names = labels)
  list(table = table, info = info, df = df)
}

native_output_arma <- function(x) {
  estimates <- native_arma_estimates(x)
  groups <- x$result$model$coefficients[c("ar", "sar", "ma", "sma")]
  counts <- lengths(groups)
  fields <- c("arima.phi", "arima.bphi", "arima.theta", "arima.btheta")
  values <- list()
  if (!is.null(estimates)) {
    cov <- estimates$info$covariance
    df <- estimates$df
    values$regression.ml.pcovar <- cov
    values[["regression.ml.pcovar-ml"]] <- cov * (df / x$output$likelihood$effective)
    if (all(diag(cov) > 0)) values$regression.ml.pcorr <- stats::cov2cor(cov)
    values$regression.ml.pscore <- estimates$info$score
    # JD+ uses an additional degrees-of-freedom adjustment only for the
    # individual coefficient descriptor, not for the parameter covariance.
    adjusted <- sqrt(df / (df + nrow(cov)))
  }
  for (j in seq_along(fields)) {
    field <- fields[j]
    if (counts[j] && is.null(estimates)) next
    offset <- sum(counts[seq_len(j - 1L)])
    entries <- lapply(offset + seq_len(counts[j]), function(i) {
      beta <- estimates$table$coef[i]
      se <- estimates$table$stderr[i] * adjusted
      t <- beta / se
      matrix(c(beta, se, t, 2 * stats::pt(-abs(t), df)), nrow = 1L,
             dimnames = list(NULL, c("Estimate", "Std. Error", "T-stat", "Pr(>|t|)")))
    })
    if (length(entries)) values[paste0(field, "(", seq_along(entries), ")")] <- entries
    values[c(field, paste0(field, "(*)"))] <- if (length(entries)) entries[1L] else list(NULL)
  }
  values
}

native_output_regression <- function(x) {
  rows <- native_regression_summary(x)
  outliers <- rows$subtype[rows$type == "outlier"]
  extra <- x$output$external_regression
  external <- length(extra$table$type) > 0L
  if (external) {
    rows <- extra$table
    rows$subtype <- NA_character_
  }
  model <- x$result$model
  td <- which(rows$type == "TD")
  duration <- if (!"EASTER" %in% rows$type) 0 else
    model$selected_calendar$easter_duration %||% model$calendar$easter_duration %||% 6
  values <- list(regression.ntd = as.numeric(length(td)), regression.leaster = as.numeric(duration),
                 regression.nmh = as.numeric(duration > 0), regression.nlp = sum(rows$type == "LP") + 0,
                 regression.nusers = sum(rows$type == "USER") + 0,
                 regression.nout = as.numeric(length(outliers)))
  for (name in c("AO", "LS", "TC", "SO"))
    values[[paste0("regression.n", tolower(name))]] <- sum(outliers %in% name) + 0
  if (NROW(rows)) {
    rows$name[rows$type == "LP"] <- "Leap year"
    rows$name[rows$type == "MEAN"] <- "Constant"
    rows$name[rows$type == "EASTER"] <- paste0("easter [", duration, "]")
    if (external && length(td)) {
      group <- if (length(td) == 1L) "r" else "REGS_TD"
      rows$name[td] <- paste(group, safe_var_name(rows$name[td]), sep = ".")
    } else if (length(td) == 1L) rows$name[td] <- "week"
    out <- which(rows$type == "outlier")
    if (length(out)) {
      date <- format(rows$date[out], "%Y-%m")
      rows$name[out] <- paste0(rows$subtype[out], " (", date, ")")
    }
    if (!external) {
      values$regression.details.coefficients <- rows$value
      values$regression.details.covar <- x$output$regression_covariance
      if (length(values$regression.details.covar)) {
        ll <- x$output$likelihood
        values[["regression.details.covar-ml"]] <- values$regression.details.covar *
          ((ll$effective - ll$estimated) / ll$effective)
      }
    }
  }
  df <- if (external) extra$df + 1 else x$output$likelihood$effective - x$output$likelihood$estimated + 1
  coefficient <- function(name, value, se) {
    t <- value / se
    matrix(c(value, se, t, 2 * stats::pt(abs(t), df, lower.tail = FALSE)), nrow = 1L,
           dimnames = list(name, c("Estimate", "Std. Error", "T-stat", "Pr(>|t|)")))
  }
  # The rjd3 result() accessor returns the first matching coefficient for
  # the unindexed and (*) descriptors. Explicit indices start at one.
  groups <- c(mu = "MEAN", easter = "EASTER", lp = "LP", td = "TD", outlier = "outlier", user = "USER")
  if (external) groups <- groups[c("td", "user")]
  for (key in names(groups)) {
    idx <- which(rows$type == groups[[key]])
    repeated <- key %in% c("td", "outlier", "user")
    base <- paste0("regression.", key)
    if (length(idx) && any(!is.finite(rows$stde[idx]))) next
    estimates <- lapply(idx, function(i) coefficient(rows$name[i], rows$value[i], rows$stde[i]))
    values[base] <- if (length(idx)) estimates[1L] else list(NULL)
    if (repeated) {
      values[paste0(base, "(*)")] <- values[base]
      if (length(idx)) values[paste0(base, "(", seq_along(idx), ")")] <- estimates
    }
  }
  if (length(td) < 2L) {
    values[c("regression.td-ftest", "regression.td-derived")] <- list(NULL, NULL)
  } else if (external) {
    values[["regression.td-ftest"]] <- native_output_test(extra$joint$value, length(td), df)
    values["regression.td-derived"] <- list(NULL)
  } else if (length(df) && all(is.finite(rows$stde[td]))) {
    beta <- rows$value[td]
    cov <- x$output$regression_covariance[td, td, drop = FALSE]
    f <- sum(beta * solve(cov, beta)) / length(td)
    values[["regression.td-ftest"]] <- native_output_test(f, length(td), df)
    if (length(td) == 6L)
      values[["regression.td-derived"]] <- coefficient("td-derived", -sum(beta), sqrt(sum(cov)))
  }
  values
}

native_output_test <- function(value, df1, df2 = NULL, pvalue = NULL) {
  if (!length(value) || !length(df1)) return(NULL)
  if (is.null(df2)) {
    description <- sprintf("Chi2 with %.1f degrees of freedom ", df1)
    if (is.null(pvalue)) pvalue <- stats::pchisq(value, df1, lower.tail = FALSE)
  } else {
    description <- sprintf("F with %.1f degrees of freedom in the nominator and %.1f degrees of freedom in the denominator", df1, df2)
    if (is.null(pvalue)) pvalue <- stats::pf(value, df1, df2, lower.tail = FALSE)
  }
  structure(list(value = unname(value), pvalue = unname(pvalue)),
            distribution = description, class = c("JD3_TEST", "JD3"))
}

native_output_diagnostics <- function(x, fields = NULL) {
  fit <- x$output
  residuals <- fit$residuals
  values <- list()
  if (length(residuals$tsres)) {
    values$full_res <- values$residuals.tsres <- residuals$tsres
    values$residuals.n <- as.numeric(length(residuals$tsres))
    values$residuals.ser <- residuals$ser
    for (name in c("lb", "doornikhansen")) {
      test <- residuals[[name]]
      values[[paste0("residuals.", name)]] <- native_output_test(test$value, test$df, pvalue = test$pvalue)
    }
  }
  metrics <- diagnostic_metrics(x)
  if (isTRUE(metrics$quality$availability == "available")) values$quality.summary <- metrics$quality$value
  n <- length(x$ts)
  f <- stats::frequency(x$ts)
  if (!is.null(fields) && length(residuals$tsres)) {
    values$residuals.type <- "QR_Transformed"
    values <- c(values, native_output_residual_tests(residuals$tsres, f, residuals$lb$df))
  }
  si <- fit$diagnostics$combined_seasonality
  values[["diagnostics.seas-si-combined"]] <- si$summary
  values["diagnostics.seas-si-combined3"] <- list(native_output_recent_si(x))
  values[["diagnostics.seas-si-stable"]] <- si$stable$pvalue
  values[["diagnostics.seas-si-evolutive"]] <- si$moving$pvalue
  for (component in c("sa", "i")) {
    td <- fit$diagnostics[[paste0("td.ftest.", component)]]
    if (length(td$value)) {
      test <- native_output_test(td$value, 6, n - 8, td$pvalue)
      values[paste0("diagnostics.td-", component, c("-all", "-last"))] <- list(test, test)
    }
  }
  model <- x$result$model
  if (is.null(model)) return(values)
  orders <- model$orders %||% model
  order <- orders[["d"]] + orders[["bd"]]
  center <- isTRUE(model$mean_correction %||% model[["mean"]])
  tests <- list(sa = quality_component(fit, "SeasonallyAdjusted", n),
                i = quality_component(fit, "Irregular", n), res = residuals$tsres)
  if (!is.null(fields)) {
    levels <- native_output_levels(x, fields)
    tests$lin <- levels$l
    multiply <- x$result$provenance$mode_effective %in% c("multiplicative", "log_additive")
    first <- stats::start(x$ts)[2L]
    level <- as.numeric(if (x$method == "x13") fields$decomposition.y_cmp else levels$ylin)
    if (length(level) == n && n > f) {
      trend <- stats::filter(level, c(0.5, rep(1, f - 1), 0.5) / f)
      selected <- seq_len(n - f) + f / 2
      level <- if (multiply) level[selected] / trend[selected] else level[selected] - trend[selected]
    }
    inputs <- list(sa = quality_component(fit, "SeasonallyAdjusted", n, levels = TRUE),
                   i = quality_component(fit, "Irregular", n, levels = TRUE),
                   res = as.numeric(residuals$tsres), lin = level)
    if (length(inputs$sa) > f / 4) inputs$sa <- diff(inputs$sa, lag = f / 4)
    for (name in names(inputs)) {
      y <- inputs[[name]]
      start <- first + if (name == "lin") f / 2 else n - length(y)
      details <- native_output_combined(y, f, start,
        as.integer(multiply && name %in% c("lin", "i")), name != "lin")
      if (length(details)) values[paste0("diagnostics.seas-", name, "-", names(details))] <- details
    }
  }
  for (name in names(tests)) {
    y <- as.numeric(tests[[name]])
    lag <- if (name %in% c("sa", "lin")) order else 0
    if (!length(lag) || length(y) <= lag + 2 * f || any(!is.finite(y))) next
    if (lag) y <- diff(y, differences = lag)
    if (name %in% c("sa", "lin") && center) y <- y - mean(y)
    if (!any(y != 0)) next
    diagnostics <- native_output_seasonality(y, f)
    if (!is.null(fields)) {
      diagnostics <- c(diagnostics, native_output_rank_tests(y, f))
      if (name == "sa") {
        changes <- diff(as.numeric(tests$sa))
        centered <- changes - mean(changes)
        diagnostics$ac1 <- sum(centered[-1L] * head(centered, -1L)) / sum(centered^2)
      }
    }
    values[paste0("diagnostics.seas-", name, "-", names(diagnostics))] <- diagnostics
  }
  values
}

native_output_recent_si <- function(x) {
  f <- stats::frequency(x$ts)
  n <- length(x$ts)
  if (n < 3L * f) return(NULL)
  fit <- x$output
  multiply <- x$result$provenance$mode_effective %in% c("multiplicative", "log_additive")
  if (x$method == "x13") {
    d8 <- fit$selection$d$tables$D8
    if (!length(d8)) return(NULL)
    si <- d8[(fit$effective_backcast %||% 0L) + seq_len(n)]
    if (identical(fit$mode_effective, "log_additive")) si <- exp(si)
  } else {
    rows <- fit$final
    component <- function(name) {
      idx <- which(rows$component == name & rows$information == "Value")
      if (length(idx)) as.numeric(rows$values[[idx]])
    }
    si <- component("Seasonal")
    i <- component("Irregular")
    if (!length(si)) return(NULL)
    if (length(i)) si <- if (multiply) si * i else si + i
  }
  grade <- combined_seasonality_grade(tail(si, 3 * f), f, stats::start(x$ts)[2L] + n, as.integer(multiply))
  switch(grade, Good = "None", Uncertain = "ProbablyNone", Severe = "Present", NULL)
}

native_output_seasonality <- function(y, f) {
  n <- length(y)
  if (f == 12) {
    tests <- rkalos::monthly_adjusted_seasonality(y, 0L, FALSE)
    qs <- tests$qs$value
    seasonal_f <- tests$seasonal_f$value
  } else {
    qs <- -2 * log(adjusted_qs_pvalue(y, f))
    rows <- seq_len(n - 1L)
    design <- cbind(1, y[rows], stats::contr.sum(f)[(rows - 1L) %% f + 1L, ])
    fit <- stats::lm.fit(design, y[-1L])
    seasonal_f <- (sum(fit$effects[3:fit$rank]^2) / (f - 1L)) /
      (sum(fit$residuals^2) / fit$df.residual)
  }
  # The periodogram F test uses the most recent complete cycles. Summing
  # all seasonal harmonics is equivalent to ANOVA on seasonal positions.
  block <- matrix(tail(y, n - n %% f), nrow = f)
  between <- ncol(block) * sum((rowMeans(block) - mean(block))^2)
  within <- sum((block - rowMeans(block))^2)
  p <- (between / (f - 1L)) / (within / (length(block) - f))
  list(qs = native_output_test(qs, 2), f = native_output_test(seasonal_f, f - 1L, n - f - 2L),
       periodogram = native_output_test(p, f - 1L, length(block) - f),
       spectralpeaks = rkalos::seasonal_spectral_peaks(y, f))
}
