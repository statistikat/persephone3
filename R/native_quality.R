# Overall diagnostic quality uses the JD+ summary weights. Individual columns
# in diagnosticsTable() retain their own, historically different, display rules.
quality_summary <- function(grades) {
  if ("Error" %in% grades) return("Error")
  if ("Severe" %in% grades) return("Severe")
  scores <- c(Good = 3, Uncertain = 2, Bad = 0)[grades]
  if (all(is.na(scores))) return("Undefined")
  average <- mean(scores, na.rm = TRUE)
  if (average >= 2.5) "Good" else if (average >= 1.5) "Uncertain" else "Bad"
}

quality_probability <- function(p, severe = 0.001, uncertain = 0.05) {
  p <- diagnostic_probability(p)
  if (is.na(p)) "Undefined" else if (p < severe) "Severe" else if (p < 0.01) "Bad" else
    if (p < uncertain) "Uncertain" else "Good"
}

quality_share <- function(value, uncertain) {
  if (!is.finite(value) || value < 0) "Undefined" else if (value > 0.1) "Severe" else
    if (value > 0.05) "Bad" else if (value > uncertain) "Uncertain" else "Good"
}

# Use only complete calendar years for the annual check, and normalize by
# the RMS of the observed series. Scale before squaring to avoid overflow.
quality_coherence <- function(components, mode, period, first) {
  y <- as.numeric(components$y)
  sa <- as.numeric(components$sa)
  s <- as.numeric(components$s)
  grades <- c(definition = "Undefined", annual = "Undefined")
  if (!length(y) || length(sa) != length(y) || any(!is.finite(c(y, sa)))) return(grades)
  scale <- max(abs(y))
  if (!scale) return(grades)
  rms <- sqrt(mean((y / scale)^2))
  if (length(s) == length(y) && all(is.finite(s)) &&
      mode %in% c("additive", "multiplicative", "log_additive")) {
    reconstructed <- if (mode == "additive") sa + s else sa * s
    error <- max(abs(reconstructed / scale - y / scale)) / rms
    grades["definition"] <- if (error > 0.001) "Error" else "Good"
  }
  skip <- (1L - first) %% period
  years <- (length(y) - skip) %/% period
  if (years > 0L) {
    idx <- skip + seq_len(years * period)
    change <- matrix(y[idx] / scale - sa[idx] / scale, nrow = period)
    grades["annual"] <- quality_share(max(abs(colMeans(change))) / rms, 0.01)
  }
  grades
}

# Standardized periodogram at seasonal harmonics below Nyquist and the
# monthly trading-day frequency. Omit DC and the one-sided Nyquist bin.
quality_peaks <- function(residuals, period) {
  grades <- c(spectral_seasonal = "Undefined", spectral_td = "Undefined")
  e <- as.numeric(residuals)
  n <- length(e)
  if (n < 2 * period || any(!is.finite(e)) || !any(e != 0)) return(grades)
  e <- auto_scale_series(e)
  spectrum <- 2 * Mod(stats::fft(e))^2 / sum(e^2)
  # JD+ uses the two bins bracketing each target on its periodogram
  # grid. Preserve angular units so harmonics on a bin boundary agree.
  interval <- 2 * pi / (n - 1L)
  peak_probability <- function(frequencies) {
    bins <- floor(frequencies / interval)
    peak <- max(spectrum[c(bins + 1L, bins + 2L)])
    -expm1(length(bins) * log1p(-exp(-peak / 2)))
  }
  harmonics <- 2 * pi * seq_len(period / 2 - 1) / period
  grades["spectral_seasonal"] <- quality_probability(peak_probability(harmonics), uncertain = 0.1)
  if (period == 12) {
    # 365.25 / (12 * 7) weeks per month, modulo whole weeks.
    td <- 2 * pi * (39 / 112)
    grades["spectral_td"] <- quality_probability(peak_probability(td), uncertain = 0.1)
  }
  grades
}

# Combined tests use decomposition levels. Residual tests use model-scale
# values. Both exclude forecast and backcast extensions and restored effects.
quality_component <- function(output, name, n, levels = FALSE) {
  if (is.list(output$initial)) {
    components <- if (levels) output$final else output$initial
    idx <- which(components$component == name & components$information == "Value")
    if (length(idx) != 1L) return(NULL)
    y <- components$values[[idx]]
  } else {
    key <- if (name == "SeasonallyAdjusted") "d11" else "d13"
    y <- output$results[[key]]
    # Explicit external RegARIMA controls keep the extended X-11 tables
    # inside the selection pass. Final values already include user effects.
    if (is.null(y) && identical(output$scope, "external_regarima"))
      y <- output$selection$d$tables[[toupper(key)]]
    if (!is.numeric(y) || !length(y)) return(NULL)
    y <- y[(output$effective_backcast %||% 0L) + seq_len(n)]
    if (!levels && (output$mode_effective %||% "") %in% c("multiplicative", "log_additive")) {
      if (any(!is.finite(y) | y <= 0)) return(NULL)
      y <- log(y)
    }
  }
  if (is.numeric(y) && length(y) == n && all(is.finite(y))) as.numeric(y)
}

quality_seasonality <- function(y, period, order, center) {
  p <- c(qs = NA_real_, seasonal_f = NA_real_)
  if (!length(y) || !order %in% 0:3 || length(y) <= order + period + 2L) return(p)
  if (period == 12) {
    tests <- rkalos::monthly_adjusted_seasonality(y, order, center)
    return(c(qs = diagnostic_probability(tests$qs$p_value),
             seasonal_f = diagnostic_probability(tests$seasonal_f$p_value)))
  }
  # Quarterly equivalent of the monthly Qs and joint seasonal dummy test
  # conditional on a constant and one autoregressive lag.
  y <- auto_scale_series(y)
  if (order) y <- diff(y, differences = order)
  if (center) y <- y - mean(y)
  if (!any(y != 0)) return(p)
  p["qs"] <- adjusted_qs_pvalue(y, period)
  rows <- seq_len(length(y) - 1L)
  design <- cbind(1, y[rows], stats::contr.sum(period)[(rows - 1L) %% period + 1L, ])
  fit <- stats::lm.fit(design, y[-1L])
  if (fit$rank == ncol(design) && fit$df.residual > 0L) {
    ss <- sum(fit$effects[3:fit$rank]^2)
    f <- (ss / (period - 1L)) / (sum(fit$residuals^2) / fit$df.residual)
    p["seasonal_f"] <- diagnostic_probability(stats::pf(f, period - 1L, fit$df.residual, lower.tail = FALSE))
  }
  p
}

# Use only the tests saved by the SEATS extraction. A missing record on an
# older fit leaves all three tests undefined and the previous grade intact.
native_wk_pvalues <- function(x) {
  result <- x$result
  if (!inherits(result, "persephone_native_tramo_fit") ||
      !identical(result$backend, "native") || !identical(result$status$code, "success"))
    return(numeric())
  wk <- diagnostic_at(x$output, c("diagnostics", "seats_wk"))
  vapply(c("seasonal_variance", "irregular_variance", "cross_correlation"), function(field) {
    test <- diagnostic_at(wk, field)
    if (!identical(diagnostic_at(test, "status"), "available")) return(NA_real_)
    diagnostic_probability(diagnostic_number(diagnostic_at(test, "p_value")))
  }, numeric(1))
}

native_quality_metrics <- function(x, metrics) {
  result <- x$result
  series <- result$components$y %||% x$ts
  n <- length(series)
  period <- if (stats::is.ts(series)) stats::frequency(series) else NA_integer_
  model <- result$model
  grades <- c(normality = quality_probability(metrics$normality$pvalue, 0, 0.1),
              independence = quality_probability(metrics$independence$pvalue, 0, 0.1),
              q = metrics$q$status, q2 = metrics$q2$status)
  if (period %in% c(4, 12) && n > 0L) {
    first <- stats::start(series)[2L]
    mode <- result$provenance$mode_effective %||% "unknown"
    grades <- c(grades, quality_coherence(result$components, mode, period, first),
                quality_peaks(x$output$residuals$tsres, period))
    if (inherits(result, c("persephone_native_automatic_fit", "persephone_native_tramo_fit",
                           "persephone_native_restricted_fit"))) {
      grades["outliers"] <- quality_share(nrow(native_outlier_table(x)) / n, 0.03)
    }
    sa <- quality_component(x$output, "SeasonallyAdjusted", n)
    irregular <- quality_component(x$output, "Irregular", n)
    combined <- native_combined_grades(
      quality_component(x$output, "SeasonallyAdjusted", n, levels = TRUE),
      quality_component(x$output, "Irregular", n, levels = TRUE),
      period, first, mode %in% c("multiplicative", "log_additive"))
    grades[paste0("combined_", names(combined))] <- combined
    orders <- model$orders %||% model
    order <- diagnostic_number(orders[["d"]]) + diagnostic_number(orders[["bd"]])
    center <- isTRUE(model$mean_correction %||% model[["mean"]])
    probs <- quality_seasonality(sa, period, order, center)
    # Preserve a supplied test, including an explicit refusal. Only fill
    # absent tests, and keep the reporting thresholds separate from grading.
    reported <- function(test, p) {
      if (!is.na(test$source) || !is.finite(p)) return(test)
      test$pvalue <- p
      test$status <- diagnostic_classify(p, "residual")
      test$availability <- "available"
      test$source <- "native/model-scale SA"
      test
    }
    metrics$residual_qs <- reported(metrics$residual_qs, probs[["qs"]])
    metrics$residual_f <- reported(metrics$residual_f, probs[["seasonal_f"]])
    grades["sa_qs"] <- quality_probability(metrics$residual_qs$pvalue)
    grades["sa_f"] <- quality_probability(metrics$residual_f$pvalue)
    # Only a significant irregular contributes residual seasonality or
    # calendar tests. Its population SD must exceed 0.5% of the SA RMS.
    significant <- FALSE
    if (length(sa) && length(irregular)) {
      scale <- max(abs(c(sa, irregular)))
      if (scale > 0) {
        scaled <- irregular / scale
        significant <- sqrt(mean((scaled - mean(scaled))^2)) > 0.005 * sqrt(mean((sa / scale)^2))
      }
    }
    if (significant) {
      grades[c("irregular_qs", "irregular_f")] <- vapply(
        quality_seasonality(irregular, period, 0L, FALSE), quality_probability, "")
    }
    if (period == 12L) {
      # Residual trading-day effects in a model that already corrected
      # for them are graded at most Bad.
      corrected <- "TD" %in% x$output$external_regression$table$type ||
        "td" %in% model$selected_calendar$terms ||
        isTRUE(model$calendar$working_days) ||
        isTRUE(model$calendar$trading_days %in% c("working_days", "trading_days"))
      severe <- if (corrected) 0 else 0.001
      grades["td_sa"] <- quality_probability(metrics$td_sa_all$pvalue, severe)
      if (significant) grades["td_irregular"] <- quality_probability(metrics$td_i_all$pvalue, severe)
    }
  }
  wk <- native_wk_pvalues(x)
  if (length(wk)) grades[paste0("wk_", names(wk))] <- vapply(wk, diagnostic_classify, "", rule = "seats_wk")
  grade <- quality_summary(grades)
  if (is.na(metrics$quality$source)) {
    metrics$quality <- list(kind = "category", value = grade, status = "",
      availability = if (grade == "Undefined") "missing" else "available",
      source = "native")
  }
  # A native fit may also carry an explicitly requested quality.summary.
  # Only attach reconstructed grades when they explain the reported total.
  if (identical(metrics$quality$value, grade)) metrics$quality$grades <- grades
  metrics
}
