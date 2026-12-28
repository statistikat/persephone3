auto_residual_td_reason <- "Trading-day effects remain in the adjusted series."

# Candidate validation under step 4 of AUTOMATIC_SEASONAL_ADJUSTMENT.md.
auto_quality <- function(fit, x, calendar, fixed_log = FALSE) {
  diagnostics <- list(fit_status = fit$result$status)
  failure <- function(reason) list(adjusted = NULL, reasons = reason, diagnostics = diagnostics)
  if (!identical(fit$result$status$code, "success"))
    return(failure("The engine did not report a successful fit."))

  adjusted <- tryCatch(release_observed(fit$result$components$sa, x), error = identity)
  if (inherits(adjusted, "error")) return(failure(conditionMessage(adjusted)))
  if (any(!is.finite(adjusted)))
    return(failure("The adjusted series lacks finite values across the observed span."))

  reasons <- character()
  # The opt-in fixed-log trial has always checked JD+ overall quality and
  # model-scale residual seasonality in addition to the local level screen.
  # Ordinary native fits retain their original selection rules.
  metrics <- diagnostic_metrics(fit, reporting = fixed_log)
  diagnostics$engine <- metrics
  # Include coefficient estimates for the calendar design, interventions,
  # and other retained terms alongside the series-level tests.
  regressors <- tryCatch(getRegressors(fit), error = identity)
  if (inherits(regressors, "error")) {
    diagnostics$regressor_error <- conditionMessage(regressors)
    reasons <- c(reasons, "The fitted regression coefficients could not be extracted.")
  } else diagnostics["regressors"] <- list(regressors)
  # Retain the actual test names. Friedman is a rank test and cannot be
  # reported as a seasonal F-test when the engine omits the latter.
  probs <- c(qs = metrics$residual_qs$pvalue, seasonal_f = metrics$residual_f$pvalue)
  source <- c(metrics$residual_qs$source, metrics$residual_f$source)
  missing <- is.na(probs)
  deterministic <- FALSE
  if (any(missing)) {
    local <- auto_seasonality_tests(adjusted)
    probs[missing] <- local[missing]
    names(probs)[missing] <- names(local)[missing]
    source[missing] <- "Persephone adjusted-series screen"
    deterministic <- auto_constant_increments(adjusted)
  }
  diagnostics$residual_seasonality <- data.frame(
    test = names(probs), pvalue = unname(probs), source = source,
    status = ifelse(is.na(probs), if (deterministic) "constant increments" else "unavailable",
                    ifelse(probs < 0.05, "detected", "not detected")),
    row.names = NULL)
  if (any(probs < 0.05, na.rm = TRUE))
    reasons <- c(reasons, "Seasonality remains in the adjusted series.")
  if (anyNA(probs) && !deterministic)
    reasons <- c(reasons, "Residual seasonality evidence is incomplete.")

  if (metrics$seasonality$value %in% c("None", "ProbablyNone"))
    reasons <- c(reasons, "The combined seasonal-irregular test questions identifiable seasonality.")
  if (metrics$quality$value %in% c("Bad", "Severe", "Error"))
    reasons <- c(reasons, paste("The engine reports overall quality", metrics$quality$value))
  if (is.na(metrics$independence$pvalue))
    reasons <- c(reasons, "The Ljung-Box test for residual autocorrelation is unavailable.")
  else if (metrics$independence$pvalue < 0.05)
    reasons <- c(reasons, "The Ljung-Box test detects residual autocorrelation.")

  diagnostics$calendar_check <- if (calendar == "none") "inapplicable" else metrics$td_sa_all$availability
  if (calendar != "none") {
    if (is.na(metrics$td_sa_all$pvalue))
      reasons <- c(reasons, "Residual trading-day evidence is unavailable.")
    else if (metrics$td_sa_all$pvalue < 0.05)
      reasons <- c(reasons, auto_residual_td_reason)
  }

  outliers <- tryCatch(diagnostic_outliers(fit), error = identity)
  if (is.null(outliers) || inherits(outliers, "error")) {
    diagnostics$outlier_status <- if (inherits(outliers, "error")) conditionMessage(outliers) else "unavailable"
    reasons <- c(reasons, "The fitted outlier inventory is unavailable.")
  } else {
    diagnostics$outlier_status <- "available"
    # Apply the same recent-period window to both engines.
    freq <- stats::frequency(x)
    k <- if (freq == 12) 5L else 3L
    last <- tail(release_periods(x), 1L)
    periods <- outlier_period_index(outliers$date, freq)
    outliers$recentout <- periods > last - k & periods <= last
    diagnostics$outliers <- outliers
    diagnostics$outlier_share <- nrow(outliers) / length(x)
    if (diagnostics$outlier_share >= 0.05)
      reasons <- c(reasons, "Outlier interventions account for at least 5% of the observation count.")
    if (anyNA(outliers$recentout))
      reasons <- c(reasons, "Some fitted outliers have no observation date.")
    if (any(outliers$recentout, na.rm = TRUE))
      reasons <- c(reasons, "An outlier near the end of the series needs interpretation.")
  }

  if (all(x >= 0) && any(adjusted < 0))
    reasons <- c(reasons, "The adjustment produces negative levels from nonnegative observations.")
  if (fit$method == "x13") {
    if (isTRUE(metrics$q$value >= 1))
      reasons <- c(reasons, "The X-11 composite quality statistic Q is at least 1.")
  } else {
    changed <- fit$output$model_changed
    diagnostics$seats_model_changed <- if (is.logical(changed) && length(changed) == 1L) changed else NA
    if (isTRUE(diagnostics$seats_model_changed))
      reasons <- c(reasons, "SEATS modified the preprocessing model for decomposition.")
  }
  list(adjusted = adjusted, reasons = reasons, diagnostics = diagnostics)
}
