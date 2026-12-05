# A fixed order or transformation can be supplied along with external inputs.
# Fit that RegARIMA model jointly, then pass the linearized series and the
# fitted model to the Kalos decomposition kernels.
native_regarima_fit <- function(series, spec, method, columns, td_names, control, pilot) {
  f <- frequency(series)
  model <- pilot$model
  orders <- control$orders %||% model$orders %||%
    unlist(model[c("p", "d", "q", "bp", "bd", "bq")])
  use_log <- switch(control$transform %||% "auto", none = FALSE, log = TRUE, auto = isTRUE(model$log))
  if (use_log && any(series <= 0)) stop("Log transformation requires positive observations.", call. = FALSE)
  design <- if (length(columns)) rkalos::prepare_inputs(series, regressors = columns)$regressors
  transformed <- if (use_log) log(series) else series
  fit <- stats::arima(transformed, order = unname(orders[1:3]),
    seasonal = list(order = unname(orders[4:6]), period = f), xreg = design,
    include.mean = FALSE, method = "ML", optim.control = list(maxit = 500))
  if (fit$code != 0L) stop("External RegARIMA fit did not converge.", call. = FALSE)
  narm <- sum(orders[c(1, 3, 4, 6)])
  beta <- setNames(fit$coef[narm + seq_along(columns)], names(columns))
  effect <- if (length(columns)) drop(design %*% beta) else 0
  adjusted <- if (use_log) series / exp(effect) else series - effect
  dates <- function(x) ts(x, start = start(series), frequency = f)
  mode <- if (use_log) "multiplicative" else "additive"
  coef <- function(prefix) unname(fit$coef[grepl(paste0("^", prefix, "[0-9]+$"), names(fit$coef)) &
    seq_along(fit$coef) <= narm])
  parameters <- list(ar = -coef("ar"), ma = coef("ma"), sar = -coef("sar"), sma = coef("sma"))
  model <- c(as.list(orders), list(orders = orders, log = use_log, mean_correction = FALSE,
    mean_coefficient = NA_real_, coefficients = parameters, phi = parameters$ar,
    theta = parameters$ma, bphi = parameters$sar, btheta = parameters$sma))
  count <- function(n) as.integer(if (n < 0) -n * f else n)
  nf <- count(spec$forecast)
  nb <- count(spec$backcast)
  residuals <- list(tsres = fit$residuals, ser = sqrt(fit$sigma2))
  likelihood <- list(log_likelihood = fit$loglik, effective_observations = fit$nobs)
  neutral <- function(y) y * 0 + as.integer(use_log)
  if (method == "tramoseats") {
    output <- rkalos::seats_from_tramo(adjusted, ssq = fit$sigma2 * fit$nobs,
      effective = fit$nobs, estimated = length(fit$coef), d = orders["d"], bd = orders["bd"],
      phi = parameters$ar, theta = parameters$ma, bphi = parameters$sar, btheta = parameters$sma,
      log = use_log, mean_correction = FALSE, forecast = nf, backcast = nb)
    if (!identical(output$status, "ok")) stop("Native SEATS decomposition: ", output$status, call. = FALSE)
    observed <- output$merged[output$merged$information == "Value", ]
    get_value <- function(key) observed$values[[match(key, observed$component)]]
    output$finalTrend <- get_value("Trend")
    output$finalSA <- get_value("SeasonallyAdjusted")
    output$finalSeasonal <- get_value("Seasonal")
    output$finalIrregular <- get_value("Irregular")
    output$calendar_effect <- neutral(series)
    future <- output$merged[output$merged$information == "Forecast" & output$merged$component == "Series", ]
    if (nrow(future)) output$calendar_effect_forecast <- neutral(future$values[[1]])
    class(output) <- c("native_tramoseats_fit", "list")
  } else {
    # Prediction on the corrected scale uses the ARIMA part of the fitted
    # state space. Its mean is zero after removing the fitted regressors.
    predict_state <- function(model, n) {
      if (!n) return(numeric())
      prediction <- stats::KalmanForecast(n, model)$pred
      if (use_log) exp(prediction) else prediction
    }
    future <- predict_state(fit$model, nf)
    past <- numeric()
    if (nb) {
      reverse <- stats::arima(rev(if (use_log) log(adjusted) else adjusted),
        order = unname(orders[1:3]), seasonal = list(order = unname(orders[4:6]), period = f),
        fixed = unname(fit$coef[seq_len(narm)]), include.mean = FALSE, transform.pars = FALSE)
      past <- rev(predict_state(reverse$model, nb))
    }
    extended <- ts(c(past, adjusted, future), start = tsp(series)[1] - nb/f, frequency = f)
    # The pinned rkalos release exposes the pass-level automatic X-11 selector
    # through its namespace. Its inputs are a complete extended series and the
    # two extension lengths in observations.
    selection <- getFromNamespace("native_x11_selection_pass", "rkalos")(extended,
      requests = rep("x11default", f), policy = spec$sigma_policy %||% "legacy",
      trend_length = 0L, forecast = nf, backcast = nb, mode = mode)
    if (!identical(selection$status, "available")) stop("Native X-11 decomposition: ", selection$status, call. = FALSE)
    d <- selection$d$tables
    obs <- function(x) window(x, start = start(series), end = end(series))
    fc <- function(x) if (nf) window(x, start = tsp(series)[2] + 1/f)
    tables <- list(d11final = obs(d$D11), d12final = obs(d$D12), d13final = obs(d$D13),
      d16 = obs(d$D10), d18 = neutral(series), d11a = fc(d$D11), d12a = fc(d$D12),
      d16a = fc(d$D10), d18a = if (nf) neutral(fc(d$D10)))
    output <- list(status = "available", mode_effective = mode, effective_backcast = nb,
      effective_forecast = nf, template = spec$template, selection = selection,
      preadjustment = list(tables = list(a1 = adjusted, a1a = fc(extended))),
      finals = list(tables = tables), results = list(d10 = d$D10),
      finalTrend = tables$d12final, finalSA = tables$d11final, finalIrregular = tables$d13final,
      irregular_forecast = if (nf) list(status = "available", values = as.numeric(fc(d$D13))))
    class(output) <- c("persephone_native_x13_automatic_fit", "list")
  }
  output$scope <- "external_regarima"
  output$series <- adjusted
  output$mode <- mode
  output$model <- model
  output$residuals <- residuals
  output$likelihood <- likelihood
  idx <- narm + seq_along(columns)
  df <- fit$nobs - length(fit$coef)
  if (df <= 1) stop("Insufficient degrees of freedom for external regression.", call. = FALSE)
  covariance <- if (length(idx)) fit$var.coef[idx, idx, drop = FALSE] * fit$nobs / df else matrix(numeric(), 0, 0)
  dimnames(covariance) <- list(names(columns), names(columns))
  output$external_regression <- native_external_record(beta, covariance, df - 1L, columns,
    td_names, adjusted, use_log)
  output
}
