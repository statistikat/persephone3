library(persephone3)

# Trim observations to start in different quarters and retain their real dates.
quarterly <- stats::aggregate(AirPassengers, nfrequency = 4)
inputs <- list(quarterly, window(quarterly, start = c(1951, 2)),
               window(quarterly, start = c(1950, 3)),
               window(quarterly, start = c(1950, 4)))
templates <- list(perX13 = c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c"),
                  perTramo = c("rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull"))
for (series in inputs) {
  forecast_start <- tail(time(series), 1) + 1 / frequency(series)
  for (method in names(templates)) {
    horizon <- if (method == "perX13") 4L else 8L
    for (preset in templates[[method]]) {
      id <- paste(method, preset, paste(start(series), collapse = " Q"))
      fit <- do.call(method, list(series, template = preset, backend = "native"))
      fit$run()
      result <- fit$result
      expect_identical(result$status$code, "success", info = id)
      expect_identical(tsp(result$components$sa), tsp(series), info = id)
      expect_true(all(is.finite(result$components$sa)), info = id)
      expect_equal(as.numeric(time(result$forecasts$points$y)[1L]), as.numeric(forecast_start), info = id)
      expect_identical(length(result$forecasts$points$y), horizon, info = id)
      expect_identical(frequency(result$forecasts$points$y), 4, info = id)
      errors <- result$forecasts$standard_errors$y
      expect_identical(length(errors), 4L, info = id)
      expect_identical(start(errors), start(result$forecasts$points$y), info = id)
      expect_true(all(is.finite(errors) & errors > 0), info = id)
      expect_identical(frequency(result$diagnostics$residuals$tsres), 4, info = id)
    }
  }
}

# A strong working-day signal checks the fitted quarterly calendar columns.
boundaries <- seq(as.Date("1990-04-01"), by = "3 months", length.out = 97L)
working_days <- vapply(seq_len(96L), function(i) {
  days <- seq(boundaries[i], boundaries[i + 1L] - 1L, by = "day")
  weekend <- as.POSIXlt(days)$wday %in% c(0L, 6L)
  sum(!weekend) - 2.5 * sum(weekend)
}, numeric(1L))
set.seed(7280L)
noise <- as.numeric(arima.sim(model = list(ar = 0.55), n = length(working_days), sd = 0.009))
quarter <- ts(exp(5 + seq_along(working_days) * 0.002 + rep(c(0.15, -0.10, 0.21, -0.18), 24L) +
                  0.012 * working_days + noise), start = c(1990, 2), frequency = 4)
calendar_presets <- list(perX13 = c("rsa2c", "rsa4", "rsa5c"),
                         perTramo = c("rsa2", "rsa4", "rsa5", "rsafull"))
for (method in names(calendar_presets)) {
  for (preset in calendar_presets[[method]]) {
    fit <- do.call(method, list(quarter, template = preset, backend = "native"))
    fit$run()
    calendar <- fit$result$components$cal
    expect_identical(tsp(calendar), tsp(quarter), info = paste(method, preset))
    expect_true(any(abs(calendar - 1) > 0.01), info = paste(method, preset))
    future <- fit$result$forecasts$points$cal
    expect_identical(length(future), 4L, info = paste(method, preset))
    expect_identical(start(future), start(fit$result$forecasts$points$y), info = paste(method, preset))
    expect_true(any(abs(future - 1) > 0.01), info = paste(method, preset))
  }
}
