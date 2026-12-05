td <- genTd(firstYear = 1949, lastYear = 1962, hd = character())[[3]][, 1:6]
for (constructor in list(perX13, perTramo)) {
  fit <- constructor(AirPassengers, "rsa0", backend = "native", td = td, td.test = "None")
  fit$run()
  table <- getTradingDaysTable(fit)
  expect_equal(nrow(table), 8L)
  expect_identical(fit$result$components$y, AirPassengers)
  if (requireNamespace("rjd3x13", quietly = TRUE) &&
      requireNamespace("rjd3tramoseats", quietly = TRUE)) {
    reference <- constructor(AirPassengers, "rsa0", backend = "rjd3", td = td, td.test = "None")
    reference$run()
    ref <- getTradingDaysTable(reference)
    expect_true(max(abs(table$Coef[1:6] - ref$Coef[1:6])) < 0.001)
  }
}

q <- stats::aggregate(AirPassengers, nfrequency = 4, FUN = sum)
qt <- genTd(4, 1949, 1962, hd = character())[[3]][, 1:2]
for (constructor in list(perX13, perTramo)) {
  fit <- constructor(q, "rsa0", backend = "native")
  fit$updateParams(td = qt, td.test = "None")
  fit$run()
  expect_equal(nrow(getTradingDaysTable(fit)), 3L)
  expect_true(all(is.finite(fit$forecasts$points$y)))
}

tree <- perHts(list = list(a = AirPassengers, b = 2 * AirPassengers, total = 3 * AirPassengers),
               groups = list(total = c("a", "b")), method = "x13", template = "rsa0",
               backend = "native", td = td, td.test = "None")
tree$run()
expect_true(all(vapply(tree$components, function(node) nrow(getTradingDaysTable(node)) == 8L, TRUE)))

# A generated calendar extends into the forecast even when its original
# modelling context was prepared only over the observed span.
calendar <- structure(list(days = list(), mean_correction = TRUE),
                      class = c("JD3_CALENDAR", "JD3_CALENDARDEFINITION"))
fit <- perTd(AirPassengers, calendar = calendar, method = "tramoseats",
             template = "rsa0", backend = "native", test = "None")
fit$run()
expect_equal(length(fit$forecasts$points$y), 24L)
expect_true(all(is.finite(fit$forecasts$points$y)))

# A known level-scale effect is retained alongside a general user variable.
set.seed(583)
weekday <- ts(rnorm(168), start = 1949, frequency = 12)
campaign <- ts(rnorm(168), start = 1949, frequency = 12)
signal <- AirPassengers + window(50 * weekday - 25 * campaign, end = end(AirPassengers))
for (constructor in list(perX13, perTramo)) {
  fit <- constructor(signal, "rsa0", backend = "native", td = weekday, user = list(campaign = campaign),
                     transform.fun = "None", arima = "(0 1 1)(0 1 1)")
  fit$run()
  coefficients <- fit$output$external_regression$table
  expect_true(abs(coefficients$value[coefficients$type == "TD"] - 50) < 4)
  expect_true(abs(coefficients$value[coefficients$type == "USER"] + 25) < 4)
  components <- fit$result$components
  expect_equal(components$sa + components$s, signal, tolerance = 1e-8)
}

# The wrapper exposes the same estimates, covariance and forecasts as direct
# rkalos callers get for the same dated design and template.
for (method in c("x13", "tramoseats")) {
  if (method == "x13") {
    direct <- rkalos::native_x13_estimated_fit(AirPassengers, td = td)
    object <- perX13(AirPassengers, "rsa0", td = td, td.test = "None", backend = "native")
  } else {
    direct <- rkalos::native_tramoseats_fit(AirPassengers, td = td)
    object <- perTramo(AirPassengers, "rsa0", td = td, td.test = "None", backend = "native")
  }
  object$run()
  expect_identical(object$output$external_regression$table, direct$external_regression$table)
  expect_identical(object$output$external_regression$covariance, direct$external_regression$covariance)
  expect_identical(object$output$finalSA, direct$finalSA)
  forecast_y <- function(fit) {
    if (method == "x13") return(fit$preadjustment$tables$a1a)
    fit$merged$values[[which(fit$merged$component == "Series" & fit$merged$information == "Forecast")]]
  }
  expect_identical(forecast_y(object$output), forecast_y(direct))
}
