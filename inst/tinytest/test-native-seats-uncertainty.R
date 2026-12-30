# The selected model can have a deterministic trend. A missing conditional
# standard error must not discard the adjusted series or the point forecasts.
local({
  set.seed(4)
  t <- seq_len(144)
  invisible(rnorm(144))
  y <- ts(100 + 18 * cos(2 * pi * t / 12) + rnorm(144, sd = 3), 1949, frequency = 12)
  x <- perTramo(y, "rsa3", backend = "native")
  x$run()
  raw <- x$output
  expect_identical(raw$status, "ok")
  expect_identical(x$adjusted, raw$finalSA)
  expect_true(all(is.finite(x$forecasts$points$t)))
  expect_identical(length(x$forecasts$points$t), 24L)

  # Exercise the omission even on providers that select a different model.
  normalize <- function(fit) {
    persephone3:::normalize_native_tramo_result(fit, x$specification, y)
  }
  keep <- with(raw$final, component != "Trend" | information != "StdevForecast")
  raw$final <- raw$final[keep, , drop = FALSE]
  result <- normalize(raw)
  fc <- result$forecasts
  expect_identical(fc$points, x$forecasts$points)
  expect_null(result$seats_forecast_standard_errors$t)
  expect_null(fc$standard_errors$t)
  expect_identical(fc$standard_errors$y, x$forecasts$standard_errors$y)
  expect_identical(fc$standard_errors$sa, x$forecasts$standard_errors$sa)
  a <- fc$availability[fc$availability$component == "t", ]
  expect_identical(a$points, "available")
  expect_identical(a$standard_errors, "unavailable")
  expect_match(a$uncertainty_reason, "SEATS")

  # Optional uncertainty does not make duplicate or missing point rows valid.
  broken <- raw
  idx <- with(raw$merged, component == "Trend" & information == "Forecast")
  broken$merged <- raw$merged[!idx, , drop = FALSE]
  expect_error(normalize(broken), "Incomplete TRAMO-SEATS component rows")
  broken$merged <- rbind(raw$merged, raw$merged[idx, , drop = FALSE])
  expect_error(normalize(broken), "Incomplete TRAMO-SEATS component rows")
})
