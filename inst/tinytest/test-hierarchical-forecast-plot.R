# The original-scale direct forecast belongs to the plotted aggregate.
# Smoothing may change the observed grid only, never the forecast dates.
local({
  classic <- perHts(a = AirPassengers, b = 0.2 * AirPassengers + 15,
                    method = "x13", backend = "native")
  grouped <- perHts(a = UKgas, b = 0.2 * UKgas + 15, c = 2 * UKgas,
                    ab = 1.2 * UKgas + 15, ac = 3 * UKgas,
                    groups = list(ab = c("a", "b"), ac = c("a", "c")),
                    method = "tramoseats", backend = "native")
  expect_false("Forecasts" %in% plot(grouped, series = "ab")$x$attrs$labels)
  classic$run()
  grouped$run()
  for (name in c("", "ab", "ac")) {
    h <- if (nzchar(name)) grouped else classic
    agg <- if (nzchar(name)) name else NULL
    model <- if (nzchar(name)) h$getComponent(agg) else h
    fc <- model$forecastsDirect
    point <- as.numeric(fc$points$y)
    se <- as.numeric(fc$standard_errors$y)
    # TRAMO/SEATS can supply only the first year of standard errors.
    expect_true(length(se) > 1L)
    lower <- upper <- rep(NA_real_, length(point))
    lower[seq_along(se)] <- point[seq_along(se)] - 1.96 * se
    upper[seq_along(se)] <- point[seq_along(se)] + 1.96 * se
    dates <- seq(if (nzchar(name)) as.Date("1987-01-01") else as.Date("1961-01-01"),
                 by = if (nzchar(name)) "quarter" else "month", length.out = length(point))
    expect_true("Forecasts" %in% plot(h, series = agg)$x$attrs$labels)
    for (mode in list(FALSE, TRUE, "spline")) {
      dy <- plot(h, series = agg, smooth = mode, forecasts = TRUE)
      expect_true("Forecasts" %in% dy$x$attrs$labels)
      values <- attr(dy$x, "data")
      expect_equal(tail(values$forecast, length(point)), point, tolerance = 0)
      expect_equal(tail(values$lowerci, length(point)), lower, tolerance = 0)
      expect_equal(tail(values$upperci, length(point)), upper, tolerance = 0)
      expect_identical(substr(tail(values[[1]], length(point)), 1, 10), as.character(dates))

      traces <- plotly::plotly_build(plot(h, series = agg, smooth = mode,
                                          forecasts = TRUE, plotEngine = "plotly"))$x$data
      line <- Filter(function(t) identical(t$name, "Forecasts"), traces)
      expect_equal(length(line), 1L)
      if (length(line)) {
        expect_identical(line[[1]]$line$dash, "dash")
        expect_equal(as.numeric(line[[1]]$y), point, tolerance = 0)
        expect_equal(as.character(line[[1]]$x), as.character(dates))
      }
      band <- which(vapply(traces, function(t) identical(t$fill, "tonexty"), TRUE))
      expect_equal(length(band), 1L)
      if (length(band)) {
        expect_equal(as.numeric(traces[[band]]$y), lower[seq_along(se)], tolerance = 0)
        expect_equal(as.numeric(traces[[band - 1L]]$y), upper[seq_along(se)], tolerance = 0)
      }
    }

    hidden <- plot(h, series = agg, forecasts = FALSE, smooth = TRUE)
    expect_false("Forecasts" %in% hidden$x$attrs$labels)
    hidden <- plotly::plotly_build(plot(h, series = agg, plotEngine = "plotly", forecasts = FALSE))
    expect_false(any(vapply(hidden$x$data, function(t) {
      identical(t$name, "Forecasts") || identical(t$fill, "tonexty")
    }, TRUE)))
  }

  # Indirect-only fits have no direct aggregate forecast to draw.
  h <- perHts(a = AirPassengers, b = AirPassengers, total = 2 * AirPassengers,
              groups = list(total = c("a", "b")), adjustment = "indirect",
              method = "x13", backend = "native")
  h$run()
  expect_false("Forecasts" %in% plot(h, forecasts = TRUE)$x$attrs$labels)
  p <- plotly::plotly_build(plot(h, forecasts = TRUE, plotEngine = "plotly"))
  expect_false(any(vapply(p$x$data, function(t) identical(t$name, "Forecasts"), TRUE)))

  # Older results may have point forecasts only. Neither plotting engine
  # should invent an interval or pass the forecasts option to Plotly.
  y <- AirPassengers
  line_only <- structure(list(
    ts = y, adjustedDirect = y, adjustedIndirect = y,
    output = list(user_defined = list(y_f = ts(1:3, start = c(1961, 1), frequency = 12)))
  ), class = "hierarchicalTimeSeries")
  dy <- plot(line_only, smooth = TRUE, showOutliers = FALSE)
  expect_equal(tail(attr(dy$x, "data")$forecast, 3), as.numeric(1:3))
  expect_false(isTRUE(dy$x$attrs$customBars))
  build <- function(on) plotly::plotly_build(plot(
    line_only, showOutliers = FALSE, forecasts = on, plotEngine = "plotly"))
  expect_silent(build(TRUE))
  expect_silent(build(FALSE))
  traces <- build(TRUE)$x$data
  expect_true(any(vapply(traces, function(t) identical(t$name, "Forecasts"), TRUE)))
  expect_false(any(vapply(traces, function(t) identical(t$fill, "tonexty"), TRUE)))
})
