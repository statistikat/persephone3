# A line-only trace needs adjacent finite values. A single forecast
# needs a marker even when observations are drawn without markers.
local({
  for (fit in list(perX13, perTramo)) {
    for (n in 1:3) {
      y <- if (n == 3L) UKgas else AirPassengers
      x <- fit(y, template = "rsa0", forecast = n, backend = "native")
      x$run()
      points <- as.numeric(x$forecasts$points$y)
      expect_identical(length(points), n)
      plain <- plot(x)
      if (n == 1L) expect_true(isTRUE(plain$x$attrs$series$Forecasts$drawPoints))
      for (smooth in list(TRUE, FALSE, "spline")) {
        dy <- plot(x, smooth = smooth)
        v <- attr(dy$x, "data")$ppm_y_f
        at <- which(is.finite(v))
        expect_true(length(at) >= n && all(diff(at) == 1L))
        expect_equal(v[at[c(1L, length(at))]], points[c(1L, n)], tolerance = 0)
        if (n == 1L) expect_true(isTRUE(dy$x$attrs$series$Forecasts$drawPoints))
        p <- plotly::plotly_build(plot(x, smooth = smooth, plotEngine = "plotly"))
        lines <- Filter(function(t) identical(t$name, "Forecasts"), p$x$data)
        expect_identical(length(lines), 1L)
        if (length(lines) == 1L) {
          line <- lines[[1L]]
          at <- which(is.finite(line$y))
          expect_true(length(at) >= n && all(diff(at) == 1L))
          expect_equal(as.numeric(line$y[at[c(1L, length(at))]]), points[c(1L, n)], tolerance = 0)
          if (n == 1L) expect_true(grepl("markers", line$mode))
        }
      }
    }
  }

  # A shorter uncertainty horizon must not truncate the forecast.
  x <- perTramo(AirPassengers, template = "rsa0", backend = "native")
  x$run()
  point <- as.numeric(x$forecasts$points$y)
  se <- as.numeric(x$forecasts$standard_errors$y)
  expect_true(length(se) > 0L && length(se) < length(point))
  dy <- plot(x)
  expect_false(isTRUE(dy$x$attrs$customBars))
  v <- attr(dy$x, "data")
  expect_equal(tail(v$y_f, length(point)), point, tolerance = 0)
  expect_equal(sum(is.finite(v$lowerci)), length(se))
  expect_false("Forecasts" %in% plot(x, forecasts = FALSE)$x$attrs$labels)

  # Older fitted results can lack forecast standard errors altogether.
  y <- AirPassengers
  old <- structure(list(ts = y, output = list(user_defined = list(
    y = y, t = y, sa = y, y_f = ts(1:3, start = 1961, frequency = 12)))),
    class = "persephoneSingle")
  dy <- plot(old, smooth = FALSE, showOutliers = FALSE)
  expect_true("Forecasts" %in% dy$x$attrs$labels)
  expect_false("Confidence Band" %in% dy$x$attrs$labels)
  expect_false("Forecasts" %in% plot(old, forecasts = FALSE, showOutliers = FALSE)$x$attrs$labels)
})
