# Read the Kalos-owned JVM corpus from the pinned R package.
helper <- new.env(parent = baseenv())
sys.source(system.file("tinytest/helpers/fixtures.R", package = "rkalos", mustWork = TRUE), helper)
path <- system.file("tinytest/fixtures/native/tramo-seats-bridge/rsa0-x86_64.txt",
                    package = "rkalos", mustWork = TRUE)
records <- readLines(path)
cases <- split(records, cumsum(startsWith(records, "case ")))
keys <- c(Series = "y", Trend = "t", SeasonallyAdjusted = "sa", Seasonal = "s", Irregular = "i")
domain <- function(value) c(start(value), end(value), frequency(value))
first_year <- function(value) window(value, end = time(value)[frequency(value)])
count <- 0L
for (case in cases) {
  input <- strsplit(case[2L], " ", fixed = TRUE)[[1L]]
  series <- ts(helper$fixture_hex_doubles(input[-seq_len(4L)]),
               start = as.integer(input[2:3]), frequency = 12)
  x <- perTramo(series, "rsa0", backend = "native")
  x$run()
  expect_identical(x$result$status$code, "success")
  expect_identical(x$result$method, "tramoseats")
  # Effective-horizon echo pass-through (m28-p3echo, rkalos >= 0.1.0.9040):
  # the envelope carries the kernel's own integer counts, never recomputed.
  expect_identical(x$result$provenance[c("effective_backcast", "effective_forecast")],
                   x$output[c("effective_backcast", "effective_forecast")], info = case[1L])
  expect_identical(x$forecasts$standard_errors$y, first_year(x$output$series_forecast_stdev), info = case[1L])
  expect_identical(x$forecasts$availability$standard_errors[1L], "partial_horizon", info = case[1L])
  expect_identical(x$result$components$cal, 0 * series)
  expect_identical(x$forecasts$points$cal, first_year(0 * x$forecasts$points$y))
  for (line in case[startsWith(case, "merged ")]) {
    row <- strsplit(line, " ", fixed = TRUE)[[1L]]
    key <- keys[[row[2L]]]
    value <- if (row[3L] == "Value") x$result$components[[key]] else x$forecasts$points[[key]]
    expect_identical(as.integer(start(value)), as.integer(row[4:5]))
    expect_identical(as.numeric(value), helper$fixture_hex_doubles(row[-seq_len(6L)]), info = case[1L])
    count <- count + length(value)
  }
}
expect_identical(c(length(cases), count), c(6L, 3960L))

x <- perTramo(AirPassengers, "rsa0", backend = "native")
x$run()
saved <- x$result
expect_identical(x$adjusted, x$output$finalSA)
expect_identical(diagnosticsTable(x)$arimaMdl, "(0 1 1)(0 1 1)")
expect_false(diagnosticsTable(x)$logTransform)
expect_identical(x$getRegressors()$value, x$output$model$mean_coefficient)
expect_identical(nrow(x$getOutliers()), 0L)
expect_true(any(grepl("TRAMO / SEATS", capture.output(summary(x)), fixed = TRUE)))
expect_identical(x$forecasts$standard_errors$y, first_year(x$output$series_forecast_stdev))
expect_identical(x$forecasts$availability$standard_errors[1L], "partial_horizon")
expect_identical(length(x$result$seats_forecast_standard_errors$y), 24L)
expect_false(identical(x$forecasts$standard_errors$y, x$result$seats_forecast_standard_errors$y))
# The original-series chart draws intervals from the fitted TRAMO model.
series <- x$hchart()$x$hc_opts$series
band <- series[[match("confidence interval", vapply(series, "[[", character(1), "name"))]]$data
expect_identical(vapply(band, "[[", numeric(1), "low"),
                 as.numeric(x$forecasts$points$y - 1.96 * x$forecasts$standard_errors$y))
expect_identical(vapply(band, "[[", numeric(1), "high"),
                 as.numeric(x$forecasts$points$y + 1.96 * x$forecasts$standard_errors$y))
# Defaults 0/24 as LIVE-recorded integers (capture m28-p3echo-probe-capture:
# all 67 default route cases echo 0L/24L; hex 00000000/00000018).
expect_identical(x$result$provenance$effective_backcast, 0L)
expect_identical(x$result$provenance$effective_forecast, 24L)
expect_identical(unserialize(serialize(x$result, NULL)), x$result)
expect_error(x$updateParams(forecast = 1.25), "whole number")
expect_error(x$updateParams(log = TRUE), "tramo_seats_fit.templates")
expect_false(x$is_stale)
expect_identical(x$result, saved)
expect_error(perTramo(AirPassengers, "rsa6", backend = "native"))
expect_error(perTramo(ts(as.numeric(UKgas), frequency = 6), "rsa0", backend = "native"), "monthly_only")
x$updateParams(forecast = 0L, backcast = 3L)
expect_true(x$is_stale)
expect_identical(x$result, saved)
x$run()
expect_null(x$forecasts)
expect_true(any(x$output$merged$information == "Backcast"))
expect_false(x$is_stale)
expect_false(identical(x$result$provenance$request_fingerprint, saved$provenance$request_fingerprint))
# The echo states what RAN: three backcast months executed, zero forecast
# months (forecasts NULL above) -- live 3L/0L (m28-p3echo capture).
expect_identical(x$result$provenance$effective_backcast, 3L)
expect_identical(x$result$provenance$effective_forecast, 0L)
# Override 3/-1 -> converted months 3L/12L (live capture; the -1 year request
# reaches the envelope already converted, matching the automatic envelope).
ov <- perTramo(AirPassengers, "rsa0", backend = "native")
ov$updateParams(backcast = 3L, forecast = -1L)
ov$run()
expect_identical(ov$result$provenance$effective_backcast, 3L)
expect_identical(ov$result$provenance$effective_forecast, 12L)
expect_identical(ov$result$provenance[c("effective_backcast", "effective_forecast")],
                 ov$output[c("effective_backcast", "effective_forecast")])
ov$updateParams(backcast = 0L, forecast = -2L)
ov$run()
expect_identical(length(ov$forecasts$points$cal), 24L)
expect_identical(ov$forecasts$standard_errors$y, ov$output$series_forecast_stdev)
expect_false(identical(ov$result$provenance$request_fingerprint, saved$provenance$request_fingerprint))

h <- perHts(a = AirPassengers, b = AirPassengers, method = "tramoseats",
            template = "rsa0", backend = "native")
h$run()
expect_identical(h$result$components$sa, h$adjustedDirect)
expect_identical(as.numeric(h$adjustedIndirect), 2 * as.numeric(saved$components$sa))
expect_identical(domain(h$adjustedIndirect), domain(saved$components$sa))
expect_equal(h$forecastsIndirect$points$y, 2 * saved$forecasts$points$y, tolerance = 0)
expect_true(all(vapply(h$forecastsIndirect$standard_errors, is.null, logical(1))))

if (requireNamespace("rjd3tramoseats", quietly = TRUE)) {
  reference <- perTramo(AirPassengers, "rsa0", backend = "rjd3")
  reference$run()
  expect_identical(as.numeric(saved$components$cal), as.numeric(reference$output$user_defined$cal))
  expect_identical(domain(saved$components$cal), domain(reference$output$user_defined$cal))
  expect_identical(saved$forecasts$points$cal, reference$forecasts$points$cal)
  target_se <- reference$forecasts$standard_errors$y
  expect_identical(domain(saved$forecasts$standard_errors$y), domain(target_se))
  expect_true(all(abs(saved$forecasts$standard_errors$y - target_se) <= 2e-8 * (1 + abs(target_se))))
  for (key in unname(keys)) {
    expect_identical(as.numeric(saved$components[[key]]), as.numeric(reference$result$components[[key]]))
    # rjd3 reconstructs tsp from its start and length. The R input's end
    # can round one ULP differently while identifying the same final month.
    expect_identical(domain(saved$components[[key]]), domain(reference$result$components[[key]]))
    expect_identical(as.numeric(saved$forecasts$points[[key]]), as.numeric(reference$forecasts$points[[key]]))
    expect_identical(tsp(saved$forecasts$points[[key]]), tsp(reference$forecasts$points[[key]]))
    column <- if (key == "y") "series" else key
    target <- reference$output$decomposition$stochastics[[column]]$fcasts.stde
    expect_identical(as.numeric(saved$seats_forecast_standard_errors[[key]]), as.numeric(target))
    expect_identical(tsp(saved$seats_forecast_standard_errors[[key]]), tsp(target))
  }
}
