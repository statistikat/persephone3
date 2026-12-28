if (requireNamespace("rjd3x13", quietly = TRUE) &&
    requireNamespace("rjd3tramoseats", quietly = TRUE)) {
  message("Convert live JDemetra+ snapshots for every stock template")
  for (method in c("x13", "tramoseats")) {
    templates <- if (method == "x13") c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c") else
      c("rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull")
    constructor <- if (method == "x13") perX13 else perTramo
    for (name in templates) {
      jd <- constructor(AirPassengers, template = name, backend = "rjd3")
      native <- constructor(AirPassengers, template = name, backend = "native")
      expect_identical(asNative(jd, run = FALSE)$params, native$params)
      expect_identical(asNative(jd$params, ts = AirPassengers, run = FALSE)$params, native$params)
    }
    jd <- constructor(AirPassengers, backend = "rjd3", arima = c(1, 1, 2, 0, 1, 1))
    orders <- asNative(jd, run = FALSE)$params$control$orders
    expect_equal(unname(orders), c(1, 1, 2, 0, 1, 1))
  }

  message("Saved fitted objects remain usable after native conversion")
  reference <- perX13(AirPassengers, backend = "rjd3", x11.fcasts = 6, transform.fun = "Log")
  invisible(reference$run())
  saved <- unserialize(serialize(reference, NULL))
  converted <- asNative(saved)
  direct <- perX13(AirPassengers, backend = "native", forecast = 6, transform.fun = "Log")
  invisible(direct$run())
  expect_identical(saved$backend, "rjd3")
  expect_identical(saved$params, reference$params)
  expect_identical(saved$adjusted, reference$adjusted)
  expect_identical(converted$backend, "native")
  expect_identical(converted$adjusted, direct$adjusted)
  calendar <- perCalendar(c("NEWYEAR", "EasterMonday"))
  ref_td <- perTd(AirPassengers, calendar = calendar, backend = "rjd3", test = "None")
  converted_td <- asNative(ref_td, run = FALSE)
  expect_identical(converted_td$context$td, ref_td$context$variables$REGS_TD)
  expect_identical(converted_td$context$test, "None")
  batch <- perBatch(list = list(A = saved, B = ref_td), method = "x13", backend = "rjd3")
  hts <- perHts(list = list(A = saved, B = ref_td), method = "x13", backend = "rjd3",
                aggregate_name = "Combined", weights = c(0.25, 0.75))
  for (x in list(batch, hts)) {
    result <- asNative(x, run = FALSE)
    expect_identical(result$components$A$params, converted$params)
    expect_identical(result$components$B$context, converted_td$context)
    expect_identical(x$components$A$backend, "rjd3")
    expect_identical(result$backend, "native")
  }
}

# Compare the estimated values with the same JVM math settings as the
# native X-13 and TRAMO reference fits. Structural checks above run in both.
if (requireNamespace("rjd3x13", quietly = TRUE) &&
    requireNamespace("rjd3tramoseats", quietly = TRUE) &&
    persephone3:::oracle_domain_allows("bridge", "test-conversion-parity.R")) {
  message("Convert live RSA0 fits with missing runs near the start and end")
  for (series in list(AirPassengers, UKgas)) {
    observed <- replace(series, c(2, 13, 16, 19, 20, length(series) - 1), NA_real_)
    for (constructor in list(perX13, perTramo)) {
      reference <- constructor(observed, template = "rsa0", backend = "rjd3")
      invisible(reference$run())
      native <- asNative(reference)
      expect_equal(native$adjusted, reference$adjusted, tolerance = 2e-8)
      expect_equal(native$output$residuals$tsres, reference$output$user_defined$residuals.tsres,
                   tolerance = 2e-8)
      expected <- reference$output$user_defined$y_ef
      actual <- native$result$forecasts$standard_errors$y
      expect_equal(as.numeric(actual)[seq_along(expected)], as.numeric(expected), tolerance = 2e-8)
    }
  }

  message("Compare inferred and calendar models with gaps and observed endpoints")
  for (series in list(AirPassengers, UKgas)) {
    positions <- if (stats::frequency(series) == 12) c(34, 35, 67) else
      c(2, 13, 16, 19, 20, length(series) - 1)
    observed <- replace(series, positions, NA_real_)
    for (method in c("x13", "tramoseats")) {
      constructor <- if (method == "x13") perX13 else perTramo
      templates <- if (method == "x13") c("rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c") else
        c("rsa1", "rsa2", "rsa3", "rsa4", "rsa5", "rsafull")
      for (template in templates) {
        reference <- constructor(observed, template = template, backend = "rjd3")
        invisible(reference$run())
        native <- asNative(reference)
        expected <- reference$output$user_defined
        actual <- native$result
        label <- paste(method, template, stats::frequency(series))
        expect_identical(native$ts, observed, info = label)
        expect_equal(native$output$residuals$tsres, expected$residuals.tsres,
                     tolerance = 2e-8, info = label)
        for (key in c("y", "sa", "t", "s", "i", "cal")) {
          expect_equal(actual$components[[key]], expected[[key]], tolerance = 2e-8, info = label)
          values <- expected[[paste0(key, "_f")]]
          points <- as.numeric(actual$forecasts$points[[key]])
          expect_equal(points[seq_along(values)], as.numeric(values), tolerance = 2e-8, info = label)
        }
        errors <- as.numeric(actual$forecasts$standard_errors$y)
        expect_equal(errors[seq_along(expected$y_ef)], as.numeric(expected$y_ef),
                     tolerance = 2e-8, info = label)
      }
    }
  }

  message("Preserve endpoint gaps and fitted domains across conversion")
  for (constructor in list(perX13, perTramo)) {
    series <- replace(AirPassengers, c(1:3, 16, 17, 35, 129, 142:144), NA_real_)
    reference <- constructor(series, "rsa3", backend = "rjd3",
                             estimate.type = "Excluding", estimate.n0 = 12L, estimate.n1 = 12L)
    invisible(reference$run())
    native <- asNative(reference)
    expect_identical(native$ts, series)
    expect_equal(tsp(native$adjusted), c(1949 + 3 / 12, 1960 + 8 / 12, 12))
    expect_equal(native$adjusted, reference$adjusted, tolerance = 2e-8)
    expect_equal(native$output$residuals$tsres, reference$output$user_defined$residuals.tsres,
                 tolerance = 2e-8)
    expect_equal(native$forecasts$points$y, reference$forecasts$points$y, tolerance = 2e-8)
    expect_equal(native$forecasts$standard_errors$y, reference$forecasts$standard_errors$y,
                 tolerance = 2e-8)

    reference <- constructor(series, "rsa3", backend = "rjd3",
                             basic.type = "Excluding", basic.n0 = 12L, basic.n1 = 12L)
    invisible(reference$run())
    native <- asNative(reference)
    expect_identical(native$ts, series)
    expect_equal(tsp(native$adjusted), c(1950 + 3 / 12, 1959 + 8 / 12, 12))
    expect_equal(native$adjusted, reference$adjusted, tolerance = 2e-8)
    expect_equal(native$forecasts$points$y, reference$forecasts$points$y, tolerance = 2e-8)
    expect_equal(native$forecasts$standard_errors$y, reference$forecasts$standard_errors$y,
                 tolerance = 2e-8)
  }
}
