message("Archived quarterly RSA0 fits with internal missing observations")
for (method in c("x13", "tramoseats")) {
  path <- system.file("tinytest", "fixtures", "backend", "extended-v1",
                      paste0(method, "-4-missing-internal.rds"), package = "persephone3")
  fixture <- readRDS(path)
  fit <- asNative(fixture$specification, ts = fixture$input, context = fixture$context)
  user <- fixture$raw_result$user_defined
  expect_identical(fit$ts, fixture$input)
  expect_true(all(is.finite(fit$adjusted)))
  expect_equal(fit$output$residuals$tsres, user$residuals.tsres, tolerance = 2e-8)
  for (key in c("y", "sa", "t", "s", "i", "cal")) {
    expect_equal(fit$result$components[[key]], user[[key]], tolerance = 2e-8, info = key)
    expected <- user[[paste0(key, "_f")]]
    actual <- fit$result$forecasts$points[[key]]
    expect_equal(as.numeric(actual)[seq_along(expected)], as.numeric(expected),
                 tolerance = 2e-8, info = paste(key, "forecast"))
  }
  errors <- fit$result$forecasts$standard_errors$y
  expect_equal(as.numeric(errors)[seq_along(user$y_ef)], as.numeric(user$y_ef), tolerance = 2e-8)
}

message("Endpoint gaps are removed before the basic sample is selected")
series <- replace(AirPassengers, c(1:3, 32, 142:144), NA_real_)
for (constructor in list(perX13, perTramo)) {
  fit <- constructor(series, "rsa3", backend = "native", basic.type = "Excluding",
                     basic.n0 = 12L, basic.n1 = 12L, userdefined = "sa")
  invisible(fit$run())
  sample <- stats::window(series, start = c(1950, 4), end = c(1959, 9))
  direct <- constructor(sample, "rsa3", backend = "native")
  invisible(direct$run())
  expect_identical(fit$ts, series)
  expect_equal(fit$adjusted, direct$adjusted)
  expect_equal(fit$output$user_defined$sa, direct$adjusted)
  expect_equal(stats::start(fit$forecasts$points$y), c(1959, 10))
  expect_error(constructor(replace(series, 6, NA_real_), "rsa0", backend = "native",
                           estimate.type = "Last", estimate.n1 = 120L),
               "span must include all missing")
}
