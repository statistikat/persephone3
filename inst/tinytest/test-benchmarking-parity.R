if (requireNamespace("rjd3x13", quietly = TRUE) &&
    requireNamespace("rjd3tramoseats", quietly = TRUE)) {
  message("Compare native benchmarks, weights, bias corrections and forecast targets")
  keys <- paste0("benchmarking.", c("original", "target", "result"))
  partial <- stats::window(AirPassengers, start = c(1949, 4), end = c(1960, 10))
  for (constructor in list(perX13, perTramo)) {
    for (series in list(partial, UKgas)) {
      for (options in list(list(),
        list(benchmarking.rho = .9, benchmarking.lambda = .5,
             benchmarking.bias = "Additive", benchmarking.forecast = TRUE),
        list(benchmarking.rho = -.4, benchmarking.lambda = 1.5,
             benchmarking.bias = "Multiplicative", benchmarking.target = "Original"))) {
        reference <- do.call(constructor, c(list(series, template = "rsa4", backend = "rjd3",
          userdefined = keys, benchmarking.enabled = TRUE), options))
        invisible(reference$run())
        native <- asNative(reference)
        for (key in keys)
          expect_equal(native$output$user_defined[[key]], reference$output$user_defined[[key]],
                       tolerance = 2e-8, info = key)
      }
    }
  }
  # The target extends by one year even when X-11 requests a shorter span.
  reference <- perX13(partial, "rsa0", backend = "rjd3", userdefined = keys,
    benchmarking.enabled = TRUE, benchmarking.forecast = TRUE, benchmarking.lambda = 0,
    benchmarking.rho = .99999, x11.fcasts = 5)
  invisible(reference$run())
  native <- asNative(reference)
  for (key in keys)
    expect_equal(native$output$user_defined[[key]], reference$output$user_defined[[key]],
                 tolerance = 2e-8, info = key)
}
