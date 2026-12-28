message("Native Cholette benchmarking against saved JDemetra+ 3.9 results")
keys <- paste0("benchmarking.", c("original", "target", "result"))
fit <- perX13(AirPassengers, "rsa0", backend = "native", userdefined = keys,
              benchmarking.enabled = TRUE)
invisible(fit$run())
output <- fit$output$user_defined
y <- output$benchmarking.result
expect_equal(output$benchmarking.target, AirPassengers)
expect_equal(as.numeric(output$benchmarking.original)[1:144], as.numeric(fit$adjusted))
expect_equal(length(y), 156)
expect_equal(y[c(1, 13, 144, 156)], c(127.43972158981840, 130.02676698082166,
             482.21034322334634, 516.47579172515941), tolerance = 2e-8)
expect_equal(colSums(matrix(y[1:144], 12)), colSums(matrix(AirPassengers, 12)), tolerance = 1e-12)
fit$updateParams(benchmarking.enabled = FALSE)
invisible(fit$run())
expect_true(all(vapply(fit$output$user_defined[keys], is.null, logical(1))))

adjust <- perTramo(AirPassengers, "rsa0", backend = "native", userdefined = keys,
                  benchmarking.enabled = TRUE, benchmarking.forecast = TRUE,
                  benchmarking.target = "Original", benchmarking.rho = .25,
                  benchmarking.lambda = 0)
invisible(adjust$run())
output <- adjust$output$user_defined
expect_equal(length(output$benchmarking.original), 168)
expect_equal(length(output$benchmarking.target), 156)
expect_equal(output$benchmarking.result[c(1, 13, 144, 168)],
  c(125.02932824059097, 128.23686784819037, 489.20487177224373, 562.58363520383477),
  tolerance = 2e-8)
expect_identical(asNative(adjust)$output$user_defined[keys], output[keys])
expect_error(adjust$updateParams(benchmarking.rho = -1), "benchmarking.rho")
expect_error(adjust$updateParams(benchmarking.lambda = Inf), "benchmarking.lambda")
expect_error(adjust$updateParams(benchmarking.bias = "Unknown"), "benchmarking.bias")
expect_error(adjust$updateParams(benchmarking.target = "Unknown"), "benchmarking.target")
expect_error(adjust$updateParams(benchmarking.forecast = 1), "TRUE or FALSE")
expect_error(adjust$updateParams(benchmarking.unknown = 1), "Unknown benchmarking")
