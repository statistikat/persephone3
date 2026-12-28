# Reference adjusted observations from JDemetra+ 3.9.0. A fixed parameter
# must survive conversion and appear among the regression coefficients.
fixed_mean_options <- list(arima = c(0, 1, 1, 0, 1, 1), arima.mean = 0.001,
                           arima.mean.type = "Fixed")
for (method in c("x13", "tramoseats")) {
  constructor <- if (method == "x13") perX13 else perTramo
  model <- constructor(AirPassengers, "rsa1", backend = "native", speclist = fixed_mean_options)
  model$run()
  expected <- if (method == "x13") {
    c(124.546656724769, 193.305402692518, 227.152863617151, 488.866074067647)
  } else {
    c(123.82942690004, 193.735671128157, 227.3808667391, 490.548556169594)
  }
  expect_true(max(abs(model$adjusted[c(1, 43, 51, 144)] - expected)) < 1e-7)
  expect_equal(model$getRegressors()$value, 0.001)
  spec <- persephone3:::native_jd_reference(method, "rsa1")
  class(spec) <- if (method == "x13") "JD3_X13_SPEC" else "JD3_TRAMOSEATS_SPEC"
  spec[[1L]]$regression$mean <- list(value = 0.001, type = "FIXED")
  converted <- asNative(spec, ts = AirPassengers)
  expect_equal(converted$adjusted, model$adjusted)
  expect_equal(converted$getRegressors()$value, 0.001)
}
