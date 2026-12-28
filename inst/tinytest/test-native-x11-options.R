# Reference values from JDemetra+ 3.9.0. The sample ends halfway through
# the year, so a ratio correction using the full span would change D10.
local({
  x <- persephone3::pi_unadj[, "AT"]
  keys <- c("decomposition.x11-all", "sa", "t", "s", "i", "seasonal", "decomposition.seasonal-filters",
            paste0("m-statistics.", c(paste0("m", 1:11), "q", "q-m2")))
  settings <- list(
    list(x11.mode = "LogAdditive", x11.bias = "LEGACY", basic.preprocessing = FALSE),
    list(x11.mode = "LogAdditive", x11.bias = "SMOOTH", basic.preprocessing = FALSE),
    list(x11.mode = "LogAdditive", x11.bias = "RATIO", basic.preprocessing = FALSE),
    list(x11.seasonal.comp = FALSE), list(x11.calendar.sigma = "All"),
    list(x11.calendar.sigma = "Signif"), list(x11.sigma.vector = rep(1:2, 6)),
    list(x11.exclude.forecast = TRUE))
  expected <- rbind(
    c(65.6328726044129, 1.05290536906463, 1.02470113904258, 1),
    c(68.1657197448736, 1.04350811910906, 1.02470113904258, 1),
    c(68.0046369140266, 1.04896863887260, 1.02232525737517, 1),
    c(64.8353552405280, 3.03780493158855, 0, 0),
    c(67.0530502412049, 5.33986842011798, 2.00257454324351, 1),
    c(67.3739915622720, 4.96707668437098, 2.09076437647217, 1),
    c(66.5792981221389, 5.25499482849018, 1.88626861977380, 1),
    c(67.9107613817912, 5.76064654184000, 2.05128017387659, 1))
  for (i in seq_along(settings)) {
    fit <- perX13(x, "rsa0", backend = "native", speclist = settings[[i]], userdefined = keys)
    fit$run()
    v <- fit$output$user_defined
    expect_equal(c(v$t[1], v$i[100], v$s[150], v$seasonal), expected[i, ], tolerance = 1e-6)
    if (i == 4L) expect_null(v[["decomposition.seasonal-filters"]])
    if (requireNamespace("rjd3x13", quietly = TRUE)) {
      ref <- perX13(x, "rsa0", backend = "rjd3", speclist = settings[[i]], userdefined = keys)
      ref$run()
      expect_equal(asNative(ref)$adjusted, fit$adjusted, tolerance = 1e-6)
      for (key in keys) expect_equal(v[[key]], ref$output$user_defined[[key]], tolerance = 1e-6,
                                     info = paste("X11 option", i, key))
    }
  }
  fit <- perX13(UKgas, "rsa0", backend = "native", x11.sigma.vector = c(1, 2, 2, 1))
  fit$run()
  expect_identical(fit$result$specification$control$calendar_sigma, "select")
  fit$updateParams(x11.calendar.sigma = "None")
  fit$run()
  expect_null(fit$result$specification$control$sigma_groups)
  expect_error(fit$updateParams(x11.sigma.vector = 1:4), "group")
  expect_error(fit$updateParams(x11.sigma.vector = 1:2), "group")
  expect_error(fit$updateParams(x11.calendar.sigma = "Select"), "sigma.vector")
  # With preprocessing off, Undefined and Additive produce identical X-11
  # adjustments but JD+ uses different variation rules for the M statistics.
  for (mode in c("Undefined", "Additive", "LogAdditive")) {
    fit <- perX13(AirPassengers, "rsa0", backend = "native", basic.preprocessing = FALSE,
                  x11.mode = mode, userdefined = c("mode", "m-statistics.q"))
    fit$run()
    expected <- switch(mode, Undefined = 1.38969692355166, Additive = 0.478979332967827,
                       LogAdditive = 0.262785417403082)
    expect_identical(fit$output$user_defined$mode, mode)
    expect_equal(fit$output$user_defined[["m-statistics.q"]], expected, tolerance = 1e-6)
  }
})

# The preliminary AO/LS scan must affect log selection and then be cleared.
# The Austrian series changes from logs to levels after this correction.
local({
  x <- persephone3::pi_unadj[, "AT"]
  fit <- perX13(x, "rsa3", backend = "native", transform.outliers = TRUE)
  fit$run()
  expect_false(fit$result$model$log)
  expect_equal(as.numeric(fit$adjusted[c(1, 100, 200)]),
               c(62.6379566668866, 104.326503880426, 104.910023116261), tolerance = 1e-6)
  plain <- perX13(x, "rsa3", backend = "native")
  plain$run()
  expect_true(plain$result$model$log)
  if (requireNamespace("rjd3x13", quietly = TRUE)) {
    ref <- perX13(x, "rsa3", backend = "rjd3", transform.outliers = TRUE)
    ref$run()
    expect_equal(asNative(ref)$adjusted, fit$adjusted, tolerance = 1e-6)
    expect_equal(fit$adjusted, ref$adjusted, tolerance = 1e-6)
    expect_equal(fit$forecasts$points$y, ref$forecasts$points$y, tolerance = 1e-6)
    expect_equal(as.numeric(fit$output$residuals$tsres),
                 as.numeric(ref$output$user_defined$residuals.tsres), tolerance = 1e-6)
  }
})
