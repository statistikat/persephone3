message("Native ramps and dated interventions without Java or other regressors")
pulse <- list(name = "pulse", sequences = list(
  list(start = "1953-02-01", end = "1953-04-04"),
  list(start = "1953-04-01", end = "1953-05-01")),
  delta = .5, seasonaldelta = .25, regeffect = "Irregular")
for (constructor in list(perX13, perTramo)) {
  fit <- constructor(AirPassengers, template = "rsa0", backend = "native",
                     addramp.start = "1952-03-01", addramp.end = "1953-08-01")
  invisible(fit$run())
  reg <- fit$getRegressors()
  expect_equal(reg$name[reg$type == "RAMP"], "rp.1952-03-01 - 1953-08-01")
  expect_true(is.finite(reg$stde[reg$type == "RAMP"]))
  ramp <- fit$output$external_regression$columns[[1]]
  expect_equal(as.numeric(ramp[39:56]), (0:17) / 17 - 1)
  fit$updateParams(addramp.start = as.Date("1954-02-01"), addramp.end = as.Date("1955-07-14"),
                   addramp.name = "rise", addramp.coef = 0.05)
  expect_equal(length(fit$context$events), 2)
  fit$updateParams(remramp.name = "rise")
  expect_equal(length(fit$context$events), 1)
  fit$updateParams(remramp.start = "1952-03-01")
  expect_true(is.null(fit$context))

  fit$updateParams(interventions = list(pulse))
  invisible(fit$run())
  reg <- fit$getRegressors()
  expect_equal(reg$name[reg$type == "IV"], "pulse")
  column <- fit$output$external_regression$columns$pulse
  expect_equal(as.numeric(column[50:54]), c(1, 1.5, 2.75, 2.375, 1.1875))
  expect_equal(as.numeric(column[62]), 0.25 + 2.375 / 2^9)
  expect_identical(asNative(fit)$adjusted, fit$adjusted)
  fit$updateParams(forecast = 7L)
  invisible(fit$run())
  expect_equal(length(fit$output$external_regression$columns$pulse), length(AirPassengers) + 7L)
  fit$updateParams(interventions = list())
  expect_true(is.null(fit$context))
}

spec <- persephone3:::native_jd_reference("x13", "rsa0")
class(spec) <- "JD3_X13_SPEC"
pulse$coef <- list(value = 0.2, type = "FIXED")
spec$regarima$regression$interventions <- list(pulse)
expect_warning(saved <- asNative(spec, ts = AirPassengers, run = FALSE), "zero decay")
expect_equal(saved$context$events$pulse$coef, 0.2)
expect_equal(saved$context$events$pulse$delta, 0)
expect_equal(saved$context$events$pulse$seasonaldelta, 0)
expect_error(perX13(AirPassengers, backend = "native", addramp.start = "1953-02-30",
                    addramp.end = "1953-08-01"), "YYYY-MM-DD")
expect_error(perX13(AirPassengers, backend = "native", addramp.start = "1953-02-01",
                    addramp.end = "1951-01-01"), "start on or before")
expect_error(perTramo(AirPassengers, backend = "native",
                      interventions = list(list(name = "bad", sequences = list()))), "sequence")
