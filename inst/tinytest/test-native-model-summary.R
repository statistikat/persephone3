# The same reporting workflow must work with the optional Java packages absent.
local({
  cap <- backend_capabilities("native")
  expect_true(all(backend_capabilities("rjd3")$specification_blocks %in% cap$specification_blocks))
  expect_false("x11" %in% backend_capabilities("native", "tramoseats")$specification_blocks)
  expect_false("seats" %in% backend_capabilities("native", "x13")$specification_blocks)

  calendar <- perCalendar(list("01-01", "01-06", "EasterMonday"))
  for (constructor in list(perX13, perTramo)) {
    fit <- constructor(AirPassengers, "rsa3", backend = "native", td = calendar,
                       td.test = "None", userdefined = "regression.ntd",
                       transform.fun = "Log", transform.adjust = NA)
    fit$run()
    summary_text <- capture.output(invisible(summary(fit)))
    expect_true(any(grepl("Frequency: 12.*Observations: 144.*1949.1 - 1960.12", summary_text)))
    expect_true(any(grepl("-- ARIMA parameters", summary_text)))
    expect_true(any(grepl("-- Trading day regressors", summary_text)))
    expect_equal(sum(grepl("^(Monday|Tuesday|Wednesday|Thursday|Friday|Saturday) ", summary_text)),
                 fit$output$user_defined$regression.ntd)
    expect_true(any(grepl("Sunday (derived)", summary_text, fixed = TRUE)))
    expect_true(any(grepl("Trading days: .*F[(]6,", summary_text)))
    expect_true(any(grepl("Total quality:", summary_text)))
    expect_equal(capture.output(fit$summary()), summary_text)
    a <- constructor(AirPassengers, "rsa0", backend = "native", arima = "(0 1 1)(0 1 1)",
                     arima.coef = c(-0.4, 0.1), arima.coef.type = "Initial")
    # Explicit ARIMA orders also reset the TRAMO template mean.
    b <- constructor(AirPassengers, "rsa0", backend = "native", arima = "(0 1 1)(0 1 1)")
    a$run()
    b$run()
    expect_equal(a$adjusted, b$adjusted, tolerance = 1e-10)
  }
  y <- AirPassengers
  y[141] <- 260
  fit <- perX13(y, backend = "native", outliers = "AO1953.7")
  fit$run()
  lines <- capture.output(summary(fit))
  expect_true(any(grepl("^AO1953[.]07.*FALSE *$", lines)))
  expect_true(any(grepl("^AO1960[.]09.*< 0[.]0001.*TRUE *$", lines)))
  expect_true(any(grepl("Henderson filter", lines)))
  expect_true(any(grepl("Q-M2", lines)))
  fit <- perX13(AirPassengers, backend = "native", transform.fun = "Log",
                transform.adjust = "LeapYear")
  fit$run()
  expect_true(persephone3:::generate_Qr_List(fit)$LeapYear)
  expect_true(any(grepl("Leap year: +Yes", capture.output(summary(fit)))))
})

# Mixed fixed and free coefficients follow the JD3 model initialization.
local({
  run <- function(constructor, free) {
    fit <- constructor(AirPassengers, "rsa0", backend = "native",
                       arima = "(0 1 1)(0 1 1)", arima.coef = c(-0.4, 0.1),
                       arima.coef.type = c("Fixed", free))
    fit$run()
    as.numeric(fit$adjusted[c(1L, 43L, 51L, 144L)])
  }
  expect_equal(run(perX13, "Initial"),
               c(127.4136280913, 188.44292944825, 229.985147304848, 482.472927701125),
               tolerance = 1e-9)
  expect_equal(run(perTramo, "Initial"),
               c(124.72539513113, 197.087847844515, 224.379868199629, 488.90577118914),
               tolerance = 1e-9)
  expect_equal(run(perTramo, "Undefined"),
               c(124.724826867493, 197.085065203779, 224.383102808604, 488.904272539832),
               tolerance = 1e-9)
})

# A free MA candidate just beyond a unit root is inverted. Clamping it
# like an AR parameter changes both the estimated model and the adjustment.
local({
  fit <- perTramo(ldeaths, "rsa3", backend = "native", transform.fun = "None",
                  arima = "(0 1 1)(0 1 1)", arima.coef = c(-0.4, 0.1),
                  arima.coef.type = c("Fixed", "Undefined"))
  fit$run()
  expect_equal(fit$getOutliers()$name, c("AO1976.2", "AO1978.2"))
  expect_equal(as.numeric(fit$result$model$coefficients$sma), -0.9999999517741959, tolerance = 1e-8)
  expect_equal(as.numeric(fit$adjusted[c(1, 21, 45, 72)]),
               c(2145.90355111271, 2010.34473342024, 1959.69466795577, 1427.12338554672),
               tolerance = 1e-9)
  fit <- perTramo(AirPassengers, "rsa3", backend = "native", transform.fun = "Log",
                  arima = "(1 1 0)(0 1 1)", arima.coef = c(0.3, -0.4),
                  arima.coef.type = c("Fixed", "Initial"))
  fit$run()
  expect_equal(as.numeric(fit$adjusted[c(1, 43, 51, 144)]),
               c(123.864440632893, 193.53766238969, 227.53861128139, 490.076159337846),
               tolerance = 1e-9)
})
