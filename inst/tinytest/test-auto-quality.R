local({
  check <- persephone3:::auto_quality
  # Capture a real native envelope, then isolate one diagnostic at a time
  # without changing the state of the fitted R6 object.
  x <- datasets::AirPassengers
  fit <- perX13(x, template = "rsa3", backend = "native")
  fit$run()
  candidate <- list(result = fit$result, output = fit$output, method = fit$method, ts = x)
  baseline <- check(candidate, x, "none")
  expect_identical(as.numeric(baseline$adjusted), as.numeric(fit$result$components$sa))
  expect_identical(tsp(baseline$adjusted), tsp(x))
  expect_identical(baseline$reasons, character())
  expect_identical(baseline$diagnostics$calendar_check, "inapplicable")
  expect_identical(baseline$diagnostics$outlier_share, 0)
  expect_identical(baseline$diagnostics$residual_seasonality$test, c("qs", "friedman"))
  expect_true(all(is.finite(baseline$diagnostics$residual_seasonality$pvalue)))
  expect_identical(baseline$diagnostics$residual_seasonality$pvalue,
                   unname(persephone3:::auto_seasonality_tests(baseline$adjusted)))
  reasons <- function(value, calendar = "none") check(value, x, calendar)$reasons

  evidence <- candidate
  evidence$output$residuals$doornikhansen$pvalue <- 1e-6
  expect_identical(reasons(evidence), character())
  for (grade in c("Bad", "Severe", "Error")) {
    evidence$output$user_defined[["quality.summary"]] <- grade
    expect_true(any(grepl(paste("overall quality", grade), reasons(evidence))))
  }
  evidence$output$residuals$lb$pvalue <- NA_real_
  expect_true(any(grepl("autocorrelation is unavailable", reasons(evidence))))
  evidence$output$residuals$lb$pvalue <- 0.049
  expect_true(any(grepl("detects residual autocorrelation", reasons(evidence))))
  evidence$output$x11_mstats$q <- 1
  expect_true(any(grepl("statistic Q", reasons(evidence))))

  evidence <- candidate
  evidence$output$diagnostics[["seas.ftest.sa"]] <- list(value = 10, pvalue = 0.001)
  checked <- check(evidence, x, "none")
  expect_true(any(grepl("Seasonality remains", checked$reasons)))
  expect_identical(checked$diagnostics$residual_seasonality$test, c("qs", "seasonal_f"))
  expect_identical(checked$diagnostics$residual_seasonality$source[2], "diagnostics/seas.ftest.sa")
  expect_identical(checked$diagnostics$residual_seasonality$pvalue[2], 0.001)

  evidence <- candidate
  evidence$output$diagnostics[["td.ftest.sa"]] <- NULL
  expect_true(any(grepl("trading-day evidence is unavailable", reasons(evidence, "test"))))
  evidence$output$diagnostics[["td.ftest.sa"]] <- list(value = 10, pvalue = 0.01)
  expect_true(any(grepl("Trading-day effects remain", reasons(evidence, "custom"))))
  expect_identical(reasons(evidence, "none"), character())

  evidence <- candidate
  evidence$result$model$variables <- data.frame(
    name = paste0("outlier", seq_len(8)), type = "AO", coefficient = 40,
    position = c(seq_len(7L), length(x)))
  checked <- check(evidence, x, "none")
  expect_true(any(grepl("5%", checked$reasons)))
  expect_true(any(grepl("end of the series", checked$reasons)))
  expect_identical(checked$diagnostics$outliers$date[8L], as.Date("1960-12-01"))

  evidence <- candidate
  evidence$result$components$sa <- 0 * x - 1
  expect_true(any(grepl("negative levels", reasons(evidence))))
  evidence$result$components$sa <- stats::window(x, start = c(1950, 1))
  expect_true(is.null(check(evidence, x, "none")$adjusted))
  evidence$result$components$sa <- stats::aggregate(x, nfrequency = 4L)
  expect_true(any(grepl("frequency", reasons(evidence))))
  evidence$result$status$code <- "incomplete"
  expect_true(any(grepl("successful fit", reasons(evidence))))
})
