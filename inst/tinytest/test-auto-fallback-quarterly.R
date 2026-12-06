local({
  # Eurostat namq_10_gdp, P51G (gross fixed capital formation), CLV20_MEUR,
  # NSA. Frozen 2011-Q1 to 2025-Q4 observations from the quarterly-TD audit.
  path <- system.file("tinytest", "fixtures", "quarterly-investment.csv",
                      package = "persephone3", mustWork = TRUE)
  raw <- utils::read.csv(path)
  periods <- unlist(lapply(2011:2025, function(year) sprintf("%d-Q%d", year, 1:4)))
  expect_identical(raw$period, periods)
  investment <- function(geo) ts(raw[[geo]], start = c(2011, 1), frequency = 4)
  assess <- function(x, ...) perAuto(x, calendar = "test", backend = "native", ...)
  td <- "Trading-day effects remain in the adjusted series."

  fi <- investment("FI")
  original <- assess(fi, fallback = "none")
  expect_identical(original$status, "review")
  expect_identical(original$fallback$baseline_reasons, td)
  expect_identical(original$fallback$attempts, list())
  recovered <- assess(fi)
  expect_identical(recovered$status, "adjusted")
  expect_identical(recovered$policy$template, "rsa5c")
  expect_identical(recovered$fallback$selected, "x13_rsa5c")
  expect_identical(names(recovered$fallback$attempts), "x13_rsa5c")
  expect_identical(recovered$fallback$baseline$template, "rsa4")
  expect_identical(recovered$fallback$baseline_reasons, td)
  expect_identical(recovered$fallback$baseline_diagnostics, original$diagnostics)
  expect_identical(recovered$adjusted, releaseSnapshot(recovered$fit)$adjusted)
  ends <- recovered$fallback$attempts$x13_rsa5c$endpoints
  expect_identical(ends$end, c("2024-Q4", "2025-Q2"))
  expect_identical(ends$accepted, c(TRUE, TRUE))
  expect_equal(ends$growth_then, c(1.9803804, 3.3266371), tolerance = 1e-5)
  expect_equal(ends$growth_final, c(1.0611174, 3.8623573), tolerance = 1e-5)

  # An earlier fit can fail quality even if it preserves the sign.
  fr <- assess(investment("FR"))
  expect_identical(fr$status, "review")
  expect_identical(fr$policy$template, "rsa4")
  expect_true(is.null(fr$fallback$selected))
  expect_identical(names(fr$fallback$attempts), "x13_rsa5c")
  attempt <- fr$fallback$attempts$x13_rsa5c
  expect_false(attempt$accepted)
  expect_identical(attempt$endpoints$same_sign, c(TRUE, TRUE))
  expect_identical(attempt$endpoints$accepted, c(FALSE, TRUE))
  expect_true(grepl("Outlier interventions", attempt$endpoints$reasons[1L], fixed = TRUE))

  # Both Hungarian endpoint fits pass quality but Q4 growth changes sign.
  # The explicit reference-log option still permits just the quarterly RSA5c trial.
  hu <- assess(investment("HU"), fallback = "with_reference_log")
  expect_identical(hu$status, "review")
  expect_true(is.null(hu$fallback$selected))
  expect_identical(names(hu$fallback$attempts), "x13_rsa5c")
  ends <- hu$fallback$attempts$x13_rsa5c$endpoints
  expect_identical(ends$status, c("adjusted", "adjusted"))
  expect_identical(ends$same_sign, c(FALSE, TRUE))
  expect_identical(ends$accepted, c(FALSE, TRUE))
  expect_equal(ends$growth_then[1L], 0.7850428, tolerance = 1e-5)
  expect_equal(ends$growth_final[1L], -0.1449852, tolerance = 1e-5)
  expect_true(grepl("changed sign", ends$reasons[1L], fixed = TRUE))

  # If full-sample RSA5c still has calendar effects, keep the baseline fit.
  failed <- assess(stats::aggregate(AirPassengers, nfrequency = 4))
  expect_identical(failed$status, "review")
  expect_identical(failed$policy$template, "rsa4")
  expect_identical(names(failed$fallback$attempts), "x13_rsa5c")
  attempt <- failed$fallback$attempts$x13_rsa5c
  expect_identical(attempt$reasons, td)
  expect_false(attempt$accepted)
  expect_identical(nrow(attempt$endpoints), 0L)

  # Significant residual TD plus residual autocorrelation requires an expert.
  mixed <- assess(window(investment("FR"), start = c(2011, 2), end = c(2024, 3)))
  expect_true(td %in% mixed$fallback$baseline_reasons)
  expect_true(any(grepl("autocorrelation", mixed$fallback$baseline_reasons)))
  expect_false(any(mixed$diagnostics$outliers$recentout))
  expect_identical(mixed$status, "review")
  expect_identical(mixed$fallback$attempts, list())

  # Verify the two endpoint growth pairs independently with an off-cycle
  # sample that both starts and ends away from the turn of a year.
  x <- window(fi, start = c(2011, 2), end = c(2025, 3))
  off_cycle <- assess(x)
  ends <- off_cycle$fallback$attempts$x13_rsa5c$endpoints
  expect_identical(ends$end, c("2024-Q3", "2025-Q1"))
  refit <- function(input) {
    fit <- perX13(input, "rsa5c", backend = "native")
    fit$run()
    releaseSnapshot(fit)$adjusted
  }
  growth <- function(levels, i) 100 * (as.numeric(levels[i]) / as.numeric(levels[i - 1L]) - 1)
  full <- refit(x)
  cutoff <- list(c(2024, 3), c(2025, 1))
  for (j in seq_along(cutoff)) {
    earlier <- refit(window(x, end = cutoff[[j]]))
    k <- length(earlier)
    then <- growth(earlier, k)
    final <- growth(full, k)
    expect_equal(ends$growth_then[j], then)
    expect_equal(ends$growth_final[j], final)
    expect_equal(ends$revision_pp[j], final - then)
    expect_identical(ends$same_sign[j], sign(then) == sign(final))
  }
})
