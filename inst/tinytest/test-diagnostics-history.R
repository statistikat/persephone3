local({
  # Eurostat avia_paoc, Kosovo, passenger count, Jan 2025 to Jun 2026.
  raw <- utils::read.csv(system.file("tinytest", "fixtures", "kosovo-air.csv",
                                    package = "persephone3", mustWork = TRUE))
  expect_identical(raw$month, format(seq(as.Date("2025-01-01"), by = "month",
                                        length.out = 18), "%Y-%m"))
  x <- stats::ts(raw$passengers, start = 2025, frequency = 12)
  short <- "Review before use (under three years)"
  fit <- perTramo(x, "rsa0", backend = "native")
  fit$run()
  expect_identical(fit$result$status$code, "success")
  expect_identical(stats::tsp(fit$adjusted), stats::tsp(x))
  expect_true(all(is.finite(fit$adjusted)))
  before <- serialize(fit$result, NULL)
  original <- diagnosticsTable(fit)
  report <- fit$diagnosticsTable(history = TRUE)
  expect_identical(report$TotalQ, "Good")
  expect_identical(report$nPeriods, 18L)
  expect_identical(report$nObserved, 18L)
  expect_identical(report$historyAdvice, short)
  expect_identical(setdiff(names(report), names(original)),
                   c("nPeriods", "nObserved", "historyAdvice"))
  expect_identical(report[names(original)], original)
  expect_identical(diagnosticsTable(fit, history = FALSE), original)
  expect_identical(serialize(fit$result, NULL), before)
  expect_identical(perAuto(x, backend = "native")$status, "review")
  expect_identical(diagnosticsTable(unserialize(serialize(fit, NULL)), history = TRUE), report)
  widget <- diagnosticsTable(fit, view = TRUE, history = TRUE)
  expect_true(inherits(widget, "datatables"))
  expect_true(grepl("History review", as.character(htmltools::as.tags(widget)), fixed = TRUE))

  # The history check works before fitting and counts neither forecasts
  # nor imputed values as additional observations.
  advice <- function(y) {
    obj <- perX13(y, template = "rsa0", backend = "native")
    diagnosticsTable(obj, history = TRUE)$historyAdvice
  }
  for (series in list(AirPassengers, UKgas)) {
    f <- stats::frequency(series)
    span <- function(n) stats::window(series, end = stats::time(series)[n])
    stability <- "Check stability and review in six months"
    expect_identical(advice(span(3 * f - 1)), short)
    expect_identical(advice(span(3 * f)), stability)
    expect_identical(advice(span(7 * f - 1)), stability)
    expect_identical(advice(span(7 * f)), "No short-history flag")
  }
  missing <- replace(AirPassengers, 12, NA_real_)
  batch <- perBatch(a = AirPassengers, b = missing, backend = "native")
  tab <- batch$diagnosticsTable(history = TRUE)
  expect_identical(tab$nPeriods, c(144L, 144L))
  expect_identical(tab$nObserved, c(144L, 143L))
  expect_identical(tab$historyAdvice, c("No short-history flag", "Review missing observations"))
  expect_identical(tab$run, c(FALSE, FALSE))
  tree <- perHts(a = mdeaths, b = fdeaths, backend = "native")
  expect_identical(tree$diagnosticsTable(history = TRUE)$nObserved, rep(72L, 3))
  for (invalid in list(NULL, 1, "yes", NA, c(TRUE, TRUE), matrix(TRUE))) {
    expect_error(diagnosticsTable(fit, history = invalid), "history must be TRUE or FALSE")
  }
  if (all(vapply(c("rjd3toolkit", "rjd3tramoseats", "rjd3x13"),
                 requireNamespace, logical(1), quietly = TRUE))) {
    reference <- perTramo(x, "rsa0", backend = "rjd3")
    expect_identical(reference$diagnosticsTable(history = TRUE)$historyAdvice, short)
    expect_error(reference$run(), "preliminary check requires at least 36 observations")
  }
})
