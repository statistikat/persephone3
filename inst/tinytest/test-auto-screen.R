local({
  screen <- persephone3:::auto_screen
  quarterly <- function(x) stats::ts(x, start = c(1982, 3), frequency = 4)
  for (x in list(1:99, ts(matrix(1:80, 40, 2), frequency = 4), ts(1+1i))) {
    expect_error(screen(x), "univariate numeric ts")
  }
  expect_identical(screen(ts(1:20))$decision, "review")
  expect_identical(screen(ts(1:40, start = 1982.45, frequency = 4))$decision, "review")
  expect_identical(screen(quarterly(1:11))$decision, "review")
  expect_identical(screen(quarterly(1:12))$review_months, 6L)
  expect_true("short_series" %in% screen(quarterly(1:27))$flags)
  expect_identical(screen(quarterly(1:28))$review_months, 12L)
  expect_false("long_series" %in% screen(quarterly(1:80))$flags)
  expect_true("long_series" %in% screen(quarterly(1:81))$flags)
  for (bad in c(NA_real_, Inf, -Inf, NaN)) {
    s <- quarterly(c(1:35, bad))
    expect_identical(screen(s)$decision, "review")
    expect_true(all(is.na(screen(s)$tests)))
  }
  for (v in list(1:40, rep(0, 40), seq(0, 20, length.out = 80),
                 seq(20, 0, length.out = 80), seq(10, -10, length.out = 80))) {
    result <- screen(quarterly(v))
    expect_identical(result$decision, "unadjusted")
    expect_true("constant_increments" %in% result$flags)
    expect_identical(result$tests, c(qs = NA_real_, friedman = NA_real_))
  }

  # R 4.1.0 overflows when seq() subtracts the two finite endpoints.
  # Generate at quarter scale and restore the full range exactly.
  limit <- .Machine$double.xmax / 4
  extreme <- seq(-limit, limit, length.out = 40) * 4

  # Representing a shallow linear trend in floating point can make its
  # first differences look seasonal in both tests.
  for (x in list(ts(seq(100, 101, length.out = 97), start = 2000, frequency = 12),
                 quarterly(seq(1000, 1001, length.out = 32)),
                 quarterly(seq(1001, 1000, length.out = 32)),
                 quarterly(extreme))) {
    assessment <- perAuto(x, calendar = "none", backend = "native")
    expect_identical(assessment$status, "unadjusted")
    expect_true("constant_increments" %in% assessment$screen$flags)
    expect_identical(assessment$adjusted, x)
  }
  fine_cycle <- quarterly(1000 + seq(0, 1, length.out = 64) +
                            rep(c(0, 1, -1, 1) * 1e-12, 16))
  expect_identical(screen(fine_cycle)$decision, "fit")

  monthly <- screen(AirPassengers)
  reference <- rkalos::tramo_seasonality(AirPassengers)
  expect_identical(monthly$decision, "fit")
  expect_equal(monthly$tests, c(qs = reference$qs$p_value, friedman = reference$friedman$p_value))
  s <- quarterly(rep(c(-3, -1, 2, 1), 18))
  expect_identical(screen(s)$decision, "fit")
  expect_identical(screen(s + 1e15)$decision, "fit")
  expect_equal(screen(s * 1e200)$tests, screen(s)$tests)
  expect_equal(screen(s * 1e-200)$tests, screen(s)$tests)
  set.seed(1)
  noise <- quarterly(rnorm(80))
  expect_identical(screen(noise)$decision, "unadjusted")
  set.seed(2)
  mixed <- screen(quarterly(rnorm(80)))
  expect_identical(mixed$decision, "review")
  expect_true(mixed$tests['qs'] < .05 && mixed$tests['friedman'] >= .05)
  # Within-block differences are all tied, so Friedman has no usable statistic.
  unavailable <- screen(quarterly(c(0, cumsum(rep(1:10, each = 4)))))
  expect_identical(unavailable$decision, "review")
  expect_true(is.na(unavailable$tests['friedman']))
  # Valid R ts with monthly indices beyond rkalos's exact ordinal range.
  far_future <- ts(rep_len(1:12, 37), start = 1e15, frequency = 12)
  unsupported <- screen(far_future)
  expect_identical(unsupported$decision, "review")
  expect_true(grepl("ordinal", unsupported$reasons))
  expect_true(all(is.na(unsupported$tests)))
})
