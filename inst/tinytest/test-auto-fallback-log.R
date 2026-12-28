# The fixed-log path was originally fitted by rjd3x13 3.9.0. These cases
# modify one positive observation so additive fits produce negative levels.
local({
  loaded <- function() intersect(c("rJava", "rjd3toolkit", "rjd3x13"), loadedNamespaces())
  before <- loaded()
  assess <- function(x) perAuto(x, calendar = "test", backend = "native",
                                 fallback = "with_reference_log")
  x <- persephone3::pi_unadj[, "BE"]
  x[111] <- 1
  original <- perAuto(x, calendar = "test", backend = "native")
  expect_identical(original$status, "review")
  expect_true(any(original$adjusted < 0))
  expect_identical(names(original$fallback$attempts), "tramoseats_rsa4")

  accepted <- assess(x)
  expect_identical(accepted$status, "adjusted")
  expect_identical(accepted$fallback$selected, "x13_rsa4_log")
  expect_identical(names(accepted$fallback$attempts), c("tramoseats_rsa4", "x13_rsa4_log"))
  expect_identical(accepted$policy$backend, "native")
  expect_identical(accepted$policy$transform, "Log")
  expect_identical(accepted$fit$backend, "native")
  expect_identical(accepted$adjusted, releaseSnapshot(accepted$fit)$adjusted)
  expect_true(all(accepted$adjusted > 0))
  expect_equal(tail(as.numeric(accepted$adjusted), 3L),
               c(114.21245139, 113.52292494, 116.43554197), tolerance = 1e-6)
  metrics <- accepted$diagnostics$engine
  expect_true(metrics$log)
  expect_identical(metrics$quality$source, "native")
  expect_identical(metrics$quality$value, "Good")
  expect_equal(metrics$residual_f$pvalue, 0.3955678454, tolerance = 1e-5)
  attempt <- accepted$fallback$attempts$x13_rsa4_log
  expect_identical(attempt$backend, "native")
  expect_identical(attempt$transform, "Log")
  expect_true(attempt$accepted)
  expect_identical(attempt$endpoints$end, c("2018-06", "2018-12"))
  expect_identical(attempt$endpoints$accepted, c(TRUE, TRUE))
  expect_equal(attempt$endpoints$growth_then, c(-0.20182045, -4.29360979), tolerance = 1e-5)
  expect_equal(attempt$endpoints$growth_final, c(-0.82342933, -4.36035198), tolerance = 1e-5)

  # A full-sample failure skips the endpoint fits.
  y <- AirPassengers
  y[51] <- 1
  rejected <- assess(y)
  trial <- rejected$fallback$attempts$x13_rsa4_log
  expect_identical(trial$backend, "native")
  expect_identical(trial$full_status, "failed")
  expect_identical(trial$reasons, "Trading-day effects remain in the adjusted series.")
  expect_equal(trial$residual_td_p, 0.013319575, tolerance = 1e-5)
  expect_identical(nrow(trial$endpoints), 0L)
  expect_true(is.null(rejected$fallback$selected))
  y[51] <- 0
  zero <- assess(y)
  expect_true(any(zero$adjusted < 0))
  expect_identical(names(zero$fallback$attempts), c("x13_rsa5c", "tramoseats_rsa4"))

  # Both shorter fits fail quality despite preserving the sign of growth.
  y <- AirPassengers
  y[55] <- 10
  held <- assess(y)
  trial <- held$fallback$attempts$x13_rsa4_log
  expect_identical(trial$full_status, "passed")
  expect_identical(trial$endpoints$same_sign, c(TRUE, TRUE))
  expect_identical(trial$endpoints$accepted, c(FALSE, FALSE))
  expect_identical(held$status, "review")
  expect_identical(held$adjusted, perAuto(y, calendar = "test", backend = "native")$adjusted)

  # Only the optional log trial applies the overall grade as a veto.
  lv <- persephone3::pi_unadj[, "LV"]
  log_fit <- persephone3:::auto_fit_candidate(lv, "x13", "rsa4", "native", "test",
                                               fixed_log = TRUE)
  veto <- "The engine reports overall quality Severe"
  expect_true(veto %in% log_fit$reasons)
  expect_false(veto %in% perAuto(lv, calendar = "test", backend = "native")$reasons)
  expect_identical(loaded(), before)

  if (requireNamespace("rjd3x13", quietly = TRUE)) {
    ref <- perX13(x, "rsa4", backend = "rjd3", transform.fun = "Log")
    ref$run()
    expect_equal(accepted$adjusted, releaseSnapshot(ref)$adjusted, tolerance = 1e-6)
    expect_identical(metrics$quality$value, persephone3:::diagnostic_metrics(ref)$quality$value)
  }
})
