local({
  # Use an off-cycle endpoint in the monthly production data shipped with
  # the package. This review is due to residual trading-day effects.
  bg <- window(persephone3::pi_unadj[, "BG"], start = c(2005, 4), end = c(2019, 2))
  assess <- function(x, ...) perAuto(x, calendar = "test", backend = "native", ...)
  original <- assess(bg, fallback = "none")
  expect_identical(original$status, "review")
  expect_identical(original$fallback$attempts, list())
  expect_true(original$diagnostics$engine$td_sa_all$pvalue < 0.05)
  recovered <- assess(bg)
  expect_identical(recovered$status, "adjusted")
  expect_identical(recovered$fallback$selected, "x13_rsa5c")
  expect_identical(names(recovered$fallback$attempts), "x13_rsa5c")
  expect_identical(recovered$fallback$baseline_reasons,
                   setdiff(original$reasons, original$screen$reasons))
  expect_identical(recovered$fallback$baseline$template, "rsa4")
  expect_identical(recovered$policy$template, recovered$fit$specification$template)
  expect_identical(recovered$adjusted, releaseSnapshot(recovered$fit)$adjusted)
  selected <- recovered$fallback$attempts$x13_rsa5c
  expect_true(selected$accepted)
  expect_identical(selected$endpoints$end, c("2018-02", "2018-08"))
  expect_true(all(selected$endpoints$same_sign))
  expect_equal(selected$endpoints$revision_pp,
               selected$endpoints$growth_final - selected$endpoints$growth_then)

  # All three RSA5c fits pass quality on this window, but the sign of
  # February 2017 growth changes with another year of observations.
  lv <- window(persephone3::pi_unadj[, "LV"], start = c(2005, 4), end = c(2018, 2))
  unstable <- assess(lv)
  check <- unstable$fallback$attempts$x13_rsa5c
  expect_identical(unstable$status, "review")
  expect_true(is.null(unstable$fallback$selected))
  expect_identical(unstable$policy$template, "rsa4")
  expect_identical(names(unstable$fallback$attempts), c("x13_rsa5c", "tramoseats_rsa4"))
  expect_false(check$accepted)
  expect_identical(check$endpoints$status, rep("adjusted", 2L))
  expect_true(check$endpoints$growth_then[1L] > 0 && check$endpoints$growth_final[1L] < 0)
  expect_identical(check$endpoints$same_sign, c(FALSE, TRUE))

  # A genuinely archived earlier fit can flag a revision even after a
  # fallback has passed the two truncated-history checks.
  published <- perX13(window(bg, end = c(2018, 12)), "rsa4", backend = "native")
  published$run()
  archived <- releaseSnapshot(published, as.Date("2019-01-15"))
  vintage <- assess(bg, previous = archived)
  expect_identical(vintage$status, "review")
  expect_identical(vintage$fallback$selected, recovered$fallback$selected)
  expect_identical(vintage$adjusted, recovered$adjusted)
  expect_true(nrow(vintage$revision$sign_reversals) > 0L)
  expect_identical(vintage$revision, compareReleases(archived, recovered$fit))

  shocked <- bg
  shocked[length(bg)] <- 2 * bg[length(bg)]
  held <- assess(shocked)
  expect_true(any(held$diagnostics$outliers$recentout))
  expect_identical(held$status, "review")
  expect_identical(held$fallback$attempts, list())
  quarterly <- assess(stats::aggregate(AirPassengers, nfrequency = 4))
  expect_identical(quarterly$status, "review")
  expect_identical(quarterly$fallback$attempts, list())
  expect_error(assess(bg, fallback = "unknown"))
})

# A zero denominator in either fit makes the endpoint unverifiable.
# Two genuine zero growth rates, on the other hand, have the same sign.
local({
  x <- datasets::AirPassengers
  y <- x
  y[] <- 100
  evaluate <- function(x) {
    adjusted <- x
    adjusted[] <- 100
    adjusted[length(x) - 1L] <- 0
    list(adjusted = adjusted, reasons = character())
  }
  rows <- persephone3:::auto_fallback_endpoints(x, y, evaluate)
  expect_true(all(is.na(rows$growth_then)))
  expect_identical(rows$growth_final, c(0, 0))
  expect_true(all(is.na(rows$same_sign)))
  expect_false(any(rows$accepted))

  evaluate <- function(x) {
    x[] <- 100
    list(adjusted = x, reasons = character())
  }
  y[length(y) - 13L] <- 0
  rows <- persephone3:::auto_fallback_endpoints(x, y, evaluate)
  expect_identical(rows$growth_then, c(0, 0))
  expect_identical(rows$growth_final, c(NA_real_, 0))
  expect_identical(rows$accepted, c(FALSE, TRUE))
})
