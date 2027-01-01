local({
  x <- datasets::AirPassengers
  for (bad in list("rsa2", "rsa5", "rsa", NA_character_, character(), NULL,
                   c("rsa2c", "rsa5c"), 2L))
    expect_error(backtestRefresh(x, bad, initial = 143L), "exact X-13 preset")
  for (name in c("rsa2c", "rsa5c"))
    expect_identical(backtestRefresh(x, name, initial = 143L)$template, name)
  review <- backtestRefresh(x, initial = 131L)
  expect_identical(review$source, "pseudo-vintages")
  expect_equal(review$summary$paired[review$summary$policy == "fixed"], c(13, 11, 2))
  expect_true(all(review$empirical_ranges$status == "pseudo-vintages"))
  expect_true(all(is.na(review$empirical_ranges$p10_revision_pp)))
  expect_identical(review$fits$full[[1L]], review$fits$fixed[[1L]])
  expect_true(all(vapply(review$fits$fixed, function(x)
    identical(x$structure, review$fits$fixed[[1L]]$structure), logical(1))))
  expect_true(all(review$seasonality$paired == 14L))
  expect_true(all(review$releases$status == "available"))

  # Verify the exact same-period growth comparison through both public engines.
  old <- stats::window(x, end = stats::time(x)[131L])
  later <- stats::window(x, end = stats::time(x)[134L])
  model <- perX13(old, template = "rsa4", backend = "native")$run()
  direct <- list(full = perX13(later, "rsa4", backend = "native")$run()$finalSA,
    fixed = rkalos::native_x13_refresh(later, model)$adjusted)
  growth <- function(x, k) 100 * (as.numeric(x[k]) / as.numeric(x[k - 1L]) - 1)
  for (policy in names(direct)) {
    row <- subset(review$revisions, horizon_months == 3 & first_release == 1)
    expect_equal(row$growth_revision_pp[row$policy == policy],
      growth(direct[[policy]], 131L) - growth(model$finalSA, 131L), tolerance = 1e-8)
    expect_equal(review$fits[[policy]][[4L]]$adjusted, direct[[policy]])
  }
  expect_true(length(model$model$selected_calendar$terms) > 0L)
  expect_identical(review$fits$fixed[[2L]]$structure$outliers, model$model$variables$name)
  old_package <- model
  old_package$model$selected_calendar <- NULL
  expect_error(rkalos::native_x13_refresh(later, old_package), "selected calendar")

  # Two updates in one publication month and an omitted publication month.
  n <- c(120L, 121L, 121L, 122L, 123L)
  dates <- as.Date(c("1959-01-05", "1959-02-13", "1959-02-21", "1959-03-17", "1959-05-15"))
  archive <- lapply(seq_along(n), function(i) {
    v <- stats::window(x, end = stats::time(x)[n[i]])
    # Deliberately use known published estimates independent of either policy.
    y <- v
    y[] <- 100 + seq_len(n[i]) + i ^ 2 * cos(seq_len(n[i]))
    list(date = dates[i], input = v, adjusted = y)
  })
  # An interior NA can now be estimated by RSA0. An infinite observation
  # still makes a release unusable under both refresh policies.
  archive[[3L]]$input[100L] <- Inf
  archive[[4L]]$input[100L] <- archive[[4L]]$input[100L] + 25
  a <- backtestRefresh(archive, "rsa0", horizons = c(1, 3), minimum_pairs = 2L)
  expect_identical(a$source, "archived releases")
  expect_true(all(a$releases$status[a$releases$release == 3L] != "available"))
  expect_true(all(is.na(a$releases$qs_p[a$releases$release == 3L])))
  records <- subset(a$revisions, policy == "published" & horizon_months == 1)
  expect_equal(records$first_release, c(1, 2, 4, 5))
  expect_equal(records$later_release, c(2, 4, NA, NA))
  expected <- c(growth(archive[[2L]]$adjusted, 120) - growth(archive[[1L]]$adjusted, 120),
    growth(archive[[4L]]$adjusted, 121) - growth(archive[[2L]]$adjusted, 121))
  expect_equal(records$growth_revision_pp[1:2], expected)
  expect_equal(a$empirical_ranges$p10_revision_pp[1L], unname(stats::quantile(expected, .1)))
  expect_equal(a$empirical_ranges$p90_revision_pp[1L], unname(stats::quantile(expected, .9)))
  expect_identical(a$empirical_ranges$status[2L], "insufficient releases")
  expect_true(is.na(a$empirical_ranges$p10_revision_pp[2L]))
  expect_error(backtestRefresh(rev(archive)), "strictly increasing")
  bad_initial <- archive
  bad_initial[[1L]]$input[100L] <- Inf
  expect_error(backtestRefresh(bad_initial, "rsa0"), "Cannot establish the initial refresh model")
  expect_error(persephone3:::refresh_observed(NULL, x), "dated adjusted series")
  expect_error(persephone3:::refresh_observed(stats::window(x, end = c(1959, 12)), x), "incomplete")

  # A high-drift quarterly series chooses a nonzero AR and a mean. Check an
  # observed-domain refit with different extension lengths than the defaults.
  q <- datasets::UKgas
  initial_q <- perX13(q, "rsa3", backend = "native")
  args <- persephone3:::backend_native_auto_request(initial_q$params, q)$args
  args$backcast <- 2L
  args$forecast <- 3L
  raw <- do.call(rkalos::native_x13_fit_automatic, args)
  locked <- rkalos::native_x13_refresh(q, raw)
  expect_true(raw$model$mean && raw$model$p > 0L)
  expect_equal(locked$adjusted, raw$finalSA, tolerance = 1e-6)
  expect_equal(locked$arima, raw$model$coefficients, tolerance = 1e-6)
  expect_equal(unlist(locked$structure$x11[c("backcast", "forecast")]), c(backcast = 2L, forecast = 3L))
  args$mode <- "pseudo_additive"
  pseudo <- do.call(rkalos::native_x13_fit_automatic, args)
  replay <- rkalos::native_x13_refresh(q, pseudo)
  expect_identical(replay$structure$x11$mode, "pseudo_additive")
  expect_equal(replay$adjusted, pseudo$finalSA, tolerance = 1e-6)

  quarterly <- backtestRefresh(q, "rsa0", initial = length(q) - 4L)
  expect_equal(quarterly$summary$paired[quarterly$summary$policy == "full"], c(0, 4, 1))
})
