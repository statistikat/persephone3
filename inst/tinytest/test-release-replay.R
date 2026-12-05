fit_x13 <- function(series, template = "rsa0") {
  fit <- perX13(series, template, backend = "native")
  fit$run()
  fit
}

previous <- fit_x13(window(AirPassengers, end = c(1959, 12)))
appended <- fit_x13(AirPassengers)
revised <- AirPassengers
revised[126L] <- revised[126L] + 60
historical <- fit_x13(revised)
current <- fit_x13(revised, "rsa2c")
old <- releaseSnapshot(previous, "1960-01-15")
new <- releaseSnapshot(current, as.Date("1961-01-15"))
restored <- unserialize(serialize(old, NULL))
expect_identical(restored, old)

review <- compareReleases(restored, new)
expect_identical(review$previous_date, as.Date("1960-01-15"))
expect_identical(review$drivers$status$status, rep("available", 3L))
expect_equal(review$periods$input_revision[126L], 60)
expect_identical(review$settings$current$template, "rsa2c")
expect_true("TD td" %in% review$model$regressors_added)
expect_true(as.Date("1959-06-01") %in% review$model$current$outliers$date)
expect_identical(review$model$previous$log, FALSE)
expect_identical(review$model$current$log, TRUE)
expect_true("1959-07" %in% review$sign_reversals$period)
expect_true(all(review$sign_reversals$previous_growth * review$sign_reversals$current_growth < 0))
expect_true(is.na(review$periods$sign_reversal[[1L]]))
expect_true(all(is.na(tail(review$periods$sign_reversal, 12L))))

common <- seq_along(previous$adjusted)
sa <- lapply(list(previous, appended, historical, current), function(fit) as.numeric(fit$adjusted))
expected_growth <- lapply(sa, function(values) c(NA_real_, 100 * diff(values) / head(values, -1)))
for (metric in c("adjusted", "growth")) {
  values <- if (metric == "adjusted") sa else expected_growth
  bridge <- review$drivers[[metric]][common, ]
  expect_equal(bridge$new_observations, values[[2L]][common] - values[[1L]])
  expect_equal(bridge$historical_data, values[[3L]][common] - values[[2L]][common])
  expect_equal(bridge$settings, values[[4L]][common] - values[[3L]][common])
  expect_equal(bridge$revision, values[[4L]][common] - values[[1L]])
  expect_equal(bridge$unattributed[is.finite(bridge$revision)], rep(0, sum(is.finite(bridge$revision))))
}

unchanged <- compareReleases(previous, previous)
expect_equal(unchanged$periods$adjusted_revision, rep(0, length(common)))
expect_identical(nrow(unchanged$sign_reversals), 0L)
expect_identical(unchanged$drivers$status$status, rep("unchanged", 3L))
expect_error(compareReleases(new, old), "previous release date")
expect_error(compareReleases(old, new, growth_lag = 0), "positive whole number")
expect_error(releaseSnapshot(previous, "1960-02-31"), "Invalid publication date")
expect_error(releaseSnapshot(perX13(AirPassengers)), "successfully fitted")

# An archived binary may be unavailable, while the observed comparison still works.
archived <- old
archived$settings$engine$core <- "old-core"
partial <- compareReleases(archived, new)
expect_identical(partial$sign_reversals, review$sign_reversals)
expect_identical(partial$drivers$status$status, rep("unavailable", 3L))
expect_true(all(grepl("engine version is unavailable", partial$drivers$status$reason)))
expect_true(all(is.na(partial$drivers$adjusted$new_observations)))
expect_equal(partial$drivers$growth$unattributed, partial$periods$growth_revision)
unreproducible <- old
unreproducible$adjusted[20L] <- unreproducible$adjusted[20L] + 1
unreproduced <- compareReleases(unreproducible, new)
expect_identical(unreproduced$drivers$status$status, rep("unavailable", 3L))
expect_true(all(grepl("could not be reproduced", unreproduced$drivers$status$reason)))

quarterly <- stats::aggregate(AirPassengers, nfrequency = 4)
old_quarter <- perTramo(window(quarterly, end = c(1959, 4)), "rsa0", backend = "native")
new_quarter <- perTramo(window(quarterly, start = c(1950, 1)), "rsa0", backend = "native")
old_quarter$run()
new_quarter$run()
quarters <- compareReleases(old_quarter, new_quarter, growth_lag = 4L)
expect_identical(quarters$periods$period[c(1L, 48L)], c("1949-Q1", "1960-Q4"))
expect_true(all(is.na(quarters$periods$current_growth[1:8])))
expect_equal(quarters$periods$current_growth[9L],
             100 * (as.numeric(new_quarter$adjusted)[5L] / as.numeric(new_quarter$adjusted)[1L] - 1))
expect_identical(quarters$drivers$status$status, c("available", "available", "unchanged"))
expect_error(compareReleases(previous, new_quarter), "same frequency")

previous$updateParams(template = "rsa1")
expect_error(releaseSnapshot(previous), "stale")
expect_identical(restored$adjusted, old$adjusted)
