# The calendar assumption changes the decision even when the candidate
# itself is identical. Check the observed span independently of the wrapper.
passengers <- datasets::AirPassengers
unknown <- perAuto(passengers, backend = "native")
known <- perAuto(passengers, backend = "native", calendar = "none")
expect_identical(unknown$status, "review")
expect_true(any(grepl("calendar", unknown$reasons, ignore.case = TRUE)))
expect_identical(unknown$policy$template, "rsa3")
expect_identical(known$policy$calendar, "none")
expect_identical(known$policy$backend, "native")
expect_identical(known$policy$version, 4L)
expect_identical(known$fit$result$status$code, "success")
expect_identical(known$status, "adjusted")
expect_equal(known$policy$review_months, 12)
expected <- releaseSnapshot(known$fit)
expect_identical(known$adjusted, expected$adjusted)
expect_equal(tsp(known$adjusted), tsp(passengers))
expect_identical(known$adjusted, unknown$adjusted)
expect_false(isTRUE(all.equal(known$adjusted, passengers)))
expect_identical(expected$settings$engine$core, rkalos::core_version()$commit)
expect_identical(expected$settings$engine$packages$rkalos, as.character(packageVersion("rkalos")))
expect_true(is.null(known$revision))

repeated <- perAuto(passengers, backend = "native", calendar = "none")
expect_identical(repeated[c("screen", "status", "reasons", "adjusted", "diagnostics", "policy")],
                 known[c("screen", "status", "reasons", "adjusted", "diagnostics", "policy")])

# A quarterly series starting in Q2 checks that neither seasonal testing
# nor extraction of adjusted values implicitly assumes a January origin.
quarterly <- window(stats::aggregate(passengers, nfrequency = 4), start = c(1950, 2))
quarter <- perAuto(quarterly, method = "tramoseats", backend = "native", calendar = "test")
expect_identical(quarter$fit$result$status$code, "success")
expect_identical(quarter$policy$method, "tramoseats")
expect_identical(quarter$policy$calendar, "test")
expect_identical(quarter$policy$template, "rsa4")
expect_identical(quarter$policy$template, quarter$fit$specification$template)
expect_identical(tsp(quarter$adjusted), tsp(quarterly))
expect_true(all(is.finite(quarter$adjusted)))

design <- genTd(firstYear = 1949, lastYear = 1962, hd = character())[[3]][, 1:2]
intervention <- ts(as.numeric(seq_len(168L) == 26L), start = 1949, frequency = 12)
custom <- perAuto(passengers, backend = "native", td = design, user = list(strike = intervention))
expect_identical(custom$fit$result$status$code, "success")
expect_identical(custom$policy$calendar, "custom")
expect_equal(length(custom$fit$context$td), 2L)
expect_identical(names(custom$fit$context$user), "strike")
expect_equal(tsp(custom$adjusted), tsp(passengers))

# If the design starts after the series the calendar cannot be estimated.
refused <- perAuto(passengers, backend = "native", td = window(design, start = 1954))
expect_identical(refused$status, "review")
expect_true(is.null(refused$adjusted))
expect_true(any(grepl("cover its full span", refused$reasons)))
expect_error(perAuto(passengers, calendar = "none", td = design), "conflicts")

shifted <- perAuto(passengers - 450, backend = "native", calendar = "none")
expect_identical(shifted$diagnostics$engine$log, FALSE)
expect_true(all(is.finite(shifted$adjusted)))
if (requireNamespace("rjd3x13", quietly = TRUE)) {
  reference <- perAuto(passengers, backend = "rjd3", calendar = "test")
  expect_identical(reference$fit$result$status$code, "success")
  expect_identical(reference$policy$backend, "rjd3")
  expect_equal(tsp(reference$adjusted), tsp(passengers))
}

# Vintage comparisons must agree with the existing release-replay API,
# including growth reversals and periods added after the previous run.
early <- perAuto(window(passengers, end = c(1959, 12)), backend = "native", calendar = "none")
archived <- releaseSnapshot(early$fit, as.Date("1960-01-15"))
current <- perAuto(passengers, backend = "native", calendar = "none", previous = archived)
comparison <- compareReleases(archived, known$fit)
expect_identical(current$revision, comparison)
expect_true(any(abs(comparison$periods$adjusted_revision) > 0, na.rm = TRUE))
expect_true(all(is.na(tail(comparison$periods$adjusted_revision, 12L))))
incompatible <- perAuto(passengers, backend = "native", calendar = "none", previous = quarter$fit)
expect_identical(incompatible$status, "review")
expect_true(grepl("frequency", incompatible$revision$error))
expect_identical(incompatible$adjusted, known$adjusted)

# Strongly regular input with zero variance after differencing is a valid
# no-adjustment decision, including for a constant nonpositive level.
for (plain in list(ts(rep(-1, 120), start = c(1990, 3), frequency = 12),
                   ts(seq_len(40L), start = c(2000, 2), frequency = 4))) {
  result <- perAuto(plain, backend = "native", calendar = "none")
  expect_identical(result$status, "unadjusted")
  expect_identical(result$adjusted, plain)
  expect_true(is.null(result$fit))
}

for (bad in list(ts(1:20, frequency = 1), window(passengers, end = c(1951, 11)),
                 replace(passengers, 30, Inf), replace(passengers, 30, NA_real_))) {
  decision <- perAuto(bad, backend = "native")
  expect_identical(decision$status, "review")
  expect_true(is.null(decision$fit))
  expect_true(length(decision$reasons) > 0L)
}
short <- perAuto(window(passengers, end = c(1954, 12)), backend = "native", calendar = "none")
expect_equal(short$policy$review_months, 6)
expect_identical(short$status, "review")
expect_error(perAuto(as.numeric(passengers)))
expect_error(perAuto(cbind(passengers, passengers)))
expect_error(perAuto(passengers, method = "unknown"))
expect_error(perAuto(passengers, calendar = "guess"))
