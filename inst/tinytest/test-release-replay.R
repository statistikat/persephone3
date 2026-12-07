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

# Exercise the public comparison entry point and the saved HTML together.
dashboard_file <- tempfile(fileext = ".html")
dashboard <- createDashboard(previous, current, file = dashboard_file, release_replay = TRUE)
dashboard_html <- paste(readLines(dashboard_file, warn = FALSE), collapse = "\n")
unlink(dashboard_file)
expect_inherits(dashboard, "shiny.tag.list")
expect_true(grepl("Comparison Summary", dashboard_html, fixed = TRUE))
expect_true(grepl("Growth sign reversals", dashboard_html, fixed = TRUE))
expect_true(grepl("All adjusted-level revisions", dashboard_html, fixed = TRUE))
expect_true(grepl("Changes to fitted regressors", dashboard_html, fixed = TRUE))
expect_true(grepl('aria-label="Growth revision chart"', dashboard_html, fixed = TRUE))
expect_true(grepl("picker.addEventListener", dashboard_html, fixed = TRUE))
expect_true(grepl(paste0('data-readout="period">', tail(review$sign_reversals$period, 1L), '<'),
                  dashboard_html, fixed = TRUE))
chart_button <- function(html, period) regmatches(html, regexpr(paste0(
  '<button[^>]*data-period="', period, '"[^>]*>'), html))
for (attribute in c('data-reversed="true"', 'data-revision="-11.71"',
                    'data-historical-data="-11.67"', 'data-settings="-1.82"')) {
  expect_true(any(grepl(attribute, chart_button(dashboard_html, "1959-07"), fixed = TRUE)),
              info = attribute)
}
flagged <- regmatches(dashboard_html, regexpr(
  '<tr class="replay-reversal">\\s*<th scope="row">1959-07</th>[\\s\\S]*?</tr>',
  dashboard_html, perl = TRUE))
expect_equal(length(flagged), 1L)
for (value in c("2.98", "-8.73", "-11.71", "1.79", "-11.67", "-1.82", "Reversed")) {
  expect_true(any(grepl(value, flagged, fixed = TRUE)), info = value)
}
expect_false(grepl("Release replay", as.character(createDashboard(previous, current)), fixed = TRUE))

snapshot_html <- as.character(createDashboard(restored, new))
expect_true(grepl("1960-01-15", snapshot_html, fixed = TRUE))
expect_true(grepl("1961-01-15", snapshot_html, fixed = TRUE))
expect_true(grepl("Growth sign reversals", snapshot_html, fixed = TRUE))
expect_false(grepl("Comparison Summary", snapshot_html, fixed = TRUE))
expect_false(grepl("<h2>Model decisions</h2>", snapshot_html, fixed = TRUE))
expect_error(createDashboard(restored, current, decision_refits = TRUE), "requires two fitted series objects")

partial_html <- as.character(createDashboard(archived, new))
expect_true(grepl("Some revision drivers are unavailable.", partial_html, fixed = TRUE))
expect_true(grepl("engine version is unavailable", partial_html, fixed = TRUE))
expect_true(grepl("Unattributed", partial_html, fixed = TRUE))
expect_true(any(grepl('data-historical-data="\u2014"', chart_button(partial_html, "1959-07"), fixed = TRUE)))
expect_true(any(grepl('data-unattributed="-11.71"', chart_button(partial_html, "1959-07"), fixed = TRUE)))
same_html <- as.character(createDashboard(previous, previous, release_replay = TRUE))
expect_true(grepl("No growth sign reversals.", same_html, fixed = TRUE))
short_growth_html <- as.character(createDashboard(old, new, growth_lag = 500L))
expect_true(grepl("No comparable growth rates.", short_growth_html, fixed = TRUE))
expect_false(grepl('aria-label="Growth revision chart"', short_growth_html, fixed = TRUE))
quarter_html <- as.character(createDashboard(old_quarter, new_quarter, release_replay = TRUE, growth_lag = 4))
expect_true(grepl("4 periods earlier", quarter_html, fixed = TRUE))
expect_true(grepl("1959-Q4", quarter_html, fixed = TRUE))

previous$updateParams(template = "rsa1")
expect_error(releaseSnapshot(previous), "stale")
expect_identical(restored$adjusted, old$adjusted)
