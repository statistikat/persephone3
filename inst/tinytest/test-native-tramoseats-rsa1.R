# Capture domain: bridge (PORTABLE). The live-JVM parity block below compares
# against rjd3 fits whose native counterpart is pinned by the tramo-seats-bridge
# captures, qualified on macOS ARM64 with HotSpot _dexp/_dlog intrinsics disabled
# (kalos/docs/contracts/tramo-seats-bridge-contract.md; evidence tmp_opencode/
# m6-c-verify/rebaseline-ledger-2026-11-24.md, scratch). On x86-64 it runs in the
# bridge pass (see R/helpers.R); the guard defers it with a documented message
# or refuses a mismatched single pass. On aarch64 the domains coincide.
helper <- new.env(parent = baseenv())
sys.source(system.file("tinytest/helpers/native-bridge.R", package = "persephone3", mustWork = TRUE), helper)
path <- file.path(helper$directory, "tramo-seats-bridge/rsa1-x86_64.txt")
cases <- helper$fixture_named_rsa0_cases(path)
additional_cases <- function(file, prefix) {
  x <- helper$fixture_named_rsa0_cases(file.path(dirname(path), file))
  stats::setNames(x, paste0(prefix, names(x)))
}
cases <- c(cases, additional_cases("rsa1-level-effects-x86_64.txt", "level_"),
           additional_cases("rsa1-level-tc-x86_64.txt", "level_tc_"),
           additional_cases("rsa1-log-tc-x86_64.txt", "log_tc_"))
diagnostics <- helper$fixture_named_rsa0_cases(file.path(dirname(path), "rsa1-residual-diagnostics-x86_64.txt"))
expect_identical(sort(names(diagnostics)), sort(names(cases)))
forecast_errors <- helper$fixture_named_rsa0_cases(file.path(dirname(path), "rsa1-forecast-errors-x86_64.txt"))
expect_identical(sort(names(forecast_errors)), sort(names(cases)))
keys <- c(Series = "y", Trend = "t", SeasonallyAdjusted = "sa", Seasonal = "s", Irregular = "i")
tokens <- function(line) strsplit(line, " ", fixed = TRUE)[[1L]]
domain <- function(x) c(start(x), end(x), frequency(x))
points <- rows <- 0L
for (id in names(cases)) {
  lines <- cases[[id]]
  input <- tokens(lines[2L])
  x <- stats::ts(helper$fixture_hex_doubles(input[-seq_len(4L)]), start = as.integer(input[2:3]), frequency = 12)
  obj <- perTramo(x, "rsa1", backend = "native", speclist = list(forecast = -2L))
  obj$run()
  fitted <- obj$result
  expect_identical(fitted$provenance$template, "rsa1", info = id)
  # The two-year override reaches the kernel as 24 periods.
  # (LIVE-recorded on all 12 cases, m28-p3echo capture).
  expect_identical(fitted$provenance[c("effective_backcast", "effective_forecast")],
                   list(effective_backcast = 0L, effective_forecast = 24L), info = id)
  expect_identical(fitted$status$code, "success", info = id)
  log <- tokens(lines[startsWith(lines, "model ")])[3L] == "true"
  expect_identical(fitted$model$log, log, info = id)
  expect_identical(fitted$forecasts$mode, if (log) "Multiplicative" else "Additive", info = id)
  expect_true(all(fitted$components$cal == as.numeric(log)), info = id)
  expect_true(all(fitted$forecasts$points$cal == as.numeric(log)), info = id)
  errors <- forecast_errors[[id]]
  expected <- tokens(errors[startsWith(errors, "y_ef ")])
  reference_errors <- helper$fixture_hex_doubles(expected[-seq_len(4L)])
  actual_errors <- fitted$forecasts$standard_errors$y
  expect_identical(actual_errors, obj$output$series_forecast_stdev, info = id)
  expect_identical(obj$output$series_forecast_stdev_status, "available", info = id)
  expect_identical(fitted$forecasts$availability$standard_errors[1L], "available", info = id)
  expect_identical(domain(actual_errors), domain(fitted$forecasts$points$y), info = id)
  expect_true(all(abs(as.numeric(actual_errors) - reference_errors) <= 2e-8 * (1 + abs(reference_errors))), info = id)
  wk <- tokens(errors[startsWith(errors, "wk_series_stdev_forecast ")])
  expect_identical(as.numeric(fitted$seats_forecast_standard_errors$y),
                   helper$fixture_hex_doubles(wk[-seq_len(4L)]), info = id)
  chart <- obj$hchart()$x$hc_opts$series
  interval <- chart[[match("confidence interval", vapply(chart, "[[", character(1), "name"))]]$data
  expect_identical(vapply(interval, "[[", numeric(1), "low"),
                   as.numeric(fitted$forecasts$points$y - 1.96 * actual_errors), info = id)
  expect_identical(vapply(interval, "[[", numeric(1), "high"),
                   as.numeric(fitted$forecasts$points$y + 1.96 * actual_errors), info = id)
  expected_outliers <- lines[startsWith(lines, "variable ") & !startsWith(lines, "variable const ")]
  outliers <- obj$getOutliers()
  expect_identical(nrow(outliers), length(expected_outliers), info = id)
  expect_identical(obj$generateQrTable()$Noutliers, length(expected_outliers), info = id)
  if (length(expected_outliers)) {
    expect_true(all(outliers$autoout & outliers$coef.type == "ESTIMATED"), info = id)
    for (j in seq_along(expected_outliers)) {
      var <- tokens(expected_outliers[j])
      expect_identical(outliers$name[j], persephone3:::outlier_label(var[2L],
      as.Date(gsub("[()]", "", var[3L])), frequency(x)), info = id)
    expect_true(is.finite(outliers$stde[j]) && is.finite(outliers$pvalue[j]), info = id)
      expect_identical(as.character(outliers$date[j]), gsub("[()]", "", var[3L]), info = id)
      expect_identical(outliers$coef.value[j], helper$fixture_hex_doubles(var[4L]), info = id)
    }
  }
  expected_residual <- tokens(lines[startsWith(lines, "residuals ")])
  tsres <- fitted$diagnostics$residuals$tsres
  expect_identical(as.integer(start(tsres)), as.integer(expected_residual[2:3]), info = id)
  expect_identical(as.numeric(tsres), helper$fixture_hex_doubles(expected_residual[-seq_len(4L)]), info = id)
  diagnostic_reference <- diagnostics[[id]]
  expected <- function(key, index) {
    line <- diagnostic_reference[startsWith(diagnostic_reference, paste0("residuals.", key, " "))]
    helper$fixture_hex_doubles(tokens(line)[index])
  }
  residuals <- fitted$diagnostics$residuals
  expect_identical(residuals$ser, expected("ser", 2L), info = id)
  metrics <- persephone3:::diagnostic_metrics(obj)
  panel <- persephone3:::diagnostic_dashboard_values(obj)
  report <- obj$generateQrTable()
  table <- obj$diagnosticsTable()
  diagnostic_keys <- c(independence = "lb", normality = "doornikhansen")
  for (name in names(diagnostic_keys)) {
    key <- diagnostic_keys[[name]]
    ref <- expected(key, 2:3)
    metric <- metrics[[name]]
    expect_identical(c(metric$statistic, metric$pvalue), ref, info = paste(id, key))
    expect_identical(metric$source, paste0("residuals/", key), info = id)
    expect_identical(metric$availability, "available", info = id)
    expect_identical(table[[name]], metric$status, info = id)
  }
  expect_identical(c(panel$p_indep, panel$p_norm),
                   c(metrics$independence$pvalue, metrics$normality$pvalue), info = id)
  expect_identical(c(report$Ljung.Box.p.value, report$Doornik.Hansen.p.value),
                   c(metrics$independence$pvalue, metrics$normality$pvalue), info = id)
  for (line in lines[startsWith(lines, "merged ")]) {
    row <- tokens(line)
    key <- unname(keys[row[2L]])
    value <- if (row[3L] == "Value") fitted$components[[key]] else fitted$forecasts$points[[key]]
    expect_identical(as.integer(start(value)), as.integer(row[4:5]), info = id)
    expect_identical(frequency(value), 12, info = id)
    expect_identical(writeBin(as.numeric(value), raw()), writeBin(helper$fixture_hex_doubles(row[-seq_len(6L)]), raw()), info = id)
    rows <- rows + 1L
    points <- points + length(value)
  }
  if (id == "fit_multi") {
    refit <- obj$clone(deep = TRUE)
    refit$fixModel()
    expect_equal(unname(refit$params$control$orders), unname(obj$result$model$orders))
    expect_identical(refit$fixOutlier(timespan = 0), refit)
    expect_identical(refit$params$control$outlier_types, character())
    refit$run()
    expect_false(any(refit$getOutliers()$autoout))
  }
  if (requireNamespace("rjd3tramoseats", quietly = TRUE) &&
      persephone3:::oracle_domain_allows("bridge", "test-native-tramoseats-rsa1.R")) {
    jd <- perTramo(x, "rsa1", backend = "rjd3", userdefined = c("cal_f(24)", "y_ef(24)"))
    jd$run()
    jd_errors <- jd$output$user_defined[["y_ef(24)"]]
    expect_identical(domain(actual_errors), domain(jd_errors), info = id)
    expect_true(all(abs(actual_errors - jd_errors) <= 2e-8 * (1 + abs(jd_errors))), info = id)
    for (name in names(diagnostic_keys)) {
      key <- diagnostic_keys[[name]]
      native <- metrics[[name]]
      ref <- jd$output$user_defined[[paste0("residuals.", key)]]
      expect_equal(c(native$statistic, native$pvalue), c(ref$value, ref$pvalue),
                   tolerance = 2e-8, info = paste(id, key))
      expect_identical(table[[name]], jd$diagnosticsTable()[[name]], info = id)
    }
    for (key in c("y", "t", "sa", "s", "i", "cal")) {
      for (part in c("observed", "forecast")) {
        actual <- if (part == "observed") fitted$components[[key]] else fitted$forecasts$points[[key]]
        reference <- if (part == "observed") jd$result$components[[key]] else if (key == "cal")
          jd$output$user_defined[["cal_f(24)"]] else jd$result$forecasts$points[[key]]
        expect_identical(domain(actual), domain(reference), info = paste(id, key, part))
        expect_true(all(abs(as.numeric(actual) - as.numeric(reference)) <= 2e-8 * (1 + abs(as.numeric(reference)))),
                    info = paste(id, key, part))
      }
    }
    native_si <- persephone3:::si_plot_data(obj)[["SI-Ratio"]]
    reference_si <- persephone3:::si_plot_data(jd)[["SI-Ratio"]]
    expect_true(all(abs(native_si - reference_si) <= 2e-8 * (1 + abs(reference_si))), info = id)
  }
  if (id == "fit_multi") {
    obj$updateParams(speclist = list(forecast = 6L, backcast = 3L))
    expect_true(obj$is_stale)
    obj$run()
    expect_identical(length(obj$forecasts$points$sa), 6L)
    expect_identical(length(obj$forecasts$points$cal), 6L)
    expect_identical(length(obj$forecasts$standard_errors$y), 6L)
    expect_identical(domain(obj$forecasts$standard_errors$y), domain(obj$forecasts$points$y))
    expect_true(all(abs(as.numeric(obj$forecasts$standard_errors$y) - head(reference_errors, 6L)) <=
                    2e-8 * (1 + abs(head(reference_errors, 6L)))))
    back <- obj$output$merged
    expect_identical(length(back$values[[which(back$component == "Trend" & back$information == "Backcast")]]), 3L)
    expect_true(all(obj$forecasts$points$cal == 1))
  }
}
expect_identical(c(length(cases), rows, points), c(12L, 120L, 7560L))
zero <- perTramo(AirPassengers, "rsa1", backend = "native", speclist = list(forecast = 0L))
zero$run()
expect_null(zero$forecasts)
expect_error(perTramo(ts(as.numeric(UKgas), frequency = 6), "rsa1", backend = "native"), "frequencies")
short <- perTramo(stats::ts(as.numeric(AirPassengers)[1:37], frequency = 12), "rsa1", backend = "native")
short$run()
expect_identical(short$diagnosticsTable()$independence, "Undefined")
expect_identical(short$generateQrTable()$Ljung.Box.p.value, NA_real_)
expect_true(is.finite(short$generateQrTable()$Doornik.Hansen.p.value))
