# Overall quality is a report on a saved fit. It uses its own thresholds
# and leaves the engine envelope and the perAuto selection policy intact.
local({
  combine <- persephone3:::quality_summary
  expect_identical(combine(c("Severe", "Error", "Good")), "Error")
  expect_identical(combine(c("Bad", "Severe", "Good")), "Severe")
  expect_identical(combine(c("Good", "Uncertain", "Undefined")), "Good")
  expect_identical(combine(c("Good", "Bad")), "Uncertain")
  expect_identical(combine(c("Uncertain", "Bad")), "Bad")
  expect_identical(combine(c(NA_character_, "Undefined")), "Undefined")
  expect_identical(combine(character()), "Undefined")
  expect_identical(vapply(c(-1, 0, 0.001, 0.01, 0.05, NA_real_), persephone3:::quality_probability, ""),
                   c("Undefined", "Severe", "Bad", "Uncertain", "Good", "Undefined"))
  expect_identical(vapply(c(0, .03, .05, .1, .101), persephone3:::quality_share, "", uncertain = .03),
                   c("Good", "Good", "Uncertain", "Bad", "Severe"))
  # Both SEATS cutoffs are inclusive. Zero is a valid probability.
  expect_identical(vapply(c(0, .005, .0050001, .05, .0500001, 1, -1, 2, NaN, Inf),
                          persephone3:::diagnostic_classify, "", rule = "seats_wk"),
                   c("Bad", "Bad", "Uncertain", "Uncertain", "Good", "Good", rep("Undefined", 4)))
  metrics <- persephone3:::diagnostic_metrics
  missing <- list(result = list(backend = "native", status = list(code = "success")),
                  ts = UKgas, output = list())
  expect_identical(metrics(missing)$quality$value, "Undefined")
  missing$result$status$code <- "failed"
  expect_identical(metrics(missing)$quality$availability, "missing")
  # The same Q and Q2 classes can accompany very different overall grades.
  loaded <- intersect(c("rJava", "rjd3toolkit", "rjd3x13", "rjd3tramoseats"), loadedNamespaces())
  fits <- list(perX13(AirPassengers, "rsa3", backend = "native"),
               perX13(AirPassengers, "rsa0", backend = "native"),
               perTramo(AirPassengers, "rsa0", backend = "native"),
               perTramo(UKgas, "rsa0", backend = "native"))
  expected <- c("Good", "Severe", "Uncertain", "Good")
  wk <- c("wk_seasonal_variance", "wk_irregular_variance", "wk_cross_correlation")
  labels <- c("WK seasonal variance", "WK irregular variance", "WK seasonal-irregular correlation")
  expect_error(getQualityGrades(AirPassengers), "single series")
  expect_error(getQualityGrades(fits[[1]]), "run")
  for (i in seq_along(fits)) {
    fit <- fits[[i]]
    fit$run()
    before <- serialize(list(fit$result, fit$output), NULL)
    m <- metrics(fit)
    expect_identical(m$quality$value, expected[i])
    expect_identical(m$quality$source, "native")
    grades <- getQualityGrades(fit)
    expect_identical(grades, m$quality$grades)
    expect_identical(combine(grades), expected[i])
    expect_identical(anyDuplicated(names(grades)), 0L)
    expect_true(all(is.finite(c(m$residual_qs$pvalue, m$residual_f$pvalue))))
    expect_identical(diagnosticsTable(fit)$TotalQ, expected[i])
    tab <- getQualityTable(fit)
    expect_identical(tab$Value[tab$Item == "Total quality"], expected[i])
    expect_identical(tab$Status[tab$Item == "Total quality"], expected[i])
    if (i <= 2L) {
      expect_false(any(wk %in% names(m$quality$grades)))
      expect_false(any(labels %in% tab$Item))
    } else {
      expect_identical(unname(m$quality$grades[wk]), rep("Good", 3))
      expect_identical(tab$Status[match(labels, tab$Item)], rep("Good", 3))
      expect_identical(fit$result$diagnostics$seats_wk, fit$output$diagnostics$seats_wk)
    }
    expect_identical(persephone3:::generate_Qr_List(fit)$Quality, expected[i])
    expect_identical(persephone3:::diagnostic_dashboard_values(fit)$quality, expected[i])
    expect_true(any(grepl(paste("Overall quality", expected[i]), capture.output(summary(fit)))))
    expect_identical(metrics(unserialize(serialize(fit, NULL)))$quality, m$quality)
    expect_identical(serialize(list(fit$result, fit$output), NULL), before)
  }
  # A release can be Good even with a Severe dashboard warning. Requesting
  # the aggregate explicitly must still allow inspection after a round trip.
  deaths <- perTramo(ldeaths, "rsa0", backend = "native", userdefined = "quality.summary")
  deaths$run()
  deaths <- unserialize(serialize(deaths, NULL))
  tab <- getQualityTable(deaths)
  expect_identical(tab$Status[tab$Item == "Normality"], "Severe")
  expect_identical(tab$Status[tab$Item == "Total quality"], "Good")
  expect_identical(deaths$output$user_defined$quality.summary, "Good")
  grades <- getQualityGrades(deaths)
  expect_identical(grades[["normality"]], "Bad")
  expect_identical(grades[["q"]], "Undefined")
  expect_identical(combine(grades), "Good")
  # Never attribute native grades to another summary or a reference fit.
  saved <- structure(list(output = deaths$output, result = deaths$result, ts = deaths$ts),
                     class = "persephoneSingle")
  saved$output$user_defined$quality.summary <- "Severe"
  expect_error(getQualityGrades(saved), "saved quality summary")
  saved$result$backend <- "rjd3"
  expect_error(getQualityGrades(saved), "successful native fit")
  # Quarterly UKgas RSA0, JDemetra+ 3.9.0. The formatted probabilities
  # in getQualityTable() must come from the corresponding saved tests.
  quarterly <- unname(persephone3:::native_wk_pvalues(fits[[4]]))
  expect_equal(quarterly, c(.44717859, .86535526, .84792094), tolerance = 1e-6)
  tab <- getQualityTable(fits[[4]])
  expect_identical(tab$Value[match(labels, tab$Item)], vapply(quarterly, format, "", digits = 4))
  # A tiny TD probability is capped at Bad only when a weekday term was
  # actually retained. Easter alone is not a weekday term.
  x <- list(result = fits[[2]]$result, output = fits[[2]]$output, ts = AirPassengers)
  x$result$model$selected_calendar <- list(terms = "td")
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Bad")
  x$result$model$selected_calendar <- list(terms = "easter")
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Severe")
  # Stock RSA2c and TRAMO store calendar choices under different keys.
  x$result$model$selected_calendar <- NULL
  x$result$model$calendar <- list(working_days = TRUE)
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Bad")
  x$result$model$calendar <- list(trading_days = "working_days")
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Bad")
  x$result$model$calendar <- list(working_days = FALSE, easter_duration = 8L)
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Severe")
  # An external regressor only counts if the fitted table retains it as
  # a TD term. The supplied series or its label alone says nothing.
  friday <- genTd(firstYear = 1949, lastYear = 1962, hd = character())[[3]][, 5]
  # Without the three Good SEATS tests this fit scores 41/17. Including
  # them gives exactly 50/20, the Good boundary reported by JDemetra+.
  tramo <- perTramo(AirPassengers, "rsa0", backend = "native", td = friday, td.test = "None")
  tramo$run()
  expect_identical(diagnosticsTable(tramo)$TotalQ, "Good")
  expect_identical(unname(metrics(tramo)$quality$grades[wk]), rep("Good", 3))
  old <- list(result = tramo$result, output = tramo$output, ts = tramo$ts)
  old$output$diagnostics$seats_wk <- NULL
  old$result$diagnostics$seats_wk <- NULL
  old$result$raw$diagnostics$seats_wk <- NULL
  old <- unserialize(serialize(old, NULL))
  expect_identical(metrics(old)$quality$value, "Uncertain")
  expect_identical(unname(metrics(old)$quality$grades[wk]), rep("Undefined", 3))
  expect_identical(metrics(tramo, reporting = FALSE), metrics(old, reporting = FALSE))
  # A refused test, a malformed p-value and an absent test cannot earn
  # points. An available test in a partial record still counts.
  old$output$diagnostics$seats_wk <- list(
    seasonal_variance = list(status = "unavailable", p_value = 1),
    irregular_variance = list(status = "available", p_value = c(.1, .2)))
  expect_identical(unname(metrics(old)$quality$grades[wk]), rep("Undefined", 3))
  old$output$diagnostics$seats_wk$cross_correlation <- list(status = "available", p_value = .005)
  expect_identical(unname(metrics(old)$quality$grades[wk]), c("Undefined", "Undefined", "Bad"))
  old$result$status$code <- "failed"
  expect_identical(metrics(old)$quality$availability, "missing")
  x$output$diagnostics$seats_wk <- tramo$output$diagnostics$seats_wk
  expect_false(any(wk %in% names(metrics(x)$quality$grades)))
  external <- perX13(AirPassengers, "rsa0", backend = "native", td = friday, td.test = "None")
  external$run()
  expect_identical(external$output$external_regression$table$type, "TD")
  expect_true(metrics(external)$td_sa_all$pvalue < 0.001)
  expect_identical(metrics(external)$quality$grades[["td_sa"]], "Bad")
  expect_identical(diagnosticsTable(external)$TotalQ, "Uncertain")
  x$output$external_regression <- list(table = data.frame(name = "td", type = "USER"))
  expect_identical(metrics(x)$quality$grades[["td_sa"]], "Severe")
  controlled <- perX13(AirPassengers, "rsa0", backend = "native", td = friday,
                       td.test = "None", arima = "(0 1 1)(0 1 1)", transform.fun = "None")
  controlled$run()
  expect_identical(controlled$output$scope, "external_regarima")
  m <- metrics(controlled)
  # JD3 uses full fitted residuals, not the shorter QR residual tail.
  expect_equal(m$residual_qs$pvalue, 0.9999910613, tolerance = 1e-8)
  expect_equal(m$residual_f$pvalue, 0.4570101194, tolerance = 1e-8)
  expect_identical(controlled$output$residuals$tsres, external$output$residuals$tsres)
  expect_identical(m$quality$grades[["combined_sa"]], "Good")
  expect_false("irregular_qs" %in% names(metrics(fits[[1]])$quality$grades))
  expect_identical(metrics(fits[[1]])$quality$grades[["spectral_td"]], "Uncertain")
  expect_identical(metrics(fits[[1]])$q$status, "Good")
  expect_identical(metrics(fits[[2]])$q$status, "Good")
  expect_identical(metrics(fits[[2]])$quality$grades[["td_sa"]], "Severe")
  expect_identical(metrics(fits[[4]])$quality$grades[["annual"]], "Uncertain")
  expect_false("td_sa" %in% names(metrics(fits[[4]])$quality$grades))
  expect_equal(metrics(fits[[1]])$residual_f$pvalue, 0.96551005, tolerance = 1e-7)
  expect_equal(metrics(fits[[4]])$residual_f$pvalue, 0.99866321, tolerance = 1e-7)
  expect_identical(intersect(c("rJava", "rjd3toolkit", "rjd3x13", "rjd3tramoseats"),
                             loadedNamespaces()), loaded)
})
