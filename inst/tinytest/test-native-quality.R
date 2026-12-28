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
  for (i in seq_along(fits)) {
    fit <- fits[[i]]
    fit$run()
    before <- serialize(list(fit$result, fit$output), NULL)
    m <- metrics(fit)
    expect_identical(m$quality$value, expected[i])
    expect_identical(m$quality$source, "native")
    expect_true(all(is.finite(c(m$residual_qs$pvalue, m$residual_f$pvalue))))
    expect_identical(diagnosticsTable(fit)$TotalQ, expected[i])
    tab <- getQualityTable(fit)
    expect_identical(tab$Value[tab$Item == "Total quality"], expected[i])
    expect_identical(tab$Status[tab$Item == "Total quality"], expected[i])
    expect_identical(persephone3:::generate_Qr_List(fit)$Quality, expected[i])
    expect_identical(persephone3:::diagnostic_dashboard_values(fit)$quality, expected[i])
    expect_true(any(grepl(paste("Overall quality", expected[i]), capture.output(summary(fit)))))
    expect_identical(metrics(unserialize(serialize(fit, NULL)))$quality, m$quality)
    expect_identical(serialize(list(fit$result, fit$output), NULL), before)
  }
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
  expect_equal(m$residual_qs$pvalue, 0.9376114, tolerance = 1e-5)
  expect_equal(m$residual_f$pvalue, 0.6216402, tolerance = 1e-5)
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
