local({
  x <- perX13(AirPassengers, "rsa5c", backend = "native")
  y <- perX13(AirPassengers, "rsa3", backend = "native")
  x$run()
  y$run()
  published <- releaseSnapshot(x)$adjusted
  scores <- persephone3:::dashboard_calendar_scores(x)
  first <- scores[scores$stage == "eas0", ]
  expect_identical(first$candidate[first$selected], "easter [1]")
  expect_equal(first$difference[first$candidate == "easter [8]"], 1.231856, tolerance = 1e-4)
  trials <- persephone3:::dashboard_decision_refits(x)
  easter <- trials[["Exclude Easter"]]
  most <- which.max(abs(easter$change))
  expect_identical(easter$period[most], "1960-03")
  expect_equal(easter$change[most], -11.28812, tolerance = 1e-4)
  growth <- function(z) 100 * (z[most] / z[most - 1L] - 1)
  expect_equal(easter$growth_pp[most], growth(easter$refit) - growth(easter$published))
  locked <- persephone3:::dashboard_fixed_refits(x, scores)
  expect_true(attr(locked, "baseline_offset") < 0.001)
  days8 <- locked[["Fix Easter at 8 days"]]
  expect_identical(days8$period[which.max(abs(days8$fixed_change))], "1958-04")
  expect_equal(max(abs(days8$fixed_change)), 2.490677, tolerance = 1e-4)
  outlier <- locked[["Omit AO (1951-05-01)"]]
  expect_equal(max(abs(outlier$fixed_change)), 4.212475, tolerance = 1e-4)
  expect_identical(releaseSnapshot(x)$adjusted, published)

  file <- tempfile(fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  createDashboard(x, y, file = file, decision_refits = TRUE, release_replay = TRUE)
  html <- paste(readLines(file), collapse = "\n")
  for (label in c("Release replay", "All candidate scores", "Isolated growth change (pp)", "1958-04", "Series A only",
                  "Outlier detection evidence", "Critical value", "1951-05-01"))
    expect_true(grepl(label, html, fixed = TRUE), info = label)
  fast <- as.character(createDashboard(x, y))
  expect_true(grepl("All candidate scores", fast, fixed = TRUE))
  expect_false(grepl("Hold other model terms fixed", fast, fixed = TRUE))

  # Missing stage scores still allow a recorded intervention to be omitted.
  sparse <- persephone3:::dashboard_fixed_refits(x, NULL)
  expect_identical(names(sparse), "Omit AO (1951-05-01)")
  expect_identical(persephone3:::dashboard_fixed_refits(y, NULL), list())
  # On unchanged data, the baseline must keep the original restrictions
  # before measuring the effect of removing a dated intervention.
  for (both in c(TRUE, FALSE)) {
    constrained <- perX13(AirPassengers, "rsa5c", backend = "native",
      arima = "(0 1 1)(0 1 1)", arima.coef = c(-0.5, if (both) -0.5 else 0),
      arima.coef.type = c("Fixed", if (both) "Fixed" else "Undefined"),
      outliers = "TC1953.7", setout.tc.rate = 0.5)
    constrained$run()
    before <- constrained$adjusted
    replay <- rkalos::native_x13_refresh(AirPassengers, constrained$output)
    expect_identical(replay$structure$fixed_coefficients, c(-0.5, if (both) -0.5 else NA_real_))
    expect_identical(replay$structure$tcrate, 0.5)
    expect_equal(replay$arima$ma, -0.5)
    if (both) expect_equal(replay$arima$sma, -0.5)
    trial <- persephone3:::dashboard_fixed_refits(constrained, NULL)
    expect_true(attr(trial, "baseline_offset") < 1e-5)
    expect_true(is.data.frame(trial[["Omit TC (1953-07-01)"]]))
    expect_identical(constrained$adjusted, before)
  }
  quarterly <- perX13(JohnsonJohnson, "rsa5c", backend = "native")
  quarterly$run()
  quarterly_scores <- persephone3:::dashboard_calendar_scores(quarterly)
  locked_q <- persephone3:::dashboard_fixed_refits(quarterly, quarterly_scores)
  expect_true(is.data.frame(locked_q[["Fix trading days at TD7"]]))
  expect_equal(max(abs(locked_q[["Fix Easter at 1 day"]]$fixed_change)), 0.01621234, tolerance = 1e-4)
  summary_q <- as.character(persephone3:::dashboard_decision_panel(quarterly, "Series A", FALSE))
  expect_true(grepl("The last Easter selection chose no Easter.", summary_q, fixed = TRUE))

  raw <- utils::read.csv(system.file("tinytest", "fixtures", "quarterly-national-td.csv",
                                     package = "persephone3", mustWork = TRUE))
  fit_country <- function(column, country) {
    series <- ts(raw[[column]], start = c(2011, 1), frequency = 4)
    design <- persephone3:::auto_country_td(series, country)
    td <- td_context(series, td = design, method = "x13", test = c("Add", "Joint_F"))
    fit <- perX13(series, "rsa5c", td = td, backend = "native")
    suppressWarnings(fit$run())
    fit
  }
  cz <- fit_country("czech_gdp", "CZ")
  ro <- fit_country("romanian_investment", "RO")
  external <- function(fit) {
    scores <- persephone3:::dashboard_calendar_scores(fit)
    scores[scores$stage == "External regression", ]
  }
  expect_identical(external(cz)$selected, c(FALSE, TRUE))
  expect_equal(external(cz)$difference[1L], 5.386353, tolerance = 1e-4)
  expect_identical(external(ro)$selected, c(TRUE, FALSE))
  expect_equal(external(ro)$difference[2L], 9.795789, tolerance = 1e-4)
  ro_trials <- persephone3:::dashboard_decision_refits(ro)
  expect_true(all(ro_trials[["Exclude trading days"]]$change == 0))
  expect_equal(min(ro_trials[["Require supplied trading days"]]$change), -1131.09, tolerance = 1e-4)
})
