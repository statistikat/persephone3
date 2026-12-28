# The native default keeps the public user-defined projection optional.
# The dashboard must still report the same calendar tests as JD+.
local({
  x <- persephone3::pi_unadj[, "BE"]
  calendar_rows <- function(obj) {
    table <- getQualityTable(obj)
    table[grepl("^Combined test", table$Item), c("Value", "Status")]
  }
  for (method in c("x13", "tramoseats")) {
    construct <- if (method == "x13") perX13 else perTramo
    for (template in c(if (method == "x13") "rsa5c" else "rsa5", "rsa4")) {
      fit <- construct(x, template, backend = "native")
      fit$run()
      expect_null(fit$output$user_defined)
      metric <- persephone3:::diagnostic_metrics(fit)$td_regression
      table <- calendar_rows(fit)
      expect_identical(nrow(table), 4L)
      expect_false(any(table$Value == "Undefined"))
      expect_identical(table$Value[c(1, 3)], table$Value[c(2, 4)])
      expect_identical(table$Status[c(1, 3)], table$Status[c(2, 4)])
      if (template == "rsa4") {
        # The reference does not publish a joint F test for one column.
        expect_true(is.na(metric$pvalue))
      } else {
        expected <- if (method == "x13") 8.067472e-39 else 1.008122e-28
        expect_equal(metric$pvalue / expected, 1, tolerance = 1e-5)
        expect_identical(metric$status, "Good")
      }
      expect_identical(persephone3:::diagnostic_dashboard_values(fit)$p_td, metric$pvalue)
      expect_identical(fit$diagnosticsTable()$TD_Ftest, signif(metric$pvalue, 3))
      if (requireNamespace(paste0("rjd3", method), quietly = TRUE)) {
        ref <- construct(x, template, backend = "rjd3")
        ref$run()
        oracle <- persephone3:::diagnostic_metrics(ref)$td_regression
        expect_equal(metric$statistic, oracle$statistic, tolerance = 1e-6)
        expect_equal(log(metric$pvalue), log(oracle$pvalue), tolerance = 1e-6)
        expect_identical(metric$status, oracle$status)
        expect_identical(table, calendar_rows(ref))
      }
    }
  }
})

# Dashboard displays should use the same coefficient labels and dates as
# JDemetra+, even when the native model omits the optional raw dictionary.
local({
  x <- perTramo(AirPassengers, "rsafull", backend = "native")
  x$run()
  table <- getOutlierTable(x)
  expect_identical(table$Variable, c("AO1951.05", "AO1954.02", "leap year"))
  expect_equal(table$t.value, table$Coef / table$Std.Error)
  td <- perX13(AirPassengers, "rsa5c", backend = "native")
  td$run()
  days <- getTradingDaysTable(td)
  expect_identical(days$Variable, c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday",
                                   "Sunday (derived)", "Trading days - FTest"))
  if (requireNamespace("rjd3tramoseats", quietly = TRUE)) {
    ref <- perTramo(AirPassengers, "rsafull", backend = "rjd3")
    ref$run()
    expect_equal(table, getOutlierTable(ref), tolerance = 1e-6)
  }
  if (requireNamespace("rjd3x13", quietly = TRUE)) {
    ref <- perX13(AirPassengers, "rsa5c", backend = "rjd3")
    ref$run()
    expect_equal(days, getTradingDaysTable(ref), tolerance = 1e-6)
  }
})

local({
  x <- perX13(AirPassengers, "rsa5c", backend = "native", x11.sigma.vector = rep(1:2, 6),
              td.option = "WorkingDays", td.test = "None", easter.enabled = TRUE,
              easter.test = "None", setout.outliers.type = "AO")
  x$run()
  trials <- persephone3:::dashboard_decision_refits(x)
  expect_identical(names(trials), c("Exclude trading days", "Exclude Easter", "Disable outlier detection"))
  for (label in names(trials)) {
    expect_true(is.data.frame(trials[[label]]))
    expect_equal(trials[[label]]$published, as.numeric(x$adjusted))
  }
  # Check the alternative against a separate fit, including the X-11 controls.
  other <- perX13(AirPassengers, "rsa5c", backend = "native", x11.sigma.vector = rep(1:2, 6),
                  td.option = "WorkingDays", td.test = "None", easter.enabled = FALSE,
                  setout.outliers.type = "AO")
  other$run()
  expect_equal(trials[["Exclude Easter"]]$refit, as.numeric(other$adjusted), tolerance = 1e-6)
  locked <- perX13(AirPassengers, "rsa5c", backend = "native", x11.mode = "LogAdditive",
                   transform.fun = "Log", x11.bias = "SMOOTH", x11.exclude.forecast = TRUE)
  locked$run()
  scores <- persephone3:::dashboard_calendar_scores(locked)
  replay <- persephone3:::dashboard_fixed_refits(locked, scores)
  expect_true(attr(replay, "baseline_offset") < 0.001)
})
