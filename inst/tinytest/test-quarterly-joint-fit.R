local({
  # Frozen Eurostat namq_10_gdp, CLV20_MEUR, NSA, 2011 Q1 to 2025 Q4.
  # The national-calendar reference fits use JDemetra+ 3.9 and 3.10.
  raw <- utils::read.csv(system.file("tinytest", "fixtures", "quarterly-joint-fit.csv",
                                    package = "persephone3", mustWork = TRUE))
  expect_identical(raw$period, sprintf("%d-Q%d", rep(2011:2025, each = 4L), 1:4))
  series <- function(y) ts(y, start = c(2011, 1), frequency = 4)
  hr <- series(raw$croatian_gdp)
  mt <- series(raw$maltese_consumption)

  # The public fallback selects the national block by AICc and drops it
  # for both series. No endpoint can qualify after a failed full sample.
  for (country in c("HR", "MT")) {
    x <- if (country == "HR") hr else mt
    result <- perAuto(x, calendar = "test", country = country, backend = "native")
    trial <- result$fallback$attempts$x13_rsa5c_country
    expect_identical(result$status, "review")
    expect_true(is.null(result$fallback$selected))
    expect_identical(trial$td_selection, "AICc")
    expect_identical(trial$td_retained, 0L)
    expect_identical(trial$full_status, "failed")
    expect_identical(nrow(trial$endpoints), 0L)
  }

  # Force all six national terms to exercise joint estimation separately.
  forced <- function(x, country) {
    design <- persephone3:::auto_country_td(x, country)
    td <- td_context(x, td = design, method = "x13", test = "None")
    fit <- perX13(x, template = "rsa5c", backend = "native", td = td)
    fit$run()
    quality <- persephone3:::auto_quality(fit, x, "test")
    list(model = fit$output$model, terms = fit$output$external_regression$table,
         engine = quality$diagnostics$engine, reasons = quality$reasons)
  }
  orders <- function(model) unname(unlist(model[c("p", "d", "q", "bp", "bd", "bq")]))
  days <- c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat")

  # Croatia passes on the full sample and at the first endpoint. In 2025
  # Q2 the AR(1) disappears and the Ljung-Box decision changes.
  expect_identical(length(forced(hr, "HR")$reasons), 0L)
  expect_identical(length(forced(window(hr, end = c(2024, 4)), "HR")$reasons), 0L)
  h <- forced(window(hr, end = c(2025, 2)), "HR")
  expect_identical(h$terms$name, days)
  expect_equal(orders(h$model), c(0, 1, 0, 0, 1, 1))
  expect_identical(sort(h$model$variables$name), c("TC (2020-04-01)", "TC (2020-07-01)"))
  expect_true(abs(h$engine$independence$pvalue - 0.0462166104623) < 2e-8)
  expect_identical(h$reasons, "The Ljung-Box test detects residual autocorrelation.")

  # Malta switches to logs and fails the full-sample residual TD test.
  m <- forced(mt, "MT")
  expect_identical(m$terms$name, days)
  expect_true(m$model$log)
  expect_equal(orders(m$model), c(1, 1, 0, 0, 1, 1))
  expect_true(abs(m$engine$td_sa_all$pvalue - 0.0110880032825) < 2e-8)
  expect_identical(m$reasons, "Trading-day effects remain in the adjusted series.")

  # The Luxembourg RSA4 fit has mean correction and a seasonal MA near -1.
  # Check the four X-11 extension values and the resulting review decision.
  lu <- perAuto(series(raw$luxembourg_gdp), method = "x13", calendar = "test",
                backend = "native")
  expect_identical(lu$status, "adjusted")
  expect_identical(lu$policy$template, "rsa4")
  expect_identical(lu$fallback$attempts, list())
  expect_true(lu$fit$output$model$mean)
  forecasts <- lu$fit$output$preadjustment$tables$a1a
  expect_equal(tsp(forecasts), c(2026, 2026.75, 4))
  # Use an absolute error bound because the previous initializer shifted
  # all four values by 1e-8 or more at this scale.
  expected <- c(17577.739432662522, 17957.992226157563,
                17723.528346371688, 18463.154857619287)
  expect_true(max(abs(as.numeric(forecasts) - expected)) < 1e-9)
  expect_true(abs(lu$diagnostics$engine$td_sa_all$pvalue - 0.0774957736988) < 2e-8)
})
