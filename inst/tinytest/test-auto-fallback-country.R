local({
  # Eurostat namq_10_gdp, CLV20_MEUR, NSA, frozen 2011 Q1 to 2025 Q4.
  path <- system.file("tinytest", "fixtures", "quarterly-national-td.csv",
                      package = "persephone3", mustWork = TRUE)
  raw <- utils::read.csv(path)
  series <- function(column) ts(raw[[column]], start = c(2011, 1), frequency = 4)
  assess <- function(x, ...) perAuto(x, calendar = "test", backend = "native", ...)
  country_fit <- "x13_rsa5c_country"
  x <- series("czech_gdp")
  cz <- assess(x, country = "cz")
  expect_identical(cz$status, "adjusted")
  expect_identical(names(cz$fallback$attempts), c("x13_rsa5c", country_fit))
  expect_identical(cz$fallback$selected, country_fit)
  expect_identical(cz$policy$template, "rsa5c")
  expect_identical(cz$policy$calendar, "custom")
  expect_identical(cz$policy$country, "CZ")
  trial <- cz$fallback$attempts[[country_fit]]
  expect_true(trial$accepted)
  expect_equal(trial$td_retained, 6L)
  expect_equal(trial$residual_td_p, 0.07135566, tolerance = 1e-5)
  expect_identical(trial$endpoints$end, c("2024-Q4", "2025-Q2"))
  expect_equal(trial$endpoints$td_retained, c(6L, 6L))
  expect_identical(trial$endpoints$accepted, c(TRUE, TRUE))
  expect_equal(trial$endpoints$growth_then, c(0.5042291, 0.8502177), tolerance = 1e-5)
  expect_equal(trial$endpoints$growth_final, c(0.5401788, 0.7437560), tolerance = 1e-5)
  expect_identical(cz$adjusted, releaseSnapshot(cz$fit)$adjusted)

  # Withhold the final two years. All six terms survive on every fit, but
  # the 2022 Q4 endpoint has residual trading days and a growth sign reversal.
  shorter <- assess(window(x, end = c(2023, 4)), country = "CZ")
  trial <- shorter$fallback$attempts[[country_fit]]
  expect_identical(shorter$status, "review")
  expect_identical(shorter$policy$template, "rsa4")
  expect_identical(trial$endpoints$end, c("2022-Q4", "2023-Q2"))
  expect_equal(trial$endpoints$td_retained, c(6L, 6L))
  expect_identical(trial$endpoints$accepted, c(FALSE, TRUE))
  expect_identical(trial$endpoints$same_sign, c(FALSE, TRUE))
  expect_true(grepl("Endpoint growth changed sign", trial$endpoints$reasons[1L]))

  # Romania passed when all six terms were forced. AICc drops the block.
  ro <- series("romanian_investment")
  original <- assess(ro, fallback = "none", country = "RO")
  rejected <- assess(ro, country = "RO")
  trial <- rejected$fallback$attempts[[country_fit]]
  expect_identical(original$fallback$attempts, list())
  expect_identical(rejected$status, "review")
  expect_identical(rejected$policy$calendar, "test")
  expect_identical(rejected$policy$template, "rsa4")
  expect_true(is.null(rejected$fallback$selected))
  expect_equal(trial$td_retained, 0L)
  expect_true(any(grepl("None of the requested trading-day regressors survived", trial$reasons)))
  expect_identical(nrow(trial$endpoints), 0L)
  expect_identical(rejected$adjusted, original$adjusted)
  expect_identical(rejected$diagnostics, original$diagnostics)

  # JD3 rejects the German design at the calendar comparison. Previously
  # an approximation at the final covariance retained all six contrasts.
  de <- assess(series("german_investment"), country = "DE")
  trial <- de$fallback$attempts[[country_fit]]
  expect_identical(de$status, "review")
  expect_equal(trial$td_retained, 0L)
  expect_equal(trial$residual_td_p, 0.04927814, tolerance = 1e-5)
  expect_true(any(grepl("None of the requested trading-day regressors survived", trial$reasons)))
  expect_identical(nrow(trial$endpoints), 0L)

  # Without a supported explicit country, the previous quarterly path applies.
  stock <- assess(x)
  expect_identical(stock$status, "review")
  expect_identical(names(stock$fallback$attempts), "x13_rsa5c")
  outside <- assess(x, country = "BE")
  expect_identical(outside$fallback, stock$fallback)
  expect_identical(outside$adjusted, stock$adjusted)
  expect_error(assess(x, country = c("CZ", "DE")), "country")
  expect_error(assess(x, country = NA_character_), "country")
  expect_error(assess(x, country = "CZE"), "country")

  # The fit needs one additional year of calendar dates for its forecasts.
  calendar <- persephone3:::auto_country_td
  inside <- ts(1:40, end = c(2034, 4), frequency = 4)
  expect_true(is.ts(calendar(inside, "CZ")))
  expect_true(is.null(calendar(ts(1:40, end = c(2035, 1), frequency = 4), "CZ")))
  expect_true(is.null(calendar(ts(1:40, start = c(1999, 4), frequency = 4), "CZ")))
})
