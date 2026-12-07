local({
  raw <- utils::read.csv(system.file("tinytest", "fixtures", "quarterly-national-td.csv",
                                    package = "persephone3", mustWork = TRUE))
  assess <- function(series, country) perAuto(stats::ts(series, start = c(2011, 1), frequency = 4),
    country = country, calendar = "test", backend = "native")
  cz <- assess(raw$czech_gdp, "CZ")
  de <- assess(raw$german_investment, "DE")
  series <- list("German fixed investment" = de, "Czech GDP" = cz)
  facts <- reviewEvidence(series)
  expect_inherits(facts, "persephone_review_evidence")
  expect_identical(names(facts), c("id", "series", "stage", "candidate", "period", "outcome", "detail"))
  expect_true(all(vapply(facts, is.character, logical(1))))
  expect_identical(anyDuplicated(facts$id), 0L)
  expect_identical(sort(facts$id), sort(reviewEvidence(rev(series))$id))
  nat <- subset(facts, candidate == "x13_rsa5c_country")
  germ <- subset(nat, series == "German fixed investment")
  expect_identical(germ$outcome[germ$stage == "endpoints"], "not attempted")
  expect_identical(germ$outcome[germ$stage == "full_sample"], "failed")
  expect_true(any(grepl("3 outlier interventions in 60 quarters", germ$detail)))
  expect_identical(sort(germ$period[germ$stage == "intervention"]), c("2013-Q1", "2020-Q2", "2021-Q3"))
  expect_true(any(grepl("0.71809", germ$detail, fixed = TRUE)))
  czech <- subset(nat, series == "Czech GDP")
  expect_identical(czech$period[czech$stage == "endpoint" & czech$outcome == "passed"], c("2024-Q4", "2025-Q2"))
  expect_equal(sum(grepl("retained 6 of 6", czech$detail, fixed = TRUE)), 3L)
  expect_true(any(grepl("36.468", czech$detail, fixed = TRUE)))
  expect_true(any(grepl("+0.50423%", czech$detail, fixed = TRUE)))
  expect_true(any(grepl("+0.54019%", czech$detail, fixed = TRUE)))
  expect_true(any(grepl("-0.10647 percentage points", czech$detail, fixed = TRUE)))

  # Early audit versions retained only the rejection reason for national fits.
  old <- de
  old$fallback$attempts$x13_rsa5c_country$outliers <- NULL
  old$fallback$attempts$x13_rsa5c_country$full_status <- NULL
  legacy <- subset(reviewEvidence(list(old = old)), candidate == "x13_rsa5c_country")
  expect_identical(legacy$outcome[legacy$stage == "outliers"], "unavailable")
  expect_false(any(legacy$stage == "intervention"))
  expect_identical(legacy$outcome[legacy$stage == "full_sample"], "failed")
  for (reason in c("Fit unavailable: missing engine", "Validation unavailable: failed to read output")) {
    old$fallback$attempts$x13_rsa5c_country$reasons <- c("Fitting warning: a warning", reason)
    legacy <- subset(reviewEvidence(list(old = old)), candidate == "x13_rsa5c_country")
    expect_identical(legacy$outcome[legacy$stage == "full_sample"], "unavailable")
    expect_identical(legacy$outcome[legacy$stage == "endpoints"], "not attempted")
    expect_true(grepl("full-sample checks unavailable", legacy$detail[legacy$stage == "endpoints"], fixed = TRUE))
  }
  old$fallback$attempts$x13_rsa5c_country$endpoints <- NULL
  legacy <- subset(reviewEvidence(list(old = old)), candidate == "x13_rsa5c_country")
  expect_identical(legacy$outcome[legacy$stage == "endpoints"], "unavailable")

  changed <- assess(head(raw$czech_gdp, 52), "CZ")
  ends <- subset(reviewEvidence(list(short = changed)), candidate == "x13_rsa5c_country" &
                 stage == "endpoint" & outcome == "failed")
  expect_identical(ends$period, "2022-Q4")
  mock <- cz
  mock$reasons <- c(mock$reasons, "Fit unavailable: secret-path-123")
  mock$fallback$attempts$x13_rsa5c_country$endpoints[1L, c("accepted", "growth_then", "reasons")] <-
    list(FALSE, NA_real_, "A policy flag. | Fitting warning: secret\ncontinued | secret-path-123")
  incomplete <- reviewEvidence(list(fake = mock))
  expect_false(any(grepl("secret", incomplete$detail, fixed = TRUE)))
  cutoff <- subset(incomplete, candidate == "x13_rsa5c_country" & period == "2024-Q4" & stage == "endpoint")
  expect_identical(cutoff$outcome, c("failed", "unavailable"))
  expect_true(grepl("gate was attempted", cutoff$detail[1L], fixed = TRUE))
  expect_true(grepl("growth sign comparison was unavailable", cutoff$detail[2L], fixed = TRUE))
  flat <- perAuto(stats::ts(rep(1, 80), frequency = 4), calendar = "none")
  short <- perAuto(stats::ts(1:4, frequency = 4), calendar = "none")
  pre <- reviewEvidence(list(level = flat, short = short))
  expect_identical(pre$outcome[pre$stage == "decision"], c("unadjusted", "review"))
  expect_true(all(pre$outcome[pre$stage == "baseline"] == "not attempted"))
  expect_false(anyDuplicated(reviewEvidence(stats::setNames(list(flat, short), c("a/b", "a%2Fb")))$id) > 0L)
  expect_error(reviewEvidence(list(flat)), "distinct, nonempty")
  expect_error(reviewEvidence(stats::setNames(list(flat, short), c("x", "x"))), "distinct, nonempty")
  expect_error(reviewEvidence(list(x = 3)), "perAuto results")
})
