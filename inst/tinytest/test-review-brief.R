local({
  base <- list(method = "x13", template = "rsa4", backend = "native")
  screen <- list(decision = "fit", reasons = "Both raw seasonality tests detect seasonal variation.")
  result <- structure(list(input = stats::ts(seq_len(60), start = 2011, frequency = 4),
    status = "review", policy = base, screen = screen, reasons = character(),
    fallback = list(baseline = base, baseline_reasons = character(), attempts = list())),
    class = "persephone_auto")
  hu <- result
  hu$fallback$baseline_reasons <- c("Trading-day effects remain in the adjusted series.",
                                      "The Ljung-Box test detects residual autocorrelation.")
  hu$reasons <- c(hu$fallback$baseline_reasons, "Growth changed sign across releases. Inspect the revision drivers.")
  ep <- data.frame(end = c("2024-Q4", "2025-Q2"), accepted = c(FALSE, TRUE),
                   reasons = c("Endpoint growth changed sign.", ""),
                   growth_then = c(0.7850428, -3.4261386), growth_final = c(-0.1449852, -3.1715257))
  stock <- list(method = "x13", template = "rsa5c", full_status = "passed",
                reasons = character(), endpoints = ep)
  hu$fallback$attempts$x13_rsa5c <- stock
  de <- result
  de$fallback$baseline_reasons <- "Trading-day effects remain in the adjusted series."
  stock$endpoints <- ep[FALSE, ]
  stock$full_status <- "failed"
  stock$reasons <- de$fallback$baseline_reasons
  de$fallback$attempts$x13_rsa5c <- stock
  nat <- c(stock, list(country = "DE"))
  nat$reasons <- "Outlier interventions account for at least 5% of the observation count."
  de$fallback$attempts$x13_rsa5c_country <- nat

  pack <- reviewEvidence(list("Hungary/investment" = hu, Germany = de))
  ans <- reviewSummary(pack)
  expect_identical(ans$status, "answered")
  expect_identical(ans$mode, "summary")
  expect_identical(ans$scope, list(series = 2L, records = nrow(pack), supplied = nrow(pack)))
  expect_identical(names(ans$lines), c("series", "section", "text", "ids"))
  expect_identical(names(ans$evidence), names(pack))
  ids <- unique(unlist(ans$lines$ids, use.names = FALSE))
  expect_identical(ans$evidence, pack[match(ids, pack$id), ])
  expect_true(all(lengths(ans$lines$ids) > 0L))
  expect_true(all(vapply(seq_len(nrow(ans$lines)), function(i)
    all(pack$series[match(ans$lines$ids[[i]], pack$id)] == ans$lines$series[i]), logical(1))))
  initial <- subset(ans$lines, series == "Hungary/investment" & section == "Initial triggers")
  expect_identical(initial$text, hu$fallback$baseline_reasons)
  expect_false(grepl("across releases", ans$text, fixed = TRUE))
  cutoff <- subset(ans$lines, series == "Hungary/investment" & grepl("2024-Q4", text))
  expect_identical(nrow(cutoff), 1L)
  expect_true(all(vapply(c("failed", "growth changed sign", "+0.78504%", "-0.14499%", "-0.93003"),
                         grepl, logical(1), x = cutoff$text, fixed = TRUE)))
  expect_true(grepl("2025-Q2 endpoint checks: passed", ans$text, fixed = TRUE))
  german <- subset(ans$lines, section == "Endpoint history" & series == "Germany")
  expect_identical(nrow(german), 2L)
  expect_true(all(grepl("not attempted", german$text, fixed = TRUE)))
  expect_true(grepl("at least 5%", german$text[2L], fixed = TRUE))
  expect_identical(unique(reviewSummary(pack, "Germany")$evidence$series), "Germany")
  expect_error(reviewSummary(pack, "missing"), "existing series")
  expect_error(reviewSummary(data.frame()), "reviewEvidence")
  expect_identical(reviewSummary(pack, character())$status, "insufficient_evidence")
  extra <- pack
  extra$extra <- 1L
  expect_identical(names(reviewSummary(extra)$evidence), names(pack))

  short <- perAuto(stats::ts(rep(1, 16), frequency = 4L), calendar = "none")
  flat <- perAuto(stats::ts(rep(1, 60), frequency = 4L), calendar = "none")
  first <- result
  first$status <- "adjusted"
  legacy <- result
  legacy$fallback <- NULL
  partial <- de
  partial$fallback$attempts$x13_rsa5c_country$endpoints <- NULL
  cases <- reviewEvidence(list(short = short, flat = flat, first = first, legacy = legacy, partial = partial))
  status <- reviewSummary(cases)
  trigger <- subset(status$lines, section == "Initial triggers")
  expect_true(any(grepl("Short history:", trigger$text[trigger$series == "short"], fixed = TRUE)))
  old <- cases[cases$series == "short" & !grepl("/screen/reason/", cases$id, fixed = TRUE), ]
  before <- reviewSummary(old)
  expect_true(grepl("Short history:", before$text, fixed = TRUE))
  expect_true(any(grepl("/decision/reason/", before$evidence$id, fixed = TRUE)))
  expect_true(any(grepl("Constant increments", trigger$text[trigger$series == "flat"], fixed = TRUE)))
  expect_true(any(grepl("first fit was accepted", trigger$text[trigger$series == "first"], fixed = TRUE)))
  expect_true(any(grepl("no record of the initial", trigger$text[trigger$series == "legacy"], fixed = TRUE)))
  history <- subset(status$lines, section == "Endpoint history")
  expect_true(grepl("no fallback audit|unavailable", history$text[history$series == "legacy"]))
  expect_true(any(grepl("endpoint history is unavailable", history$text[history$series == "partial"], fixed = TRUE)))
  # Removing an endpoint's summary row must not convert a full-sample failure into a claim of no endpoints.
  removed <- pack[pack$series == "Germany" & !endsWith(pack$id, "/endpoints"), ]
  unknown <- reviewSummary(removed)
  expect_false(grepl("were not attempted", unknown$text, fixed = TRUE))
  expect_true(grepl("has no endpoint history", unknown$text, fixed = TRUE))

  many <- hu
  many$fallback$baseline_reasons <- sprintf("Initial issue %d.", seq_len(22))
  many$fallback$attempts[[1L]]$endpoints <- data.frame(end = sprintf("%d-Q1", 2001:2020),
    accepted = TRUE, reasons = "", growth_then = 1, growth_final = 1)
  all <- reviewSummary(reviewEvidence(list(many = many)))
  expect_identical(sum(all$lines$section == "Initial triggers"), 22L)
  expect_identical(sum(grepl("endpoint checks: passed", all$lines$text, fixed = TRUE)), 20L)
})
