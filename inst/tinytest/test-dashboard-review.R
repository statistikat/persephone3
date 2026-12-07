local({
  facts <- structure(data.frame(
    id = c("A/decision", "A/endpoints", "B/decision", "B/endpoints", "A/baseline/reason/1", "A/screen"),
    series = c("A", "A", "B", "B", "A", "A"),
    stage = c("decision", "endpoints", "decision", "endpoints", "reason", "screen"),
    candidate = "", period = "", outcome = c("review", "not attempted", "adjusted", "passed", "flagged", "passed"),
    detail = c("Needs review.", "Endpoint tests were not attempted.", "Adjusted.", "Endpoint tests passed.",
               "Baseline reason: Outliers exceeded the threshold.", "Screen passed."),
    stringsAsFactors = FALSE), class = c("persephone_review_evidence", "data.frame"))
  calls <- list()
  reviewer <- function(prompt) {
    calls[[length(calls) + 1L]] <<- prompt
    if (grepl("partial evidence example", prompt, fixed = TRUE))
      list(status = "insufficient_evidence", rows = 1L) else list(status = "answered", rows = 1L)
  }
  app <- persephone3:::review_dashboard_app(facts, "Analyst <test>", reviewer)
  expect_error(createDashboard(facts, reviewer = 42), "function or NULL")
  expect_error(createDashboard(facts, file = tempfile()), "evidence panel")
  shiny::testServer(app, {
    session$setInputs(series = "A", decision = "", mode = "report")
    summary_html <- output$decision_summary$html
    expect_true(grepl("Decision summary", summary_html, fixed = TRUE))
    expect_true(grepl("Initial triggers", summary_html, fixed = TRUE))
    expect_true(grepl("Endpoint history", summary_html, fixed = TRUE))
    expect_true(grepl("Inspect source A/baseline/reason/1", summary_html, fixed = TRUE))
    expect_false(grepl("B/endpoints", summary_html, fixed = TRUE))
    session$setInputs(summary_citation = match("A/screen", facts$id))
    expect_null(citation())
    session$setInputs(summary_citation = match("A/baseline/reason/1", facts$id))
    expect_identical(citation(), "A/baseline/reason/1")
    expect_null(output$decision_summary)
    session$setInputs(show_all = 1L)
    expect_null(citation())
    expect_identical(output$decision_summary$html, summary_html)
    session$setInputs(question = paste("What initially triggered expert review for this series,",
                                       "and were any fallback endpoint checks attempted?"), ask = 1L)
    expect_true(grepl("Initial triggers", output$response$html, fixed = TRUE))
    expect_true(grepl("Endpoint history", output$response$html, fixed = TRUE))
    expect_false(grepl("review-facts", output$response$html, fixed = TRUE))
    session$setInputs(citation = match("A/endpoints", facts$id))
    expect_identical(citation(), "A/endpoints")
    session$setInputs(show_all = 2L)
    session$setInputs(series = "B", summary_citation = match("A/endpoints", facts$id))
    expect_null(citation())
    session$setInputs(series = "A")
    session$setInputs(question = "What do the endpoint tests show?", ask = 1L)
    expect_identical(length(calls), 0L)
    expect_identical(response()$result$mode, "report")
    expect_true(all(response()$result$evidence$series == "A"))
    session$setInputs(mode = "reviewer", series = c("A", "B"))
    expect_null(response())
    expect_identical(history(), list())
    for (i in 1:3)
      session$setInputs(question = paste("Which endpoint tests were recorded?", i), ask = i + 1L)
    expect_identical(length(calls), 3L)
    expect_identical(length(history()), 2L)
    expect_true(all(vapply(history(), function(turn) length(turn$ids) == 1L, logical(1))))
    id <- response()$result$evidence$id[1L]
    session$setInputs(citation = match(id, facts$id))
    expect_identical(citation(), id)
    expect_true(grepl(id, output$citation_focus$html, fixed = TRUE))
    session$setInputs(show_all = 1L)
    expect_null(citation())
    session$setInputs(series = "B")
    expect_identical(history(), list())
    expect_null(response())
    session$setInputs(citation = 2L)
    expect_null(citation())
    session$setInputs(ask = 5L, question = strrep("x", 2001))
    expect_identical(length(calls), 3L)
    expect_true(grepl("2,000", output$response$html, fixed = TRUE))
    session$setInputs(question = "Why did these endpoints pass?", ask = 6L)
    expect_identical(length(calls), 4L)
    expect_identical(response()$result$evidence$series, "B")
    session$setInputs(reset = 1L)
    expect_null(response())
    expect_identical(history(), list())
    session$setInputs(series = character(), ask = 7L, question = "Which endpoint?")
    expect_identical(length(calls), 4L)
    expect_true(grepl("Select at least one series", output$response$html, fixed = TRUE))
    session$setInputs(series = "B")
    session$setInputs(question = "Endpoint partial evidence example?", ask = 8L)
    expect_identical(response()$result$status, "insufficient_evidence")
    expect_true(grepl("remains unresolved", output$response$html, fixed = TRUE))
    expect_true(grepl("Inspect source", output$response$html, fixed = TRUE))
  })
  group <- do.call(rbind, lapply(LETTERS[1:4], function(series) {
    one <- facts[facts$series == "A", ]
    one$series <- series
    one$id <- sub("^A/", paste0(series, "/"), one$id)
    one
  }))
  shiny::testServer(persephone3:::review_dashboard_app(group), {
    session$setInputs(series = LETTERS[1:4])
    html <- output$decision_summary$html
    expect_true(grepl('<details class="review-series-card" open=', html, fixed = TRUE))
    for (series in LETTERS[1:4]) {
      expect_true(grepl(paste0("<summary>", series, "</summary>"), html, fixed = TRUE))
      expect_true(grepl(paste0("Inspect source ", series, "/endpoints"), html, fixed = TRUE))
    }
    session$setInputs(summary_citation = match("D/endpoints", group$id))
    expect_identical(citation(), "D/endpoints")
  })
})
