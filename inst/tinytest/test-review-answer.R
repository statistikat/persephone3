local({
  ev <- data.frame(id = c("A/decision","A/endpoint","B/decision","B/endpoint"),
    series = c("A","A","B","B"), stage = c("decision","endpoint","decision","endpoints"),
    candidate = c("","rsa5c","","rsa5c"), period = c("","2024-Q4","",""),
    outcome = c("review","failed","review","not attempted"),
    detail = c("A required expert review.","At 2024-Q4 the endpoint failed.",
               "B required expert review.","B's endpoint was never attempted."),
    stringsAsFactors = FALSE)
  class(ev) <- c("persephone_review_evidence","data.frame")
  called <- 0L
  select <- function(prompt) {
    called <<- called + 1L
    stopifnot(!grepl("B's endpoint", prompt, fixed = TRUE), !grepl("private history", prompt, fixed = TRUE))
    # One row may safely be used as evidence even if it is not first in rank order.
    payload <- jsonlite::fromJSON(tail(strsplit(prompt, "\n", fixed = TRUE)[[1]], 1L))
    ix <- payload$records$row[payload$records$outcome == "failed"]
    list(status = "answered", rows = ix)
  }
  turns <- list(list(question = "private history", ids = "B/decision"))
  a <- reviewAnswer(ev, "Which endpoint failed?", select, "A", turns)
  expect_identical(a$status, "answered")
  expect_identical(a$evidence$id, "A/endpoint")
  expect_true(grepl("[A/endpoint]", a$text, fixed = TRUE))
  expect_identical(called, 1L)
  expect_identical(reviewAnswer(ev,"Why?", select, character())$status, "insufficient_evidence")
  expect_identical(called, 1L)
  b <- reviewAnswer(ev, "Why?", series = "B")
  overview <- "What initially triggered expert review, and were any fallback endpoint checks attempted?"
  expect_identical(reviewAnswer(ev, overview, series = "A"), reviewSummary(ev, "A"))
  expect_identical(reviewAnswer(ev, "Why was this series flagged?", series = "A"), reviewSummary(ev, "A"))
  expect_identical(reviewAnswer(ev, "Show the endpoint history.", series = "A"), reviewSummary(ev, "A"))
  expect_identical(reviewAnswer(ev, series = "A"), reviewSummary(ev, "A"))
  expect_identical(reviewAnswer(ev, series = character())$status, "insufficient_evidence")
  expect_identical(reviewAnswer(ev, overview, select, "A")$mode, "reviewer")
  expect_identical(reviewAnswer(ev, "Why did growth change sign at the first endpoint?")$mode, "report")
  expect_identical(reviewAnswer(ev, "Which initial triggers and endpoint p-values were recorded?")$mode, "report")
  expect_identical(b$mode, "report")
  expect_true(all(b$evidence$series == "B"))
  expect_error(reviewAnswer(ev, "Why?", series = "unknown"), "existing series")
  expect_error(reviewAnswer(ev, NA_character_), "question")
  expect_error(reviewAnswer(ev, paste(rep("x", 2001), collapse = "")), "question")
  wrong <- list('{"status":"answered","rows":[100]}','{"status":"answered","rows":[1,1]}',
    '{"status":"answered","rows":[1.5]}','{"status":"answered","rows":[]}',
    '{"status":"answered","rows":["1"]}','{"status":"answered","rows":[1],"text":"made up"}',
    'not JSON',list(status = "answered", rows = NA_integer_))
  for (x in wrong) {
    invalid <- reviewAnswer(ev, "What happened?", function(prompt) x)
    expect_identical(invalid$status, "reviewer_error")
    expect_identical(nrow(invalid$evidence), 0L)
  }
  expect_identical(reviewAnswer(ev, "What caused it?", function(p)
    '{"status":"insufficient_evidence","rows":[]}')$status, "insufficient_evidence")
  expect_identical(reviewAnswer(ev, "Why?", function(p) stop("private backend message"))$status,
                   "reviewer_error")
  chats <- 0L
  adapter <- reviewLLM(function() {
    chats <<- chats + 1L
    list(chat = function(prompt) '{"status":"answered","rows":[1]}')
  })
  for (i in 1:2) expect_identical(reviewAnswer(ev,"Why?",adapter)$status, "answered")
  expect_identical(chats, 2L)
  # Full series selection and a bounded retrieval context are visible separately.
  large <- ev[rep(1L, 52), ]
  large$id <- paste0("A/",seq_len(nrow(large)))
  result <- reviewAnswer(large, "Why?", function(p) list(status = "answered", rows = 1L))
  expect_identical(result$scope$supplied, 48L)
  expect_identical(result$scope$records, 52L)
  expect_true(grepl("48 of 52",result$text))
})
