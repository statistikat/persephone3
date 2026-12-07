# The summary and question interface share validation and series selection.
review_scope_evidence <- function(evidence, series = NULL) {
  fields <- c("id", "series", "stage", "candidate", "period", "outcome", "detail")
  if (!inherits(evidence, "persephone_review_evidence") ||
      !all(fields %in% names(evidence)) || anyNA(evidence$id) ||
      anyDuplicated(evidence$id) || !all(nzchar(evidence$id)))
    stop("Supply evidence from reviewEvidence().", call. = FALSE)
  if (!is.null(series)) {
    if (!is.character(series) || anyNA(series) || !all(series %in% evidence$series))
      stop("Select existing series IDs.", call. = FALSE)
    evidence <- evidence[evidence$series %in% series, , drop = FALSE]
  }
  evidence[, fields, drop = FALSE]
}

review_summary_series <- function(e) {
  lines <- list()
  add <- function(section, text, rows) {
    line <- data.frame(series = e$series[1L], section = section,
                       text = paste(text, collapse = " "), stringsAsFactors = FALSE)
    line$ids <- I(list(unique(rows$id)))
    lines[[length(lines) + 1L]] <<- line
  }
  # The first slash follows the encoded series ID, even when the raw ID contains slashes.
  path <- sub("^[^/]*/", "", e$id)
  screen <- e[path == "screen", ]
  base <- e[path == "baseline", ]
  decision <- e[path == "decision", ]
  trigger <- e[startsWith(path, "baseline/reason/") | startsWith(path, "screen/reason/"), ]
  # Older ledgers stored these perAuto span flags under the final decision.
  # Their source is unambiguous. Other decision reasons may concern later releases.
  if (any(screen$outcome %in% c("review", "unadjusted")) && !any(startsWith(path, "screen/reason/"))) {
    span <- e[startsWith(path, "decision/reason/") & grepl("^Decision reason: (Short|Long) history:", e$detail), ]
    trigger <- rbind(trigger, span)
  }
  unknown <- e[path == "baseline/reasons-unavailable", ]
  fallback <- e[path == "fallback", ]
  part <- "Initial triggers"
  if (any(screen$outcome %in% c("review", "unadjusted")))
    add(part, screen$detail, screen)
  # Only the first colon belongs to the source label; keep any colon in the reason itself.
  reason_text <- function(rows) sub("^[^:]*: ?", "", rows$detail)
  for (i in seq_len(nrow(trigger))) add(part, reason_text(trigger[i, ]), trigger[i, ])
  if (nrow(unknown)) add(part, unknown$detail, unknown)
  if (!length(lines)) {
    none <- e[path == "fallback" & e$outcome == "not attempted", ]
    if (any(decision$outcome == "adjusted") && nrow(none) && any(base$outcome == "recorded")) {
      add(part, "The first fit was accepted without a recorded review trigger.", rbind(base, decision, none))
    } else if (any(fallback$outcome == "unavailable")) {
      add(part, "Initial review trigger history is unavailable in the supplied evidence.", fallback)
    } else if (any(base$outcome == "recorded")) {
      add(part, "No initial review trigger is recorded in the supplied baseline evidence.", base)
    } else {
      add(part, "Initial review trigger history is unavailable in the supplied evidence.",
          if (nrow(screen)) screen else e[1L, ])
    }
  }

  part <- "Endpoint history"
  global <- e[path == "endpoints", ]
  if (nrow(global)) {
    if (nrow(fallback) && global$outcome == "not attempted" && fallback$outcome == "not attempted")
      add(part, "No fallback was attempted, so no endpoint checks ran.", rbind(fallback, global))
    else add(part, global$detail, global)
  }
  candidates <- e[startsWith(path, "fallback/") & nzchar(e$candidate), ]
  for (candidate in unique(candidates$candidate)) {
    a <- candidates[candidates$candidate == candidate, ]
    full <- a[a$stage == "full_sample", ]
    skipped <- a[a$stage == "endpoints", ]
    reasons <- a[a$stage == "reason" & !nzchar(a$period), ]
    selected <- a[a$stage == "fallback" & a$outcome == "passed", ]
    dates <- unique(a$period[nzchar(a$period) & a$stage %in% c("endpoint", "reason", "trading_days")])
    if (nrow(skipped)) {
      # The explicit endpoint-history row can report non-attempt or missing history.
      verdict <- skipped$detail
      if (any(skipped$outcome == "unavailable") && nrow(full)) verdict <- c(full$detail, verdict)
      add(part, c(verdict, reason_text(reasons)), rbind(skipped, full, reasons))
    } else if (nrow(full) || nrow(selected)) {
      add(part, c(full$detail, reason_text(reasons), selected$detail), rbind(full, reasons, selected))
    }
    if (!nrow(skipped) && !length(dates)) {
      add(part, paste(candidate, "has no endpoint history in the supplied evidence."),
          if (nrow(full)) full else a[1L, ])
    }
    for (period in dates) {
      at <- a[a$period == period, ]
      gate <- at[at$stage == "endpoint" & endsWith(at$id, "/check"), ]
      if (!nrow(gate)) {
        add(part, paste(candidate, "at", period, "has no recorded endpoint verdict."), at[1L, ])
        next
      }
      why <- at[at$stage == "reason" & gate$outcome != "passed", ]
      growth <- at[at$stage == "endpoint" & endsWith(at$id, "/growth"), ]
      if (!any(grepl("growth changed sign", why$detail, ignore.case = TRUE)) &&
          !any(gate$outcome != "passed" & growth$outcome == "unavailable"))
        growth <- growth[FALSE, ]
      growth_text <- sub("^.* growth was ", "Growth was ", growth$detail)
      add(part, c(gate$detail, reason_text(why), growth_text), rbind(gate, why, growth))
    }
  }
  if (!nrow(global) && !nrow(candidates)) {
    if (any(fallback$outcome == "not attempted")) add(part, fallback$detail, fallback)
    else add(part, "Fallback endpoint history is unavailable in the supplied evidence.",
             if (nrow(fallback)) fallback else e[1L, ])
  }
  do.call(rbind, lines)
}

#' Summarize initial review triggers and fallback endpoint checks
#'
#' @param evidence A table returned by [reviewEvidence()].
#' @param series Character vector of series IDs to include. The default covers
#'   all supplied series. An empty vector selects none.
#' @return A list with `mode = "summary"`, readable `text`, the cited
#'   `evidence` rows, and `scope` counts for series, records and supplied rows.
#'   The `lines` data frame gives the series, section and text of each displayed
#'   line and a list-column of source `ids`. The status is `"answered"` for a
#'   nonempty selection, including when a line reports unavailable records, and
#'   `"insufficient_evidence"` for an empty selection.
#' @details Reads all selected records locally and includes each recorded
#'   initial trigger, candidate and cutoff. A dated gate can reject a candidate
#'   even when growth cannot be compared. Later release comparisons are outside
#'   the initial review stage.
#' @examples
#' x <- perAuto(AirPassengers, calendar = "test")
#' reviewSummary(reviewEvidence(list(passengers = x)))$text
#' @export
reviewSummary <- function(evidence, series = NULL) {
  e <- review_scope_evidence(evidence, series)
  series_ids <- unique(e$series)
  scope <- list(series = length(series_ids), records = nrow(e), supplied = nrow(e))
  if (!length(series_ids)) {
    lines <- data.frame(series = character(), section = character(), text = character(), ids = I(list()))
    return(list(status = "insufficient_evidence", mode = "summary", text = "No series selected.",
                evidence = e, scope = scope, lines = lines))
  }
  lines <- do.call(rbind, lapply(series_ids, function(s) review_summary_series(e[e$series == s, ])))
  rownames(lines) <- NULL
  ids <- unique(unlist(lines$ids, use.names = FALSE))
  paragraphs <- vapply(series_ids, function(s) {
    local <- lines[lines$series == s, ]
    parts <- vapply(unique(local$section), function(section)
      paste(c(section, local$text[local$section == section]), collapse = "\n"), character(1))
    paste(c(s, parts), collapse = "\n")
  }, character(1))
  list(status = "answered", mode = "summary", text = paste(paragraphs, collapse = "\n\n"),
       evidence = e[match(ids, e$id), , drop = FALSE], scope = scope, lines = lines)
}
