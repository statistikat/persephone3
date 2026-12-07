#' Prepare citable evidence from completed automatic adjustments
#'
#' @param results A named list of [perAuto()] results with distinct, nonempty
#'   series IDs. The input order determines display order.
#' @return A data frame of class `persephone_review_evidence` with character
#'   columns `id`, `series`, `stage`, `candidate`, `period`, `outcome` and
#'   `detail`. Each ID identifies one recorded fact within the supplied result.
#'   IDs are independent of the order of the series. Keep the table alongside
#'   an exported review to preserve its citations across runs and vintages.
#' @details Reads the saved audit without fitting models. Dates and counts for
#'   rejected alternatives require a fallback audit that retained their outlier
#'   inventories. Older results explicitly report unavailable evidence. The
#'   table includes series IDs, measured diagnostics, fitted intervention dates
#'   and growth comparisons. It excludes input observations, adjusted levels,
#'   model objects and free-text engine warning or error payloads.
#' @examples
#' x <- perAuto(AirPassengers, calendar = "test")
#' facts <- reviewEvidence(list(passengers = x))
#' facts[facts$stage == "decision", ]
#' @export
reviewEvidence <- function(results) {
  ids <- names(results)
  if (!is.list(results) || !length(results) || is.null(ids) || anyNA(ids) ||
      any(!nzchar(trimws(ids))) || anyDuplicated(ids) ||
      !all(vapply(results, inherits, logical(1), "persephone_auto")))
    stop("Supply a named list of perAuto results with distinct, nonempty series IDs.", call. = FALSE)
  result <- do.call(rbind, unname(Map(review_series_evidence, results, ids)))
  rownames(result) <- NULL
  class(result) <- c("persephone_review_evidence", "data.frame")
  result
}

# Strip raw engine messages, which can include data, paths or model input.
review_reason <- function(reason) {
  if (!length(reason)) return(character())
  messages <- c("Fit unavailable" = "The fitting engine could not produce a fit.",
    "Validation unavailable" = "Validation of this fit was unavailable.",
    "Fitting warning" = "The fitting engine reported a warning.",
    "Raw seasonality evidence unavailable" = "Raw seasonality evidence was unavailable.",
    "Revision comparison unavailable" = "The requested release comparison was unavailable.")
  for (prefix in names(messages))
    reason[startsWith(reason, paste0(prefix, ":"))] <- messages[[prefix]]
  reason[reason == "No fallback passed the full-sample and endpoint checks."] <-
    "No attempted fallback met all acceptance conditions."
  unique(reason[!is.na(reason) & nzchar(reason)])
}

review_spec_label <- function(spec) {
  method <- switch(spec$method %||% "", x13 = "X-13", tramoseats = "TRAMO-SEATS", "model")
  name <- paste(method, sub("C$", "c", toupper(spec$template %||% "")))
  if (!is.null(spec$country)) sprintf("National %s (%s)", name, spec$country) else name
}

review_number <- function(value) sprintf("%.5g", value)

review_series_evidence <- function(x, series) {
  rows <- list()
  val <- function(z) length(z) == 1L && is.finite(z)
  add <- function(key, stage, outcome, detail, candidate = "", period = "") {
    rows[[length(rows) + 1L]] <<- list(
      id = paste0(utils::URLencode(enc2utf8(series), reserved = TRUE, repeated = TRUE), "/", key),
      series = series, stage = stage, candidate = candidate, period = period, outcome = outcome, detail = detail)
  }
  reasons <- function(items, path, candidate, label, period = "") {
    items <- review_reason(items)
    for (i in seq_along(items))
      add(paste0(path, "/reason/", i), "reason", "recorded", paste(label, items[i]), candidate, period)
  }
  td <- function(p, path, candidate, label, period = "") {
    detail <- if (val(p)) sprintf("%s residual trading-day p-value was %s.", label, review_number(p)) else
      sprintf("%s residual trading-day p-value was unavailable.", label)
    add(paste0(path, "/td-p"), "trading_days", if (val(p)) "recorded" else "unavailable", detail, candidate, period)
  }
  retained <- function(n, path, candidate, label, period = "") {
    detail <- if (val(n)) sprintf("%s retained %d of 6 national trading-day contrasts by AICc.", label, n) else
      sprintf("%s has no recorded national trading-day retention count.", label)
    add(paste0(path, "/td-terms"), "trading_days", if (val(n)) "recorded" else "unavailable", detail, candidate, period)
  }
  inventory <- function(tbl, path, candidate, label) {
    if (!is.data.frame(tbl) || !all(c("type", "date") %in% names(tbl))) {
      add(paste0(path, "/outliers"), "outliers", "unavailable",
          sprintf("%s has no retained outlier inventory in this audit.", label), candidate)
      return()
    }
    n <- nrow(tbl)
    span <- length(x$input)
    units <- switch(as.character(stats::frequency(x$input)), "4" = "quarters", "12" = "months", "observations")
    add(paste0(path, "/outliers"), "outliers", "recorded",
        sprintf("%s fitted %d outlier intervention%s in %d %s (%s%%).", label, n, if (n == 1L) "" else "s",
                span, units, review_number(100 * n / span)), candidate)
    for (i in seq_len(n)) {
      date <- tbl$date[i]
      period <- if (is.na(date)) "" else if (stats::frequency(x$input) == 4L)
        sprintf("%s-Q%d", format(date, "%Y"), (as.integer(format(date, "%m")) - 1L) %/% 3L + 1L) else
          format(date, "%Y-%m")
      type <- as.character(tbl$type[i])
      if (is.na(type) || !type %in% c("AO", "LS", "TC", "SO", "IO")) type <- "outlier"
      add(paste0(path, "/intervention/", i), "intervention", "recorded",
          paste0(label, " recorded a fitted ", type, " intervention",
                 if (nzchar(period)) paste0(" in ", period) else " with an unavailable date", "."), candidate, period)
    }
  }

  audit <- x$fallback
  selected <- audit$selected
  returned <- if (!is.null(x$fit)) sprintf(" Returned fit: %s.", review_spec_label(
    x$policy[c("method", "template")])) else ""
  add("decision", "decision", x$status, paste0("perAuto decision: ", x$status, ".", returned))
  screen <- x$screen
  add("screen", "screen", screen$decision,
      paste(c(sprintf("Raw seasonality screen: %s.", screen$decision), review_reason(screen$reasons)), collapse = " "))
  for (test in names(screen$tests)) {
    p <- screen$tests[[test]]
    if (val(p))
      add(paste0("screen/", test), "screen", "recorded",
          sprintf("Raw seasonality %s test p-value was %s.", test, review_number(p)))
  }
  # A span flag can require review even when the raw screen stops before
  # fitting. For a fitted series the same flag is recorded in baseline_reasons.
  if (!identical(screen$decision, "fit") || is.null(audit$baseline_reasons)) {
    span_flags <- x$reasons[grepl("^(Short|Long) history:", x$reasons)]
    reasons(span_flags, "screen", "", "Screen flag:")
  }
  reasons(setdiff(x$reasons, screen$reasons), "decision", "", "Decision reason:")
  baseline <- audit$baseline
  if (is.null(baseline) && is.null(selected)) baseline <- x$policy[c("method", "template", "backend")]
  base_name <- review_spec_label(baseline)
  base_id <- paste(baseline$method, baseline$template, sep = "_")
  if (!identical(screen$decision, "fit")) {
    add("baseline", "baseline", "not attempted", "Screening stopped before a baseline fit.", base_id)
  } else {
    add("baseline", "baseline", "recorded", paste("Initial specification:", base_name), base_id)
    reasons(audit$baseline_reasons, "baseline", base_id, paste0("Baseline ", base_name, ":"))
    if (is.null(audit$baseline_reasons))
      add("baseline/reasons-unavailable", "baseline", "unavailable",
          "The audit has no record of the initial review triggers.", base_id)
    metrics <- if (is.null(selected)) x$diagnostics else audit$baseline_diagnostics
    if (!is.null(metrics$engine) && !identical(metrics$calendar_check, "inapplicable"))
      td(metrics$engine$td_sa_all$pvalue, "baseline", base_id, base_name)
    lb <- metrics$engine$independence$pvalue
    if (val(lb))
      add("baseline/ljung-box", "baseline", "recorded",
          sprintf("%s residual autocorrelation (Ljung-Box) p-value was %s.", base_name, review_number(lb)), base_id)
    tests <- metrics$residual_seasonality
    if (is.data.frame(tests)) {
      for (i in seq_len(nrow(tests))) {
        p <- tests$pvalue[i]
        detail <- if (val(p)) paste("p-value was", review_number(p)) else as.character(tests$status[i])
        add(paste0("baseline/seasonality/", i), "baseline", if (val(p)) "recorded" else "unavailable",
            sprintf("%s residual seasonality %s test: %s.", base_name, tests$test[i], detail), base_id)
      }
    }
    inventory(metrics$outliers, "baseline", base_id, base_name)
  }
  if (!length(audit$attempts)) {
    known <- !is.null(audit) && "attempts" %in% names(audit)
    add("fallback", "fallback", if (known) "not attempted" else "unavailable",
        if (known) "No fallback was attempted." else "This result has no fallback audit.")
    add("endpoints", "endpoints", if (known) "not attempted" else "unavailable",
        if (known) "No fallback endpoint checks were attempted." else "Fallback endpoint records are unavailable.")
  }

  for (key in names(audit$attempts)) {
    a <- audit$attempts[[key]]
    path <- paste0("fallback/", key)
    label <- review_spec_label(a)
    if (identical(key, "x13_rsa5c")) label <- paste("Stock", label)
    ep <- a$endpoints
    state <- a$full_status
    if (is.null(state)) {
      # Earlier audits stored the engine failure or rejection reason only.
      unavailable <- any(grepl("^(Fit|Validation) unavailable:", a$reasons))
      state <- if (NROW(ep) > 0L) "passed" else if (length(a$reasons) && !unavailable) "failed" else "unavailable"
    }
    add(paste0(path, "/full"), "full_sample", state,
        sprintf("%s full-sample checks: %s.", label, state), key)
    reasons(a$reasons, path, key, paste0(label, " full sample:"))
    td(a$residual_td_p, path, key, paste(label, "full-sample"))
    if (identical(a$td_selection, "AICc")) {
      retained(a$td_retained, path, key, paste(label, "full sample"))
      if (val(a$aicc_gain))
        add(paste0(path, "/aicc"), "trading_days", "recorded",
            sprintf("%s full-sample AICc gain from including the national block was %s.", label, review_number(a$aicc_gain)), key)
    }
    tbl <- a$outliers
    if (is.null(tbl) && identical(key, selected)) tbl <- x$diagnostics$outliers
    inventory(tbl, path, key, label)
    if (identical(selected, key))
      add(paste0(path, "/selected"), "fallback", "passed", sprintf("%s was the selected fallback.", label), key)
    if (is.null(ep)) {
      add(paste0(path, "/endpoints"), "endpoints", "unavailable",
          sprintf("%s endpoint history is unavailable in this audit.", label), key)
      next
    }
    if (!nrow(ep)) {
      cause <- switch(state, failed = " because the full-sample gate did not pass",
                      unavailable = " (full-sample checks unavailable)", "")
      add(paste0(path, "/endpoints"), "endpoints", "not attempted",
          sprintf("%s endpoint checks were not attempted%s.", label, cause), key)
      next
    }
    for (i in seq_len(nrow(ep))) {
      e <- ep[i, , drop = FALSE]
      period <- as.character(e$end)
      epath <- paste(path, period, sep = "/")
      elabel <- paste(label, "at", period)
      outcome <- if (isTRUE(e$accepted)) "passed" else if (identical(e$accepted, FALSE)) "failed" else "unavailable"
      comparable <- val(e$growth_then) && val(e$growth_final)
      verdict <- if (outcome == "failed" && !comparable)
        sprintf("%s endpoint gate was attempted and did not accept the candidate.", elabel) else
          sprintf("%s endpoint checks: %s.", elabel, outcome)
      add(paste0(epath, "/check"), "endpoint", outcome, verdict, key, period)
      detail <- if (comparable)
        sprintf("%s growth was %+.5g%% at the cutoff and %+.5g%% in the full sample (%+.5g percentage points).",
                elabel, e$growth_then, e$growth_final, e$growth_final - e$growth_then) else
          sprintf("%s growth sign comparison was unavailable because comparable finite growth was missing.", elabel)
      add(paste0(epath, "/growth"), "endpoint", if (comparable) "recorded" else "unavailable",
          detail, key, period)
      # Legacy endpoint reasons concatenate messages using " | ". An engine
      # message can itself contain that delimiter, so redact its entire tail.
      reason_text <- sub("(?s)(^| \\| )((Fit unavailable|Validation unavailable|Fitting warning|Raw seasonality evidence unavailable):).*",
                         "\\1\\2", e$reasons %||% "", perl = TRUE)
      reasons(strsplit(reason_text, " | ", fixed = TRUE)[[1L]], epath, key, paste0(elabel, ":"), period)
      if ("td_retained" %in% names(e)) retained(e$td_retained, epath, key, elabel, period)
      if ("residual_td_p" %in% names(e)) td(e$residual_td_p, epath, key, elabel, period)
    }
  }
  as.data.frame(do.call(rbind, lapply(rows, unlist, use.names = TRUE)), stringsAsFactors = FALSE)
}
