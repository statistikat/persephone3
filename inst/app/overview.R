# Collect one row per selectable node. Selection changes only filter these
# rows, so no model or diagnostics need to be rerun when changing scope.
overview_facts <- function(hts, registry) {
  if (!nrow(registry)) return(data.frame(id = character()))
  metrics <- utils::getFromNamespace("diagnostic_metrics", "persephone3")
  outliers <- utils::getFromNamespace("diagnostic_outliers", "persephone3")
  forecast_mode <- utils::getFromNamespace("forecast_mode", "persephone3")

  rows <- lapply(registry$id, function(id) {
    x <- dashboard_series(hts, id, registry)
    d <- if (length(x$output)) metrics(x)
    row <- data.frame(id = id, observations = if (length(x$ts)) length(x$ts) else NA_integer_,
                      log = NA, mode = NA_character_, model = NA_character_,
                      quality = get_quality(x, d), automatic = NA)
    if (!length(x$output)) return(row)
    row$log <- d$log
    row$model <- d$arima
    mode <- if (identical(x$result$backend, "native")) {
      x$result$provenance$mode_effective
    } else forecast_mode(x$output)
    if (length(mode) == 1L && !is.na(mode) && nzchar(mode) && mode != "unknown") {
      row$mode <- switch(tolower(mode),
        additive = "Additive", multiplicative = "Multiplicative",
        log_additive = "Log-additive", pseudo_additive = "Pseudo-additive", mode)
    }
    # Missing outlier information differs from a fitted model with none.
    found <- tryCatch(outliers(x), error = function(e) NULL)
    if (is.logical(found$autoout)) row$automatic <- any(found$autoout)
    row
  })
  do.call(rbind, rows)
}

overview_table <- function(title, values) {
  counts <- table(values, useNA = "ifany")
  labels <- names(counts)
  labels[is.na(labels)] <- "Unavailable"
  labels[labels == "(0 1 1)(0 1 1)"] <- "Airline (0 1 1)(0 1 1)"
  tags$table(
    tags$caption(title),
    tags$thead(tags$tr(tags$th(scope = "col", "Group"),
                       tags$th(scope = "col", "Series"), tags$th(scope = "col", "Share"))),
    tags$tbody(lapply(seq_along(counts), function(i) {
      share <- 100 * counts[i] / length(values)
      tags$tr(
        tags$th(scope = "row", labels[i]),
        tags$td(as.integer(counts[i])),
        tags$td(sprintf("%.1f%%", share),
          tags$span(`aria-hidden` = "true", style = sprintf("width: %.3f%%", share)))
      )
    }))
  )
}

overview_panel <- function(rows, selected) {
  if (!nrow(rows)) {
    return(tags$p(class = "overview-count", if (selected) "No series selected." else
      "No series available."))
  }
  tags$div(
    tags$p(class = "overview-count",
      tags$strong(nrow(rows), if (selected) "selected series" else "series"),
      "Shares include series with unavailable results."
    ),
    tags$div(class = "overview-grid",
      overview_table("Observations per series", rows$observations),
      overview_table("Log transformation", ifelse(rows$log, "Yes", "No")),
      overview_table("Decomposition mode", rows$mode),
      overview_table("ARIMA models", rows$model),
      overview_table("Overall quality", tools::toTitleCase(rows$quality)),
      overview_table("Automatic outliers", ifelse(rows$automatic, "Detected", "None detected"))
    )
  )
}
