dashboard_replay_chart <- function(periods, bridge, rows, reversals) {
  tags <- htmltools::tags
  reversals <- intersect(reversals, rows)
  selected <- if (length(reversals)) max(reversals) else rows[1L]
  chart_rows <- seq.int(min(rows), max(rows))
  largest <- max(abs(bridge$revision[rows]))
  limit <- if (largest == 0) 1 else largest
  tick_steps <- if (length(chart_rows) > 24L) 12L else 6L
  tick_rows <- utils::tail(chart_rows, 1L) - seq.int(0L, length(chart_rows) - 1L, by = tick_steps)
  number <- dashboard_replay_number
  driver_values <- function(i) {
    c(previous = number(periods$previous_growth[i], precise = TRUE),
      current = number(periods$current_growth[i], precise = TRUE),
      revision = number(bridge$revision[i], precise = TRUE),
      newObservations = number(bridge$new_observations[i], precise = TRUE),
      historicalData = number(bridge$historical_data[i], precise = TRUE),
      settings = number(bridge$settings[i], precise = TRUE),
      unattributed = number(bridge$unattributed[i]))
  }
  labels <- c(previous = "Previous growth (%)", current = "Current growth (%)",
              revision = "Revision (pp)", newObservations = "New observations (pp)",
              historicalData = "Historical data (pp)", settings = "Settings and engine (pp)",
              unattributed = "Unattributed (pp)")
  item <- function(i) {
    period <- periods$period[i]
    revision <- bridge$revision[i]
    reversed <- isTRUE(periods$sign_reversal[i])
    values <- driver_values(i)
    description <- paste(period, "\u00b7", values[["revision"]], "pp",
                         if (reversed) "\u00b7 Growth sign reversal")
    tags$div(class = "replay-chart-column",
      if (is.finite(revision)) tags$button(
        type = "button", class = "replay-chart-period", tabindex = "-1",
        `aria-pressed` = if (i == selected) "true" else "false",
        `aria-label` = description, title = description,
        `data-period` = period, `data-reversed` = if (reversed) "true" else "false",
        `data-previous` = values[["previous"]], `data-current` = values[["current"]],
        `data-revision` = values[["revision"]], `data-new-observations` = values[["newObservations"]],
        `data-historical-data` = values[["historicalData"]], `data-settings` = values[["settings"]],
        `data-unattributed` = values[["unattributed"]],
        tags$span(class = if (revision < 0) "replay-chart-bar below" else "replay-chart-bar above",
                  style = sprintf("height: %.5f%%", 50 * (abs(revision) / limit)))
      ),
      if (i %in% tick_rows) tags$span(class = "replay-chart-tick", `aria-hidden` = "true", period)
    )
  }
  selected_values <- driver_values(selected)
  tags$section(class = "replay-chart-panel", `aria-label` = "Growth revision chart",
    tags$div(class = "replay-chart-heading",
      tags$h3("Growth revisions"),
      tags$label("Period", tags$select(lapply(rows, function(i) {
        period <- periods$period[i]
        tags$option(value = periods$period[i], selected = if (i == selected) NA,
                    if (isTRUE(periods$sign_reversal[i])) paste(period, "\u00b7 Sign reversal") else period)
      })))
    ),
    tags$div(class = "replay-chart-legend",
      tags$span(class = "replay-key-revision", "Growth revision (pp)"),
      tags$span(class = "replay-key-reversal", "Growth sign reversal")
    ),
    tags$div(class = "replay-chart-frame",
      tags$div(class = "replay-chart-axis", `aria-hidden` = "true",
        tags$span(number(limit, precise = TRUE)), tags$span("0"), tags$span(number(-limit, precise = TRUE))
      ),
      tags$div(class = "replay-chart-scroll", role = "region", `aria-label` = "Growth revisions by period",
        tags$div(class = "replay-chart-bars", lapply(chart_rows, item))
      )
    ),
    tags$div(class = "replay-chart-readout", `aria-live` = "polite", `aria-atomic` = "true",
      tags$h4("Revision drivers for", tags$span(`data-readout` = "period", periods$period[selected]),
              tags$span(class = "replay-chart-badge", hidden = if (!isTRUE(periods$sign_reversal[selected])) NA,
                        "Growth sign reversal")),
      tags$dl(lapply(names(labels), function(key) {
        tags$div(tags$dt(labels[[key]]), tags$dd(`data-readout` = key, selected_values[[key]]))
      }))
    ),
    htmltools::includeScript(system.file("js", "release_replay.js", package = "persephone3", mustWork = TRUE))
  )
}
