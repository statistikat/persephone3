dashboard_release_replay <- function(report) {
  tags <- htmltools::tags
  periods <- report$periods
  reversals <- which(periods$sign_reversal)
  growth_rows <- rev(which(is.finite(periods$growth_revision)))
  level_rows <- rev(which(is.finite(periods$adjusted_revision)))
  statuses <- report$drivers$status
  unavailable <- which(statuses$status == "unavailable")
  step_names <- c(new_observations = "New observations", historical_data = "Historical data",
                  settings = "Settings and engine")
  previous_settings <- report$settings$previous
  current_settings <- report$settings$current
  release_label <- function(settings, date) {
    paste(c(toupper(settings$method), toupper(settings$template), settings$backend,
            if (!is.null(date)) paste("\u00b7", format(date))), collapse = " ")
  }

  tags$section(
    class = "card release-replay", `aria-label` = "Release replay",
    tags$h2(class = "card-title", "Release replay"),
    tags$div(class = "replay-vintages",
      tags$div(tags$strong("Previous release"), release_label(previous_settings, report$previous_date)),
      tags$div(tags$strong("Current release"), release_label(current_settings, report$current_date))
    ),
    tags$p(sprintf("Growth compares each period with %s earlier. Growth rates are in percent and their revisions are in percentage points.",
                   if (report$growth_lag == 1) "one period" else paste(report$growth_lag, "periods"))),
    tags$p("The revision bridge applies new observations, historical data corrections, then changes to settings or engine."),
    if (length(unavailable)) tags$div(class = "replay-warning",
      tags$strong("Some revision drivers are unavailable."),
      tags$ul(lapply(unavailable, function(i) {
        tags$li(tags$strong(step_names[[statuses$step[i]]]), paste("\u2014", statuses$reason[i]))
      })),
      "The unattributed column shows the remaining revision. A dash marks an unavailable value."
    ),
    if (length(growth_rows)) dashboard_replay_chart(periods, report$drivers$growth, growth_rows, reversals),
    if (length(reversals)) tags$details(open = NA,
      tags$summary(sprintf("Growth sign reversals (%d)", length(reversals))),
      dashboard_replay_table(periods, report$drivers$growth, rev(reversals), "Growth sign reversals", growth = TRUE)
    ) else tags$p(class = "replay-empty", if (length(growth_rows)) {
      "No growth sign reversals."
    } else "No comparable growth rates."),
    if (length(growth_rows)) tags$details(open = if (!length(reversals)) NA,
      tags$summary("All growth revisions"),
      dashboard_replay_table(periods, report$drivers$growth, growth_rows, "All growth revisions", growth = TRUE)
    ),
    if (length(level_rows)) tags$details(
      tags$summary("All adjusted-level revisions"),
      dashboard_replay_table(periods, report$drivers$adjusted, level_rows, "All adjusted-level revisions", growth = FALSE)
    ) else tags$p(class = "replay-empty", "No comparable adjusted levels."),
    if (length(report$model$regressors_added) || length(report$model$regressors_removed)) tags$details(
      tags$summary("Changes to fitted regressors"),
      tags$ul(
        if (length(report$model$regressors_added)) tags$li(tags$strong("Added"), paste(report$model$regressors_added, collapse = ", ")),
        if (length(report$model$regressors_removed)) tags$li(tags$strong("Removed"), paste(report$model$regressors_removed, collapse = ", "))
      )
    )
  )
}

dashboard_replay_table <- function(periods, bridge, rows, label, growth) {
  tags <- htmltools::tags
  values <- if (growth) periods[c("previous_growth", "current_growth")] else
    periods[c("previous_adjusted", "current_adjusted")]
  columns <- c("Previous", "Current", "Revision", "New observations", "Historical data",
               "Settings and engine", "Unattributed")
  if (growth) columns <- c(columns, "Growth sign")
  tags$div(class = "replay-table-scroll", role = "region", tabindex = "0", `aria-label` = label,
    tags$table(class = "compact-table replay-table", `aria-label` = label,
      tags$thead(tags$tr(tags$th(scope = "col", "Period"),
                         lapply(columns, function(column) tags$th(scope = "col", column)))),
      tags$tbody(lapply(rows, function(i) {
        reversed <- growth && isTRUE(periods$sign_reversal[i])
        effects <- bridge[i, c("revision", "new_observations", "historical_data", "settings", "unattributed")]
        tags$tr(class = if (reversed) "replay-reversal",
          tags$th(scope = "row", periods$period[i]),
          tags$td(dashboard_replay_number(values[[1L]][i], precise = growth)),
          tags$td(dashboard_replay_number(values[[2L]][i], precise = growth)),
          lapply(effects, function(value) tags$td(dashboard_replay_number(value))),
          if (growth) tags$td(if (reversed) "Reversed" else "\u2014")
        )
      }))
    )
  )
}

dashboard_replay_number <- function(value, precise = FALSE) {
  if (!is.finite(value)) return("\u2014")
  if (precise && value != 0 && abs(value) < 0.005) return(sprintf("%.2e", value))
  rounded <- round(value, 2)
  if (rounded == 0) return("0.00")
  sprintf("%.2f", rounded)
}
