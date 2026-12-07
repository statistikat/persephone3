#' Compare two single series dashboards
#'
#' Compares two fitted single series side by side. For successive releases of
#' the same series, release replay highlights growth sign reversals and shows
#' the revision drivers when you select a period in the chart. Saved release
#' snapshots show the replay section.
#'
#' @param x First fitted single series or release snapshot. In replay this is
#'   the previous release.
#' @param y Second fitted single series or release snapshot. In replay this is
#'   the current release.
#' @param title Main title for the comparison (default: "Series Comparison")
#' @param file Optional file path to save HTML output
#' @param release_replay Enable replay for two fitted single series. Replay is
#'   enabled automatically when either argument is a release snapshot. Supply
#'   the previous release as the first argument. Select a period in the chart
#'   or its menu to inspect the revision drivers.
#' @param growth_lag Number of periods used to calculate growth in [compareReleases()].
#'   Use 1 for period-on-period growth, 12 for year-on-year monthly growth
#'   or 4 for year-on-year quarterly growth.
#' @param decision_refits Run same-input sensitivity fits for native automatic
#'   X-13 models. Change a detection setting or, for a stock fit, hold the other
#'   terms fixed while changing a calendar choice or omitting one dated outlier.
#'   The tables report changes in published levels and period-on-period growth.
#'   Individual term effects also use a matched refit of the original structure.
#'   The default displays saved decisions. Set to `TRUE` to calculate the refits.
#'   Refits require two fitted objects. A replay involving a saved snapshot
#'   displays the archived release comparison.
#' @return browsable HTML UI for comparison
#' @export
#' @note This is an internal function; use `createDashboard(x, y)` instead for the public API.
#' @examples
#' obj1 <- perX13(AirPassengers, "rsa3")
#' obj1$run()
#' obj2 <- perX13(AirPassengers, "rsa1")
#' obj2$run()
#' createDashboard(obj1, obj2)  # preferred
#'
dashboard_compare <- function(x, y, title = "Series Comparison", file = NULL,
                              decision_refits = FALSE, release_replay = FALSE, growth_lag = 1L) {
  if (!is.logical(release_replay) || length(release_replay) != 1L || is.na(release_replay)) {
    stop("'release_replay' must be TRUE or FALSE.", call. = FALSE)
  }
  x_snapshot <- inherits(x, "persephone_release")
  y_snapshot <- inherits(y, "persephone_release")
  if (!x_snapshot) validate_dashboard_series(x)
  if (!y_snapshot) validate_dashboard_series(y)
  if (!is.logical(decision_refits) || length(decision_refits) != 1L || is.na(decision_refits))
    stop("decision_refits must be TRUE or FALSE.", call. = FALSE)
  if (decision_refits && (x_snapshot || y_snapshot))
    stop("decision_refits requires two fitted series objects.", call. = FALSE)
  # ---- required packages ----
  pkgs <- c("htmltools", "htmlwidgets", "base64enc")
  miss <- pkgs[
    !vapply(pkgs, requireNamespace, quietly = TRUE, FUN.VALUE = logical(1))
  ]
  if (length(miss) > 0) {
    stop(
      "Please install required packages first: ",
      paste(miss, collapse = ", ")
    )
  }

  # Shared typed metrics and formatting, including unavailable values.
  fmt_num <- diagnostic_format
  fmt_p <- diagnostic_format_p

  status_color <- function(status) {
    status <- tolower(as.character(status))
    switch(
      status,
      "good" = "#1b8a3c",
      "uncertain" = "#e38b16",
      "bad" = "#cc2f2f",
      "severe" = "#cc2f2f",
      "undefined" = "#8a8a8a",
      "#8a8a8a"
    )
  }

  metric_box_comp <- function(label, value, status = NULL, small = FALSE) {
    color <- if (is.null(status)) "#4f46e5" else status_color(status)
    htmltools::tags$div(
      class = if (small) "mini-box" else "value-box",
      style = paste0("border-left: 4px solid ", color, ";"),
      htmltools::tags$div(class = "box-label metric-label", label),
      htmltools::tags$div(class = "box-value", value),
      if (!is.null(status) && nzchar(status)) htmltools::tags$div(class = "box-status", status)
    )
  }

  card <- function(title, ...) {
    htmltools::tags$div(
      class = "card",
      htmltools::tags$div(class = "card-title", title),
      ...
    )
  }

  show_diagnostics <- !x_snapshot && !y_snapshot
  replay <- if (release_replay || !show_diagnostics) {
    dashboard_release_replay(compareReleases(x, y, growth_lag = growth_lag))
  }
  if (show_diagnostics) {
    metrics_x <- diagnostic_dashboard_values(x)
    metrics_y <- diagnostic_dashboard_values(y)
  }

  # ---- comparison table ----
  comp_df <- if (show_diagnostics) data.frame(
    Metric = c(
      "Normality (p)",
      "Independence (p)",
      "Combined seasonality",
      "TD regression F-test (p)",
      "Residual TD F-test (p)",
      "Quality summary",
      "Q1",
      "Q2"
    ),
    Series_A = c(
      fmt_p(metrics_x$p_norm),
      fmt_p(metrics_x$p_indep),
      fmt_num(metrics_x$seasonality),
      fmt_p(metrics_x$p_td),
      fmt_p(metrics_x$p_residual_td),
      fmt_num(metrics_x$quality),
      fmt_num(metrics_x$q1),
      fmt_num(metrics_x$q2)
    ),
    Series_B = c(
      fmt_p(metrics_y$p_norm),
      fmt_p(metrics_y$p_indep),
      fmt_num(metrics_y$seasonality),
      fmt_p(metrics_y$p_td),
      fmt_p(metrics_y$p_residual_td),
      fmt_num(metrics_y$quality),
      fmt_num(metrics_y$q1),
      fmt_num(metrics_y$q2)
    ),
    Status_A = c(
      metrics_x$st_norm,
      metrics_x$st_indep,
      metrics_x$st_seas,
      metrics_x$st_td,
      metrics_x$st_residual_td,
      "",
      metrics_x$st_q1,
      metrics_x$st_q2
    ),
    Status_B = c(
      metrics_y$st_norm,
      metrics_y$st_indep,
      metrics_y$st_seas,
      metrics_y$st_td,
      metrics_y$st_residual_td,
      "",
      metrics_y$st_q1,
      metrics_y$st_q2
    ),
    stringsAsFactors = FALSE
  )

  # ---- HTML ----
  ui <- htmltools::tagList(
    htmltools::tags$head(
      htmltools::tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      htmltools::tags$style(htmltools::HTML(
        "
        body {
          margin: 0;
          background: #f5f7fb;
          font-family: Inter, Segoe UI, Roboto, Helvetica, Arial, sans-serif;
          color: #1f2937;
        }
        .comp-header {
          padding: 14px;
        }
        .comp-title {
          font-size: 24px;
          font-weight: 700;
          margin: 0 0 12px 0;
        }
        .comp-grid {
          display: grid;
          grid-template-columns: 1fr 1fr 380px;
          gap: 14px;
          padding: 0 14px 14px 14px;
        }
        .series-panel {
          display: flex;
          flex-direction: column;
          gap: 14px;
        }
        .card {
          background: #ffffff;
          border: 1px solid #e5e7eb;
          border-radius: 14px;
          box-shadow: 0 1px 3px rgba(0,0,0,.05);
          padding: 12px 12px 10px 12px;
          overflow: hidden;
        }
        .card-title {
          font-size: 15px;
          font-weight: 700;
          margin-bottom: 10px;
          color: #111827;
        }
        .comparison-panel {
          background: #ffffff;
          border: 1px solid #e5e7eb;
          border-radius: 14px;
          box-shadow: 0 1px 3px rgba(0,0,0,.05);
          padding: 12px;
          height: fit-content;
          position: sticky;
          top: 14px;
        }
        .compare-metric {
          margin-bottom: 10px;
          padding-bottom: 10px;
          border-bottom: 1px solid #ececec;
        }
        .compare-metric:last-child {
          border-bottom: none;
        }
        .metric-label {
          font-size: 12px;
          color: #6b7280;
          margin-bottom: 6px;
          text-transform: uppercase;
          letter-spacing: .02em;
        }
        .metric-values {
          display: grid;
          grid-template-columns: 1fr 1fr;
          gap: 8px;
        }
        .value-box, .mini-box {
          background: #fafafa;
          border: 1px solid #ececec;
          border-radius: 12px;
          padding: 10px 12px;
          min-height: 62px;
        }
        .box-value {
          font-size: 18px;
          line-height: 1.15;
          font-weight: 700;
          color: #111827;
        }
        .compact-table {
          width: 100%;
          border-collapse: collapse;
          margin-top: 10px;
          font-size: 12px;
        }
        .compact-table th, .compact-table td {
          border-bottom: 1px solid #ececec;
          padding: 6px 4px;
          text-align: left;
          vertical-align: top;
        }
        .compact-table th {
          background: #fafafa;
          font-weight: 700;
          font-size: 11px;
        }
        .legend {
          margin-top: 12px;
          font-size: 11px;
          color: #6b7280;
        }
        .legend span {
          margin-right: 12px;
        }
        .status-dot {
          display: inline-block;
          width: 10px;
          height: 10px;
          border-radius: 50%;
          margin-right: 4px;
        }
        .release-replay { margin: 0 14px 14px; padding: 16px; }
        .release-replay h2 { font-size: 19px; margin: 0 0 12px; }
        .release-replay p { margin: 8px 0; font-size: 13px; }
        .replay-vintages { display: flex; flex-wrap: wrap; gap: 8px 30px; font-size: 13px; }
        .replay-vintages strong { display: block; margin-bottom: 4px; }
        .release-replay details { border-top: 1px solid #e5e7eb; margin-top: 10px; padding-top: 10px; }
        .release-replay summary { cursor: pointer; font-size: 14px; font-weight: 600; }
        .replay-table-scroll { max-height: 360px; overflow: auto; margin: 8px 0 2px; }
        .replay-table { min-width: 720px; font-variant-numeric: tabular-nums; }
        .replay-table thead th { position: sticky; top: 0; z-index: 1; }
        .replay-table th:first-child { position: sticky; left: 0; box-shadow: 1px 0 #e5e7eb; }
        .replay-table thead th:first-child { z-index: 2; }
        .replay-table th, .replay-table td { padding: 7px 8px; }
        .replay-table th[scope=col]:not(:first-child), .replay-table td { text-align: right; }
        .replay-table th[scope=row] { white-space: nowrap; }
        .replay-table td:nth-child(4) { font-weight: 700; }
        .replay-reversal td, .replay-reversal th[scope=row] { background: #fff7ed; }
        .replay-reversal td:last-child { color: #85400a; font-weight: 700; }
        .replay-warning { background: #fffbeb; border-left: 3px solid #b45309; padding: 10px; font-size: 13px; }
        .replay-warning ul { margin: 6px 0; padding-left: 20px; }
        .replay-empty { color: #4b5563; }
        .replay-chart-panel { border: 1px solid #e5e7eb; border-radius: 10px; padding: 12px; margin-top: 12px; }
        .replay-chart-heading { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 8px; }
        .replay-chart-heading h3, .replay-chart-readout h4 { font-size: 15px; margin: 0; }
        .replay-chart-heading label { font-size: 13px; }
        .replay-chart-heading select { margin-left: 6px; padding: 4px; max-width: 100%; font: inherit; }
        .replay-chart-legend { display: flex; flex-wrap: wrap; gap: 5px 16px; margin: 8px 0 12px; font-size: 12px; }
        .replay-chart-legend span::before { content: ''; display: inline-block; width: 9px; height: 9px; margin-right: 5px; background: #5372be; }
        .replay-chart-legend .replay-key-reversal::before { background: #b45309; }
        .replay-chart-frame { display: grid; grid-template-columns: max-content minmax(0, 1fr); gap: 8px; }
        .replay-chart-axis { display: flex; flex-direction: column; justify-content: space-between; height: 132px; text-align: right; font-size: 11px; color: #4b5563; }
        .replay-chart-scroll { overflow-x: auto; }
        .replay-chart-bars { display: flex; position: relative; width: max-content; min-width: 100%; padding-bottom: 20px; }
        .replay-chart-bars::before { content: ''; position: absolute; top: 66px; left: 0; right: 0; border-top: 1px solid #9ca3af; z-index: 1; pointer-events: none; }
        .replay-chart-column { position: relative; flex: 1 0 16px; height: 132px; }
        .replay-chart-period { position: relative; width: 100%; height: 100%; border: 0; padding: 0; background: transparent; cursor: pointer; }
        .replay-chart-period:hover, .replay-chart-period[aria-pressed=true] { background: #e7eefb; }
        .replay-chart-period[aria-pressed=true] { box-shadow: inset 0 0 0 1px #4866a8; }
        .replay-chart-bar { position: absolute; left: 2px; right: 2px; min-height: 2px; background: #5372be; pointer-events: none; }
        .replay-chart-bar.above { bottom: 50%; }
        .replay-chart-bar.below { top: 50%; }
        .replay-chart-period[data-reversed=true] .replay-chart-bar { background: #b45309; }
        .replay-chart-tick { position: absolute; top: 100%; right: 0; padding-top: 3px; white-space: nowrap; font-size: 11px; color: #4b5563; }
        .replay-chart-readout { background: #f5f7fb; padding: 10px; margin-top: 8px; border-radius: 8px; }
        .replay-chart-badge { margin-left: 8px; color: #85400a; font-size: 12px; }
        .replay-chart-readout dl { display: grid; grid-template-columns: repeat(auto-fit, minmax(128px, 1fr)); gap: 8px; margin: 8px 0 0; }
        .replay-chart-readout dt { font-size: 12px; color: #4b5563; }
        .replay-chart-readout dd { margin: 3px 0 0; font-size: 14px; font-weight: 700; font-variant-numeric: tabular-nums; }
        @media (max-width: 860px) {
          .comp-grid { grid-template-columns: minmax(0, 1fr); }
          .comparison-panel { position: static; }
        }
        .model-decisions { margin: 0 14px 14px; }
        .decision-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(100%, 24rem), 1fr)); gap: 14px; }
        .model-decisions .card { overflow-x: auto; margin-bottom: 12px; }
        .model-decisions summary { cursor: pointer; padding: 6px 0; }
        .decision-periods { max-height: 22rem; overflow: auto; }
      "
      ))
    ),
    htmltools::tags$div(
      class = "comp-header",
      htmltools::tags$div(class = "comp-title", title)
    ),
    replay,
    if (show_diagnostics) htmltools::tags$div(
      class = "comp-grid",

      # Left panel: Series A
      htmltools::tags$div(
        class = "series-panel",
        card(
          paste("Series A - ARIMA", metrics_x$arima_txt),
          htmltools::tags$div(
            class = "value-box",
            style = "border-left: 6px solid #4f46e5;",
            htmltools::tags$div(class = "box-label", "Log transformation"),
            htmltools::tags$div(class = "box-value", metrics_x$log_txt)
          )
        ),
        card(
          "Diagnostics",
          htmltools::tags$div(
            class = "status-box-grid",
            metric_box_comp(
              "Normality",
              fmt_p(metrics_x$p_norm),
              metrics_x$st_norm,
              small = TRUE
            ),
            metric_box_comp(
              "Independence",
              fmt_p(metrics_x$p_indep),
              metrics_x$st_indep,
              small = TRUE
            ),
            metric_box_comp(
              "Combined seasonality",
              fmt_num(metrics_x$seasonality),
              metrics_x$st_seas,
              small = TRUE
            ),
            metric_box_comp(
              "TD regression F-test",
              fmt_p(metrics_x$p_td),
              metrics_x$st_td,
              small = TRUE
            ),
            metric_box_comp(
              "Residual TD F-test",
              fmt_p(metrics_x$p_residual_td),
              metrics_x$st_residual_td,
              small = TRUE
            )
          )
        )
      ),

      # Middle panel: Series B
      htmltools::tags$div(
        class = "series-panel",
        card(
          paste("Series B - ARIMA", metrics_y$arima_txt),
          htmltools::tags$div(
            class = "value-box",
            style = "border-left: 6px solid #4f46e5;",
            htmltools::tags$div(class = "box-label", "Log transformation"),
            htmltools::tags$div(class = "box-value", metrics_y$log_txt)
          )
        ),
        card(
          "Diagnostics",
          htmltools::tags$div(
            class = "status-box-grid",
            metric_box_comp(
              "Normality",
              fmt_p(metrics_y$p_norm),
              metrics_y$st_norm,
              small = TRUE
            ),
            metric_box_comp(
              "Independence",
              fmt_p(metrics_y$p_indep),
              metrics_y$st_indep,
              small = TRUE
            ),
            metric_box_comp(
              "Combined seasonality",
              fmt_num(metrics_y$seasonality),
              metrics_y$st_seas,
              small = TRUE
            ),
            metric_box_comp(
              "TD regression F-test",
              fmt_p(metrics_y$p_td),
              metrics_y$st_td,
              small = TRUE
            ),
            metric_box_comp(
              "Residual TD F-test",
              fmt_p(metrics_y$p_residual_td),
              metrics_y$st_residual_td,
              small = TRUE
            )
          )
        )
      ),

      # Right panel: Comparison summary
      htmltools::tags$div(
        class = "comparison-panel",
        htmltools::tags$div(class = "card-title", "Comparison Summary"),
        htmltools::tags$table(
          class = "compact-table",
          htmltools::tags$thead(
            htmltools::tags$tr(
              htmltools::tags$th("Metric"),
              htmltools::tags$th("A"),
              htmltools::tags$th("B"),
              htmltools::tags$th("Status A"),
              htmltools::tags$th("Status B")
            )
          ),
          htmltools::tags$tbody(
            lapply(seq_len(nrow(comp_df)), function(i) {
              htmltools::tags$tr(
                htmltools::tags$td(comp_df$Metric[i]),
                htmltools::tags$td(comp_df$Series_A[i]),
                htmltools::tags$td(comp_df$Series_B[i]),
                htmltools::tags$td(comp_df$Status_A[i]),
                htmltools::tags$td(comp_df$Status_B[i])
              )
            })
          )
        ),
        htmltools::tags$div(
          class = "legend",
          htmltools::tags$span(
            htmltools::tags$span(
              class = "status-dot",
              style = "background: #1b8a3c;"
            ),
            "Good"
          ),
          htmltools::tags$span(
            htmltools::tags$span(
              class = "status-dot",
              style = "background: #e38b16;"
            ),
            "Uncertain"
          ),
          htmltools::tags$span(
            htmltools::tags$span(
              class = "status-dot",
              style = "background: #cc2f2f;"
            ),
            "Bad/Severe"
          )
        )
      )
    ),
    if (show_diagnostics) htmltools::tags$section(class = "model-decisions", htmltools::tags$h2("Model decisions"),
      htmltools::tags$p("Calendar decisions are ordered by the AICc gap between the selected candidate and its closest alternative.",
        if (decision_refits) "Each refit uses the same observations. Changing a detection setting allows downstream model selection to run again. Fixing an individual term retains the other interventions, calendar decisions and model orders. Growth changes are in percentage points per period." else
          htmltools::tagList("To inspect changes to adjusted levels and growth, use ", htmltools::tags$code("decision_refits = TRUE"), ".")),
      htmltools::tags$div(class = "decision-grid",
        dashboard_decision_panel(x, "Series A", decision_refits),
        dashboard_decision_panel(y, "Series B", decision_refits)),
      card("Fitted outliers", dashboard_outlier_changes(x, y)))
  )

  out <- htmltools::browsable(ui)

  if (!is.null(file)) {
    htmltools::save_html(out, file = file, background = "white")
  }

  out
}
