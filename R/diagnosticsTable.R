#' Generate diagnostics table for persephone objects (internal)
#'
#' @param x an object of class \code{\link{persephone}}
#' @return A data.frame with one row containing diagnostic measures
#'
#' @details
#' The function classifies various diagnostic statistics into quality categories:
#' \itemize{
#'   \item \strong{Normality/Independence tests:} "Good" (p >= 0.1), "Uncertain" (0.01 <= p < 0.1),
#'         "Bad" (0.001 <= p < 0.01), "Severe" (p < 0.001)
#'   \item \strong{Seasonality/TD tests:} "Good" (p >= 0.1), "Uncertain" (0.05 <= p < 0.1),
#'         "Bad" (0.01 <= p < 0.05), "Severe" (p < 0.01)
#'   \item \strong{TD regression F-test (\code{TD_status}):} small p indicates a
#'         significant trading day effect and thus justified trading-day
#'         regressors, i.e. the reverse direction of the residual tests:
#'         "Good" (p < 0.05), "Uncertain" (0.05 <= p < 0.1), "Bad" (p >= 0.1)
#'   \item \strong{Combined seasonality:} categorical backend outcome,
#'         preserved as text rather than interpreted as a p-value.
#'   \item \strong{Outliers:} "Good" (< 3\%), "Uncertain" (3\% to below 5\%), "Severe" (>= 5\%)
#' }
#'
#' @section Returned Columns:
#' \describe{
#'   \item{run}{Logical indicating if the model has been run}
#'   \item{method}{Seasonal adjustment method used (x13 or tramoseats)}
#'   \item{type}{Type of series ("single" or "aggregate")}
#'   \item{seasonality}{Result of combined seasonality test}
#'   \item{normality}{Classification of Doornik-Hansen normality test}
#'   \item{independence}{Classification of Ljung-Box test for independence}
#'   \item{QS_seas}{Classification of QS test for residual seasonality}
#'   \item{F_seas}{Classification of F-test for residual seasonality}
#'   \item{combSA_all}{Combined test for calendar effects in SA (all observations)}
#'   \item{combSA_last}{Combined test for calendar effects in SA (last window, full span by default)}
#'   \item{combI_all}{Combined test for calendar effects in irregular (all observations)}
#'   \item{combI_last}{Combined test for calendar effects in irregular (last window, full span by default)}
#'   \item{fTestSA_td}{F-test for trading day effects in SA series}
#'   \item{TD_Ftest}{P-value of regression F-test for trading days. \code{NA}
#'         if the final model contains no trading-day regressors — e.g.
#'         templates without calendar effects (\code{"rsa3"}) or when the
#'         automatic pre-test (\code{td.test = "Remove"}, as in \code{"rsa5c"})
#'         dropped them; use \code{td.test = "None"} to force their inclusion}
#'   \item{TD_status}{Classification of the regression F-test for trading days:
#'         "Good" if the trading day effect is significant (small p), "Bad" if
#'         the trading-day regressors are not justified by the data}
#'   \item{logTransform}{Logical indicating if log transformation was applied}
#'   \item{arimaMdl}{ARIMA model specification as string}
#'   \item{nOutliers_Q}{Classification of outlier proportion}
#'   \item{nOutliers}{Number of outliers in the model}
#'   \item{nAutoout}{Number of automatically detected outliers (see the
#'         \code{autoout} column of \code{\link{getOutliers}})}
#'   \item{nRecentout}{Number of outliers falling into the last observations
#'         of the series (see the \code{recentout} column of
#'         \code{\link{getOutliers}})}
#'   \item{nSigRecentout}{Number of \emph{significant} recent outliers: those
#'         recent outliers whose absolute t-statistic exceeds the model's
#'         critical value, i.e. \code{recentout} and \code{abs(t) > crit.value}
#'         in \code{\link{getOutliers}}. This is the same threshold JDemetra+
#'         uses to decide whether an effect enters the model at all, so
#'         automatically detected recent outliers essentially always count.
#'         The value differs from \code{nRecentout} mainly for manually
#'         specified recent outliers that do not reach the threshold, and for
#'         outliers with a non-estimable t-statistic (e.g. \code{coef.type =
#'         "FIXED"}), which are never counted as significant.}
#'   \item{Q}{Composite quality indicator built from the X-11 M-statistics
#'         (M1 to M11): a weighted mean of the individual statistics, each of
#'         which ranges from 0 to 3 and is accepted below 1; a value below 1
#'         indicates a satisfactory quality}
#'   \item{Q2}{The same composite computed without the M2 statistic
#'         (\code{Q-M2})}
#'   \item{nMstatOutside}{Number of X-11 M-statistics outside their acceptance
#'         limits (value above 1); statistics that could not be computed do
#'         not count, and the value is \code{NA} when no M-statistics are
#'         available at all (e.g. TRAMO-SEATS)}
#'   \item{TotalQ}{Overall quality summary for an individual fit, graded
#'         from its saved diagnostics on the native backend or read from
#'         \code{quality.summary} on the reference backend. Values include
#'         \code{Good}, \code{Uncertain}, \code{Bad}, \code{Severe},
#'         \code{Error} and \code{Undefined}.
#'         See the
#'         [diagnostics vignette](https://statistikat.github.io/persephone3/articles/persephone-diagnostics.html)
#'         for details}
#' }
#'
#' @keywords internal
generate_diagnostics_table <- function(x) {
  type <- ifelse(grepl("Single", class(x)[1]), "single", "aggregate")

  if (is.null(x$output) | length(x$output) == 0) {
    return(data.frame(
      run = !is.null(x$output),
      method = x$method,
      type = type,
      seasonality = NA,
      normality = NA,
      independence = NA,
      QS_seas = NA,
      F_seas = NA,
      combSA_all = NA,
      combSA_last = NA,
      combI_all = NA,
      combI_last = NA,
      fTestSA_td = NA,
      TD_Ftest = NA,
      TD_status = NA,
      logTransform = NA,
      arimaMdl = NA,
      nOutliers_Q = NA,
      nOutliers = NA,
      nAutoout = NA,
      nRecentout = NA,
      nSigRecentout = NA,
      Q = NA,
      Q2 = NA,
      nMstatOutside = NA,
      TotalQ = NA
    ))
  }

  metrics <- diagnostic_metrics(x)
  out <- diagnostic_outliers(x)
  n_out <- if (is.null(out)) NA_integer_ else nrow(out)
  out_p <- if (length(x$ts)) n_out / length(x$ts) else NA_real_
  # m-statistic acceptance counts (m1..m11, accepted below 1; NA entries such as
  # M6 without a 3x5 filter are not counted). Both lanes: the reference reads the
  # rjd3 mstats block; the native lane reads the rkalos envelope's x11_mstats
  # battery (M14, rkalos 0.1.0.9034), whose members carry the same words, so the
  # count formula is shared verbatim (a refused answer's -1 defaults never count
  # as outside, exactly as on the Java lane). A build without the battery field
  # keeps the honest NA fallback.
  mstats <- if (identical(x$result$backend, "native")) x$output$x11_mstats else x$output$mstats
  mvals <- suppressWarnings(as.numeric(
    unlist(mstats[grepl("^m[0-9]{1,2}$", names(mstats))], use.names = FALSE)
  ))
  data.frame(
    run = TRUE,
    method = x$method,
    type = type,
    seasonality = metrics$seasonality$value,
    normality = metrics$normality$status,
    independence = metrics$independence$status,
    QS_seas = metrics$residual_qs$status,
    F_seas = metrics$residual_f$status,
    combSA_all = metrics$td_sa_all$status,
    combSA_last = metrics$td_sa_last$status,
    combI_all = metrics$td_i_all$status,
    combI_last = metrics$td_i_last$status,
    fTestSA_td = metrics$td_sa_f$status,
    TD_Ftest = signif(metrics$td_regression$pvalue, 3),
    TD_status = metrics$td_regression$status,
    logTransform = metrics$log,
    arimaMdl = metrics$arima,
    nOutliers_Q = diagnostic_classify(out_p, "outliers"),
    nOutliers = n_out,
    nAutoout = if (is.null(out)) NA_integer_ else sum(out$autoout),
    nRecentout = if (is.null(out)) NA_integer_ else sum(out$recentout),
    nSigRecentout = if (is.null(out) || (identical(x$result$backend, "native") &&
      any(out$recentout %in% c(TRUE, NA)))) NA_integer_ else sum(
      out$recentout & abs(out$t) > out$crit.value, na.rm = TRUE
    ),
    Q = round(metrics$q$value, 2),
    Q2 = round(metrics$q2$value, 2),
    nMstatOutside = if (all(is.na(mvals))) NA else sum(mvals > 1, na.rm = TRUE),
    TotalQ = metrics$quality$value,
    stringsAsFactors = FALSE
  )
}

# labels of the columns of the diagnostics table: friendly names (the DT
# column headers) and, in the header tooltip, a short explanation of what a
# "Good" result means for the test
diagColumnMeta <- function() {
  list(
    component = list(label = "Component", title = ""),
    method = list(label = "Method", title = ""),
    nPeriods = list(label = "Periods", title = "Input months or quarters, including gaps"),
    nObserved = list(label = "Observed", title = "Finite input values before interpolation"),
    historyAdvice = list(label = "History review", title = "Review of the input history, independent of TotalQ"),
    arimaMdl = list(
      label = "ARIMA",
      title = "reg-ARIMA model of the pre-transformed series"
    ),
    logTransform = list(
      label = "Log", title = "the model was estimated in logs"
    ),
    seasonality = list(
      label = "Seasonality",
      title = "combined seasonality test (SI ratios): Present / Absent"
    ),
    normality = list(
      label = "Normality",
      title = "Doornik-Hansen test on the residuals; Good: p >= 0.1"
    ),
    independence = list(
      label = "Independence",
      title = "Ljung-Box test on the residuals; Good: p >= 0.1"
    ),
    QS_seas = list(
      label = "QS seasonality",
      title = "QS test of residual seasonality in the s.a. series;
      Good: p >= 0.1"
    ),
    F_seas = list(
      label = "F seasonality",
      title = "F test of residual seasonality in the s.a. series;
      Good: p >= 0.1"
    ),
    combSA_all = list(
      label = "Combined test on SA",
      title = "combined test of the significance of the calendar effects
      left in the s.a. series, all observations. Good when p >= 0.1"
    ),
    combSA_last = list(
      label = "Combined test on SA (last window)",
      title = "combined test of the calendar effects left in the s.a.
      series, last window (full span by default). Good when p >= 0.1"
    ),
    combI_all = list(
      label = "Combined test on irregular",
      title = "combined test of the calendar effects left in the
      irregular component, all observations. Good when p >= 0.1"
    ),
    combI_last = list(
      label = "Combined test on irregular (last window)",
      title = "combined test of the calendar effects left in the
      irregular component, last window (full span by default). Good when p >= 0.1"
    ),
    fTestSA_td = list(
      label = "TD in SA",
      title = "F test of the significance of the trading day effects left
      in the s.a. series; Good: p >= 0.1"
    ),
    TD_Ftest = list(
      label = "TD p-value",
      title = "p-value of the regression F test for the trading day
      regressors"
    ),
    nOutliers = list(
      label = "Outliers",
      title = "share of observations flagged as outliers;
      Good: < 3%, Uncertain: 3-5%, Severe: > 5%"
    ),
    Q = list(label = "Q", title = "M-statistic Q (0 = perfect model)"),
    Q2 = list(label = "Q2", title = "modified M-statistic Q-M2"),
    TotalQ = list(label = "Quality", title = "overall quality summary")
  )
}

# order of the columns of the viewer table (grouped by topic); columns not
# listed keep their position at the end
diagColumnOrder <- c(
  "component", "method", "arimaMdl", "logTransform",
  "seasonality", "normality", "independence", "QS_seas", "F_seas",
  "combSA_all", "combSA_last", "combI_all", "combI_last",
  "fTestSA_td", "TD_Ftest", "nOutliers",
  "Q", "Q2", "TotalQ"
)

# colours of the quality classes: font colours on the dark page (dark =
# TRUE) or their darker counterparts for a light page
diagClassColors <- function(dark = TRUE) {
  if (dark) {
    c(
      Good = "#4bd464", Uncertain = "#ffb340",
      Bad = "#ff6a3d", Severe = "#ff4040", Undefined = "#9e9e9e"
    )
  } else {
    c(
      Good = "#1a803c", Uncertain = "#b26a00",
      Bad = "#c93c00", Severe = "#cc0000", Undefined = "#888888"
    )
  }
}

# style sheet of the page of the widget when dark = TRUE: black background
# with bright text, DT's controls (search field, filter inputs, sorting
# arrows, info text) adapted to the dark page
diagDarkCss <- function() {
  paste(
    "body { background: #141414; color: #dddddd; }",
    ".dataTables_wrapper { color: #dddddd; }",
    "table.dataTable th, table.dataTable td { color: #dddddd;",
    "  border-bottom-color: #3a3a3a !important; }",
    "table.dataTable thead th, table.dataTable thead td,",
    "table.dataTable tfoot th, table.dataTable tfoot td { color: #dddddd;",
    "  border-bottom-color: #5a5a5a !important;",
    "  border-top-color: #5a5a5a !important; }",
    "table.dataTable tbody tr { background-color: #141414; }",
    "table.dataTable tbody tr.odd, table.dataTable.stripe tbody tr.odd,",
    "table.dataTable.display tbody tr.odd { background-color: #1c1c1c; }",
    "table.dataTable.hover tbody tr:hover,",
    "table.dataTable.display tbody tr:hover { background-color: #2a2a2a; }",
    ".dataTables_wrapper .dataTables_filter input,",
    ".dataTables_wrapper .dataTables_length select,",
    "input[type=\"search\"], select.form-control {",
    "  background: #262626 !important; color: #dddddd !important;",
    "  border: 1px solid #555 !important; border-radius: 3px; }",
    ".dataTables_wrapper .dataTables_info,",
    ".dataTables_wrapper .dataTables_filter, .dataTables_wrapper label {",
    "  color: #cccccc; }",
    ".dataTables_wrapper .dataTables_paginate .paginate_button { color:",
    "  #cccccc !important; }",
    "::-webkit-scrollbar { background: #1c1c1c; }",
    "::-webkit-scrollbar-thumb { background: #555; border-radius: 4px; }",
    "::-webkit-scrollbar-corner { background: #1c1c1c; }",
    sep = " "
  )
}

# interactive viewer table of the diagnostics table of diagnosticsTable():
# readable column headers with explanatory tooltips, the quality classes in
# traffic light font colours, columns grouped by topic; DT shows it in the
# viewer pane (RStudio) or the browser
#' @importFrom DT datatable formatStyle
diagnosticsDatatable <- function(df, dark = TRUE, ...) {
  meta <- diagColumnMeta()
  # drop the columns that are uninformative in the viewer: run (rows are
  # only shown for objects that were run) and type (all series of one call
  # have the same type)
  drop <- intersect(c("run", "type"), names(df))
  for (dc in drop) {
    if (all(!is.na(df[[dc]])) && all(df[[dc]] %in% c(TRUE, "single"))) {
      df[[dc]] <- NULL
    }
  }
  ord <- c(intersect(diagColumnOrder, names(df)),
           setdiff(names(df), diagColumnOrder))
  df <- df[, ord, drop = FALSE]

  labels <- vapply(ord, function(cn) {
    if (is.null(meta[[cn]])) cn else meta[[cn]]$label
  }, "")
  titles <- vapply(ord, function(cn) {
    if (is.null(meta[[cn]]) || is.null(meta[[cn]]$title)) {
      ""
    } else {
      gsub("[[:space:]]+", " ", trimws(meta[[cn]]$title))
    }
  }, "")

  # one tooltip per column: DataTables' "title" option replaces the column
  # header on the client side and is inserted as HTML (DT itself escapes
  # colnames), so the span with the tooltip has to be built here
  colDefs <- unname(lapply(which(titles != ""), function(i) {
    list(
      targets = i - 1L,
      title = paste0(
        '<span title="', htmltools::htmlEscape(titles[i], attribute = TRUE),
        '">', labels[i], "</span>"
      )
    )
  }))
  # style sheet injected into the page of the widget for a black background
  # (dark = TRUE); the widget remains self contained, it also works when
  # saved to a file or embedded in a dashboard
  container <- paste0(
    if (dark) paste0("<style>", diagDarkCss(), "</style>") else "",
    "<table class=\"display\">",
    "<thead><tr>",
    paste0(
      "<th>", htmltools::htmlEscape(unname(labels)), "</th>",
      collapse = ""
    ),
    "</tr></thead><tbody></tbody></table>"
  )
  dt <- DT::datatable(
    df,
    rownames = FALSE,
    container = container,
    filter = if (nrow(df) > 1) "top" else "none",
    colnames = unname(labels),
    options = list(
      scrollX = TRUE,
      paging = FALSE,
      searching = nrow(df) > 1,
      info = nrow(df) > 1,
      ordering = TRUE,
      columnDefs = colDefs
    )
  )
  # quality classes as coloured fonts
  classes <- diagClassColors(dark)
  coloured <- c(
    "seasonality", "normality", "independence", "QS_seas", "F_seas",
    "combSA_all", "combSA_last", "combI_all", "combI_last",
    "fTestSA_td", "nOutliers", "TotalQ"
  )
  for (cn in intersect(coloured, ord)) {
    dt <- dt %>% DT::formatStyle(
      cn, color = DT::styleEqual(
        names(classes), unname(classes)
      )
    )
  }
  # right alignment of the numeric columns
  for (cn in ord) {
    if (is.numeric(df[[cn]])) {
      dt <- dt %>% DT::formatStyle(cn, textAlign = "right")
    }
  }
  dt
}

# Use the same three- and seven-year boundaries as perAuto(). The diagnostic
# grades describe interpretable tests and can be Good on very short histories.
diagnostics_with_history <- function(x) {
  row <- generate_diagnostics_table(x)
  series <- x$ts
  row$nPeriods <- NA_integer_
  row$nObserved <- NA_integer_
  row$historyAdvice <- NA_character_
  if (!stats::is.ts(series) || !stats::frequency(series) %in% c(4, 12)) return(row)
  row$nPeriods <- length(series)
  row$nObserved <- sum(is.finite(series))
  years <- row$nPeriods / stats::frequency(series)
  row$historyAdvice <- if (years < 3) {
    "Review before use (under three years)"
  } else if (row$nObserved < row$nPeriods) {
    "Review missing observations"
  } else if (years < 7) {
    "Check stability and review in six months"
  } else {
    "No short-history flag"
  }
  row
}

#' Diagnostics table for persephone objects
#'
#' Creates a comprehensive table of diagnostic statistics and quality indicators
#' for seasonal adjustment results. For hierarchical persephone objects, the
#' function uses the iterate mechanism to process all components.
#'
#' @details
#' Native fits use saved components and diagnostics to compute `TotalQ`
#' without Java or refitting. Each test contributes a grade. Error and
#' Severe take precedence, followed by the mean score of interpretable
#' tests. Undefined means that no test was interpretable. For native
#' TRAMO/SEATS fits, see [getQualityTable()] for the three saved
#' Wiener-Kolmogorov tests. The reference backend supplies its own
#' `quality.summary`. See `vignette("persephone-diagnostics")`.
#'
#' @param x a persephone object created with \code{\link{perX13}},
#'   \code{\link{perTramo}}, \code{\link{perBatch}} or \code{\link{perHts}}
#' @param view logical. If `TRUE`, the table is shown as an interactive
#'   widget (sortable columns, explanatory tooltips in the headers and the
#'   quality classes in coloured fonts), displayed in the RStudio
#'   viewer pane or the browser, instead of being returned as a data.frame.
#' @param dark if `view = TRUE`: logical, draw the page of the widget with a
#'   black background and bright text (the colours of the quality classes
#'   are adapted accordingly). Use `dark = FALSE` for the standard light
#'   page.
#' @param ... passed to [DT::datatable()] if `view = TRUE`
#' @param history Set `history = TRUE` to append the input span in months or
#'   quarters (`nPeriods`), finite value count (`nObserved`) and `historyAdvice`.
#'   Specify this argument by name.
#'
#' @return A data.frame with diagnostic statistics if `view = FALSE` (for
#'   hierarchical objects, includes a 'component' column identifying each
#'   series), otherwise a `datatables` htmlwidget.
#'
#' @details
#' The optional history review uses each original series, including gaps
#' and excluding forecast and backcast extensions. Review series under three
#' years before using their adjustments, even if `TotalQ` is Good.
#' On longer histories, check gaps first. With three to under seven complete
#' years, check stability and review the specification in six months, following
#' [perAuto()]. A longer span alone does not establish reliability. Asking for
#' this advice leaves saved results, grades and fitting rules unchanged.
#'
#' The diagnostics table provides an overview of key quality indicators:
#' \itemize{
#'   \item \strong{Residual diagnostics:} normality and independence tests
#'   \item \strong{Seasonality tests:} QS and F-tests for residual seasonality
#'   \item \strong{Calendar effects:} tests for trading day and other calendar effects
#'   \item \strong{Model information:} ARIMA specification, transformation, outliers
#'   \item \strong{Quality measures:} composite M-statistics indicators
#'   (Q, Q2), number of M-statistics outside their acceptance limits
#'   (nMstatOutside) and overall quality
#' }
#'
#' All p-values are classified into quality categories (Good, Uncertain, Bad, Severe)
#' based on commonly used thresholds in seasonal adjustment diagnostics.
#'
#' @seealso
#' \code{\link{generateQrTable}} for the Eurostat quality report
#'
#' @examples
#' \dontrun{
#' # Single series
#' obj <- perX13(AirPassengers, template = "rsa3")
#' obj$run()
#' diagnosticsTable(obj)
#' diagnosticsTable(obj, history = TRUE)
#' # interactive table with tooltips and coloured quality classes on a
#' # black page (dark = FALSE for a light page), shown in the RStudio
#' # viewer pane
#' diagnosticsTable(obj, view = TRUE)
#'
#' # Hierarchical series
#' obj1 <- perX13(AirPassengers, "rsa3")
#' obj2 <- perTramo(AirPassengers, "rsafull")
#' ht <- perHts(x13_series = obj1, tramo_series = obj2, iterate = FALSE)
#' ht$run()
#' diagnosticsTable(ht)
#'
#' # R6 method
#' obj$diagnosticsTable()
#' obj$diagnosticsTable(view = TRUE)
#' }
#'
#' @export
diagnosticsTable <- function(x, view = FALSE, dark = TRUE, ..., history = FALSE) {
  if (!inherits(x, "persephone")) {
    stop("x must be a persephone object", call. = FALSE)
  }
  if (!is.logical(history) || length(history) != 1L || is.na(history) || !is.null(dim(history))) {
    stop("history must be TRUE or FALSE.", call. = FALSE)
  }
  diagnostic <- if (history) diagnostics_with_history else generate_diagnostics_table
  res <- x$iterate(diagnostic, asTable = TRUE)
  if (view) {
    diagnosticsDatatable(res, dark = dark, ...)
  } else {
    res
  }
}
