effect_chart_labels <- c(s = "Seasonal Component", i = "Irregular Component",
                         cal = "Calendar Effects", s_f = "Forecasts Seasonal Comp.",
                         i_f = "Forecasts Irregular Comp.", cal_f = "Forecasts Calendar Eff.")

effect_chart_series <- function(x, forecasts = TRUE) {
  series <- fitted_plot_series(x)
  if (is.null(series)) stop("No results from run available.", call. = FALSE)
  fields <- if (forecasts) names(effect_chart_labels) else c("s", "i", "cal")
  available <- intersect(fields, names(series))
  values <- Filter(length, series[available])
  if (!length(values)) stop("The fit supplies no seasonal, irregular or calendar effects.",
                            call. = FALSE)
  values
}

#' Interactive Seasonal, Irregular, and Calendar Effects Plot
#'
#' Create interactive plots of seasonal, irregular, and calendar effects using
#' dygraphs, plotly or Highcharts. This is a unified interface for
#' [plotSeasIrrCalDygraph], [plotSeasIrrCalPlotly] and [plotSeasIrrCalHc].
#'
#' @param x an object of class [persephone].
#' @param plotEngine One of `"dygraph"`, `"plotly"` or `"hc"`. Native fits
#'   default to Highcharts. Specifying smoothing, point markers or an annual
#'   comparison selects dygraphs by default.
#' @param main plot title
#' @param forecasts logical flag indicating if forecasts should be plotted
#' @param rangeSelector if `plotEngine="dygraph"`: logical flag specifying if a range selector should be
#'   included in the plot; if `plotEngine="plotly"`: logical flag specifying if
#'   a range slider should be shown below the plot. `NULL` (default) uses the
#'   default of the plot engine: the range selector is shown for dygraphs and
#'   hidden for plotly.
#' @param smooth logical flag or `"spline"` specifying if the series should be
#'   drawn as smoothed lines (monotone piecewise cubic interpolation, or the
#'   overshooting not-a-knot cubic spline for `"spline"`)
#' @param drawPoints if `plotEngine="dygraph"`: logical flag indicating if a small dot should be drawn at
#'   each point, in addition to a line going through the point.
#' @param annualComparison integer corresponding to the month or quarter which
#'   should be highlighted in the plot for every year. If NULL (default), no
#'   annual comparison is shown.
#' @param ... passed to the underlying plot function (for
#'   `plotEngine="plotly"` to [plotly::plot_ly()])
#'
#' @return A dygraph, plotly or highchart object.
#'
#' @examples
#' x <- perX13(AirPassengers)
#' x$run()
#' plotSeasIrrCal(x, plotEngine = "dygraph")
#' plotSeasIrrCal(x, plotEngine = "plotly")
#'
#' @export
plotSeasIrrCal <- function(
    x,
    plotEngine = c("dygraph", "plotly", "hc"),
    main = NULL,
    forecasts = TRUE,
    rangeSelector = NULL,
    smooth = TRUE,
    drawPoints=FALSE,
    annualComparison = NULL,
    ...
) {
  stopifnot(inherits(x, "persephone"))
  if (missing(plotEngine) && identical(x$result$backend, "native") &&
      missing(smooth) && !drawPoints && is.null(annualComparison)) plotEngine <- "hc"
  plotEngine <- match.arg(plotEngine)
  if (plotEngine == "hc") return(plotSeasIrrCalHc(x, forecasts, main, rangeSelector %||% TRUE))
  if (missing(smooth) && identical(x$result$backend, "native")) smooth <- FALSE
  # NULL: the default of the engine: the dygraphs plot has always shown the
  # range selector, the plotly plot hides the range slider below the plot
  if (is.null(rangeSelector)) {
    rangeSelector <- plotEngine == "dygraph"
  }

  if (plotEngine == "plotly") {
    plotSeasIrrCalPlotly(
      x,
      main = main,
      forecasts = forecasts,
      rangeSelector = rangeSelector,
      smooth = smooth,
      drawPoints = drawPoints,
      annualComparison = annualComparison,
      ...
    )
  } else {
    plotSeasIrrCalDygraph(
      x,
      main = main,
      forecasts = forecasts,
      rangeSelector=rangeSelector,
      smooth = smooth,
      drawPoints=drawPoints,
      annualComparison = annualComparison
    )
  }
}
