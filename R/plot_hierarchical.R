# the aggregate series a plot of a hierarchicalTimeSeries object shows: in
# 'groups' mode it is the series given by `series`, or the single aggregate of
# the object if it has only one. The returned y, sa_dir and sa_indir are the
# original, the directly and the indirectly adjusted series of that aggregate;
# an adjustment that is not available (not run yet, or adjustment = "indirect",
# where the aggregate series are not adjusted themselves) is NULL and is left
# out of the plot.
hierFocus <- function(x, series = NULL) {
  indirect_only <- identical(x$adjustmentMode, "indirect")
  if (is.null(x$groups)) {
    fitted <- !is.null(x$output) || !is.null(x$result)
    return(list(
      name = x$aggregate_name,
      object = x,
      y = x$ts,
      sa_dir = if (fitted && !indirect_only) x$adjustedDirect,
      sa_indir = if (fitted || indirect_only) x$adjustedIndirect
    ))
  }
  aggs <- x$getSeries(aggregates = TRUE)
  agg <- series
  if (is.null(agg)) {
    if (length(aggs) != 1L) {
      stop(
        "this object has more than one aggregate (",
        paste(aggs, collapse = ", "), "), so 'series' must be given",
        call. = FALSE
      )
    }
    agg <- aggs
  } else if (!agg %in% aggs) {
    stop(
      "'", agg, "' is not an aggregate series of this object. Aggregates are: ",
      paste(aggs, collapse = ", "),
      call. = FALSE
    )
  }
  object <- x$getComponent(agg)
  list(
    name = agg,
    object = object,
    y = object$ts,
    sa_dir = if (!indirect_only) tryCatch(x$getAdjustedDirect(agg), error = function(e) NULL),
    sa_indir = tryCatch(x$getAdjustedIndirect(agg), error = function(e) NULL)
  )
}

# plot title for an aggregate series with the name of the aggregate in brackets
hierPlotTitle <- function(title, name) {
  if (is.null(name)) title else paste0(title, " (", name, ")")
}

# The direct model forecasts the original aggregate. Keep these points on
# their own grid even when the observed lines are drawn on a finer grid.
hierForecastData <- function(object) {
  fit <- fitted_plot_series(object)
  point <- fit$y_f
  if (!length(point) || !any(is.finite(point))) return(NULL)
  out <- data.frame(
    Date = timesToDates(time(point), frequency(point)),
    forecast = as.numeric(point)
  )
  se <- fit$y_ef
  # Standard errors may cover only the first year of a longer forecast.
  if (length(se) && length(se) <= length(point) && any(is.finite(se)) &&
      frequency(se) == frequency(point) && identical(stats::start(se), stats::start(point))) {
    margin <- rep(NA_real_, length(point))
    margin[seq_along(se)] <- 1.96 * as.numeric(se)
    out$lowerci <- out$forecast - margin
    out$upperci <- out$forecast + margin
  }
  out
}

# Keep both plotting engines on the same aggregate, components and horizon.
hierPlotData <- function(x, series, main, smooth, showOutliers, forecasts,
                         marker_columns = FALSE) {
  focus <- hierFocus(x, series)
  history <- Filter(Negate(is.null),
                    list(y = focus$y, sa_dir = focus$sa_dir, sa_indir = focus$sa_indir))
  labels <- c(y = "Original", sa_dir = "Direct SA", sa_indir = "Indirect SA")[names(history)]
  if (is.null(main)) {
    title <- if (length(history) > 1L) {
      "Original, Directly and Indirectly Adjusted Aggregate Series"
    } else {
      "Original Aggregate Time Series"
    }
    main <- hierPlotTitle(title, focus$name)
  }
  direct <- !is.null(focus$sa_dir)
  outliers <- hierOutliers(focus$object, focus$y, direct && showOutliers)
  observed <- do.call(cbind, history)
  if (is.null(dim(observed))) dim(observed) <- c(length(observed), 1L)
  colnames(observed) <- names(history)
  if (marker_columns) observed <- hierMarkerSeries(observed, focus$y, outliers)
  list(
    main = main, y = focus$y, labels = labels, outliers = outliers,
    data = dyData(observed, smooth = smooth, smooth_cols = names(history)),
    future = if (direct && isTRUE(forecasts)) hierForecastData(focus$object)
  )
}

# Use the selected aggregate's own fit. Its children can have different
# outliers, and an indirectly adjusted aggregate may have no fit at all.
hierOutliers <- function(object, y, showOutliers) {
  if (!isTRUE(showOutliers) || is.null(object$output)) return(list())
  outliers <- getOutliers(object)
  if (!nrow(outliers)) return(list())
  freq <- stats::frequency(y)
  periods <- outlier_period_index(outliers$date, freq)
  index <- match(periods, round(as.numeric(stats::time(y)) * freq))
  keep <- !is.na(index) & outliers$type %in% names(hierOutlierColors)
  if (!any(keep)) return(list())
  points <- data.frame(
    index = index[keep], date = outlier_period_dates(periods[keep], freq),
    value = as.numeric(y[index[keep]])
  )
  types <- outliers$type[keep]
  split(points, factor(types, levels = unique(types)))
}

hierOutlierColors <- c(AO = "red", LS = "orange", TC = "dodgerblue")

hierMarkerSeries <- function(series, y, outliers) {
  for (type in names(outliers)) {
    marker <- y
    marker[] <- NA_real_
    marker[outliers[[type]]$index] <- outliers[[type]]$value
    columns <- colnames(series)
    series <- cbind(series, marker)
    colnames(series) <- c(columns, paste0("otl", type))
  }
  series
}

dyHierOutliers <- function(graph, outliers) {
  for (type in names(outliers)) {
    color <- hierOutlierColors[[type]]
    graph <- dySeries(graph, paste0("otl", type), label = type,
                      drawPoints = TRUE, strokeWidth = 0, color = color,
                      pointShape = "dot", pointSize = 2.5)
    for (date in as.character(outliers[[type]]$date)) {
      graph <- dyEvent(graph, date, label = NULL, labelLoc = "bottom",
                       strokePattern = "dashed", color = color)
    }
  }
  graph
}

#' Interactive time series plot for a persephone object
#'
#' Produces an interactive time series plot for objects of class [persephone]
#' with the dygraphs engine (`plotEngine = "dygraph"`, see the [online
#' documentation](https://rstudio.github.io/dygraphs/) for more detail) or
#' with the plotly engine (`plotEngine = "plotly"`).
#' In case of ``persephoneSingle`` objects,
#' the function generates an interactive time series plot
#' of the original series, the seasonally adjusted (SA) series and the trend as
#' well as original-series forecasts with prediction intervals where available.
#' For [perHts()] objects, the function plots the original
#' aggregate series
#' as well as the directly and indirectly seasonally adjusted aggregate series.
#' A default title includes the aggregate name when available.
#'
#' If no run has been performed on the [persephone] object,
#' only the original (aggregate) time series is plotted.
#'
#' @details
#'
#' The interactive plots fill the plot pane of RStudio and Positron: a plot
#' shown on its own gets the whole pane and is redrawn when the pane is
#' resized, so a small pane gives a small plot and nothing has to be scrolled.
#' In a knitr document (reports, vignettes) and in the dashboards the plots
#' keep their own size, `options(persephone3.plotFill = FALSE)` switches the
#' filling off everywhere, and `options(persephone3.plotHeight = 300)` (with
#' `persephone3.plotWidth`) gives a plot a size of its own. While the mouse
#' moves over a plot, a vertical line marks its position and the values of all
#' plotted series at this date are shown together; no dots are drawn at the
#' hovered points.
#'
#' @name plot
#' @param x an object of class [persephone].
#' @param main plot title (`""`: no title)
#' @param forecasts logical flag indicating if forecasts should be plotted.
#'   For a single series, both engines show all forecast dates, marking a
#'   one-period forecast with a point. Intervals use only available errors.
#'   For a hierarchy, both engines use the selected aggregate's direct model
#'   for the original series. The 95% prediction band covers the dates with
#'   standard errors. Indirect-only fits have no direct forecast to display.
#' @param showOutliers logical flag specifying if outliers should be highlighted
#'   in the plot. For a hierarchy, only outliers from the selected aggregate's
#'   own fit are marked, at the original monthly or quarterly observations.
#' @param rangeSelector logical flag specifying if a range selector should be
#'   included in the plot (default: `FALSE`)
#' @param smooth logical flag or `"spline"` specifying if the series should be
#'   drawn as smoothed lines instead of straight line segments (default:
#'   `TRUE`, monotone piecewise cubic interpolation between the observations,
#'   which cannot overshoot the data). `"spline"` uses a not-a-knot cubic
#'   spline that can overshoot. In a hierarchy, smoothing applies only to
#'   observed lines. Forecasts, prediction bands and outlier markers retain
#'   their original dates. Classic hierarchy dygraphs use the observations
#'   directly when this argument is omitted.
#' @param drawPoints logical flag indicating if a small dot should be drawn at
#'   each point, in
#'   addition to a line going through the point.
#' @param annualComparison integer corresponding to the month or quarter which
#'   should be highlighted in the plot for every year.
#' @param series for [perHts()] objects created with `groups`: the name of the
#'   aggregate series that is plotted. It is needed when the object has more
#'   than one aggregate; if it has only one, that one is plotted by default.
#' @param plotEngine character. Either `"dygraph"` (default, interactive
#'   dygraphs plots) or `"plotly"` (plotly plots); both in the style of
#'   [plotSeasIrrCal()] with smoothed lines and Highcharts colours.
#' @param ... additional options passed to [plotly::plot_ly()] for Plotly plots.
#'
#' @return Returns a `dygraphs` (if `plotEngine="dygraph"`) or `plotly`
#'   object.
#'
#' @examples
#' # Plotting hierarchicalTimeSeries objects
#'
#' # Monthly data
#' data(AirPassengers, package = "datasets")
#' # Generate two persephoneSingle objects, in this case two tramoseatsSingle
#' # objects
#' tsAir1 <- perTramo(AirPassengers, "rsa1")
#' tsAir2 <- perTramo(AirPassengers, "rsa1")
#' # Generate a hierarchicalTimeSeries object
#' htAir <- perHts(tsAir1 = tsAir1, tsAir2 = tsAir2)
#' # Plot before run of persephone object
#' plot(htAir, drawPoints = TRUE)
#' htAir$run()
#' # Plot after run
#' plot(htAir, drawPoints=TRUE)
#'
#' # Quarterly data
#' data(UKgas, package = "datasets")
#' tsUKgas1 <- perTramo(UKgas, "rsa3")
#' tsUKgas2 <- perTramo(UKgas, "rsa3")
#' htUKgas <- perHts(tsUKgas1=tsUKgas1, tsUKgas2=tsUKgas2)
#' plot(htUKgas)
#' htUKgas$run()
#' plot(htUKgas)
#'
#' @importFrom stats time cycle dnorm frequency lag acf qnorm pacf
#' @importFrom dygraphs dyCSS dyLegend dyRangeSelector dySeries dygraph
#'   dyHighlight dyAnnotation dyPlotter dyEvent
#' @import ggplot2
#' @export
plot.hierarchicalTimeSeries <- function(
  x, main = NULL, rangeSelector = FALSE, smooth = TRUE, drawPoints = FALSE,
  annualComparison = NULL, series = NULL, plotEngine = c("dygraph", "plotly"),
  ..., showOutliers = TRUE, forecasts = TRUE
) {
  plotEngine <- match.arg(plotEngine)
  if (plotEngine == "plotly") {
    return(plotHierPlotly(
      x, main = main, rangeSelector = rangeSelector, smooth = smooth,
      drawPoints = drawPoints, annualComparison = annualComparison,
      series = series, showOutliers = showOutliers, forecasts = forecasts, ...
    ))
  }

  # Preserve the original monthly or quarterly observations by default
  # for classic hierarchy dygraphs.
  if (missing(smooth) && is.null(x$groups) && is.null(series)) smooth <- FALSE
  view <- hierPlotData(x, series, main, smooth, showOutliers, forecasts,
                       marker_columns = TRUE)
  data <- view$data
  future <- view$future
  if (!is.null(future)) data <- merge(data, future, by = "Date", all = TRUE)
  graph <- dygraph(data, main = view$main)
  for (col in names(view$labels)) {
    label <- view$labels[[col]]
    graph <- dySeries(graph, col, label = label, color = p3_series_colors[[label]],
                      drawPoints = drawPoints && col == "y" && !isSmoothed(smooth))
  }
  graph <- dyHierOutliers(graph, view$outliers)
  if (!is.null(future)) {
    # Custom bars require all three values at every point. If the standard
    # errors end earlier, draw their band separately from the full line.
    band <- !is.null(future$lowerci)
    bars <- band && !anyNA(future$lowerci)
    columns <- if (bars) c("lowerci", "forecast", "upperci") else "forecast"
    graph <- dySeries(graph, columns, label = "Forecasts",
                      color = p3_series_colors[["Forecasts"]], strokePattern = "dashed",
                      drawPoints = drawPoints || nrow(future) == 1L)
    if (band && !bars) graph <- p3_band_series(graph)
  }
  if (length(view$labels) > 1L) {
    graph <- dyLegend(graph, width = if (is.null(future)) 290 else 400)
  }
  if (rangeSelector) graph <- dyRangeSelector(graph, height = 20)
  if (!is.null(annualComparison)) {
    y <- view$y
    dates <- timesToDates(time(y)[cycle(y) == annualComparison], frequency(y))
    label <- if (frequency(y) == 4) paste0("Q", annualComparison) else month.abb[annualComparison]
    for (date in as.character(dates)) {
      graph <- dyEvent(graph, date, label, labelLoc = "bottom", color = "lightgrey")
    }
  }
  p3_fluid(graph)
}
