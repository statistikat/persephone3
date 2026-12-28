# Extract the same dated inputs for the interactive and static SI plots.
si_plot_data <- function(x) {
  if (is.null(x$output)) stop("No results from run available.", call. = FALSE)
  native <- identical(x$result$backend, "native")
  x11 <- inherits(x$output$decomposition, "JD3X11") ||
    (native && identical(x$result$method, "x13"))
  if (x11) {
    if (native) {
      tables <- x$output$selection$d$tables
      d8 <- tables$D8
      d9 <- tables$D9
      if (identical(x$output$mode_effective, "log_additive")) {
        d8 <- exp(d8)
        d9 <- exp(d9)
      }
      seasonal <- x$output$results$d10
    } else {
      d8 <- x$output$decomposition$d8
      d9 <- x$output$decomposition$d9
      seasonal <- x$output$decomposition$d10
    }
    phase <- cycleName(seasonal)
    return(data.frame(cycleName = phase, year = floor(as.numeric(stats::time(seasonal))),
      `SI-Ratio` = as.numeric(d8), `Replaced SI-Ratio` = as.numeric(d9),
      `Seasonal Factor` = as.numeric(seasonal),
      `SF Mean` = stats::ave(as.numeric(seasonal), phase, FUN = mean), check.names = FALSE))
  }
  if (native && identical(x$result$method, "tramoseats")) {
    # The dashboard uses SEATS components before restoring AO and LS effects.
    table <- x$output$final
    component <- function(key) {
      row <- which(table$component == key & table$information == "Value")
      if (length(row)) table$values[[row]]
    }
    s <- component("Seasonal")
    i <- component("Irregular")
    additive <- identical(x$output$mode, "additive")
  } else if (inherits(x$output$decomposition, "JD3_SEATS")) {
    ud <- x$output$user_defined
    s <- ud$decomposition.s_cmp
    i <- ud$decomposition.i_cmp
    additive <- ud$mode == "Additive"
  } else stop("The fit supplies no SI-ratio decomposition.", call. = FALSE)
  if (!length(s)) stop("The fitted SEATS model has no stochastic seasonal component for an SI-ratio plot.", call. = FALSE)
  si <- if (additive) s + i else s * i
  phase <- cycleName(si)
  data.frame(cycleName = phase, year = floor(as.numeric(stats::time(si))),
    `SI-Ratio` = as.numeric(si), Mean = stats::ave(as.numeric(si), phase, FUN = mean),
    check.names = FALSE)
}

#' SI-Ratio Plot
#'
#' Create SI-ratio plots using [plotSiRatiosHc], [plotSiRatiosPlotly] or
#' [plotSiRatiosGgplot]. The interactive plots use small dots for the SI
#' ratios so nearby observations remain visible.
#'
#' @param x an object of class [persephone].
#' @param plotEngine character. Use `"hc"` for interactive Highcharts plots
#'   (default for native fits), `"plotly"` for interactive plotly plots
#'   (default for rjd3 fits) or `"ggplot"` for static ggplot2 plots.
#' @param main Optional plot title. Use `""` to omit the title.
#' @param interactive If `plotEngine="ggplot"`, whether to wrap in plotly for
#'   basic interactivity. Ignored for the other engines.
#' @param ... other parameters passed to the underlying plot function.
#'
#' @details
#' For `x13Single` objects, displays SI-ratios, replaced SI-ratios, seasonal
#' factors, and their mean. For `tramoseatsSingle` objects, shows SI-ratios
#' and their mean.
#'
#' @return A highchart, plotly or ggplot object.
#'
#' @examples
#' x <- perX13(AirPassengers)
#' x$run()
#' plotSiRatios(x, plotEngine = "plotly")
#' plotSiRatios(x, plotEngine = "ggplot")
#' plotSiRatios(x, plotEngine = "ggplot", interactive = TRUE)
#'
#' @export
plotSiRatios <- function(
    x,
    plotEngine = c("plotly", "ggplot", "hc"),
    main = NULL,
    interactive = FALSE,
    ...
) {
  stopifnot(inherits(x, "persephone"))
  if (missing(plotEngine) && identical(x$result$backend, "native")) plotEngine <- "hc"
  plotEngine <- match.arg(plotEngine)
  if (plotEngine == "hc") {
    hc <- plotSiRatiosHc(x)
    if (!is.null(main)) hc <- highcharter::hc_title(hc, text = main)
    return(hc)
  }

  if (plotEngine == "ggplot") {
    plotSiRatiosGgplot(x, main = main, interactive = interactive, ...)
  } else {
    plotSiRatiosPlotly(x, main = main, ...)
  }
}
