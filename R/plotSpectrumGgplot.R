#' Spectral Plots (ggplot2 version)
#'
#' Create spectral plots using ggplot2, suitable for publications and reports
#' with easy export to PDF, PNG, and other formats. Supports optional plotly
#' conversion for basic interactivity. For advanced interactive features,
#' see [plotSpectrum].
#'
#' Produces a `ggplot`/`plotly` object for objects of class [persephone].
#'
#' @param x an object of class [persephone].
#' @param tsType character vector with one or more of
#' (`"original"`,`"sa"`,`"irregular"`,`"residuals"`)
#' selecting the preferred type(s) of time series to plot. If more than one
#' type is given, all spectra are overlaid in a single plot (with a legend);
#' except for plotType `"arSpecBars"`, which only supports a single series
#' type. A numeric
#' value (`1:4`) corresponding to one of these characters is also accepted.
#' @param plotType character vector with one or more of
#' (`"arSpec"`,`"arSpecBars"`,`"periodogram"`)
#' selecting the preferred type(s) of plot, see Details. If more than one
#' type is given, a named list with one plot per plot type is returned (each
#' one overlaying the requested series types). `"arSpecBars"` is only
#' available for a single plotType and series type. A numeric
#' value (`1:3`) corresponding to one of these characters is also accepted.
#' @param layout character. `"overplot"` (default) overlays the spectra of all
#' requested series types in a single plot (one plot per plot type).
#' `"panels"` places every combination of plot type and series type in a
#' panel of its own (a single plot object with the panels in a grid of at
#' most two equally wide columns is returned, see [plotSpectrum]).
#' @param maxobs maximum number of observations of the time series. If NULL,
#' `maxobs` equals the length of the time series for plotTypes
#' `"arSpec"` and `"periodogram"` and `maxobs=96` for plotType `"arSpecBars"`.
#' @param n.freq the number of frequencies, i.e. the number of points at which
#'   to plot. If NULL, `n.freq=301` for plotTypes `"arSpec"` and `"periodogram"`
#'   and `n.freq=61` for plotType `"arSpecBars"`.
#' @param order order of the AR model
#' @param main plot title (for several plot types, it is extended by the name
#'   of the plot type of each plot)
#' @param interactive If TRUE, wrap the `ggplot` object in [plotly::ggplotly]
#'   to add basic interactivity (zoom, pan, hover tooltips). If FALSE (default),
#'   returns a static ggplot object suitable for export.
#' @param ... other plotting parameters to affect the plot. Not currently used.
#'
#' @details
#'
#' The following options are available for the parameter `plotType`.
#'
#' * `arSpec`: The autoregressive spectrum similar to JD+ plots. The default
#'   settings for the number of frequencies, i.e. the number of points at which
#'   to plot, the order of the AR model to be fitted and the maximum number of
#'   observations of the time series are n.freq = 301, order = 30 and
#'   maxobs='length of the time series' in this case.
#' * `arSpecBars`: The autoregressive spectrum similar to X-13ARIMA-SEATS plots.
#'   The default settings for the number of frequencies, the order of the AR
#'   model to be fitted and the maximum number of observations are n.freq = 61,
#'   order = 30 and maxobs=96 in this case.
#' * `periodogram`: The raw periodogram similar to JD+ plots. The default
#'   settings for the number of frequencies and the maximum number of
#'   observations are n.freq = 301 and maxobs='length of the time series' in
#'   this case.
#'
#' @return Returns an object of class `ggplot` or `plotly`, or a named list of
#'   such objects if several plot types are requested and
#'   `layout = "overplot"`. The seasonal and
#'   trading day frequencies are indicated in blue and red. For monthly data,
#'   the seasonal frequencies are 1/12, 2/12, ..., 6/12 and the trading day
#'   frequencies are 0.348 and 0.432. For quarterly data, the seasonal
#'   frequency is 1/4 and the trading day frequencies are 0.044375, 0.08875,
#'   0.294375, 0.33875 and 0.38125.
#'
#' @examples
#' # Monthly Data Example
#' data(AirPassengers, package = "datasets")
#' # Generate a persephone object, in this case an x13Single object
#' obj <- perX13(AirPassengers, "rsa5c")
#' obj$run()
#'
#' # Plot the AR-Spectrum after run
#' # Autoregressive Spectrum of the original series
#' # (similar to JD+ plots)
#' # where n.freq = 301 and order = 30
#' plotSpectrumGgplot(obj)
#'
#' # Autoregressive Spectrum of the original series
#' # (similar to X-13ARIMA-SEATS plots)
#' # where n.freq = 61 and order = 30
#' plotSpectrumGgplot(obj, plotType="arSpecBars")
#'
#' # Periodogram
#' plotSpectrumGgplot(obj, plotType="periodogram")
#' # same as
#' plotSpectrumGgplot(obj, plotType=3)
#'
#' # the spectra of the original, s.a. and irregular series overlaid in one
#' # plot
#' plotSpectrumGgplot(obj, tsType = c("original", "sa", "irregular"))
#'
#' # the spectra of the original, the s.a. and the irregular series in
#' # panels (three spectra give two rows of two panels)
#' plotSpectrumGgplot(obj, tsType = c("original", "sa", "irregular"),
#'                    layout = "panels")
#'
#' # Quarterly Data Example
#' data(UKgas, package = "datasets")
#' # Generate a persephone object, in this case a tramoseats object
#' obj2 <- perTramo(UKgas, "rsafull")
#' obj2$run()
#' plotSpectrumGgplot(obj2, tsType="original")
#' plotSpectrumGgplot(obj2, tsType="sa")
#' plotSpectrumGgplot(obj2, tsType="irregular")
#' plotSpectrumGgplot(obj2, tsType="residuals")
#'
#' @importFrom stats window ts spec.ar spec.pgram
#'
#' @export
plotSpectrumGgplot <- function(
  x,
  tsType = "original",
  plotType = "arSpec",
  layout = c("overplot", "panels"),
  maxobs = NULL,
  n.freq = NULL,
  order = 30,
  main = NULL,
  interactive = FALSE,
  ...
) {
  freq <- spec <- spec_new1 <- type <- panel <- NULL # nolint

  if (is.null(x$output)) {
    stop("No results from run available.\n")
  }

  layout <- match.arg(layout)
  plotType <- spec_plotTypes(plotType)
  tsType <- spec_tsTypes(tsType)
  if ("arSpecBars" %in% plotType &&
      (length(tsType) > 1 || length(plotType) > 1)) {
    stop(
      "plotType \"arSpecBars\" is only available for a single series type",
      call. = FALSE
    )
  }
  if (is.null(n.freq)) {
    if ("arSpecBars" %in% plotType) {
      n.freq <- 61
    } else {
      n.freq <- 301
    }
  }

  specSeries <- function(tsType) {
    if (identical(x$result$backend, "native")) return(plotSpectrum_series(x, tsType))
    if (tsType == "original") {
      tsobj <- x$ts
      # First differences -> stationary ts
      d1 <- diff(tsobj, 1)
    } else if (tsType == "sa") {
      tsobj <- fitted_plot_series(x)$sa
      # First differences -> stationary ts
      d1 <- diff(tsobj, 1)
    } else if (tsType == "irregular") {
      tsobj <- fitted_plot_series(x)$i
      d1 <- tsobj
    } else if (tsType == "residuals") {
      tsobj <- fitted_residuals(x)$tsres
      d1 <- tsobj
    }
    list(ts = tsobj, d = d1, type = tsType)
  }
  series_list <- lapply(tsType, function(tt) specSeries(tt))

  # Seasonal and trading day frequencies
  if (frequency(series_list[[1]]$ts) == 4) {
    td_freq <- c(0.044375, 0.08875, 0.294375, 0.33875, 0.38125)
    seas_freq <- 1 / 4
    seas_freq_lab <- c("1/4")
    minobs <- 60
  } else if (frequency(series_list[[1]]$ts) == 12) {
    td_freq <- c(0.348, 0.432)
    seas_freq <- c(1 / 12, 2 / 12, 3 / 12, 4 / 12, 5 / 12, 6 / 12)
    seas_freq_lab <- c("1/12", "2/12", "3/12", "4/12", "5/12", "6/12")
    minobs <- 80
  }

  # minobs error (minobs=60 for quartlery data, minobs=80 for monthly data)
  for (s in series_list) {
    if (length(s$ts) <= minobs) {
      stop(
        "The minimum number of observations needed to compute the spectrum",
        " is ",
        minobs,
        "."
      )
    }
  }

  # maxobs
  # The default starting date for the spectral plots is set to be 96
  # observations (8 years of monthly data)
  # from the end of the series for X-13ARIMA-SEATS
  # maxobs <- length(tsobj) # JD+
  # maxobs <- 96 # X-13ARIMA-SEATS
  if (is.null(maxobs)) {
    if ("arSpecBars" %in% plotType) {
      # Default settings in X-13ARIMA-SEATS
      maxobs <- 96
    } else {
      # Default settings in JD+
      maxobs <- length(series_list[[1]]$ts)
    }
  }
  if (length(series_list[[1]]$ts) > maxobs) {
    series_list <- lapply(series_list, function(s) {
      s$d <- window(
        s$d,
        start = start(lag(
          ts(end = end(s$d), frequency = frequency(s$d)),
          maxobs - 2
        ))
      )
      s
    })
  }

  series_labels <- vapply(series_list, function(s) s$type, "")

  # theme and (optional) plotly conversion of a finished plot; grid is the
  # c(rows, cols) panel grid of the figure (p3_fluid_plotly)
  finish <- function(p, grid = c(1, 1)) {
    p <- p + theme_bw()
    if (interactive) {
      p <- p %>%
        plotly::ggplotly() %>%
        p3_frame() %>%
        # the vertical line at the position of the mouse, the highlighting of
        # the hovered series, and a plot that fills the plot pane
        p3_hover() %>%
        p3_hover_highlight() %>%
        p3_fluid_plotly(grid = grid)
    }
    p
  }

  # the title of the plot of one plot type (overplots) and of the panels
  # figure: for several plot types a given main is extended by the name of
  # the plot type, the panels figure names the series types in its title
  spec_main <- function(ptype) {
    if (ptype == "periodogram") {
      paste0(
        "Periodogram of the ",
        paste(series_labels, collapse = ", "),
        " series"
      )
    } else {
      paste0(
        "Autoregressive spectrum of the ",
        paste(series_labels, collapse = ", "),
        " series"
      )
    }
  }
  plot_main <- function(ptype, nptypes) {
    if (is.null(main)) {
      spec_main(ptype)
    } else if (nptypes == 1) {
      main
    } else {
      paste0(main, " (", specPlotTypeLabel(ptype), ")")
    }
  }

  ptypes <- setdiff(plotType, "arSpecBars")

  # spectrum data of one series type for one plot type
  specFrame <- function(s, ptype) {
    sp <- if (ptype == "periodogram") {
      spec.pgram(s$d, plot = FALSE)
    } else {
      spec.ar(s$d, n.freq = n.freq, order = order, plot = FALSE)
    }
    dfspec <- data.frame(freq = sp$freq / frequency(s$d))
    dfspec$spec <- if (ptype == "periodogram") {
      sp$spec
    } else {
      10 * log10(2 * sp$spec)
    }
    dfspec
  }

  if (length(ptypes) > 0 && layout == "panels") {
    # one panel per combination of plot type and series type, side by side in
    # the order of the arguments; the facets distribute the panels equally
    # wide, the theme_bw() panel borders frame every one of them
    dfl <- list()
    titles <- character(0)
    for (ptype in ptypes) {
      for (s in series_list) {
        df <- specFrame(s, ptype)
        title <- if (length(ptypes) == 1) {
          s$type
        } else {
          paste(specPlotTypeLabel(ptype), s$type, sep = " / ")
        }
        df$type <- s$type
        df$panel <- title
        dfl[[length(dfl) + 1]] <- df
        titles <- c(titles, title)
      }
    }
    d1s <- do.call(rbind, dfl)
    d1s$type <- factor(d1s$type, levels = series_labels)
    d1s$panel <- factor(d1s$panel, levels = unique(titles))
    # the grid of panels has at most two columns and as many rows as
    # needed, the last row may be partially empty (as in the plotly
    # engine)
    ncols <- min(2L, length(titles))
    nrows <- ceiling(length(titles) / ncols)
    panels_main <- if (is.null(main)) {
      if (length(ptypes) == 1) {
        spec_main(ptypes[1])
      } else {
        paste0("Spectra of the ", paste(series_labels, collapse = ", "),
               " series")
      }
    } else {
      main
    }
    return(finish(
      ggplot(d1s, aes(x = freq, y = spec, col = type)) +
        geom_line() +
        geom_vline(xintercept = td_freq, col = "red", alpha = 0.3) +
        geom_vline(xintercept = seas_freq, col = p3_blue, alpha = 0.3) +
        scale_colour_manual(values = stats::setNames(
          rep_len(p3_spec_colors, length(series_labels)), series_labels
        )) +
        facet_wrap(vars(panel), ncol = ncols) +
        labs(title = panels_main, col = NULL) +
        ylab("Spectrum") +
        xlab("Frequency"),
      grid = c(nrows, ncols)
    ))
  }

  if (length(ptypes) > 0) {
    # one plot per plotType, the (several) spectra overlaid in it
    plots <- lapply(ptypes, function(ptype) {
      dfr <- lapply(series_list, function(s) specFrame(s, ptype))
      d1s <- do.call(rbind, Map(function(df, lab) {
        df$type <- lab
        df
      }, dfr, series_labels))
      d1s$type <- factor(d1s$type, levels = series_labels)

      finish(
        ggplot(d1s, aes(x = freq, y = spec, col = type)) +
          geom_line() +
          geom_vline(xintercept = td_freq, col = "red", alpha = 0.3) +
          geom_vline(xintercept = seas_freq, col = p3_blue, alpha = 0.3) +
          labs(title = plot_main(ptype, length(ptypes)), col = NULL) +
          scale_colour_manual(values = stats::setNames(
            rep_len(p3_spec_colors, length(series_labels)), series_labels
          )) +
          theme_minimal() +
          ylab("Spectrum") +
          xlab("Frequency")
      )
    })
    names(plots) <- specPlotTypeLabel(ptypes)
    if (length(plots) == 1L) {
      return(plots[[1L]])
    }
    return(plots)
  }

  # Autoregressive Spectrum X-13ARIMA-SEATS ("arSpecBars")
  if (is.null(main)) {
    main <- paste0(
      "Autoregressive spectrum of the ", series_labels[1], " series"
    )
  }
  d1 <- series_list[[1]]$d

  # Default settings in X-13ARIMA-SEATS
  # d3s <- spec.ar(d1, n.freq = 61, order = 30, plot = FALSE)
  # Not 100% sure what X-13ARIMA-SEATS really does but
  # 10 * log10(d3s$spec/sum(d3s$spec)
  # comes closest to the scale they use
  d3s <- spec.ar(d1, n.freq = n.freq, order = order, plot = FALSE)
  d3s <- data.frame(
    freq = d3s$freq / frequency(d1),
    spec = 10 * log10(d3s$spec / sum(d3s$spec))
  )

  ## Quick-Fix: use closest value of d3s$freq to td_freq
  ## (spec.ar() only allows for a parameter "n.freq=The number of points at
  ## which to plot."
  ## but not for a vector of frequencies at which to plot)
  td_freq_approx <- sapply(td_freq, function(f) {
    d3s$freq[which(abs(d3s$freq - f) == min(abs(d3s$freq - f)))]
  })

  # Workaround to recreate X-13ARIMA-SEATS spectral plots (as far as possible)
  # where the scale of the y-axis
  # ranges from a low negative value (e.g. -40) to a higher negative value
  # (e.g. -15)
  d3s$spec_new1 <- scales::rescale(
    d3s$spec,
    from = range(d3s$spec),
    to = c(1, max(d3s$spec - min(d3s$spec)))
  )
  breaks_15 <- seq(1, max(d3s$spec_new1), length = 15)
  labels_15 <- as.character(round(
    scales::rescale(breaks_15, to = c(min(d3s$spec), max(d3s$spec))),
    digits = 0
  ))

  seas_td_col <- rep("grey", length(d3s$freq))
  seas_td_col[which(d3s$freq %in% seas_freq)] <- p3_blue
  seas_td_col[which(d3s$freq %in% td_freq_approx)] <- "red"

  finish(
    ggplot(d3s, aes(x = freq, y = abs(spec_new1))) +
      geom_bar(
        stat = "identity",
        position = "dodge",
        fill = seas_td_col,
        width = 0.003
      ) +
      scale_x_continuous(
        breaks = c(seas_freq, td_freq_approx),
        labels = c(
          seas_freq_lab,
          as.character(round(td_freq_approx, digits = 3))
        )
      ) +
      scale_y_continuous(breaks = breaks_15, labels = labels_15) +
      theme(
        axis.text.x = element_text(angle = 90, hjust = 1, size = rel(0.9))
      ) +
      ggtitle(main) +
      ylab("Spectrum") +
      xlab("Frequency")
  )
}
