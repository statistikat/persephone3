# Deterministic aggregate results exercise rendering independently of Java.
make_plot_hierarchy <- function(freq = 12, with_outliers = TRUE) {
  y <- ts(seq_len(3 * freq), start = c(2020, 1), frequency = freq)
  variables <- if (with_outliers) {
    lapply(seq_along(c("AO", "LS", "TC", "AO")), function(i) {
      list(name = paste0(c("AO", "LS", "TC", "AO")[i], " (",
                         c("2020-01-01", "2021-04-01", "2022-07-01", "2010-01-01")[i], ")"),
           type = c("AO", "LS", "TC", "AO")[i],
           coef = list(value = 1, type = "FIXED"))
    })
  } else list()
  structure(list(
    ts = y, adjustedDirect = y - 1, adjustedIndirect = y - 2,
    params = list(),
    output = structure(list(
      user_defined = list(
        y_f = ts(3 * freq + seq_len(freq), start = c(2023, 1), frequency = freq),
        y_ef = ts(rep(2, freq), start = c(2023, 1), frequency = freq)),
      preprocessing = list(description = list(variables = variables),
                           estimation = list(likelihood = list(
                             neffectiveobs = length(y), nparams = 1)))
    ), class = "JD3_X13_RSLTS")
  ), class = "hierarchicalTimeSeries")
}

for (freq in c(12, 4)) {
  fixture <- make_plot_hierarchy(freq)
  graph <- plot(fixture)
  expect_inherits(graph, "dygraphs")
  expect_true(all(c("Original", "Direct SA", "Indirect SA", "Forecasts",
                    "AO", "LS", "TC") %in% graph$x$attrs$labels))
  values <- attr(graph$x, "data")
  expect_equal(tail(values$lowerci, freq), as.numeric(fixture$output$user_defined$y_f) - 3.92)
  expect_equal(tail(values$upperci, freq), as.numeric(fixture$output$user_defined$y_f) + 3.92)
  expect_equal(which(!is.na(values$otlAO)), 1L)
  expect_equal(which(!is.na(values$otlLS)), as.integer(freq + freq / 4 + 1))
  expect_equal(which(!is.na(values$otlTC)), as.integer(2 * freq + freq / 2 + 1))
  expect_equal(length(graph$x$events), 3L)
  expect_equal(length(graph$x$attrs$colors), length(graph$x$attrs$labels) - 1L)
  palette <- setNames(graph$x$attrs$colors, graph$x$attrs$labels[-1])
  expect_equal(unname(palette[c("AO", "LS", "TC")]), c("red", "orange", "dodgerblue"))

  # Changing the interpolation must never create or move outliers.
  fixture$aggregate_name <- "Total"
  positions <- c(AO = 1, LS = freq + freq / 4 + 1, TC = 2 * freq + freq / 2 + 1)
  dates <- c(AO = "2020-01-01", LS = "2021-04-01", TC = "2022-07-01")
  expect_true(endsWith(plot(fixture)$x$attrs$title, "(Total)"))
  for (method in list(TRUE, FALSE, "spline")) {
    dy <- plot(fixture, smooth = method)
    expect_true(endsWith(dy$x$attrs$title, "(Total)"))
    expect_equal(length(dy$x$events), 3L)
    interactive_plot <- plotly::plotly_build(plot(fixture, plotEngine = "plotly", smooth = method))
    expect_true(endsWith(interactive_plot$x$layout$title$text, "(Total)"))
    expect_identical(interactive_plot$x$layout$title$yref, "container")
    expect_identical(interactive_plot$x$layout$legend$yanchor, "bottom")
    expect_equal(length(interactive_plot$x$layout$shapes), 3L)
    for (type in names(positions)) {
      marker <- attr(dy$x, "data")[[paste0("otl", type)]]
      stride <- if (isFALSE(method)) 1 else 8
      expect_equal(which(!is.na(marker)), 1 + stride * (positions[[type]] - 1))
      expect_equal(marker[!is.na(marker)], positions[[type]])
      traces <- Filter(function(t) identical(t$name, type), interactive_plot$x$data)
      expect_equal(length(traces), 1L)
      expect_identical(traces[[1]]$mode, "markers")
      expect_equal(as.character(traces[[1]]$x), dates[[type]])
      expect_equal(as.numeric(traces[[1]]$y), positions[[type]])
    }
  }
  hidden <- plot(fixture, main = "Custom", smooth = TRUE, showOutliers = FALSE)
  expect_identical(hidden$x$attrs$title, "Custom")
  expect_equal(length(hidden$x$events), 0L)
  hidden <- plotly::plotly_build(plot(fixture, main = "Custom", plotEngine = "plotly",
                                      showOutliers = FALSE))
  expect_identical(hidden$x$layout$title$text, "Custom")
  expect_equal(length(hidden$x$layout$shapes), 0L)
  expect_false(any(vapply(hidden$x$data, function(t) t$name %in% names(positions), TRUE)))

  plain <- plot(fixture, forecasts = FALSE, showOutliers = FALSE)
  expect_equal(plain$x$attrs$labels[-1], c("Original", "Direct SA", "Indirect SA"))
  expect_equal(length(plain$x$data[[1]]), length(fixture$ts))
  expect_equal(length(plain$x$events), 0L)

  fixture$output$user_defined$y_ef <- NULL
  line_only <- plot(fixture, showOutliers = FALSE)
  expect_true("Forecasts" %in% line_only$x$attrs$labels)
  expect_false(isTRUE(line_only$x$attrs$customBars))

  fixture$output$user_defined$y_f <- NULL
  expect_false("Forecasts" %in% plot(fixture)$x$attrs$labels)
  fixture$output <- NULL
  expect_equal(plot(fixture)$x$attrs$labels[-1], "Original")
  expect_true(endsWith(plot(fixture)$x$attrs$title, "(Total)"))
  expect_identical(plot(fixture, main = "Custom", smooth = TRUE)$x$attrs$title, "Custom")

  no_outliers <- plot(make_plot_hierarchy(freq, FALSE))
  expect_equal(length(no_outliers$x$events), 0L)
}

# The aggregate chosen in groups mode owns the markers. In particular,
# indirect adjustment alone has no fitted aggregate outliers to display.
nodes <- list(direct = make_plot_hierarchy(), indirect = make_plot_hierarchy())
nodes$indirect$output <- NULL
nodes$indirect$adjustedDirect <- NULL
grouped <- structure(list(
  groups = names(nodes),
  getSeries = function(aggregates) names(nodes),
  getComponent = function(name) nodes[[name]],
  getAdjustedDirect = function(name) nodes[[name]]$adjustedDirect,
  getAdjustedIndirect = function(name) nodes[[name]]$adjustedIndirect
), class = "hierarchicalTimeSeries")
for (name in names(nodes)) {
  count <- if (name == "direct") 3L else 0L
  dy <- plot(grouped, series = name)
  expect_equal(length(dy$x$events), count)
  expect_true(endsWith(dy$x$attrs$title, paste0("(", name, ")")))
  p <- plotly::plotly_build(plot(grouped, series = name, plotEngine = "plotly"))
  expect_equal(length(p$x$layout$shapes), count)
}
