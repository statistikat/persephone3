# Label the root only after matching direct and indirect diagnostics by path.
hts_display_labels <- function(component, aggregate_name) {
  if (!is.null(aggregate_name)) component[component == ""] <- aggregate_name
  component
}

# join a component prefix ("" for the root of a hierarchical object) with the
# name of a sub-series, as asTable_nested_list() builds the component ids
aggPath <- function(prefix, name) {
  if (nzchar(prefix)) paste0(prefix, "/", name) else name
}

# Match seasonality_qs(type = 1) on the adjusted levels. The correlations
# are uncentered. Only positive seasonal correlations count, and the first
# seasonal lag must be positive for the second to contribute.
adjusted_qs_pvalue <- function(y, period) {
  n <- length(y)
  lags <- c(period, 2 * period)
  if (n <= max(lags)) return(NA_real_)
  energy <- sum(y^2)
  if (energy == 0) return(1)
  ac <- vapply(lags, function(k) {
    i <- seq_len(n - k)
    sum(y[i] * y[i + k]) / energy
  }, 0)
  if (ac[1L] <= 0) return(1)
  qs <- n * (n + 2) * sum(pmax(ac, 0)^2 / (n - lags))
  stats::pchisq(qs, df = 2L, lower.tail = FALSE)
}

# td_f(model = "WN") centers the response and fits the six weekday
# contrasts without an intercept. Short quarterly samples can have fewer
# than six independent contrasts. Use the actual rank in the joint F test.
adjusted_td_pvalue <- function(y, period, first, last) {
  if (all(y == y[1L])) return(NA_real_)
  # A ts with no explicit start has year 1. Shift early years by whole
  # Gregorian cycles into the range accepted by genTd().
  shift <- 400 * max(0, ceiling((1583 - first[1L]) / 400))
  if (last[1L] + shift > 9999) return(NA_real_)
  td <- genTd(period, first[1L] + shift, last[1L] + shift, hd = character())[[2L]]
  rows <- first[2L] - 1L + seq_along(y)
  fit <- stats::lm.fit(td[rows, , drop = FALSE], y - mean(y))
  if (fit$rank == 0L || fit$df.residual <= 0L) return(NA_real_)
  f <- (sum(fit$fitted.values^2) / fit$rank) / (sum(fit$residuals^2) / fit$df.residual)
  stats::pf(f, fit$rank, fit$df.residual, lower.tail = FALSE)
}

# The direct and indirect rows describe the displayed adjusted series.
# Model-specific tests on transformed components have different inputs.
adjusted_test_pvalues <- function(x) {
  if (!stats::is.ts(x) || !is.numeric(x) || !is.null(dim(x)) || !length(x) ||
      !stats::frequency(x) %in% c(4, 12) || any(!is.finite(x)))
    return(c(seasTest = NA_real_, tdTest = NA_real_))
  period <- stats::frequency(x)
  y <- auto_scale_series(as.numeric(x))
  c(seasTest = adjusted_qs_pvalue(y, period),
    tdTest = adjusted_td_pvalue(y, period, stats::start(x), stats::end(x)))
}

adjustedTests <- function(x) round(adjusted_test_pvalues(x), 3)

# one row of the quality overview for the indirectly adjusted aggregate
# `component` with the adjusted series `series`. The indicators of a model fit
# are not available for the indirect adjustment (an indirect aggregate has no
# model of its own, so its outlier counts are NA as well), but the series is
# tested on residual seasonality and trading day effects.
indirectAggDiagnostics <- function(component, series) {
  tests <- adjustedTests(series)
  data.frame(
    component = component,
    run = TRUE,
    method = NA_character_,
    type = "aggregate",
    agg = "indirect",
    seasonality = NA_real_,
    logTransform = NA,
    arimaMdl = NA_character_,
    nOutliers = NA_real_,
    nAutoout = NA,
    nRecentout = NA,
    Q = NA_real_,
    Q2 = NA_real_,
    TotalQ = NA_real_,
    seasTest = unname(tests[["seasTest"]]),
    tdTest = unname(tests[["tdTest"]]),
    stringsAsFactors = FALSE
  )
}

# the adjusted series that is directly computed for every row of the quality
# overview of a hierarchical object, named by the component id of the row: in
# `groups` mode the adjusted series of every series of the structure, in the
# classic mode the directly adjusted aggregate and, recursively, the adjusted
# series of its components.
directSeriesMap <- function(node, prefix = "") {
  if (!inherits(node, "hierarchicalTimeSeries")) {
    out <- list(node[["adjusted"]])
    names(out) <- prefix
    return(out)
  }
  if (!is.null(node$groups)) {
    ids <- node$getSeries()
    out <- lapply(ids, function(id) node$getComponent(id)[["adjusted"]])
    names(out) <- vapply(ids, aggPath, "", prefix = prefix)
    return(out)
  }
  out <- list(node$adjustedDirect)
  names(out) <- prefix
  for (nm in names(node$components)) {
    out <- c(out, directSeriesMap(node$components[[nm]], aggPath(prefix, nm)))
  }
  out
}

# the indirectly adjusted series of every aggregate row of the quality
# overview of a hierarchical object, named by the component id of the row;
# NULL for an aggregate whose sub-series are not run yet
indirectSeriesMap <- function(node, prefix = "") {
  if (!inherits(node, "hierarchicalTimeSeries")) {
    return(NULL)
  }
  if (!is.null(node$groups)) {
    aggs <- node$getSeries(aggregates = TRUE)
    out <- lapply(aggs, function(agg) {
      tryCatch(node$getAdjustedIndirect(agg), error = function(e) NULL)
    })
    names(out) <- vapply(aggs, aggPath, "", prefix = prefix)
    return(out)
  }
  # A selected indirect result respects the choices made at lower levels.
  # Otherwise the indirect comparison is the fully indirect series.
  out <- list(tryCatch({
    if (isTRUE(node$indirect)) node$adjusted else node$adjustedIndirect
  }, error = function(e) NULL))
  names(out) <- prefix
  for (nm in names(node$components)) {
    out <- c(out, indirectSeriesMap(node$components[[nm]], aggPath(prefix, nm)))
  }
  out
}

# Classic children own their fitting mode, whereas grouped aggregates share one.
aggregateModeMap <- function(node, prefix = "") {
  if (!inherits(node, "hierarchicalTimeSeries")) return(character())
  mode <- node$adjustmentMode %||% environment(node$run)$private$adjustment
  if (!is.null(node$groups)) {
    ids <- vapply(names(node$groups), aggPath, "", prefix = prefix)
    return(stats::setNames(rep(mode, length(ids)), ids))
  }
  out <- stats::setNames(mode, prefix)
  for (nm in names(node$components)) {
    out <- c(out, aggregateModeMap(node$components[[nm]], aggPath(prefix, nm)))
  }
  out
}

# Older R6 objects retain an agg_table() method that calls this helper.
directAggIds <- function(node, prefix = "") {
  names(aggregateModeMap(node, prefix))
}

printDiagnostics <- function(x) {
  #browser()
  type <- ifelse(grepl("Single",class(x)[1]),  "single" , "aggregate")

  if (is.null(x$output) | length(x$output)==0)
    return(data.frame(
      run = !is.null(x$output),
      #class = class(x)[1],
      method = x$method,
      type = type,
      seasonality = NA,
      logTransform = NA,
      arimaMdl = NA,
      nOutliers = NA,
      nAutoout = NA,
      nRecentout = NA,
      Q = NA,
      Q2 = NA,
      TotalQ = NA
    ))

  if (identical(x$result$backend, "native")) {
    row <- generate_diagnostics_table(x)
    return(row[c("run", "method", "type", "seasonality", "logTransform", "arimaMdl",
                 "nOutliers", "nAutoout", "nRecentout", "Q", "Q2", "TotalQ")])
  }

  userdef <-  x$output$user_defined
  preproc <-  x$output$preprocessing


  bpbdbq <- paste0("(", userdef$arima.p, " ",
                   userdef$arima.d, " ",
                   userdef$arima.q, ")",
                   "(", userdef$arima.bp, " ",
                   userdef$arima.bd, " ",
                   userdef$arima.bq, ")")
  qStat  <- x$output$mstats$q
  qStat2 <- x$output$mstats$qm2
  out <- getOutliers(x)
  data.frame(
    run = !is.null(x$output),
    #class = class(x)[1],
    method = x$method,
    type = type,
    # seasonality: placeholder (test for stable seasonality)
    seasonality = userdef$`diagnostics.seas-si-combined`,
    logTransform = preproc$description$log,
    arimaMdl = bpbdbq,
    nOutliers = nrow(out),
    nAutoout = sum(out$autoout),
    nRecentout = sum(out$recentout),
    Q = ifelse(is.null(qStat), NA, round(qStat, digits = 2)),
    Q2 = ifelse(is.null(qStat2), NA, round(qStat2, digits = 2)),
    TotalQ = userdef$quality.summary
  )

}
