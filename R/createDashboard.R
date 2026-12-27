#' Create diagnostic dashboard for time series objects
#'
#' Creates a diagnostic dashboard for time series objects. For single series
#' objects, returns an HTML dashboard. For hierarchical time series, launches
#' an interactive Shiny application. Two fitted series can be compared side
#' by side or as successive releases. A panel from [reviewEvidence()] opens
#' a cited summary of its [perAuto()] decisions.
#'
#' @details
#' For batches and hierarchies, the Start tab summarizes all series in the
#' table or just those selected. Each listed series, including a fitted
#' aggregate, counts once. The overview uses saved results without refitting.
#' It groups series by observation count, log transformation, decomposition
#' mode, ARIMA orders, overall quality and automatic outlier detection.
#' Airline denotes ARIMA (0 1 1)(0 1 1). A series with several automatically
#' detected outliers counts once, and manually specified outliers do not
#' count as detections. Shares include series with unavailable results.
#'
#' @param x A time series object, a release snapshot from [releaseSnapshot()],
#'   or a panel produced by [reviewEvidence()].
#' @param y Optional second fitted series or release snapshot for comparison.
#' @param title Main title for the dashboard (default depends on object type)
#' @param file Optional file path to save a single-series or comparison dashboard as HTML.
#' @param launch.browser Open the interactive dashboard in a browser.
#' @param startup.timeout Maximum seconds to wait for the Shiny server to start.
#' @param ... Additional arguments passed to specific methods
#' @param reviewer Optional reviewer callback for [reviewAnswer()]. The evidence
#'   dashboard opens with a cited [reviewSummary()] and the full evidence
#'   table for the selected series. Switching to reviewer mode and submitting a
#'   question sends evidence for the selected series to the configured callback.
#'   Each browser session keeps up to two previous questions and their cited
#'   source IDs for follow-ups. Changing the series or mode clears that history.
#' @inheritParams dashboard_compare
#' @return For single series: browsable HTML UI. For batches, hierarchies and review panels:
#'   an invisible `callr` process, with its local URL in `attr(process, "url")`.
#'   Call `process$kill()` to stop the app.
#' @export
#' @examples
#' # For single series - returns HTML dashboard
#' obj <- perX13(AirPassengers, "rsa3")
#' obj$run()
#' createDashboard(obj)
#'
#' # Compare two series
#' obj1 <- perX13(AirPassengers, "rsa3")
#' obj1$run()
#' obj2 <- perX13(AirPassengers, "rsa1")
#' obj2$run()
#' createDashboard(obj1, obj2, title = "rsa3 vs rsa1")
#' # Include period-by-period impacts from native automatic model decisions.
#' createDashboard(obj1, obj2, decision_refits = TRUE)
#'
#' # Compare successive releases of the same series
#' previous <- perX13(window(AirPassengers, end = c(1959, 12)), "rsa0", backend = "native")
#' previous$run()
#' current <- perX13(AirPassengers, "rsa0", backend = "native")
#' current$run()
#' createDashboard(previous, current, release_replay = TRUE)
#'
#' # For hierarchical series - launches Shiny app
#' # createDashboard(hts_object)
#'
#' \dontrun{
#' panel <- reviewEvidence(list(passengers = perAuto(AirPassengers)))
#' createDashboard(panel)
#' }
createDashboard <- function(x, y = NULL, title = NULL, file = NULL,
                            launch.browser = TRUE, startup.timeout = 30, ..., decision_refits = FALSE,
                            reviewer = NULL, release_replay = FALSE, growth_lag = 1L) {
  if (inherits(x, "persephone_review_evidence")) {
    if (!is.null(y) || !is.null(file))
      stop("A review dashboard takes one evidence panel and opens an interactive app.", call. = FALSE)
    if (!is.null(reviewer) && !is.function(reviewer))
      stop("reviewer must be a function or NULL.", call. = FALSE)
    return(launch_dashboard(x, title, launch.browser, startup.timeout, reviewer))
  }
  # Check if comparing two series
  if (!is.null(y)) {
    classes <- c("x13Single", "tramoseatsSingle", "persephone_release")
    if (!inherits(x, classes)) {
      stop("First object must be x13Single, tramoseatsSingle or a release snapshot for comparison")
    }
    if (!inherits(y, classes)) {
      stop("Second object must be x13Single, tramoseatsSingle or a release snapshot for comparison")
    }
    return(createDashboard_compare(x, y, title = title, file = file, ..., decision_refits = decision_refits,
                                   release_replay = release_replay, growth_lag = growth_lag))
  }

  # Single object mode
  if (inherits(x, "x13Single") || inherits(x, "tramoseatsSingle")) {
    createDashboard_single(x, title = title, file = file, ...)
  } else if (
    inherits(x, "hierarchicalTimeSeries") || inherits(x, "multipleTimeSeries")
  ) {
    # Both hts and multipleTimeSeries use the same Shiny app
    # For multipleTimeSeries, the app will show components without aggregates
    createDashboard_hts(x, title = title, launch.browser = launch.browser,
                        startup.timeout = startup.timeout, ...)
  } else {
    stop(
      "Unsupported object class: ",
      class(x)[1],
      ". Supported classes: x13Single, tramoseatsSingle, multipleTimeSeries, hierarchicalTimeSeries, persephone_review_evidence"
    )
  }
}

#' @describeIn createDashboard Internal helper for single series dashboards
createDashboard_single <- function(
  x,
  title = "Series Diagnostics",
  file = NULL,
  ...
) {
  if (is.null(title)) title <- "Series Diagnostics"
  dashboard_single(x, file = file, title = title)
}

#' @describeIn createDashboard Internal helper for hierarchical time series dashboards
createDashboard_hts <- function(x, title = NULL, file = NULL,
                                launch.browser = TRUE, startup.timeout = 30, ...) {
  launch_dashboard(x, title, launch.browser, startup.timeout)
}

launch_dashboard <- function(x, title, launch.browser, startup.timeout, reviewer = NULL) {
  if (!is.logical(launch.browser) || length(launch.browser) != 1L ||
      is.na(launch.browser)) {
    stop("launch.browser must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(startup.timeout) || length(startup.timeout) != 1L ||
      !is.finite(startup.timeout) || startup.timeout <= 0) {
    stop("startup.timeout must be a positive number", call. = FALSE)
  }

  # Resolve from the loaded namespace, never the caller's working directory.
  pkg_dir <- getNamespaceInfo(asNamespace("persephone3"), "path")
  source_package <- dir.exists(file.path(pkg_dir, "inst", "app"))
  app_dir <- file.path(pkg_dir, if (source_package) "inst/app" else "app")
  if (!dir.exists(app_dir)) stop("Could not find the app directory.")

  port <- httpuv::randomPort()
  shiny_url <- paste0("http://127.0.0.1:", port)
  p <- callr::r_bg(
    function(app_dir, obj, pkg_dir, source_package, port, title, reviewer) {
      if (source_package) {
        suppressPackageStartupMessages(devtools::load_all(pkg_dir))
      } else {
        loadNamespace("persephone3", lib.loc = dirname(pkg_dir))
      }
      if (inherits(obj, "persephone_review_evidence")) {
        app <- utils::getFromNamespace("review_dashboard_app", "persephone3")(obj, title, reviewer)
      } else {
        options(persephone.dashboard.object = obj, persephone.dashboard.title = title)
        app <- app_dir
      }
      shiny::runApp(app, host = "127.0.0.1", port = port,
                    launch.browser = FALSE)
    },
    args = list(app_dir = app_dir, obj = x, pkg_dir = pkg_dir,
                source_package = source_package, port = port, title = title, reviewer = reviewer),
    libpath = .libPaths(),
    supervise = TRUE
  )

  ready <- FALSE
  on.exit(if (!ready && p$is_alive()) p$kill(), add = TRUE)
  start_time <- proc.time()[["elapsed"]]
  repeat {
    remaining <- startup.timeout - (proc.time()[["elapsed"]] - start_time)
    if (remaining <= 0) break
    if (!p$is_alive()) {
      stop("Dashboard process exited before startup: ", p$read_error(), call. = FALSE)
    }
    if (dashboard_probe(port, timeout = min(0.5, remaining))) {
      ready <- TRUE
      break
    }
    remaining <- startup.timeout - (proc.time()[["elapsed"]] - start_time)
    if (remaining > 0) Sys.sleep(min(0.2, remaining))
  }
  if (!ready) {
    stop("Dashboard failed to start within ", startup.timeout, " seconds.",
         call. = FALSE)
  }
  attr(p, "url") <- shiny_url
  if (launch.browser) utils::browseURL(shiny_url)
  message("Dashboard running at ", shiny_url)
  invisible(p)
}

# Use an explicitly bounded socket read: opening a URL can wait for the global
# network timeout when a child accepts a connection without sending a response.
dashboard_probe <- function(port, timeout) {
  tryCatch(suppressWarnings({
    deadline <- proc.time()[["elapsed"]] + timeout
    con <- socketConnection(host = "127.0.0.1", port = port, server = FALSE,
                            blocking = FALSE, open = "a+b", timeout = timeout)
    on.exit(close(con), add = TRUE)
    writeBin(charToRaw(paste0("GET / HTTP/1.0\r\nHost: 127.0.0.1\r\n",
                             "Connection: close\r\n\r\n")), con)
    flush(con)
    # A select call can return early after a signal from the child process.
    repeat {
      remaining <- deadline - proc.time()[["elapsed"]]
      if (remaining <= 0) return(FALSE)
      if (socketSelect(list(con), timeout = remaining)[1L]) break
    }
    status <- readLines(con, n = 1L, warn = FALSE)
    length(status) == 1L && grepl("^HTTP/[0-9.]+ 200( |$)", status)
  }), error = function(e) FALSE)
}

#' @describeIn createDashboard Internal helper for comparing two single series dashboards
createDashboard_compare <- function(
  x,
  y,
  title = "Series Comparison",
  file = NULL,
  ...,
  decision_refits = FALSE,
  release_replay = FALSE,
  growth_lag = 1L
) {
  if (is.null(title)) title <- "Series Comparison"
  dashboard_compare(x, y, file = file, title = title, decision_refits = decision_refits,
                    release_replay = release_replay, growth_lag = growth_lag)
}
