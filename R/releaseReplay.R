#' Capture and compare seasonal adjustment releases
#'
#' Capture a fitted single series as a snapshot that can be saved with
#' [saveRDS()]. Compare two snapshots, or supply two fitted series directly.
#' Pass releases for the same indicator, on the same scale, in publication order.
#'
#' @param x A fitted, up-to-date `perX13()` or `perTramo()` object.
#' @param date Optional publication date as a `Date` or ISO date string.
#' @param previous,current Two snapshots or fitted single-series objects.
#' @param growth_lag Number of periods used to calculate percentage growth.
#'   The default is 1 (month-on-month or quarter-on-quarter). Use 12 for
#'   year-on-year monthly growth or 4 for year-on-year quarterly growth.
#'
#' @details Growth is calculated from unrounded adjusted levels. Missing or
#'   zero comparison levels yield missing growth. A sign reversal is a move
#'   from strictly positive to strictly negative growth, or vice versa.
#'
#'   The revision bridge first appends observations beyond the previous end
#'   using the previous settings, then switches to the current input history
#'   (including changes in coverage), then switches to the current settings and
#'   engine. Each step is a difference between two successive fits. Automatic
#'   model choices can change when the input changes. The effects depend on the
#'   order of the steps. Before fitting an intermediate scenario, the function
#'   checks that it can reproduce the previous adjustment. If a fit is unavailable, the bridge
#'   reports its status and puts the unexplained difference in `unattributed`.
#'
#' @return `releaseSnapshot()` returns a versioned list with the dated inputs,
#'   adjusted levels, fitted model summary, settings and engine versions.
#'   `compareReleases()` returns a list with `periods` (input and adjusted levels,
#'   growth rates and revisions), `sign_reversals` (the flagged rows), `drivers`
#'   (level and percentage-point bridges plus step statuses), `settings`
#'   (method, template and engine for each release), and `model` (fitted model
#'   summaries and added or removed regressors). Periods that lack comparable
#'   observations have missing revisions. An unavailable growth comparison
#'   has a missing reversal flag.
#'
#' @examples
#' previous <- perX13(window(AirPassengers, end = c(1959, 12)), "rsa0",
#'                    backend = "native")
#' previous$run()
#' revised <- AirPassengers
#' revised[126] <- revised[126] + 60  # Illustrate a correction to June 1959.
#' current <- perX13(revised, "rsa2c", backend = "native")
#' current$run()
#' review <- compareReleases(releaseSnapshot(previous, "1960-01-15"),
#'                           releaseSnapshot(current, "1961-01-15"))
#' subset(review$sign_reversals, period == "1959-07")
#' subset(review$drivers$growth, period == "1959-07")
#' @export
releaseSnapshot <- function(x, date = NULL) {
  if (!inherits(x, "persephoneSingle") || !identical(x$result$status$code, "success")) {
    stop("A release requires a successfully fitted single series.", call. = FALSE)
  }
  if (x$is_stale) stop("The fit is stale. Run it before capturing the release.", call. = FALSE)
  if (!is.null(date)) {
    if (!inherits(date, "Date") && (!is.character(date) || length(date) != 1L ||
        is.na(date) || !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", date))) {
      stop("'date' must be a single publication date in YYYY-MM-DD format.", call. = FALSE)
    }
    date <- as.Date(date, format = "%Y-%m-%d")
    if (length(date) != 1L || !is.finite(date)) stop("Invalid publication date.", call. = FALSE)
  }
  adjusted <- release_observed(x$result$components$sa, x$ts)
  if (!any(is.finite(adjusted))) stop("The fit has no observed adjusted values.", call. = FALSE)

  metrics <- diagnostic_metrics(x)
  outliers <- diagnostic_outliers(x)
  regressors <- getRegressors(x)
  engine <- release_engine(x$backend, x$method)
  if (x$backend == "native") engine$core <- x$result$provenance$core_commit
  if (x$backend == "rjd3") engine$packages <- x$result$provenance$packages
  structure(list(schema_version = 1L, date = date, input = x$ts, adjusted = adjusted,
                 settings = list(backend = x$backend, method = x$method,
                                 template = x$specification$template, spec = x$params,
                                 context = x$context, engine = engine),
                 model = list(arima = metrics$arima, log = metrics$log,
                              outliers = outliers[c("name", "type", "date", "coef.value")],
                              regressors = regressors[c("name", "type", "value")])),
            class = "persephone_release")
}

#' @rdname releaseSnapshot
#' @export
compareReleases <- function(previous, current, growth_lag = 1L) {
  previous <- as_release_snapshot(previous)
  current <- as_release_snapshot(current)
  frequency <- stats::frequency(previous$input)
  if (frequency != stats::frequency(current$input)) {
    stop("The releases must have the same frequency.", call. = FALSE)
  }
  if (!is.null(previous$date) && !is.null(current$date) && previous$date >= current$date) {
    stop("The previous release date must precede the current release date.", call. = FALSE)
  }
  if (!is.numeric(growth_lag) || length(growth_lag) != 1L || !is.finite(growth_lag) ||
      growth_lag < 1 || growth_lag != floor(growth_lag)) {
    stop("'growth_lag' must be a positive whole number.", call. = FALSE)
  }

  old_periods <- release_periods(previous$input)
  new_periods <- release_periods(current$input)
  if (!length(intersect(old_periods, new_periods))) {
    stop("The releases must share at least one observation period.", call. = FALSE)
  }
  periods <- sort(union(old_periods, new_periods))
  labels <- switch(as.character(frequency),
    `12` = sprintf("%04d-%02d", periods %/% frequency, periods %% frequency + 1),
    `4` = sprintf("%04d-Q%d", periods %/% frequency, periods %% frequency + 1),
    `1` = sprintf("%04d", periods),
    sprintf("%04d-P%d", periods %/% frequency, periods %% frequency + 1))

  old_input <- release_align(previous$input, periods)
  new_input <- release_align(current$input, periods)
  appended <- previous$input
  if (max(new_periods) > max(old_periods)) {
    extension <- seq(from = max(old_periods) + 1, to = max(new_periods))
    appended <- stats::ts(c(as.numeric(appended), release_align(current$input, extension)),
                          start = stats::start(appended), frequency = frequency)
  }
  settings_changed <- !identical(previous$settings, current$settings)
  same_input <- function(x, y) {
    identical(release_periods(x), release_periods(y)) && identical(as.numeric(x), as.numeric(y))
  }
  changed <- c(new_observations = !same_input(previous$input, appended),
               historical_data = !same_input(appended, current$input),
               settings = settings_changed)

  before <- list(adjusted = previous$adjusted)
  after <- list(adjusted = current$adjusted)
  baseline <- NULL
  replay <- function(input) {
    if (!settings_changed && same_input(input, current$input)) return(after)
    if (same_input(input, previous$input)) return(before)
    if (is.null(baseline)) baseline <<- release_refit(previous$input, previous$settings)
    if (!is.null(baseline$error)) return(baseline)
    if (!isTRUE(all.equal(baseline$adjusted, previous$adjusted, tolerance = 1e-10))) {
      return(list(error = "The previous adjustment could not be reproduced."))
    }
    release_refit(input, previous$settings)
  }
  with_append <- if (changed[[1L]]) replay(appended) else before
  with_history <- if (changed[[2L]]) replay(current$input) else with_append
  fits <- list(before, with_append, with_history, after)
  reasons <- vapply(seq_along(changed), function(i) {
    if (!changed[[i]]) return(NA_character_)
    problems <- unique(c(fits[[i]]$error, fits[[i + 1L]]$error))
    if (length(problems)) paste(problems, collapse = " / ") else NA_character_
  }, character(1))
  statuses <- data.frame(step = names(changed),
                         status = ifelse(!changed, "unchanged", ifelse(is.na(reasons), "available", "unavailable")),
                         reason = reasons, row.names = NULL)
  levels <- lapply(fits, function(fit) release_align(fit$adjusted, periods))
  growth <- lapply(fits, function(fit) release_growth(fit$adjusted, periods, growth_lag))
  level_bridge <- release_bridge(levels, labels, changed)
  growth_bridge <- release_bridge(growth, labels, changed)
  reversal <- sign(growth[[1L]]) * sign(growth[[4L]]) == -1
  review <- data.frame(period = labels, previous_input = old_input, current_input = new_input,
                       input_revision = new_input - old_input,
                       previous_adjusted = levels[[1L]], current_adjusted = levels[[4L]],
                       adjusted_revision = level_bridge$revision,
                       previous_growth = growth[[1L]], current_growth = growth[[4L]],
                       growth_revision = growth_bridge$revision, sign_reversal = reversal)
  regressor_keys <- function(x) paste0(x$type, " ", x$name, recycle0 = TRUE)
  old_keys <- regressor_keys(previous$model$regressors)
  new_keys <- regressor_keys(current$model$regressors)
  settings_display <- c("method", "template", "backend", "engine")
  list(previous_date = previous$date, current_date = current$date, growth_lag = growth_lag,
       periods = review, sign_reversals = review[which(reversal), , drop = FALSE],
       drivers = list(adjusted = level_bridge, growth = growth_bridge, status = statuses),
       settings = list(previous = previous$settings[settings_display],
                       current = current$settings[settings_display]),
       model = list(previous = previous$model, current = current$model,
                    regressors_added = setdiff(new_keys, old_keys),
                    regressors_removed = setdiff(old_keys, new_keys)))
}

as_release_snapshot <- function(x) {
  if (!inherits(x, "persephone_release")) return(releaseSnapshot(x))
  if (!identical(x$schema_version, 1L)) stop("Unsupported release snapshot version.", call. = FALSE)
  x
}

release_engine <- function(backend, method) {
  list(persephone3 = as.character(utils::packageVersion("persephone3")),
       packages = if (backend == "native")
         list(rkalos = as.character(utils::packageVersion("rkalos"))) else backend_versions(backend, method),
       core = if (backend == "native") rkalos::core_version()$commit)
}

release_periods <- function(series) {
  start <- stats::tsp(series)[1L] * stats::frequency(series)
  if (abs(start - round(start)) > 1e-6) {
    stop("Release series must start on an observation period boundary.", call. = FALSE)
  }
  round(start) + seq_along(series) - 1
}

release_align <- function(series, periods) {
  if (is.null(series)) return(rep(NA_real_, length(periods)))
  as.numeric(series)[match(periods, release_periods(series))]
}

release_observed <- function(adjusted, input) {
  if (!stats::is.ts(adjusted) || !is.numeric(adjusted) || !is.null(dim(adjusted)) ||
      stats::frequency(adjusted) != stats::frequency(input)) {
    stop("The fit did not return a dated adjusted series at the input frequency.", call. = FALSE)
  }
  input[] <- release_align(adjusted, release_periods(input))
  input
}

release_refit <- function(input, settings) {
  tryCatch({
    if (!identical(settings$engine, release_engine(settings$backend, settings$method))) {
      stop("The previous release's engine version is unavailable.", call. = FALSE)
    }
    output <- backend_fit(input, settings$spec, settings$context, userdefined_default,
                          settings$method, settings$backend)
    result <- normalize_backend_result(output, settings$method, settings$backend, settings$spec, input)
    if (!identical(result$status$code, "success")) {
      stop("The replay did not return a successful fit.", call. = FALSE)
    }
    adjusted <- release_observed(result$components$sa, input)
    if (!any(is.finite(adjusted))) stop("The replay has no observed adjusted values.", call. = FALSE)
    list(adjusted = adjusted)
  }, error = function(e) list(error = conditionMessage(e)))
}

release_growth <- function(series, periods, lag) {
  value <- release_align(series, periods)
  base <- release_align(series, periods - lag)
  growth <- 100 * ((value - base) / base)
  growth[!is.finite(growth)] <- NA_real_
  growth
}

release_bridge <- function(values, periods, changed) {
  revision <- values[[4L]] - values[[1L]]
  comparable <- is.finite(revision)
  revision[!comparable] <- NA_real_
  effects <- lapply(seq_along(changed), function(i) {
    effect <- if (changed[[i]]) values[[i + 1L]] - values[[i]] else rep(0, length(periods))
    effect[!comparable | !is.finite(effect)] <- NA_real_
    effect
  })
  unattributed <- revision - rowSums(do.call(cbind, effects), na.rm = TRUE)
  data.frame(period = periods, revision = revision, new_observations = effects[[1L]],
             historical_data = effects[[2L]], settings = effects[[3L]], unattributed = unattributed)
}
