#' Compare native X-13 refresh policies over consecutive releases
#'
#' Full reselection runs the requested stock template independently at every
#' release. The other policy retains the first release's transformation, ARIMA
#' orders, mean, selected calendar regressors and dated interventions. It
#' re-estimates the coefficients and runs X-11 again on each vintage with
#' the original filter settings, including automatic filter selection.
#'
#' @param vintages A monthly or quarterly time series, or a chronologically
#'   ordered list of dated [releaseSnapshot()] records of the same series.
#'   Imported releases may instead be lists with `date` (a publication Date),
#'   `input` (the vintage's time series) and optional `adjusted` (the adjusted
#'   levels actually published with that release). A
#'   time series generates successive truncated samples (pseudo-vintages).
#'   An archive must contain the actual first publication for each endpoint
#'   to interpret the resulting ranges as first-release revisions.
#' @param template Native stock X-13 template, one of `rsa0`, `rsa1`, `rsa2c`,
#'   `rsa3`, `rsa4` or `rsa5c`. Supply the full name. Partial matches
#'   such as `rsa2` and `rsa5` are rejected.
#' @param horizons Positive, distinct calendar-month horizons.
#' @param initial Number of observations in the initial pseudo-vintage.
#'   Defaults to seven years. Archived inputs use the first supplied release.
#' @param minimum_pairs Minimum number of distinct first-release periods with
#'   observed published growth revisions before reporting an empirical range.
#' @return A list with `source`, `releases` (fit status and residual Qs and
#'   Friedman p-values by policy), `fits` (adjusted histories and ARIMA
#'   coefficients), `initial_model`, `revisions` (levels and period-on-period
#'   growth from the first and later estimates), `summary` (signed and absolute
#'   mean revisions, using periods available to both policies), `seasonality`
#'   (paired release counts with residual seasonality p-values below 0.05), and
#'   `empirical_ranges` (10th and 90th percentiles of published growth revisions
#'   in percentage points, sample counts and availability by horizon).
#' @details A period enters as the endpoint of its first captured release.
#'   Later estimates must occur in the exact target calendar month. For an
#'   archive with multiple updates that month, the earliest published update
#'   is used. For pseudo-vintages, the calendar month is the end of the last
#'   observation period. Quarterly truncations have no one-month pair. Missing
#'   releases and failed fits stay visible in the counts. The first release
#'   must fit successfully to establish the common initial model. Published ranges use
#'   the archive's adjusted levels and include historical source-data revisions.
#'   Truncated samples measure endpoint sensitivity on a single data vintage.
#' @examples
#' \dontrun{
#' b <- backtestRefresh(AirPassengers, initial = 120)
#' b$summary
#' b$seasonality
#' b$empirical_ranges
#' }
#' @export
backtestRefresh <- function(vintages, template = "rsa4", horizons = c(1L, 3L, 12L),
                           initial = NULL, minimum_pairs = 20L) {
  templates <- c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c")
  if (!is.character(template) || length(template) != 1L || !template %in% templates)
    stop("'template' must be an exact X-13 preset name. Choose one of ",
         paste(templates, collapse = ", "), ".", call. = FALSE)
  if (!refresh_whole(horizons) || any(horizons < 1) || anyDuplicated(horizons))
    stop("'horizons' must contain distinct positive whole months.", call. = FALSE)
  if (!refresh_whole(minimum_pairs) || length(minimum_pairs) != 1L || minimum_pairs < 2)
    stop("'minimum_pairs' must be a whole number of at least two.", call. = FALSE)
  if (!all(c("native_x13_refresh", "native_x13_structure") %in% getNamespaceExports("rkalos")))
    stop("Install rkalos with native_x13_refresh() to compare refresh policies.", call. = FALSE)

  data <- refresh_vintages(vintages, initial)
  inputs <- data$inputs
  full <- function(input) {
    out <- perX13(input, template, backend = "native")$run()
    if (!identical(out$status, "available")) stop("Native X-13 status: ", out$status, call. = FALSE)
    out$finalSA <- refresh_observed(out$finalSA, input)
    out
  }
  initial_fit <- tryCatch(full(inputs[[1L]]), error = function(e) {
    stop("Cannot establish the initial refresh model: ", conditionMessage(e), call. = FALSE)
  })
  short_fit <- function(x) list(adjusted = x$finalSA, arima = x$model$coefficients,
    structure = rkalos::native_x13_structure(x))
  fits <- list(full = vector("list", length(inputs)), fixed = vector("list", length(inputs)))
  fits$fixed[[1L]] <- fits$full[[1L]] <- short_fit(initial_fit)
  attempt <- function(expr) tryCatch(expr, error = function(e) list(error = conditionMessage(e)))
  for (i in seq.int(2L, length(inputs))) {
    fits$full[[i]] <- attempt(short_fit(full(inputs[[i]])))
    fits$fixed[[i]] <- attempt({
      out <- rkalos::native_x13_refresh(inputs[[i]], initial_fit)
      out$adjusted <- refresh_observed(out$adjusted, inputs[[i]])
      out
    })
  }
  releases <- do.call(rbind, lapply(names(fits), function(policy) {
    series <- fits[[policy]]
    tests <- t(vapply(series, function(x) {
      if (is.null(x$adjusted)) return(c(qs = NA_real_, friedman = NA_real_))
      auto_seasonality_tests(x$adjusted)
    }, c(qs = 0, friedman = 0)))
    data.frame(release = seq_along(inputs), date = data$dates, endpoint = data$labels, policy = policy,
      status = vapply(series, function(x) x$error %||% "available", character(1)),
      qs_p = tests[, "qs"], friedman_p = tests[, "friedman"], row.names = NULL)
  }))
  estimates <- lapply(fits, function(x) lapply(x, `[[`, "adjusted"))
  if (data$archive) estimates$published <- data$published
  revisions <- refresh_revisions(data, estimates, horizons)
  list(source = if (data$archive) "archived releases" else "pseudo-vintages", template = template,
    releases = releases, fits = fits, initial_model = initial_fit$model, revisions = revisions,
    summary = refresh_revision_summary(revisions, horizons),
    seasonality = refresh_seasonality_summary(releases),
    empirical_ranges = refresh_ranges(revisions, horizons, minimum_pairs, data$archive))
}

refresh_observed <- function(adjusted, input) {
  out <- release_observed(adjusted, input)
  if (any(!is.finite(out))) stop("The fit returned incomplete adjusted levels.", call. = FALSE)
  out
}

refresh_whole <- function(x) {
  is.numeric(x) && !is.complex(x) && length(x) > 0L && all(is.finite(x) & x == floor(x))
}

refresh_vintages <- function(vintages, initial) {
  archive <- !stats::is.ts(vintages)
  if (archive) {
    if (!is.null(initial)) stop("'initial' applies only to pseudo-vintages.", call. = FALSE)
    if (!is.list(vintages) || length(vintages) < 2L ||
        !all(vapply(vintages, function(x) is.list(x) && all(c("date", "input") %in% names(x)), logical(1))))
      stop("Supply a monthly/quarterly ts or at least two dated release snapshots.", call. = FALSE)
    snapshots <- lapply(vintages, function(x) {
      if (inherits(x, "persephone_release")) as_release_snapshot(x) else x
    })
    dates <- vapply(snapshots, function(x) {
      if (!inherits(x$date, "Date") || length(x$date) != 1L) return(NA_real_)
      as.numeric(x$date)
    }, numeric(1))
    if (any(!is.finite(dates)) || is.unsorted(dates, strictly = TRUE))
      stop("Snapshot publication dates must be present and strictly increasing.", call. = FALSE)
    dates <- as.Date(dates, origin = "1970-01-01")
    months <- as.integer(format(dates, "%Y")) * 12 + as.integer(format(dates, "%m")) - 1L
    inputs <- lapply(snapshots, `[[`, "input")
    published <- lapply(snapshots, `[[`, "adjusted")
  } else {
    freq <- stats::frequency(vintages)
    if (!freq %in% c(4, 12) || !is.null(dim(vintages)) || !is.numeric(vintages))
      stop("Pseudo-vintages require a monthly or quarterly numeric series.", call. = FALSE)
    if (is.null(initial)) initial <- 7 * freq
    if (!refresh_whole(initial) || length(initial) != 1L || initial < 3 * freq || initial >= length(vintages))
      stop("'initial' must cover at least three years and leave a subsequent release.", call. = FALSE)
    inputs <- lapply(seq.int(initial, length(vintages)), function(n)
      stats::window(vintages, end = stats::time(vintages)[n]))
    dates <- rep(as.Date(NA), length(inputs))
  }
  freq <- stats::frequency(inputs[[1L]])
  initial_start <- stats::start(inputs[[1L]])
  valid <- vapply(inputs, function(x) stats::is.ts(x) && is.numeric(x) && is.null(dim(x)) &&
    stats::frequency(x) == freq && all(stats::start(x) == initial_start), logical(1))
  if (!freq %in% c(4L, 12L) || !all(valid) || is.unsorted(lengths(inputs)))
    stop("Releases must share a monthly or quarterly start and frequency, with nondecreasing endpoints.", call. = FALSE)
  endpoints <- vapply(inputs, function(x) utils::tail(release_periods(x), 1), numeric(1))
  labels <- if (freq == 12) sprintf("%04d-%02d", endpoints %/% freq, endpoints %% freq + 1)
    else sprintf("%04d-Q%d", endpoints %/% freq, endpoints %% freq + 1)
  if (archive) {
    published <- Map(function(y, input) {
      if (!is.null(y)) release_observed(y, input)
    }, published, inputs)
  } else {
    published <- NULL
    months <- (endpoints + 1) * (12 / freq) - 1
  }
  list(archive = archive, inputs = inputs, published = published, dates = dates,
       months = months, endpoints = endpoints, labels = labels)
}

refresh_revisions <- function(data, estimates, horizons) {
  first <- which(!duplicated(data$endpoints))
  do.call(rbind, lapply(horizons, function(h) {
    later <- match(data$months[first] + h, data$months)
    do.call(rbind, lapply(names(estimates), function(policy) {
      series <- estimates[[policy]]
      records <- lapply(seq_along(first), function(k) {
        a <- first[k]
        b <- later[k]
        period <- data$endpoints[a]
        old <- series[[a]]
        new <- if (!is.na(b)) series[[b]]
        g0 <- release_growth(old, period, 1L)
        g1 <- release_growth(new, period, 1L)
        y0 <- release_align(old, period)
        y1 <- release_align(new, period)
        data.frame(policy = policy, period = data$labels[a], horizon_months = h, first_release = a,
          later_release = b, first_level = y0, later_level = y1, level_revision = y1 - y0,
          first_growth = g0, later_growth = g1, growth_revision_pp = g1 - g0)
      })
      do.call(rbind, records)
    }))
  }))
}

refresh_revision_summary <- function(revisions, horizons) {
  avg <- function(x) if (length(x)) mean(x) else NA_real_
  do.call(rbind, lapply(horizons, function(h) {
    d <- revisions[revisions$horizon_months == h, ]
    full <- d[d$policy == "full", ]
    fixed <- d[d$policy == "fixed", ]
    both <- is.finite(full$growth_revision_pp) & is.finite(fixed$growth_revision_pp)
    do.call(rbind, lapply(list(full, fixed), function(x) data.frame(policy = x$policy[1L],
      horizon_months = h, matched_releases = sum(!is.na(x$later_release)),
      usable = sum(is.finite(x$growth_revision_pp)), paired = sum(both),
      mean_level_revision = avg(x$level_revision[both]), mean_abs_level_revision = avg(abs(x$level_revision[both])),
      mean_growth_revision_pp = avg(x$growth_revision_pp[both]),
      mean_abs_growth_revision_pp = avg(abs(x$growth_revision_pp[both])))))
  }))
}

refresh_ranges <- function(revisions, horizons, minimum_pairs, archive) {
  do.call(rbind, lapply(horizons, function(h) {
    v <- revisions$growth_revision_pp[revisions$policy == "published" & revisions$horizon_months == h]
    v <- v[is.finite(v)]
    status <- if (!archive) "pseudo-vintages" else if (length(v) < minimum_pairs) "insufficient releases" else "available"
    bounds <- if (status == "available") stats::quantile(v, c(.1, .9), names = FALSE) else c(NA_real_, NA_real_)
    data.frame(horizon_months = h, pairs = length(v), minimum_pairs = minimum_pairs,
      status = status, p10_revision_pp = bounds[1L], p90_revision_pp = bounds[2L])
  }))
}

refresh_seasonality_summary <- function(releases) {
  # Compare on the same releases separately for each diagnostic.
  do.call(rbind, lapply(c("qs_p", "friedman_p"), function(test) {
    values <- split(releases[[test]], releases$policy)
    paired <- is.finite(values$full) & is.finite(values$fixed)
    do.call(rbind, lapply(names(values), function(policy) {
      p <- values[[policy]]
      data.frame(policy = policy, test = sub("_p$", "", test), usable = sum(is.finite(p)),
        paired = sum(paired), flagged_at_05 = sum(p[paired] < .05))
    }))
  }))
}
