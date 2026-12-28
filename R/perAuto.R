#' Automatically assess and adjust a seasonal indicator
#'
#' Screen one series for identifiable seasonality, fit the chosen automatic
#' specification and evaluate the observed adjustment. Use this at the first
#' adjustment and when reviewing a specification. Running it on another vintage
#' re-identifies the model.
#'
#' @param ts A univariate numeric monthly or quarterly time series.
#' @param method Either `"x13"` (default) or `"tramoseats"`.
#' @param backend Computation backend as in [perX13()].
#' @param calendar Set `"test"` if stock working-day and Easter effects are
#'   economically plausible, or `"none"` to omit them. The default,
#'   `"unspecified"`, fits a candidate without calendar regressors and asks for
#'   a calendar decision whenever a fit is needed.
#' @param td Optional national trading-day design as in [perTd()]. Supplying
#'   it selects a custom calendar. The design must be appropriate to the
#'   series, including its stock or flow measurement convention.
#' @param user Optional dated intervention or other regressors as in [perX13()].
#' @param previous Optional [releaseSnapshot()] or previously fitted series for
#'   the same indicator, in the same units. Reversal flags compare growth since
#'   the preceding month or quarter on the two vintages.
#'
#' @param fallback The default, `"validated"`, tries native alternatives for
#'   eligible native X-13 RSA4 fits using stock calendar testing. The rules
#'   below depend on the frequency. Use `"none"` for the initial specification
#'   alone. For monthly series, `"with_reference_log"` also tries native X-13
#'   RSA4 with a fixed log transformation when strictly positive observations
#'   produce negative adjusted levels. This option retains its historical
#'   name and reference quality checks and runs without Java.
#' @param country Optional two-letter country code, case-insensitive, for
#'   the quarterly national trading-day fallback with `calendar = "test"`.
#'   Bundled calendars cover CZ, DE, HR, IT, MT and RO from 2000 Q1 to
#'   2035 Q4. The fallback runs only when the calendar covers the fit and
#'   its forecast horizon. Omitting the code or supplying another country
#'   uses the stock fallback policy.
#'
#' @details A pair of seasonal tests is evaluated at 5 percent. Agreement on
#'   seasonal evidence admits an automatic fit. Disagreement or missing
#'   evidence requires review. Constant levels or increments, and agreement
#'   on lack of evidence, retain the input. Gaps and very short histories
#'   require review. Histories of three to under seven years have a six-month
#'   specification review interval. Histories exceeding twenty years require
#'   inspection for breaks.
#'
#'   Calendar testing uses RSA4. A custom trading-day design or an omitted
#'   calendar uses RSA3. The fitting engine selects transformation, ARIMA
#'   specification and outliers. The report retains the fitted model and
#'   records unavailable diagnostics. Review the reasons, inspect the fit
#'   and resolve domain questions before approving a production release.
#'
#'   For monthly series with quality flags, significant residual trading-day
#'   effects trigger X-13 RSA5c before TRAMO-SEATS RSA4. Other monthly quality
#'   flags start with TRAMO-SEATS RSA4. For quarterly series, X-13 RSA5c
#'   is tried when the only baseline quality flag is a residual trading-day
#'   test with a finite p-value below 0.05.
#'   RSA5c tests six weekday contrasts and can omit them during model selection.
#'   If the full-sample stock RSA5c fit still has that same single flag and
#'   a country calendar is available, a second RSA5c fit replaces the
#'   stock weekday contrasts with six national contrasts. Public holidays
#'   count as Sundays. Each contrast is centered by quarter over 2000-2023.
#'   AICc selects the national terms as a block in each fit. They must be
#'   retained on the full sample and at both earlier endpoints.
#'
#'   Each candidate must pass the full-sample checks and two earlier refits
#'   removing the most recent 12 and 6 months or 4 and 2 quarters. Growth over
#'   the final period of each shorter fit must be finite and retain its sign
#'   in the full fit. The first qualifying specification supplies the
#'   returned fit, adjusted series, diagnostics and release comparison. Short or
#'   long spans, recent baseline outliers, fitting failures and externally
#'   supplied regressors stay on their original review path.
#'
#' @return A list with `status` (adjusted, unadjusted, or review), `reasons`,
#'   original `input`, `screen` (tests and span flags), versioned `policy`,
#'   `fit`, `adjusted`, `diagnostics`, `fallback` and optional `revision`.
#'   The fallback record gives the original specification and reasons, the
#'   selected alternative (NULL if none), and the attempts. Each attempt
#'   records its full-sample reasons and its earlier growth comparisons.
#'   A national-calendar attempt also reports the country, selection rule,
#'   number of trading-day terms retained and residual trading-day p-values
#'   for the full sample and the tested endpoints. On review,
#'   `adjusted` contains candidate levels when available. It is NULL if the
#'   procedure could not produce levels. For an unadjusted result it is the
#'   input. A requested comparison that cannot be computed carries an
#'   `error` message. The policy records the effective calendar, backend,
#'   template and recommended interval between full reviews (in months).
#'
#' @references
#' ESS Guidelines on Seasonal Adjustment (2024). \doi{10.2785/705102}
#'
#' Handbook on Seasonal Adjustment (2018). \doi{10.2785/279605}
#' @examples
#' review <- perAuto(AirPassengers, calendar = "test")
#' review
#' review$screen$tests
#' if (!is.null(review$fit)) plot(review$fit)
#' @export
perAuto <- function(ts, method = "x13", backend = NULL,
                    calendar = c("unspecified", "none", "test"),
                    td = NULL, user = NULL, previous = NULL,
                    fallback = c("validated", "none", "with_reference_log"),
                    country = NULL) {
  method <- backend_method(method)
  backend <- resolve_backend(backend)
  calendar <- match.arg(calendar)
  fallback <- match.arg(fallback)
  if (!is.null(country)) {
    if (!is.character(country) || length(country) != 1L || !is.null(dim(country)) ||
        is.na(country) || !grepl("^[A-Za-z]{2}$", country)) {
      stop("country must be a single two-letter country code.", call. = FALSE)
    }
    country <- chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", unname(country))
  }
  if (!is.null(td)) {
    if (calendar == "none") stop("A trading-day design conflicts with calendar = 'none'.", call. = FALSE)
    calendar <- "custom"
  }
  template <- if (calendar == "test") "rsa4" else "rsa3"
  screen <- auto_screen(ts)
  policy <- list(version = 4L, alpha = 0.05, fallback = fallback, method = method, backend = backend,
                 calendar = calendar, country = country, template = template, review_months = screen$review_months)
  audit <- list(baseline = policy[c("method", "template", "backend")],
                baseline_reasons = character(), selected = NULL, attempts = list())
  result <- structure(list(status = screen$decision, reasons = screen$reasons, input = ts,
                           screen = screen, policy = policy, fit = NULL, adjusted = NULL,
                           diagnostics = NULL, fallback = audit, revision = NULL), class = "persephone_auto")

  issues <- character()
  if ("short_series" %in% screen$flags)
    issues <- c(issues, "Short history: inspect stability and review the specification in six months.")
  if ("long_series" %in% screen$flags)
    issues <- c(issues, "Long history: inspect subperiods for breaks and changing seasonality.")

  if (screen$decision == "unadjusted") result$adjusted <- ts
  if (screen$decision == "fit") {
    if (calendar == "unspecified")
      issues <- c(issues, "Confirm whether calendar effects are economically plausible for this indicator.")
    candidate <- auto_fit_candidate(ts, method, template, backend, calendar, td, user)
    result$fallback$baseline_reasons <- c(issues, candidate$reasons)
    # A fallback can resolve a model-quality issue. A missing calendar decision,
    # operational error, or ambiguous recent intervention still needs review.
    eligible <- fallback != "none" && method == "x13" && backend == "native" &&
      calendar == "test" && is.null(user) &&
      !length(issues) && length(candidate$reasons) > 0L && candidate$operational_ok &&
      !is.null(candidate$adjusted) &&
      identical(candidate$diagnostics$outlier_status, "available") &&
      !anyNA(candidate$diagnostics$outliers$recentout) &&
      !any(candidate$diagnostics$outliers$recentout)
    if (eligible) {
      selection <- auto_select_fallback(ts, candidate, fixed_log = fallback == "with_reference_log",
                                        country = country)
      result$fallback$attempts <- selection$attempts
      if (!is.null(selection$selected)) {
        result$fallback$selected <- selection$selected
        result$fallback$baseline_diagnostics <- candidate$diagnostics
        candidate <- selection$candidate
        spec <- selection$attempts[[selection$selected]]
        result$policy[c("method", "template", "backend")] <- spec[c("method", "template", "backend")]
        if (!is.null(spec$calendar)) result$policy$calendar <- spec$calendar
        if (!is.null(spec$transform)) result$policy$transform <- spec$transform
      } else if (length(selection$attempts)) {
        issues <- c(issues, "No fallback passed the full-sample and endpoint checks.")
      }
    }
    result[c("fit", "adjusted", "diagnostics")] <- candidate[c("fit", "adjusted", "diagnostics")]
    issues <- c(issues, candidate$reasons)
    result$status <- "adjusted"
  }
  if (!is.null(previous)) {
    result$revision <- tryCatch({
      if (is.null(result$fit) || is.null(result$adjusted))
        stop("The current series has no comparable adjustment.", call. = FALSE)
      compareReleases(previous, result$fit)
    }, error = function(e) list(error = conditionMessage(e)))
    if (!is.null(result$revision$error)) {
      issues <- c(issues, paste("Revision comparison unavailable:", result$revision$error))
    } else {
      if (!any(is.finite(result$revision$periods$growth_revision)))
        issues <- c(issues, "No periods have comparable finite growth in the two releases.")
      if (nrow(result$revision$sign_reversals))
        issues <- c(issues, "Growth changed sign across releases. Inspect the revision drivers.")
      if (any(result$revision$drivers$status$status == "unavailable"))
        issues <- c(issues, "Part of the revision could not be attributed. Inspect the replay status.")
    }
  }
  if (length(issues)) result$status <- "review"
  result$reasons <- unique(c(result$reasons, issues))
  result
}

#' @export
print.persephone_auto <- function(x, ...) {
  cat("Automatic seasonal adjustment: ", x$status, "\n", sep = "")
  if (!is.null(x$fit))
    cat("Fit: ", x$policy$method, " / ", x$policy$template, " (", x$policy$backend, ")\n", sep = "")
  if (!is.null(x$fallback$selected))
    cat("Fallback passed the full-sample and both endpoint checks.\n")
  if (length(x$reasons)) cat(paste0("  - ", x$reasons), sep = "\n")
  invisible(x)
}

# Fit baseline and alternative specifications through the same quality checks.
auto_fit_candidate <- function(x, method, template, backend, calendar,
                               td = NULL, user = NULL, fixed_log = FALSE) {
  fit <- NULL
  warnings <- character()
  assessment <- tryCatch(withCallingHandlers({
    constructor <- if (method == "x13") perX13 else perTramo
    changes <- if (fixed_log) list(transform.fun = "Log")
    obj <- constructor(x, template = template, backend = backend,
                       td = td, user = user, speclist = changes)
    obj$run()
    fit <- obj
    quality <- auto_quality(fit, x, calendar, fixed_log = fixed_log)
    if (fixed_log) {
      if (!isTRUE(quality$diagnostics$engine$log))
        quality$reasons <- c(quality$reasons, "The fitted log transformation could not be verified.")
      # Also apply the local seasonal tests used when native diagnostics are missing.
      p <- if (is.null(quality$adjusted)) NA_real_ else auto_seasonality_tests(quality$adjusted)
      if (anyNA(p) || any(p < 0.05))
        quality$reasons <- c(quality$reasons, "The local residual seasonality screen failed.")
    }
    quality$operational_ok <- TRUE
    quality
  }, warning = function(w) {
    warnings <<- c(warnings, paste("Fitting warning:", conditionMessage(w)))
    invokeRestart("muffleWarning")
  }), error = function(e) {
    stage <- if (is.null(fit)) "Fit unavailable:" else "Validation unavailable:"
    list(adjusted = NULL, diagnostics = NULL, operational_ok = FALSE,
         reasons = paste(stage, conditionMessage(e)))
  })
  assessment["fit"] <- list(fit)
  assessment$reasons <- unique(c(warnings, assessment$reasons))
  assessment$operational_ok <- assessment$operational_ok && !length(warnings)
  assessment
}
