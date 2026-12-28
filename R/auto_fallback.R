# End each pseudo-vintage one year or half a year before the observed end. Refit the
# same specification at each cutoff, then compare the latest common growth.
auto_fallback_endpoints <- function(x, adjusted, evaluate, offsets = NULL, country_td = FALSE) {
  frequency <- stats::frequency(x)
  if (is.null(offsets)) offsets <- c(frequency, frequency %/% 2L)
  periods <- tail(release_periods(x), 1L) - offsets
  years <- periods %/% frequency
  positions <- periods %% frequency + 1L
  ends <- sprintf(if (frequency == 4L) "%04d-Q%d" else "%04d-%02d", years, positions)
  n <- length(periods)
  checks <- data.frame(end = ends, status = rep("review", n), reasons = character(n),
                       growth_then = rep(NA_real_, n),
                       growth_final = release_growth(adjusted, periods, 1L),
                       revision_pp = rep(NA_real_, n), same_sign = rep(NA, n),
                       accepted = logical(n), stringsAsFactors = FALSE)
  if (country_td) {
    checks$td_retained <- rep(NA_integer_, n)
    checks$residual_td_p <- rep(NA_real_, n)
  }
  for (i in seq_along(periods)) {
    period <- periods[i]
    input <- stats::window(x, end = c(years[i], positions[i]))
    screen <- auto_screen(input)
    if (screen$decision != "fit" || length(screen$flags)) {
      checks$reasons[i] <- paste(c(screen$reasons, screen$flags), collapse = " | ")
      next
    }

    fit <- evaluate(input)
    if (country_td) {
      checks$td_retained[i] <- fit$td_retained
      checks$residual_td_p[i] <- fit$diagnostics$engine$td_sa_all$pvalue %||% NA_real_
    }
    issues <- fit$reasons
    if (!length(issues) && !is.null(fit$adjusted)) checks$status[i] <- "adjusted"
    checks$growth_then[i] <- release_growth(fit$adjusted, period, 1L)
    before <- checks$growth_then[i]
    after <- checks$growth_final[i]
    if (is.finite(before) && is.finite(after)) {
      checks$revision_pp[i] <- after - before
      checks$same_sign[i] <- sign(after) == sign(before)
      if (!checks$same_sign[i]) issues <- c(issues, "Endpoint growth changed sign.")
    } else {
      issues <- c(issues, "Comparable endpoint growth is unavailable.")
    }
    checks$reasons[i] <- paste(issues, collapse = " | ")
    checks$accepted[i] <- checks$status[i] == "adjusted" && isTRUE(checks$same_sign[i])
  }
  checks
}

# The caller screens eligibility and protects outstanding baseline review
# decisions. Try the bounded, prespecified alternatives in audit order.
auto_select_fallback <- function(x, baseline, fixed_log = FALSE, country = NULL) {
  candidates <- list()
  monthly <- stats::frequency(x) == 12L
  td_p <- baseline$diagnostics$engine$td_sa_all$pvalue
  if ((monthly || identical(baseline$reasons, auto_residual_td_reason)) &&
      isTRUE(is.finite(td_p) && td_p < 0.05)) {
    candidates$x13_rsa5c <- list(method = "x13", template = "rsa5c", backend = "native")
    if (!monthly && !is.null(country))
      candidates$x13_rsa5c_country <- c(candidates$x13_rsa5c,
        list(calendar = "custom", country = country, td_selection = "AICc"))
  }
  if (monthly) {
    candidates$tramoseats_rsa4 <- list(method = "tramoseats", template = "rsa4", backend = "native")
    if (fixed_log && all(x > 0) && any(baseline$adjusted < 0))
      candidates$x13_rsa4_log <- list(method = "x13", template = "rsa4", backend = "native",
                                      transform = "Log")
  }

  attempts <- list()
  for (key in names(candidates)) {
    spec <- candidates[[key]]
    national <- identical(key, "x13_rsa5c_country")
    td <- NULL
    if (national) {
      stock <- attempts$x13_rsa5c
      if (!identical(stock$reasons, auto_residual_td_reason) ||
          !is.finite(stock$residual_td_p) || stock$residual_td_p >= 0.05) next
      design <- auto_country_td(x, country)
      if (is.null(design)) next
      td <- td_context(x, td = design, method = "x13", test = c("Add", "Joint_F"))
    }
    evaluate <- function(input) {
      fit <- auto_fit_candidate(input, method = spec$method, template = spec$template,
                                backend = spec$backend, calendar = spec$calendar %||% "test",
                                td = td, fixed_log = identical(spec$transform, "Log"))
      if (national) {
        table <- fit$fit$output$external_regression$table
        retained <- which(table$type == "TD")
        fit$td_retained <- if (is.null(fit$fit)) NA_integer_ else length(retained)
        if (!length(fit$reasons) && (!identical(table$name[retained], colnames(design)) ||
                                     !all(is.finite(table$value[retained]))))
          fit$reasons <- "The six national trading-day coefficients could not be verified."
      }
      fit
    }
    full <- evaluate(x)
    offsets <- if (!length(full$reasons) && !is.null(full$adjusted)) NULL else integer()
    endpoints <- auto_fallback_endpoints(x, full$adjusted, evaluate, offsets, country_td = national)
    accepted <- nrow(endpoints) == 2L && all(endpoints$accepted)
    if (national) {
      spec$td_retained <- full$td_retained
      spec$aicc_gain <- full$fit$output$external_td_selection$aicc_gain
    }
    # Keep measured evidence from the attempted model even if the caller
    # receives the original fit. Never substitute the baseline's inventory.
    spec$full_status <- if (is.null(full$adjusted)) "unavailable" else if (length(full$reasons)) "failed" else "passed"
    if (identical(full$diagnostics$outlier_status, "available"))
      spec$outliers <- as.data.frame(full$diagnostics$outliers)[c("type", "date", "recentout")]
    attempts[[key]] <- c(spec, list(reasons = full$reasons, endpoints = endpoints, accepted = accepted,
                                    residual_td_p = full$diagnostics$engine$td_sa_all$pvalue %||% NA_real_))
    if (accepted) return(list(selected = key, candidate = full, attempts = attempts))
  }
  list(selected = NULL, candidate = NULL, attempts = attempts)
}
