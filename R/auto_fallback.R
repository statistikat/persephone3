# End each pseudo-vintage one year or half a year before the observed end. Refit the
# same specification at each cutoff, then compare the latest common growth.
auto_fallback_endpoints <- function(x, adjusted, evaluate, offsets = NULL) {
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
  for (i in seq_along(periods)) {
    period <- periods[i]
    input <- stats::window(x, end = c(years[i], positions[i]))
    screen <- auto_screen(input)
    if (screen$decision != "fit" || length(screen$flags)) {
      checks$reasons[i] <- paste(c(screen$reasons, screen$flags), collapse = " | ")
      next
    }

    fit <- evaluate(input)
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
auto_select_fallback <- function(x, baseline, reference_log = FALSE) {
  candidates <- list()
  monthly <- stats::frequency(x) == 12L
  td_p <- baseline$diagnostics$engine$td_sa_all$pvalue
  if ((monthly || identical(baseline$reasons, auto_residual_td_reason)) &&
      isTRUE(is.finite(td_p) && td_p < 0.05)) {
    candidates$x13_rsa5c <- list(method = "x13", template = "rsa5c", backend = "native")
  }
  if (monthly) {
    candidates$tramoseats_rsa4 <- list(method = "tramoseats", template = "rsa4", backend = "native")
    if (reference_log && all(x > 0) && any(baseline$adjusted < 0))
      candidates$x13_rsa4_log <- list(method = "x13", template = "rsa4", backend = "rjd3")
  }

  attempts <- list()
  for (key in names(candidates)) {
    spec <- candidates[[key]]
    evaluate <- function(input) {
      auto_fit_candidate(input, method = spec$method, template = spec$template,
                         backend = spec$backend, calendar = "test", fixed_log = key == "x13_rsa4_log")
    }
    full <- evaluate(x)
    offsets <- if (!length(full$reasons) && !is.null(full$adjusted)) NULL else integer()
    endpoints <- auto_fallback_endpoints(x, full$adjusted, evaluate, offsets)
    accepted <- nrow(endpoints) == 2L && all(endpoints$accepted)
    attempts[[key]] <- c(spec, list(reasons = full$reasons, endpoints = endpoints, accepted = accepted))
    if (accepted) return(list(selected = key, candidate = full, attempts = attempts))
  }
  list(selected = NULL, candidate = NULL, attempts = attempts)
}
