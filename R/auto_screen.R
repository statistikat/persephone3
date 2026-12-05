# Deterministic paths have no hypothesis test or associated probability.
auto_constant_increments <- function(x) {
  x <- as.numeric(x)
  n <- length(x)
  if (n < 2L || any(!is.finite(x))) return(FALSE)
  if (all(x == x[1L])) return(TRUE)
  # Compare displacement from the first observation with a straight line.
  # Measuring roundoff relative to displacement keeps the test sensitive to
  # small seasonal movements on top of a large baseline.
  x <- auto_scale_series(x)
  # With a small slope on a large level, rounding the observations can
  # create a recurring pattern in their differences. First check whether
  # the observed levels agree exactly with the reconstructed straight line.
  if (all(x == seq(x[1L], x[n], length.out = n))) return(TRUE)
  delta <- x - x[1L]
  expected <- delta[n] * ((seq_len(n) - 1) / (n - 1))
  all(abs(delta - expected) <= 2 * .Machine$double.eps * abs(delta[n]))
}

auto_scale_series <- function(x) {
  exponent <- max(-1022, min(1023, floor(log2(max(abs(x))))))
  x / 2^exponent
}

auto_seasonality_tests <- function(x) {
  period <- stats::frequency(x)
  unavailable <- c(qs = NA_real_, friedman = NA_real_)
  if (!period %in% c(4, 12) || length(x) < 3L * period ||
      any(!is.finite(x)) || auto_constant_increments(x)) return(unavailable)

  # Power-of-two scaling preserves the ranks and correlations while keeping
  # differences and sums of squares in range for very small or large units.
  scaled <- auto_scale_series(x)
  if (period == 12) {
    tests <- rkalos::tramo_seasonality(scaled)
    probability <- function(test) if (isTRUE(test$valid)) test$p_value else NA_real_
    return(c(qs = probability(tests$qs), friedman = probability(tests$friedman)))
  }

  # The public TRAMO test wrapper accepts monthly series. Apply the same Qs
  # definition at lags 4 and 8 and rank the quarters within complete blocks
  # of first differences, working back from the last observed quarter.
  dx <- diff(as.numeric(scaled))
  n <- length(dx)
  lags <- c(period, 2 * period)
  ac <- as.numeric(stats::acf(dx, lag.max = max(lags), plot = FALSE)$acf)[lags + 1L]
  qs <- if (ac[1L] > 0) n * (n + 2) * sum(pmax(ac, 0)^2 / (n - lags)) else 0
  blocks <- matrix(utils::tail(dx, n - n %% period), ncol = period, byrow = TRUE)
  friedman <- stats::friedman.test(blocks)$p.value
  c(qs = stats::pchisq(qs, df = 2, lower.tail = FALSE),
    friedman = if (is.finite(friedman)) friedman else NA_real_)
}

auto_screen <- function(x) {
  if (!stats::is.ts(x) || !is.numeric(x) || is.complex(x) ||
      !is.null(dim(x)) || !length(x)) {
    stop("x must be a nonempty univariate numeric ts.", call. = FALSE)
  }
  period <- stats::frequency(x)
  tests <- c(qs = NA_real_, friedman = NA_real_)
  review_months <- NA_integer_
  flags <- character()
  report <- function(decision, reasons) {
    list(decision = decision, reasons = reasons, tests = tests,
         review_months = review_months, flags = flags)
  }
  if (!period %in% c(4, 12)) return(report("review", "Frequency must be monthly or quarterly."))
  start_ordinal <- stats::tsp(x)[1L] * period
  if (!is.finite(start_ordinal) || abs(start_ordinal - round(start_ordinal)) > 1e-6) {
    return(report("review", "Start date does not align with a calendar month or quarter."))
  }
  years <- length(x) / period
  if (years < 3) return(report("review", "Fewer than three years of observations."))
  review_months <- if (years < 7) 6L else 12L
  if (years < 7) flags <- "short_series"
  if (years > 20) flags <- "long_series"
  if (any(!is.finite(x))) return(report("review", "Series contains missing or infinite observations."))
  if (auto_constant_increments(x)) {
    flags <- c(flags, "constant_increments")
    return(report("unadjusted", "Constant increments leave no recurring seasonal variation."))
  }
  evidence <- tryCatch(auto_seasonality_tests(x), error = identity)
  if (inherits(evidence, "error")) {
    return(report("review", paste("Raw seasonality evidence unavailable:", conditionMessage(evidence))))
  }
  tests <- evidence
  if (anyNA(tests)) return(report("review", "At least one raw seasonality test is unavailable."))
  if (all(tests < 0.05)) return(report("fit", "Both raw seasonality tests detect seasonal variation."))
  if (all(tests >= 0.05)) return(report("unadjusted", "Neither raw seasonality test detects seasonal variation."))
  report("review", "The raw seasonality tests disagree.")
}
