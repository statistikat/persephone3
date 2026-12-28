# The JD+ test descriptor includes the distribution name as well as the
# statistic and tail probability, including the decimal form of its scale.
native_output_normal <- function(value, mean = 0, sd = 1) {
  decimal <- function(x) {
    if (x == trunc(x)) return(sprintf("%.1f", x))
    for (n in 1:17) {
      text <- sprintf("%.*g", n, x)
      if (as.numeric(text) == x) break
    }
    text
  }
  dist <- paste0("Normal with Mean = ", decimal(mean), " and Stdev = ", decimal(sd))
  structure(list(value = value, pvalue = 2 * stats::pnorm(-abs((value - mean) / sd))),
            distribution = dist, class = c("JD3_TEST", "JD3"))
}

native_output_residual_tests <- function(r, f, df) {
  r <- as.numeric(r)
  n <- length(r)
  lags <- if (f == 4L) 16L else 24L
  if (n <= max(lags, 2 * f) || !length(df) || any(!is.finite(r))) return(list())
  z <- r - mean(r)
  variance <- mean(z^2)
  if (variance == 0) return(list())
  t <- sum(r) / sqrt(sum(r^2))
  mean_test <- structure(list(value = t, pvalue = 2 * stats::pt(-abs(t), n)),
                         distribution = sprintf("T with %.1f degrees of freedom", n),
                         class = c("JD3_TEST", "JD3"))
  values <- list(residuals.mean = mean_test,
    residuals.skewness = native_output_normal(mean(z^3) / variance^1.5, 0, sqrt(6 / n)),
    residuals.kurtosis = native_output_normal(mean(z^4) / variance^2, 3, sqrt(24 / n)))
  # The residual series is not centered. Its squares are centered.
  correlations <- function(x) vapply(seq_len(lags), function(k)
    sum(x[-seq_len(k)] * x[seq_len(n - k)]) / sum(x^2), numeric(1))
  rho <- correlations(r)
  squared <- correlations(r^2 - mean(r^2))
  which_lags <- f * 1:2
  seasonal <- pmax(rho[which_lags], 0)
  values$residuals.bp <- native_output_test(n * sum(rho^2), df)
  values$residuals.seasbp <- native_output_test(n * sum(seasonal^2), 2)
  lb <- if (seasonal[1] == 0) 0 else n * (n + 2) * sum(seasonal^2 / (n - which_lags))
  values$residuals.seaslb <- native_output_test(lb, 2)
  if (all(is.finite(squared))) {
    values$residuals.bp2 <- native_output_test(n * sum(squared^2), df)
    values$residuals.lb2 <- native_output_test(n * (n + 2) * sum(squared^2 / (n - seq_len(lags))), df)
  }

  # The run-length tests compare the observed histogram to the expected
  # counts for consecutive deviations from the mean and for monotone runs.
  length_test <- function(runs, expected) {
    observed <- tabulate(runs, nbins = length(expected))
    score <- expected
    used <- observed > 0 & expected > 0
    score[used] <- (observed[used] - expected[used])^2 / expected[used]
    score[observed > 0 & expected == 0] <- 999999
    native_output_test(sum(score), length(score))
  }
  above <- z >= 0
  runs <- rle(above)$lengths
  p <- mean(above)
  q <- 1 - p
  cross <- 2 * sum(above) * sum(!above)
  variance <- cross * (cross - n) / (n^2 * (n - 1))
  values$residuals.nruns <- native_output_normal(
    (length(runs) - 1 - cross / n) / sqrt(max(variance, 1e-9)))
  k <- seq_len(n)
  expected <- n / (p / q + q / p) * (q * p^k + p * q^k)
  values$residuals.lruns <- length_test(runs, expected)
  runs <- rle(diff(r) >= 0)$lengths
  values$residuals.nudruns <- native_output_normal(
    (length(runs) - (2 * n - 1) / 3) / sqrt((16 * n - 29) / 90))
  k <- seq_len(n - 1L)
  expected <- 2 * (n * (k^2 + 3 * k + 1) - (k^3 + 3 * k^2 - k - 4)) / factorial(k + 3)
  expected[n - 1L] <- 2 / factorial(n)
  values$residuals.ludruns <- length_test(runs, expected)
  values
}

native_output_rank_tests <- function(y, f) {
  # Friedman keeps only complete trailing periods, while Kruskal-Wallis
  # uses the entire sample and the uncorrected mean ranks in tied groups.
  n <- length(y)
  blocks <- n %/% f
  ranks <- apply(matrix(tail(y, blocks * f), nrow = f), 2L, rank)
  centered <- ranks - (f + 1) / 2
  friedman <- blocks^2 * (f - 1) * sum(rowMeans(centered)^2) / sum(centered^2)
  kw <- seasonal_rank_statistic(y, f)
  list(friedman = native_output_test(friedman, f - 1L), kw = native_output_test(kw, f - 1L))
}

native_output_combined <- function(y, f, first, center, recent = TRUE) {
  if (!length(y) || any(!is.finite(y))) return(list())
  verdict <- function(x, first) switch(combined_seasonality_grade(x, f, first, center),
     Good = "None", Uncertain = "ProbablyNone", Severe = "Present", NULL)
  summary <- verdict(y, first)
  if (!length(summary)) return(list())
  values <- list(combined = summary)
  if (recent) values$combined3 <- verdict(tail(y, 3L * f), first + length(y) - 3L * f)
  stats <- combined_seasonality_tests(y, f, first, center)
  values$stable <- stats$stable_p
  values$evolutive <- stats$moving_p
  values
}
