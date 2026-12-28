# The strict JD+ combined diagnostic grades identifiable seasonality as
# Severe, probably absent as Uncertain and absent as Good. It uses the same
# stable, moving and rank tests as Kalos' combined SI test, but with different
# series, dates and windows. A missing test is never evidence of a good fit.
combined_seasonality_grade <- function(x, period, first, center) {
  n <- length(x)
  if (n < 3L * period || any(!is.finite(x))) return("Undefined")
  if (all(x == x[1L])) return("Uncertain")

  tests <- combined_seasonality_tests(x, period, first, center)
  stable <- tests$stable
  moving <- tests$moving
  if (is.na(stable)) return("Uncertain")
  if (tests$stable_p >= 0.001) return("Good")
  t1 <- min(7 / stable, 9)
  t2 <- min(3 * moving / stable, 9)
  if (isTRUE(t1 + t2 >= 2) &&
      isTRUE(tests$moving_p < 0.05))
    return("Good")
  if (t1 >= 1 || isTRUE(t2 >= 1)) return("Uncertain")

  # The JD+ Kruskal-Wallis statistic uses mean ranks without the usual
  # correction factor for ties.
  h <- seasonal_rank_statistic(x, period)
  if (stats::pchisq(h, period - 1, lower.tail = FALSE) >= 0.001) "Uncertain" else "Severe"
}

seasonal_rank_statistic <- function(x, period) {
  n <- length(x)
  group <- rep_len(seq_len(period), n)
  sums <- rowsum(rank(x), group)[, 1L]
  12 * sum(sums^2 / tabulate(group)) / (n * (n + 1)) - 3 * (n + 1)
}

combined_seasonality_tests <- function(x, period, first, center) {
  n <- length(x)
  # One-way ANOVA across seasons, including incomplete years.
  group <- rep_len(seq_len(period), n)
  counts <- tabulate(group)
  averages <- rowsum(x, group)[, 1L] / counts
  between <- sum(counts * (averages - mean(x))^2)
  within <- max(0, sum((x - mean(x))^2) - between)
  stable <- (between / (period - 1)) / (within / (n - period))
  stable_p <- stats::pf(stable, period - 1, n - period, lower.tail = FALSE)

  # Moving seasonality compares annual means of absolute deviations, after
  # accounting for season. Only complete calendar years enter this test.
  skip <- (1L - first) %% period
  years <- (n - skip) %/% period
  a <- matrix(abs(x[skip + seq_len(years * period)] - center), nrow = period)
  grand <- mean(a)
  annual <- period * sum((colMeans(a) - grand)^2)
  seasonal <- years * sum((rowMeans(a) - grand)^2)
  error <- max(0, sum((a - grand)^2) - seasonal - annual)
  moving <- annual * (period - 1) / error
  moving_p <- stats::pf(moving, years - 1, (years - 1) * (period - 1), lower.tail = FALSE)
  list(stable = stable, moving = moving, stable_p = stable_p, moving_p = moving_p)
}

# Inputs are the observed SA and irregular levels, before taking logs.
# Compare one-quarter changes in SA and the irregular itself. Each series
# gets its own full and trailing three-year test, with dates shifted to
# account for differencing and truncation.
native_combined_grades <- function(sa, irregular, period, first, multiplicative = FALSE) {
  grades <- c(sa = "Undefined", sa_recent = "Undefined",
              irregular = "Undefined", irregular_recent = "Undefined")
  if (!period %in% c(4, 12) || !first %in% seq_len(period)) return(grades)
  pair <- function(x, start, center) {
    offset <- max(0, length(x) - 3L * period)
    whole <- combined_seasonality_grade(x, period, start, center)
    if (!offset) return(c(whole, whole))
    recent <- combined_seasonality_grade(x[seq.int(offset + 1, length(x))],
                                         period, start + offset, center)
    c(whole, recent)
  }
  lag <- period / 4
  if (length(sa) >= 3L * period + lag)
    grades[1:2] <- pair(diff(as.numeric(sa), lag = lag), first + lag, 0)
  if (length(irregular) >= 3L * period)
    grades[3:4] <- pair(as.numeric(irregular), first, if (multiplicative) 1 else 0)
  grades
}
