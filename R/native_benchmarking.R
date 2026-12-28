# Cholette reconciliation to complete calendar years, as in the JD3
# SaBenchmarkingSpec. Preserve the controls independently of model selection.
native_benchmark_update <- function(spec, changes) {
  keys <- grep("^benchmarking[.]", names(changes), value = TRUE)
  if (!length(keys)) return(list(spec = spec, changes = changes))
  settings <- attr(spec, "benchmarking", exact = TRUE) %||%
    list(enabled = FALSE, target = "CalendarAdjusted", rho = 1, lambda = 1,
         forecast = FALSE, bias = "None")
  for (key in keys) {
    field <- sub("^benchmarking[.]", "", key)
    value <- changes[[key]]
    if (!field %in% names(settings))
      stop("Unknown benchmarking setting '", key, "'.", call. = FALSE)
    if (length(value) != 1L || !is.null(dim(value)))
      stop("Supply one value for ", key, ".", call. = FALSE)
    if (is.na(value)) next
    if (field %in% c("enabled", "forecast")) {
      if (!is.logical(value)) stop(key, " must be TRUE or FALSE.", call. = FALSE)
    } else if (field %in% c("rho", "lambda")) {
      if (!is.numeric(value) || !is.finite(value) ||
          (field == "rho" && (value <= -1 || value > 1)))
        stop("Invalid ", key, ".", call. = FALSE)
    } else {
      allowed <- if (field == "target") c("CalendarAdjusted", "Original") else
        c("None", "Additive", "Multiplicative")
      idx <- match(toupper(value), toupper(allowed))
      if (is.na(idx)) stop("Invalid ", key, ".", call. = FALSE)
      value <- allowed[idx]
    }
    settings[[field]] <- value
  }
  attr(spec, "benchmarking") <- settings
  changes[keys] <- NULL
  list(spec = spec, changes = changes)
}

# In each complete year the adjustment is w[t] * x[t], where x follows
# AR(1) with unit innovation variance. The annual sum of these adjustments
# is observed exactly. Filtering one year at a time leaves only its initial
# state to carry forward. The backward pass recovers every innovation.
native_cholette <- function(sa, target, rho, lambda, bias) {
  f <- stats::frequency(sa)
  if (f != stats::frequency(target) || stats::tsp(sa)[1] != stats::tsp(target)[1])
    stop("Benchmarking requires matching frequencies and start dates.", call. = FALSE)
  first <- 1L + (1L - stats::start(sa)[2]) %% f
  blocks <- function(x) {
    count <- max(0, (length(x) - first + 1L) %/% f)
    matrix(as.numeric(x)[first - 1L + seq_len(count * f)], nrow = count, ncol = f, byrow = TRUE)
  }
  totals <- rowSums(blocks(target))
  sums <- rowSums(blocks(sa))
  years <- min(length(totals), length(sums))
  if (!years) return(sa)
  if (any(!is.finite(sa)) || any(!is.finite(totals)))
    stop("Benchmarking requires finite adjusted values and annual totals.", call. = FALSE)
  values <- as.numeric(sa)
  if (bias == "Multiplicative") values <- values * (sum(totals) / sum(sums))
  if (bias == "Additive") values <- values + (mean(totals) - mean(sums))
  scale <- mean(abs(values))
  if (!is.finite(scale) || scale == 0) stop("Cannot normalize the benchmarking series.", call. = FALSE)
  values <- values / scale
  years <- seq_len(years)
  y <- blocks(values)[years, , drop = FALSE]
  gaps <- totals[years] / scale - rowSums(y)
  weights <- abs(values)^lambda
  if (any(!is.finite(weights))) stop("Non-finite Cholette weights.", call. = FALSE)
  w <- blocks(weights)[years, , drop = FALSE]
  # h is the sensitivity of the annual sum to the initial state, a and b
  # are sensitivities of the sum and next initial state to new innovations.
  h <- drop(w %*% rho^(0:(f - 1L)))
  a <- matrix(0, length(years), f)
  for (j in rev(seq_len(f - 1L))) a[, j] <- w[, j + 1L] + rho * a[, j + 1L]
  b <- rho^rev(0:(f - 1L))
  transition <- rho^f
  prior <- 1 / (1 - rho^2)
  state <- 0
  gains <- scores <- numeric(length(years))
  diffuse <- rho == 1
  for (i in years) {
    discrepancy <- gaps[i] - h[i] * state
    if (diffuse && i == 1L) {
      if (!h[i]) stop("Zero weights in the first benchmark year.", call. = FALSE)
      gains[i] <- 1 / h[i]
      prior <- sum((b - gains[i] * a[i, ])^2)
    } else {
      variance <- prior * h[i]^2 + sum(a[i, ]^2)
      if (variance == 0 && discrepancy != 0)
        stop("Cannot reconcile a year with zero weights.", call. = FALSE)
      if (variance > 0) {
        scores[i] <- discrepancy / variance
        gains[i] <- (prior * transition * h[i] + sum(a[i, ] * b)) / variance
      }
      prior <- prior * (transition - gains[i] * h[i])^2 + sum((b - gains[i] * a[i, ])^2)
    }
    state <- transition * state + gains[i] * discrepancy
  }
  adjoint <- 0
  innovations <- matrix(0, length(years), f)
  for (i in rev(years)) {
    score <- scores[i] - gains[i] * adjoint
    innovations[i, ] <- a[i, ] * score + b * adjoint
    adjoint <- h[i] * score + transition * adjoint
  }
  # A random walk has a diffuse initial state. Its first exact annual
  # constraint pins down the level once the innovations have been smoothed.
  initial <- if (diffuse) (gaps[1] - sum(a[1, ] * innovations[1, ])) / h[1] else
    adjoint / (1 - rho^2)
  noise <- as.numeric(t(innovations))
  path <- numeric(length(values))
  path[seq_len(first)] <- initial * rho^rev(seq_len(first) - 1L)
  last <- first + length(noise) - 1L
  for (i in seq.int(first + 1L, length(path)))
    path[i] <- rho * path[i - 1L] + if (i <= last) noise[i - first] else 0
  # OrdinarySmoother rounds the backward state before multiplying by
  # its variance. This matters for incomplete first years near a unit root.
  if (!diffuse) {
    zero <- abs(path[seq_len(first)] * (1 - rho^2)) < 1e-9
    path[which(zero)] <- 0
  }
  stats::ts((values + weights * path) * scale, start = stats::start(sa), frequency = f)
}

native_benchmark_outputs <- function(x, spec, context = NULL) {
  outputs <- list(benchmarking.original = NULL, benchmarking.target = NULL,
                  benchmarking.result = NULL, benchmarking.sa = NULL,
                  benchmarking.benchmarked = NULL)
  settings <- attr(spec, "benchmarking", exact = TRUE)
  if (!isTRUE(settings$enabled)) return(outputs)
  components <- x$result$components
  points <- x$result$forecasts$points
  append_ts <- function(before, after) {
    stats::ts(c(as.numeric(before), as.numeric(after)), start = stats::start(before),
              frequency = stats::frequency(before))
  }
  original <- append_ts(components$sa, points$sa)
  unadjust <- function(y, calendar) {
    if (settings$target == "Original" || !length(calendar)) return(y)
    if (isTRUE(x$output$model$log)) y / calendar else y - calendar
  }
  y <- components$y
  if (anyNA(y) && x$method == "tramoseats") {
    table <- x$output$merged
    row <- which(table$component == "Series" & table$information == "Value")
    if (length(row)) y <- table$values[[row]]
  }
  target <- unadjust(y, components$cal)
  if (settings$forecast) {
    f <- stats::frequency(y)
    # The target uses a year of preprocessing forecasts even if the
    # decomposition attaches fewer. Keep the requested SA span intact.
    if (length(points$y) < f) {
      extended <- spec
      extended$forecast <- -1L
      raw <- backend_fit(x$ts, extended, context = context, method = x$method, backend = "native")
      x$result <- normalize_backend_result(raw, x$method, "native", extended, x$ts)
      x$output <- raw
      points <- x$result$forecasts$points
    }
    future <- if (x$method == "tramoseats") native_preprocessing_forecast(x) else points$y
    calendar <- x$output$calendar_effect_forecast %||% points$cal
    if (length(future)) {
      i <- seq_len(min(length(future), f))
      target <- append_ts(target, unadjust(future[i], if (length(calendar)) calendar[i]))
    }
  }
  outputs$benchmarking.original <- original
  outputs$benchmarking.target <- target
  outputs$benchmarking.result <- native_cholette(original, target, settings$rho,
                                                  settings$lambda, settings$bias)
  outputs
}
