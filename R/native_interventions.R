# Keep dated rules in the native context so that estimation, forecast extension
# and refits expand exactly the same columns. The fitted order used by JD3 is
# ordinary user variables, then interventions, then ramps.
native_event_fields <- c("addramp.start", "addramp.end", "addramp.name", "addramp.coef",
                         "remramp.start", "remramp.end", "remramp.name", "interventions")

native_event_date <- function(x) {
  if (inherits(x, "Date")) x <- format(x, "%Y-%m-%d")
  if (!is.character(x) || !length(x) || anyNA(x) ||
      !all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) ||
      anyNA(as.Date(x, format = "%Y-%m-%d")))
    stop("Supply dates as Date values or YYYY-MM-DD strings.", call. = FALSE)
  x
}

native_event_number <- function(value, label) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value))
    stop("Supply a finite number for ", label, ".", call. = FALSE)
  as.numeric(value)
}

native_event_name <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name))
    stop("Each ramp and intervention requires a name.", call. = FALSE)
  name
}

native_iv_rule <- function(x) {
  if (!is.list(x) || anyDuplicated(names(x)) ||
      !all(names(x) %in% c("name", "sequences", "delta", "seasonaldelta", "coef", "regeffect")) ||
      !is.list(x$sequences) || !length(x$sequences))
    stop("Supply a named intervention with at least one sequence.", call. = FALSE)
  sequences <- lapply(x$sequences, function(span) {
    if (!is.list(span) || length(span) != 2L || !setequal(names(span), c("start", "end")))
      stop("Each intervention sequence requires start and end dates.", call. = FALSE)
    first <- native_event_date(span$start)
    last <- native_event_date(span$end)
    if (length(first) != 1L || length(last) != 1L || first > last)
      stop("Each intervention sequence requires a start on or before its end.", call. = FALSE)
    list(start = first, end = last)
  })
  effect <- x$regeffect %||% "Undefined"
  if (!is.character(effect) || length(effect) != 1L ||
      !effect %in% c("Undefined", "Series", "Trend", "Seasonal", "SeasonallyAdjusted",
                     "Irregular", "CalendarEffect"))
    stop("Unknown intervention regression effect.", call. = FALSE)
  list(type = "IV", name = native_event_name(x$name), sequences = sequences,
       delta = native_event_number(x$delta %||% 0, "delta"),
       seasonaldelta = native_event_number(x$seasonaldelta %||% 0, "seasonaldelta"),
       coef = native_event_number(x$coef %||% 0, "coef"), regeffect = effect)
}

native_event_update <- function(events, changes) {
  ramp <- vapply(events, function(rule) rule$type == "RAMP", logical(1))
  ramps <- events[ramp]
  ivs <- events[!ramp]
  if ("interventions" %in% names(changes)) {
    if (!is.null(changes$interventions) && !is.list(changes$interventions))
      stop("Supply interventions as a list of intervention definitions.", call. = FALSE)
    ivs <- lapply(changes$interventions, native_iv_rule)
  }
  if (any(startsWith(names(changes), "addramp."))) {
    first <- native_event_date(changes$addramp.start)
    last <- native_event_date(changes$addramp.end)
    label <- changes$addramp.name %||% sprintf("rp.%s - %s", first, last)
    beta <- changes$addramp.coef %||% 0
    sizes <- lengths(list(first, last, label, beta))
    if (any(!sizes %in% c(1L, max(sizes))))
      stop("Supply one start, end, name and coefficient per ramp.", call. = FALSE)
    added <- Map(function(start, end, name, coef) {
      if (start > end) stop("A ramp must start on or before its end.", call. = FALSE)
      list(type = "RAMP", start = start, end = end, name = native_event_name(name),
           coef = native_event_number(coef, "addramp.coef"), regeffect = "Undefined")
    }, first, last, label, beta)
    ramps <- c(ramps, added)
    keys <- vapply(ramps, function(r) paste(r$start, r$end), "")
    duplicate <- duplicated(keys, fromLast = TRUE)
    if (any(duplicate)) warning("Duplicated ramps removed", call. = FALSE)
    ramps <- ramps[!duplicate]
  }
  remove <- changes[startsWith(names(changes), "remramp.")]
  if (length(remove)) {
    names(remove) <- sub("^remramp[.]", "", names(remove))
    for (field in intersect(names(remove), c("start", "end")))
      remove[[field]] <- native_event_date(remove[[field]])
    if ("name" %in% names(remove)) remove$name <- vapply(remove$name, native_event_name, "")
    if (any(!lengths(remove) %in% c(1L, max(lengths(remove)))))
      stop("Supply matching lengths for remramp arguments.", call. = FALSE)
    matches <- function(r) {
      hits <- lapply(names(remove), function(field) r[[field]] == remove[[field]])
      any(Reduce(`&`, hits))
    }
    ramps <- ramps[!vapply(ramps, matches, logical(1))]
  }
  rules <- c(ivs, ramps)
  if (length(rules)) stats::setNames(rules, vapply(rules, `[[`, "", "name"))
}

native_event_column <- function(rule, domain) {
  f <- stats::frequency(domain)
  period <- function(date) {
    as.numeric(substr(date, 1, 4)) * f + (as.numeric(substr(date, 6, 7)) - 1) %/% (12 / f)
  }
  t <- round(stats::time(domain) * f)
  if (rule$type == "RAMP") {
    first <- period(rule$start)
    last <- period(rule$end)
    values <- if (last == first) numeric(length(t)) else
      pmax(-1, pmin(0, (as.numeric(t) - first) / (last - first) - 1))
  } else {
    starts <- vapply(rule$sequences, function(span) period(span$start), numeric(1))
    ends <- vapply(rule$sequences, function(span) period(span$end), numeric(1))
    # A pulse before the sample can still affect its first observations.
    origin <- min(starts, t[1])
    pulses <- numeric(max(t) - origin + 1L)
    for (j in seq_along(starts)) {
      if (starts[j] > max(t)) next
      index <- seq.int(starts[j], min(ends[j], max(t))) - origin + 1L
      pulses[index] <- pulses[index] + 1
    }
    if (rule$delta != 0 || rule$seasonaldelta != 0) {
      # Invert (1 - delta B)(1 - seasonalDelta B^f), then convolve in
      # chronological pulse order to match IVFactory.
      ar <- numeric(f + 1L)
      ar[c(1L, f, f + 1L)] <- c(rule$delta, rule$seasonaldelta, -rule$delta * rule$seasonaldelta)
      impulse <- as.numeric(stats::filter(c(1, numeric(length(pulses) - 1L)), ar, method = "recursive"))
      values <- numeric(length(pulses))
      for (j in which(pulses != 0)) {
        index <- seq.int(j, length(pulses))
        values[index] <- values[index] + pulses[j] * impulse[seq_along(index)]
      }
    } else values <- pulses
    values <- values[as.numeric(t) - origin + 1L]
  }
  stats::ts(values, start = stats::start(domain), frequency = f)
}

native_event_labels <- function(fit, events) {
  if (length(events) && !is.null(fit$external_regression$table)) {
    table <- fit$external_regression$table
    labels <- vapply(events, `[[`, "", "type")
    idx <- match(table$name, names(labels))
    rows <- which(!is.na(idx))
    table$type[rows] <- labels[idx[rows]]
    fit$external_regression$table <- fit$model$external_regression <- table
  }
  fit
}
