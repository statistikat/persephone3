# The native and reference constructors accept the same dated regression inputs.
# Keep the entire supplied span in the context for forecast restoration.
prepare_external_regressors <- function(ts, method, backend, td, user, context, changes) {
  td_obj <- resolve_td_input(ts, td, method)
  users <- if (!is.null(user)) user_context(ts, user)
  test <- changes[["td.test"]] %||% td_obj$speclist$td.test
  if (!is.null(test)) check_td_test(test, method)
  if (backend == "rjd3") {
    check_user_td_combination(method, td, user)
    context <- context_add(context, td_obj$context$variables)
    context <- context_add(context, users$variables)
    return(list(context = context, changes = utils::modifyList(td_obj$speclist %||% list(), changes),
                vars = users$vars))
  }
  event_fields <- intersect(names(changes), native_event_fields)
  context_fields <- intersect(names(changes), c(paste0("usrdefvar.", c("group", "name", "label",
    "coef", "lag", "regeffect")), "td.uservariable", "td.calendar.name"))
  if (!length(event_fields) && !length(context_fields) && is.null(td) && is.null(user) &&
      !inherits(context, "persephone_native_regressors"))
    return(list(context = context, changes = changes))
  if (is.null(context))
    context <- structure(list(td = list(), user = list()), class = "persephone_native_regressors")
  if (!inherits(context, "persephone_native_regressors") &&
      is.list(context) && all(c("calendars", "variables") %in% names(context))) {
    context <- structure(c(context, list(td = list(), user = list())), class = "persephone_native_regressors")
  }
  if (!inherits(context, "persephone_native_regressors"))
    stop("Supply native regression variables through td or user.", call. = FALSE)
  if (length(context_fields)) {
    if (!is.null(td_obj) && any(startsWith(context_fields, "td.")))
      stop("Supply trading days only once.", call. = FALSE)
    if ("td.calendar.name" %in% context_fields) {
      if ("td.uservariable" %in% context_fields)
        stop("Supply a calendar or trading-day variables.", call. = FALSE)
      calendar <- native_jd_calendar(changes$td.calendar.name, context$calendars)
      groups <- switch(changes$td.option %||% "TradingDays",
        TradingDays = c(1:6, 0), WorkingDays = c(1, 1, 1, 1, 1, 0, 0),
        TD2c = c(1, 1, 1, 1, 1, 1, 0), TD3 = c(1, 1, 1, 1, 1, 2, 0),
        TD3c = c(1, 1, 1, 1, 2, 2, 0), TD4 = c(1, 1, 1, 1, 2, 3, 0),
        stop("Choose a calendar trading-day grouping.", call. = FALSE))
      td_obj <- td_context(ts, calendar = calendar, groups = groups, method = method, test = test %||% "None")
      changes[["td.option"]] <- NULL
    }
    if ("td.uservariable" %in% context_fields) {
      ids <- changes$td.uservariable
      if (!is.character(ids) || !length(ids) || anyNA(ids) || anyDuplicated(ids))
        stop("Supply unique trading-day variable names.", call. = FALSE)
      context$calendar_design <- NULL
      context$td <- stats::setNames(lapply(ids, function(id) native_context_variable(context, id)),
                                    sub("^[^.]+[.]", "", ids))
    }
    if (any(startsWith(context_fields, "usrdefvar.")))
      context <- native_context_add_user(context, changes)
    changes[context_fields] <- NULL
  }
  if (!is.null(td_obj)) {
    context$calendar_design <- attr(td_obj, "calendar_design", exact = TRUE)
    td_matrix <- td_obj$td
    check_regressor_span(ts, td_matrix, "'td'", "extend the trading-day regressors")
    context$td <- setNames(lapply(seq_len(NCOL(td_matrix)), function(i) td_matrix[, i]),
                           colnames(td_matrix))
  }
  if (!is.null(users)) {
    for (v in users$vars) context$user[[v$label]] <- users$variables[[v$name]][, 1L]
  }
  if (length(event_fields)) {
    context$events <- native_event_update(context$events, changes[event_fields])
    changes[event_fields] <- NULL
  }
  if (anyDuplicated(c(names(context$td), names(context$user), names(context$events))))
    stop("Trading-day and user regressor names must be distinct, including ramps and interventions.", call. = FALSE)
  if (length(context$td)) {
    if (!is.null(test)) context$test <- test
    if (!is.null(changes$td.option) && !identical(changes$td.option, "UserDefined"))
      stop("External trading days require td.option = 'UserDefined'.", call. = FALSE)
    changes[["td.test"]] <- changes[["td.option"]] <- NULL
  }
  for (key in intersect(c("user.coef", "user.regeffect"), names(changes))) {
    value <- changes[[key]]
    if (!length(context$user) || !length(value) %in% c(1L, length(context$user)))
      stop("Supply one ", key, " per user variable.", call. = FALSE)
    if (key == "user.coef" && (!is.numeric(value) || any(!is.finite(value))))
      stop("Supply finite user coefficients, using zero for estimation.", call. = FALSE)
    if (key == "user.regeffect" && !all(value %in% c("Undefined", "Series", "Trend", "Seasonal",
                                                    "SeasonallyAdjusted", "Irregular", "CalendarEffect")))
      stop("Unknown user regression effect.", call. = FALSE)
    field <- if (key == "user.coef") "user_coefficients" else "user_effects"
    context$control[[field]] <- rep_len(value, length(context$user))
    changes[[key]] <- NULL
  }
  if (length(context$td) || length(context$user))
    rkalos::prepare_inputs(ts, regressors = c(context$td, context$user))
  else if (!length(context$events)) context <- NULL
  list(context = context, changes = changes)
}

# Expand the same dated regression design for an original fit and its refits.
native_external_arguments <- function(ts, spec, context, method) {
  if (!is.null(context$calendar_design) || length(context$events)) {
    f <- frequency(ts)
    nperiods <- function(n) if (n < 0L) -n * f else n
    domain <- window(ts, start = tsp(ts)[1] - nperiods(spec$backcast) / f,
                     end = tsp(ts)[2] + nperiods(spec$forecast) / f, extend = TRUE)
  }
  if (!is.null(context$calendar_design)) {
    expanded <- do.call(td_context, c(list(ts = domain, method = method), context$calendar_design))$td
    context$td <- setNames(lapply(seq_len(NCOL(expanded)), function(i) expanded[, i]), colnames(expanded))
  }
  # Old saved contexts can carry the ARIMA and transformation choices.
  control <- utils::modifyList(context$control %||% list(), native_fit_control(spec, ts) %||% list())
  if (length(context$user) && is.null(control$user_effects))
    control$user_effects <- rep("Undefined", length(context$user))
  if (length(context$events)) {
    control$user_coefficients <- c(control$user_coefficients %||% numeric(length(context$user)),
      unname(vapply(context$events, `[[`, numeric(1), "coef")))
    control$user_effects <- c(control$user_effects, unname(vapply(context$events, `[[`, "", "regeffect")))
    context$user <- c(context$user, lapply(context$events, native_event_column, domain = domain))
  }
  if (inherits(spec, "persephone_native_estimated_spec")) {
    control$backcast <- spec$backcast
    control$forecast <- spec$forecast
  }
  list(td = context$td, user = context$user, td_test = context$test %||% "None", control = control)
}

native_external_fit <- function(ts, spec, context, userdefined, method) {
  if (identical(spec$template, "restricted"))
    stop("Use an estimated template to estimate external regression coefficients.", call. = FALSE)
  external <- native_external_arguments(ts, spec, context, method)
  if (method == "tramoseats") {
    validate_native_tramo_spec(spec, ts)
    fit <- do.call(rkalos::native_tramoseats_fit, c(list(series = ts, template = spec$template,
      forecast = spec$forecast, backcast = spec$backcast), external))
    return(native_event_labels(fit, context$events))
  }
  backend_validate_native_spec(spec, "x13", ts, sampled = TRUE)
  if (inherits(spec, "persephone_native_estimated_spec")) {
    fit <- do.call(rkalos::native_x13_estimated_fit, c(list(series = ts, template = spec$template), external))
    return(native_event_labels(fit, context$events))
  }
  request <- backend_native_auto_request(spec, ts)
  request$args$control <- NULL
  fit <- do.call(rkalos::native_x13_fit_automatic, c(request$args, external))
  attr(fit, "persephone_request_fingerprint") <- native_text_fingerprint(paste(request$fingerprint, "external"))
  native_event_labels(fit, context$events)
}

native_context_variable <- function(ctx, id) {
  group <- sub("[.].*$", "", id)
  name <- substring(id, nchar(group) + 2L)
  part <- ctx$variables[[group]]
  if (is.list(part)) part <- part[[name]]
  else if (!is.null(colnames(part)) && name %in% colnames(part)) part <- part[, name]
  if (!stats::is.ts(part) || NCOL(part) != 1L)
    stop("Missing saved regressor '", id, "' in the modelling context.", call. = FALSE)
  if (!is.null(dim(part))) part <- part[, 1L]
  part
}

native_context_add_user <- function(context, changes) {
  group <- changes$usrdefvar.group %||% "r"
  name <- changes$usrdefvar.name
  id <- paste0(group, ".", name)
  label <- changes$usrdefvar.label %||% id
  lag <- changes$usrdefvar.lag %||% 0L
  coef <- changes$usrdefvar.coef %||% 0
  effect <- changes$usrdefvar.regeffect %||% "Undefined"
  valid <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!valid(group) || !valid(name) || !valid(label) || label %in% names(context$user))
    stop("Supply a named context variable with a unique label.", call. = FALSE)
  if (!is.numeric(lag) || length(lag) != 1L || !is.finite(lag) || lag != trunc(lag) || lag < 0 ||
      !is.numeric(coef) || length(coef) != 1L || !is.finite(coef))
    stop("Supply a non-negative integer lag and a finite coefficient.", call. = FALSE)
  effect <- match.arg(effect, c("Undefined", "Trend", "Seasonal", "Irregular", "Series", "SeasonallyAdjusted"))
  values <- native_context_variable(context, id)
  n <- length(context$user)
  control <- context$control
  control$user_coefficients <- c(control$user_coefficients %||% numeric(n), coef)
  control$user_effects <- c(control$user_effects %||% rep("Undefined", n), effect)
  context$control <- control
  context$user[[label]] <- if (lag) stats::lag(values, -lag) else values
  context
}
