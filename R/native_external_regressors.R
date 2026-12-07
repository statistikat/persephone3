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
  if (is.null(td) && is.null(user) && is.null(changes[["arima"]]) && !inherits(context, "persephone_native_regressors"))
    return(list(context = context, changes = changes))
  if (is.null(context))
    context <- structure(list(td = list(), user = list()), class = "persephone_native_regressors")
  if (!inherits(context, "persephone_native_regressors") &&
      is.list(context) && all(c("calendars", "variables") %in% names(context))) {
    context <- structure(c(context, list(td = list(), user = list())), class = "persephone_native_regressors")
  }
  if (!inherits(context, "persephone_native_regressors"))
    stop("Supply native regression variables through td or user.", call. = FALSE)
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
  if (anyDuplicated(c(names(context$td), names(context$user))))
    stop("Trading-day and user regressor names must be distinct.", call. = FALSE)
  if (!is.null(test)) context$test <- test
  if (!is.null(changes$td.option) && !identical(changes$td.option, "UserDefined"))
    stop("External trading days require td.option = 'UserDefined'.", call. = FALSE)
  changes[["td.test"]] <- changes[["td.option"]] <- NULL
  keys <- paste0("arima.", c("p", "d", "q", "bp", "bd", "bq"))
  if ("arima" %in% names(changes) && any(keys %in% names(changes)))
    stop("Supply either arima or the individual orders, not both.", call. = FALSE)
  if (!is.null(changes[["arima"]])) context$control$orders <- parse_arima_orders(changes[["arima"]])
  if (any(keys %in% names(changes))) {
    orders <- context$control$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    specified <- intersect(keys, names(changes))
    orders[sub("^arima[.]", "", specified)] <- unlist(changes[specified])
    context$control$orders <- parse_arima_orders(orders)
  }
  if ("automdl.enabled" %in% names(changes)) {
    if (isTRUE(changes$automdl.enabled)) context$control$orders <- NULL
    else if (identical(changes$automdl.enabled, FALSE))
      context$control$orders <- context$control$orders %||% parse_arima_orders(c(0, 1, 1, 0, 1, 1))
    else stop("automdl.enabled must be TRUE or FALSE.", call. = FALSE)
  }
  if ("transform.fun" %in% names(changes))
    context$control$transform <- match.arg(tolower(changes$transform.fun), c("auto", "log", "none"))
  if (!is.null(changes$easter.enabled)) {
    if (!is.logical(changes$easter.enabled) || length(changes$easter.enabled) != 1L || is.na(changes$easter.enabled))
      stop("easter.enabled must be TRUE or FALSE.", call. = FALSE)
    context$control$easter <- changes$easter.enabled
    changes[["easter.enabled"]] <- NULL
  }
  changes <- changes[setdiff(names(changes), c(keys, "arima", "automdl.enabled", "transform.fun"))]
  rkalos::prepare_inputs(ts, regressors = c(context$td, context$user))
  list(context = context, changes = changes)
}

# Expand the same dated regression design for an original fit and its refits.
native_external_arguments <- function(ts, spec, context, method) {
  if (!is.null(context$calendar_design)) {
    f <- frequency(ts)
    nperiods <- function(n) if (n < 0L) -n * f else n
    domain <- window(ts, start = tsp(ts)[1] - nperiods(spec$backcast) / f,
                     end = tsp(ts)[2] + nperiods(spec$forecast) / f, extend = TRUE)
    expanded <- do.call(td_context, c(list(ts = domain, method = method), context$calendar_design))$td
    context$td <- setNames(lapply(seq_len(NCOL(expanded)), function(i) expanded[, i]), colnames(expanded))
  }
  list(td = context$td, user = context$user, td_test = context$test %||% "None",
       control = context$control %||% list())
}

native_external_fit <- function(ts, spec, context, userdefined, method) {
  if (!all(userdefined %in% userdefined_default)) stop("Unsupported native output descriptor.", call. = FALSE)
  if (identical(spec$template, "restricted"))
    stop("Use an estimated template to estimate external regression coefficients.", call. = FALSE)
  external <- native_external_arguments(ts, spec, context, method)
  if (method == "tramoseats") {
    validate_native_tramo_spec(spec, ts)
    return(do.call(rkalos::native_tramoseats_fit, c(list(series = ts, template = spec$template,
      forecast = spec$forecast, backcast = spec$backcast), external)))
  }
  backend_validate_native_spec(spec, "x13", ts)
  if (inherits(spec, "persephone_native_estimated_spec"))
    return(do.call(rkalos::native_x13_estimated_fit, c(list(series = ts, template = spec$template), external)))
  request <- backend_native_auto_request(spec, ts)
  fit <- do.call(rkalos::native_x13_fit_automatic, c(request$args, external))
  attr(fit, "persephone_request_fingerprint") <- native_text_fingerprint(paste(request$fingerprint, "external"))
  fit
}
