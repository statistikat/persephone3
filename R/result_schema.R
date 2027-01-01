# Verified projections from current rjd3 results. The raw output is retained for
# compatibility; these envelopes do not assert that unimplemented fields exist.
backend_domain <- function(series) {
  if (is.null(series)) return(NULL)
  if (!stats::is.ts(series)) stop("A normalized series must have a time domain.", call. = FALSE)
  list(start = stats::start(series), end = stats::end(series),
       frequency = stats::frequency(series), length = length(series),
       missing = is.na(series))
}

backend_metric <- function(value) {
  if (is.null(value)) return(list(kind = "missing", value = NULL))
  if (is.list(value) && all(c("value", "pvalue") %in% names(value))) {
    return(list(kind = "test", statistic = value$value, pvalue = value$pvalue,
                distribution = attr(value, "distribution", exact = TRUE)))
  }
  if (is.character(value)) return(list(kind = "category", value = value))
  if (is.numeric(value)) return(list(kind = "statistic", value = value))
  list(kind = "unclassified", value = value)
}

# Availability tables normally contain only plain character vectors. Strip
# vapply() names to match data.frame(row.names = NULL), and let data.frame()
# handle recycling, name repair and columns that need method dispatch.
availability_table <- function(...) {
  columns <- list(...)
  if (is.null(names(columns)) ||
      !identical(names(columns), make.names(names(columns), unique = TRUE)) ||
      !all(vapply(columns, is.vector, logical(1), mode = "character")) ||
      any(lengths(columns) != length(columns[[1L]]))) {
    return(data.frame(..., stringsAsFactors = FALSE, row.names = NULL))
  }
  list2DF(lapply(columns, unname))
}

backend_versions <- function(backend, method) {
  if (backend != "rjd3") return(list())
  packages <- c("rjd3toolkit", paste0("rjd3", method), "rjd3jars")
  stats::setNames(lapply(packages, function(package) {
    if (!nzchar(system.file(package = package))) return(NA_character_)
    as.character(utils::packageVersion(package))
  }), packages)
}

# Effective-horizon echo for the reference-backend envelope (M12, 2026-11-27):
# the canonical result mirrors the native automatic envelope's
# effective_backcast/effective_forecast fields, so "what ran" is visible on
# both backends' result objects under one name pair. X-13 JVM semantics: a
# positive count is months, a negative count is years (|n| x frequency); the
# X-11 spec default when unstated is zero. TRAMO-SEATS horizons are explicit
# forecast/backcast fields on each lane's own specification (the JVM templates
# measure seats.nfcasts = -2 / seats.nbcasts = 0; re-measured 2026-11-27), so
# that lane echoes nothing. [RETIRED 2026-11-29 (m28-p3echo) FOR THE NATIVE
# LANE: with rkalos 0.1.0.9040 the TRAMO kernel echoes the pair itself and
# normalize_native_tramo_result() passes it through verbatim, so native TRAMO
# results state what ran under this same name pair. For the JVM lane the
# absence is re-confirmed, not assumed: the live probe (scratch
# m28-p3echo-probe-jvm) finds no effective/backcast/horizon node anywhere in
# the rjd3 tramoseats result tree (only the estimation count neffectiveobs),
# the result carries no post-fit spec node -- the seats.nfcasts/nbcasts
# REQUEST lives on the caller's spec alone -- and rjd3toolkit exports no
# effective-horizon getter. This builder therefore keeps returning list() for
# JVM tramoseats; the presence is native-only, honestly stated.]
effective_horizon <- function(method, parameters, frequency) {
  if (!identical(method, "x13")) return(list())
  resolve <- function(n) {
    if (is.null(n) || !length(n) || is.na(n)) return(0L)
    n <- as.integer(n[1L])
    if (n >= 0L) n else as.integer(-n * as.integer(frequency))
  }
  list(effective_backcast = resolve(parameters$x11$nbcasts),
       effective_forecast = resolve(parameters$x11$nfcasts))
}

normalize_backend_result <- function(output, method, backend, spec, ts, sampled = FALSE) {
  method <- backend_method(method)
  backend <- resolve_backend(backend)
  if (backend == "native" && !sampled) {
    parameters <- if (inherits(spec, "persephone_spec")) spec$parameters else spec
    ts <- native_sample(ts, parameters)
  }
  if (inherits(output, "native_tramoseats_fit")) {
    return(normalize_native_tramo_result(output, spec, ts))
  }
  if (inherits(output, "persephone_native_x13_fit")) {
    return(normalize_native_result(output, spec, ts))
  }
  if (inherits(output, c("persephone_native_x13_automatic_fit", "native_x13_estimated_fit"))) {
    return(normalize_native_automatic_result(output, spec, ts))
  }
  if (!is.null(output) && !is.list(output)) {
    stop("Backend output must be a list or NULL.", call. = FALSE)
  }
  if (inherits(spec, "persephone_spec")) {
    backend_spec_parameters(spec, method, backend)
    if (!identical(as.numeric(spec$frequency), as.numeric(stats::frequency(ts)))) {
      stop("Specification frequency does not match the result's observed series.", call. = FALSE)
    }
    specification <- spec
  } else {
    specification <- new_backend_spec(method, frequency = stats::frequency(ts),
                                      parameters = spec, backend = backend)
  }
  user_defined <- output$user_defined
  component_names <- c("y", "t", "sa", "s", "i", "cal")
  components <- stats::setNames(lapply(component_names, function(name) user_defined[[name]]),
                                component_names)
  # A basic span may end before the last observation in the supplied series.
  block <- if (method == "x13") "regarima" else "tramo"
  basic <- specification$parameters[[block]]$basic$span
  if (backend == "rjd3") ts <- trim_unobserved_ends(ts)
  if (length(basic) && basic$type != "ALL" && stats::is.ts(components$sa)) ts <- components$sa
  forecasts <- forecasts_from_output(output, ts, method, specification$parameters)
  diagnostics_names <- names(user_defined)[grepl(
    "^(diagnostics\\.|residuals\\.(doornikhansen|lb)$|regression\\.td-ftest$|quality\\.summary$|m-statistics\\.)",
    names(user_defined))]
  diagnostics <- stats::setNames(lapply(diagnostics_names, function(name) {
    backend_metric(user_defined[[name]])
  }), diagnostics_names)
  field_names <- c(component_names, paste0(component_names, "_f"), "y_ef")
  availability <- availability_table(
    field = field_names,
    state = vapply(field_names, function(name) {
      value <- if (endsWith(name, "_f")) forecasts$points[[sub("_f$", "", name)]]
        else if (name == "y_ef") forecasts$standard_errors$y else user_defined[[name]]
      if (is.null(value)) "not_provided" else if (length(value) && all(is.na(value))) "missing" else "available"
    }, character(1))
  )
  code <- if (is.null(output)) "failed" else if (is.null(components$sa)) "incomplete" else "success"
  structure(list(schema_version = 1L, method = method, backend = backend,
                 specification = specification,
                 provenance = c(list(backend = backend, packages = backend_versions(backend, method)),
                                if (backend == "rjd3")
                                  effective_horizon(method, specification$parameters,
                                                    stats::frequency(ts))),
                 status = list(code = code, convergence = "not_reported"),
                 domain = backend_domain(ts), components = components,
                 forecasts = forecasts,
                 diagnostics = diagnostics, availability = availability,
                 raw = output), class = "persephone_result")
}
