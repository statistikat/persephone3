#' @importFrom highcharter hchart hc_title
#' @export
highcharter::hchart

#' @export
highcharter::hc_title

#' @importFrom highcharter %>%
#' @export
highcharter::`%>%`

#' @keywords internal
"_PACKAGE"

## usethis namespace: start
## usethis namespace: end
NULL

ignore_unused_imports <- function() {
  rjd3tramoseats::tramoseats
  rjd3x13::x13
}

.onLoad <- function(...) {
  # avoid issues with missing rprotobuf descriptor which looks like this during
  # devtools::check()
  #> perX13(AirPassengers)$run()
  #> Error in h(simpleError(msg, call)) :
  #>   error in evaluating the argument 'descriptor' in selecting a method for
  #>   function 'read': object 'x13.X13Output' not found
  #> Calls: <Anonymous> ... .x13_output -> <Anonymous> -> .handleSimpleError -> h
  if (!requireNamespace("rjd3toolkit", quietly = T)) {
    stop("Loading rjd3toolkit failed")
  }
}

# Null-Coalescing
`%||%` <- function(x, y) {
  if (is.null(x)) {
    y
  } else {
    x
  }
}

rescale <- function(x, min, max) {
  stopifnot(
    is.numeric(x),
    is.numeric(min),
    is.numeric(max),
    length(min) == 1,
    length(max) == 1
  )
  rg <- range(x)
  min + (x - rg[1]) / (rg[2] - rg[1]) * (max - min)
}

# interne Template-Mengen je Methode (einzig wahre Quelle)
sa_templates <- function(method = c("x13", "tramoseats")) {
  switch(
    match.arg(method),
    x13 = c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c"),
    tramoseats = c("rsafull", "rsa0", "rsa1", "rsa2", "rsa3", "rsa4", "rsa5")
  )
}

# expliziter Exakt-Check (match.arg wuerde partiell matchen: "rsa5" -> "rsa5c")
check_template <- function(template, method) {
  allowed <- sa_templates(method)
  if (length(template) != 1L || !(template %in% allowed)) {
    stop(sprintf(
      "Invalid template '%s' for method '%s'. Allowed values: %s",
      template,
      method,
      paste(allowed, collapse = ", ")
    ))
  }
  template
}

validate_rjd3_history <- function(ts, spec, method) {
  frequency <- stats::frequency(ts)
  minimum <- max(8, 3 * frequency)
  if (length(ts) >= minimum) return(invisible(NULL))
  basic <- if (method == "x13") spec$regarima$basic else spec$tramo$basic
  if (isTRUE(basic$preliminaryCheck)) {
    label <- if (method == "x13") "X-13" else "TRAMO-SEATS"
    stop(sprintf("The Java %s preliminary check requires at least %g observations at frequency %g (received %d).",
                 label, minimum, frequency, length(ts)), call. = FALSE)
  }
  invisible(NULL)
}

# Methode ist die R6-Klasse und laesst sich an bestehenden Objekten nicht
# aendern; iterate = TRUE kann sie daher nicht umschreiben.
check_component_method <- function(components, method, iterate = FALSE) {
  comp_method <- vapply(
    components,
    function(x) {
      if (is.persephone(x)) x$method else NA_character_
    },
    character(1)
  )
  conflict <- names(comp_method)[!is.na(comp_method) & comp_method != method]
  if (length(conflict) == 0) {
    return(invisible(NULL))
  }
  methods <- paste(unique(comp_method[conflict]), collapse = "/")
  msg <- sprintf(
    paste0(
      "Components %s are already '%s' objects and cannot be switched to ",
      "method = \"%s\"; they stay '%s'."
    ),
    paste(sQuote(conflict), collapse = ", "),
    methods,
    method,
    methods
  )
  if (isTRUE(iterate)) {
    msg <- paste0(
      msg,
      paste0(
        " iterate = TRUE updates their spec parameters but not their method; ",
        "pass them as plain ts/mts objects to have them created with '",
        method,
        "'."
      )
    )
  }
  warning(msg, call. = FALSE)
  invisible(NULL)
}

# spec-blocks and their corresponding functions
specfun_list <- list(
  arima = rjd3toolkit::set_arima,
  automdl = rjd3toolkit::set_automodel,
  basic = rjd3toolkit::set_basic,
  easter = rjd3toolkit::set_easter,
  estimate = rjd3toolkit::set_estimate,
  setout = rjd3toolkit::set_outlier,
  td = rjd3toolkit::set_tradingdays,
  transform = rjd3toolkit::set_transform,
  addout = rjd3toolkit::add_outlier,
  remout = rjd3toolkit::remove_outlier,
  addramp = rjd3toolkit::add_ramp,
  remramp = rjd3toolkit::remove_ramp,
  usrdefvar = rjd3toolkit::add_usrdefvar,
  x11 = rjd3x13::set_x11, # only for x13
  benchmarking = rjd3toolkit::set_benchmarking
)

# persephone3 internal spec names
p3_spec_names <- c("outliers")
