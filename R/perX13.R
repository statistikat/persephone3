#' x13 class
#'
#' An R6 class that represents a x13 model.
#'
#' @examples
#' data(AirPassengers, package = "datasets")
#'
#' obj <- perX13(AirPassengers, "rsa3")
#' obj$run()
#' obj$output
#' @export
x13Single <- R6::R6Class(
  "x13Single",
  inherit = persephoneSingle,
  ## read-only access to params, ts, and output
  active = list(
    #' @field method SA method used
    method = function() {
      private$.method
    }),
  # ---- Private Methods ----
  private = list(
    # updateFun = function(...) {
    #   rjd3x13::x13_spec(...)
    # },
    .method = "x13",
    updateFun = function(name = NULL, freq, init_spec = NULL, method = NULL, spec_list = NULL, ...) {
      # browser()  # Debugger startet hier
      # initialize basic spec
      # soll init_spec jedes Mal neu ausgeführt werden? Oder wollen wir alte spec-Stände modifizieren können?
      # Wenn init_spec NULL ist, nimm das gespeicherte Spec
      if (is.null(init_spec)) {
        init_spec <- private$params_internal
      }
      # Falls das auch NULL ist (z. B. beim ersten Mal), erzeuge neues Spec
      if (is.null(init_spec)) {
        init_spec <- backend_default_spec("x13", name, freq, self$backend)
      }
      if (is.null(method)) {
        method <- "x13"
      }
      init_spec <- backend_spec_parameters(init_spec, method, self$backend, freq)
      if(is.null(spec_list)) {
      # extract additional parameters from ...
      spec_list <- list(...) # extra arguments
      }
      if(length(spec_list) > 0) {
        spec_new <- backend_update_spec(spec = init_spec, method = method, freq = freq, spec_list = spec_list, backend = self$backend)
      } else {
        spec_new <- init_spec
      }
      # neue specs speichern
      if (self$backend == "native")
        backend_validate_native_spec(spec_new, method, private$ts_internal, allow_unset_filters = TRUE)
      private$params_internal <- spec_new
      return(spec_new)
    },
    runFun = function(...) {
      backend_fit(..., method = "x13", backend = self$backend)
    }
  )
)
#' x13 class
#'
#' An R6 class that represents a x13 model.
#'
#' @section Inherits:
#' The returned object is an instance of the [`x13Single`] class, which inherits from
#' [`persephoneSingle`] and ultimately from [`persephone`].
#' @param ts a time series.
#' @param template the name of the predefined specification, passed as the `name` argument to [rjd3x13::x13_spec()].
#' Must be one of:
#' `"rsa0"`, `"rsa1"`, `"rsa2c"`, `"rsa3"`, `"rsa4"`, `"rsa5c"`.
#' Defaults to `"rsa3"`.
#' @param context a list of external regressors (calendar or other) to be used for estimation,
#' including any variables named by `usrdefvar.name`.
#' @param td trading day regressors to be used as user-defined regression
#' variables. Use a calendar from [perCalendar()] or an existing
#' `JD3_CALENDAR` object to generate the regressors in R. Use [td_context()]
#' to change the default grouping. Also accepted are the output of [genTd()] (the
#' centered day regressors `[[3]][, 1:6]` are then used), a precomputed
#' `mts` object, or a list as returned by [td_context()]. The regressors are
#' registered in
#' `context` and the trading days spec block is set to `option =
#' "UserDefined"`, see [perTd()]. Arguments `td.*` given in `...` or `speclist`
#' override the automatically generated ones. Regressors that are not
#' significant under the residual trading day test (`td.test = "Add"`, the
#' default) are removed from the estimated model; `run()` warns when this
#' affects all regressors of `td`.
#' @param user further user-defined regressors for the regression model, e.g.
#' the leap year regressor `genTd()[[3]][, "lpYear", drop = FALSE]`. A
#' `ts`/`mts` object with one regressor per column or a named list of such
#' objects; the regressors are named by their column names (the name of a
#' list element is used when a regressor has none) and must have the frequency
#' of `ts` and cover its full span. Keep the column name by subsetting with
#' `drop = FALSE` or by naming the list element: an unnamed regressor is
#' called "user1", "user2", ... in the output and in `summary()`. The regression coefficients are shown by
#' [summary][summary.persephone()]. Can be combined with `td`, which then
#' estimates the trading day regressors and these regressors in one model.
#' @param userdefined Character vector of additional output names. See
#'   [native_userdefined] for the native backend and `$output$user_defined`.
#' @param speclist A named list of specification arguments, as an alternative to `...`.
#' @param spec an existing model specification (`JD3_X13_SPEC`, e.g. the
#' `params` of a run object or the result of [fixModel()]/[fixOutlier()]): it
#' replaces the `template` and is still updated by `speclist`/`...`.
#' @param ... Additional arguments for customizing the model specifications.
#' The native backend supports `transform.outliers = TRUE` to fit temporary
#' additive outliers and level shifts during automatic log selection.
#' Use `x11.seasonal.comp = FALSE` to omit seasonal filtering,
#' `x11.exclude.forecast = TRUE` to exclude projections from dispersion
#' estimation, or `x11.calendar.sigma` to select `"None"`, `"All"` or
#' `"Signif"` (Cochran's test). Supplying `x11.sigma.vector` selects
#' `"Select"` and assigns each month or quarter to group 1 or 2.
#' In log-additive mode, `x11.bias` accepts `"RATIO"`, `"SMOOTH"` and
#' `"LEGACY"`.
#'
#' These arguments allow you to set or update the specifications of the
#' seasonal adjustment method by modifying one or more parameters.
#' Parameters are organized into **spec-blocks**:
#' - The first part of the parameter name (before the dot) indicates the
#'   block.
#' - The second part (after the dot) specifies the parameter within that
#'   block.
#'
#' Supported spec-blocks and their corresponding functions:
#' - `arima`        → [`rjd3toolkit::set_arima`]
#' - `automdl`      → [`rjd3toolkit::set_automodel`]
#' - `basic`        → [`rjd3toolkit::set_basic`]
#' - `easter`       → [`rjd3toolkit::set_easter`]
#' - `estimate`     → [`rjd3toolkit::set_estimate`]
#' - `setout`       → [`rjd3toolkit::set_outlier`]
#' - `td`           → [`rjd3toolkit::set_tradingdays`]
#' - `transform`    → [`rjd3toolkit::set_transform`]
#' - `addout`       → [`rjd3toolkit::add_outlier`]
#' - `remout`       → [`rjd3toolkit::remove_outlier`]
#' - `addramp`      → [`rjd3toolkit::add_ramp`]
#' - `remramp`      → [`rjd3toolkit::remove_ramp`]
#' - `usrdefvar`    → [`rjd3toolkit::add_usrdefvar`]
#' - `x11`          → [`rjd3x13::set_x11`] (x13 only)
#' - `benchmarking` → [`rjd3toolkit::set_benchmarking`]
#'
#' Native fits accept \code{addramp.start} and \code{addramp.end} as dates or
#' YYYY-MM-DD strings. Each ramp rises from -1 at the first period to zero
#' at the last. Supply \code{addramp.name} to label it and \code{addramp.coef}
#' to fix its coefficient. Omit the coefficient or use zero to estimate it.
#' Remove a ramp with \code{remramp.name} or the corresponding
#' \code{remramp.start} and \code{remramp.end} dates.
#'
#' On the native backend, \code{interventions} replaces the list of dated
#' interventions. Give each entry a \code{name} and a \code{sequences} list
#' of inclusive \code{start} and \code{end} date pairs. Optional fields are
#' \code{coef}, \code{regeffect} (default \code{"Undefined"}), \code{delta}
#' and \code{seasonaldelta} for regular and seasonal decay. The defaults
#' estimate one coefficient for all pulses in an entry with no decay.
#' The native engine regenerates the dated columns for each forecast horizon.
#'
#' Use \code{benchmarking.enabled = TRUE} to reconcile the adjusted series
#' to annual sums by the Cholette method. Request \code{benchmarking.original},
#' \code{benchmarking.target} and \code{benchmarking.result} via
#' \code{userdefined}. The ordinary adjusted series stays unchanged.
#' \code{benchmarking.target} selects \code{"CalendarAdjusted"} (default)
#' or \code{"Original"}. Set \code{benchmarking.forecast = TRUE} to extend
#' the target by one year of preprocessing forecasts. The autoregressive
#' coefficient \code{benchmarking.rho} and weight exponent
#' \code{benchmarking.lambda} default to one. The bias correction
#' \code{benchmarking.bias} accepts \code{"None"} (default),
#' \code{"Additive"} or \code{"Multiplicative"}.
#'
#' The package offers two convenient shorthands among these arguments:
#'
#' - `outliers` takes the outliers as a character vector of type and date,
#'   `c("AO1953.7", "LS1954.6")`, and is converted to `addout.type` and
#'   `addout.date`.
#' - `arima` takes the six orders as a vector, `c(0, 1, 1, 0, 1, 1)`, or as a
#'   string, `"(0 1 1)(0 1 1)"` — the format in which [summary()] prints the
#'   model, so that it can be copied back directly. It stands for `arima.p`,
#'   `arima.d`, `arima.q`, `arima.bp`, `arima.bd` and `arima.bq` (which must
#'   not be used as well) and disables `automdl` unless `automdl.enabled` is
#'   given explicitly, since the automatic model selection overrides fixed
#'   orders.
#'
#' @details
#' The function initializes an x13 model with the given time series and
#' template. Internally, it creates an [`x13Single`] object, stores the
#' specification, and prepares the model for execution. To perform the
#' seasonal adjustment, call the `$run()` method on the returned object.
#'
#' @return An object of class [`x13Single`] representing an x13 seasonal
#' adjustment model.
#'
#' @examples
#' data(AirPassengers, package = "datasets")
#'
#' # create an x13Single object with the "rsa3" template
#' obj <- perX13(AirPassengers, "rsa3")
#' obj$run()
#'
#' # access the ts object stored in the x13Single object
#' obj$ts
#'
#' # inspect the engine output
#' obj$output
#'
#' # set some additional parameters when initializing the object
#' # by using the persephone3 parameters for setting outliers
#' obj <- perX13(AirPassengers, "rsa3",
#'               transform.fun = "Log", transform.adjust = NA,
#'               easter.enabled = TRUE,
#'               outliers = c("AO1953.7", "LS1954.6"),
#'               automdl.enabled = FALSE,
#'               arima.p = 1, arima.d = 2, arima.q = 0,
#'               arima.bp = 1, arima.bd = 1, arima.bq = 0)
#' obj$run()
#' obj$output
#'
#' # the same ARIMA model in one argument, in the format of the summary()
#' # output (the explicit arima.* arguments and the shortcut must not be mixed)
#' obj <- perX13(AirPassengers, "rsa3", arima = "(1 2 0)(1 1 0)")
#' obj$run()
#'
#' # set some additional parameters when initializing the object
#' # by using the specification parameters for setting outliers
#' obj2 <- perX13(AirPassengers, "rsa3",
#'                transform.fun = "Log", transform.adjust = NA,
#'                easter.enabled = TRUE,
#'                addout.type = c("AO","LS"),
#'                addout.date = c("1953-07-01","1954-06-01"),
#'                automdl.enabled = FALSE,
#'                arima.p = 1, arima.d = 2, arima.q = 0,
#'                arima.bp = 1, arima.bd = 1, arima.bq = 0)
#' obj2$run()
#' obj2$output
#'
#' # user-defined trading day regressors, see also perTd()
#' AT <- perCalendar(list("01-01", "01-06", "EasterMonday"))
#' obj3 <- perX13(AirPassengers, "rsa3", td = AT)
#' obj3$run()
#' obj3$getRegressors()
#'
#' # trading days and the leap year regressor of genTd() in one model
#' tdAT <- genTd(freq = 12, firstYear = 1949, lastYear = 1961, hd = "01-01")
#' obj4 <- perX13(AirPassengers, "rsa3", td = tdAT[[3]][, 1:6, drop = FALSE],
#'                user = tdAT[[3]][, 7, drop = FALSE])
#' obj4$run()
#' summary(obj4)
#'
#' @seealso [rjd3x13::x13_spec()], [rjd3x13::x13_fast()]
#' @references
#' For more details on x13 specifications and the underlying implementation,
#' see the rjd3x13 documentation:
#' \url{https://rjdverse.github.io/rjd3x13/}
#' @param backend Either `"native"` (default) or `"rjd3"` (requires Java).
#'   With `NULL`, the `persephone.backend` option takes precedence.
#'   The native engine accepts monthly and quarterly data, including
#'   internal missing observations. Leading and trailing gaps are trimmed
#'   before the basic span is applied. The estimation span must contain
#'   any remaining gaps. The original `ts` is preserved.
#'   Supply whole numbers for `forecast`
#'   and `backcast`. Positive values specify periods and negative values
#'   specify years. X-13 defaults to one forecast year and no backcasts.
#'   Set `basic.preprocessing = FALSE` to apply X-11 directly.
#'   The additional `"restricted"` template takes fixed effects and filters.
#' @export
perX13 <- function(ts,
                   template = c( "rsa3", "rsa0", "rsa1", "rsa2c", "rsa4","rsa5c"),
                   context = NULL,
                   userdefined = NULL,
                   speclist = NULL,
                   ..., td = NULL, user = NULL, spec = NULL, backend = NULL) {
  backend <- resolve_backend(backend)
  if (identical(backend, "native")) {
    # The native template contract owns the templates: 'restricted' and the
    # pinned automatic 'rsa3' qualify; everything else is refused naming the
    # violated scope field(s).
    if (missing(template)) template <- "rsa3"
    backend_native_check_template(template)
  } else {
    template <- match.arg(template)
  }
  x13Single$new(ts, template, context, userdefined, speclist, ..., td = td, user = user, spec = spec, backend = backend)
}
