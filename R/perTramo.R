#' tramoseats class
#'
#' An R6 class that represents a tramoseats model.
#'
#' @examples
#' data(AirPassengers, package = "datasets")
#'
#' obj <- perTramo(AirPassengers, "rsa3")
#' obj$run()
#' obj$output
#' @export
tramoseatsSingle <- R6::R6Class(
  "tramoseatsSingle",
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
    #   rjd3tramoseats::tramoseats_spec(...)
    # },
    .method = "tramoseats",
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
        init_spec <- backend_default_spec("tramoseats", name, freq, self$backend)
      }
      if (is.null(method)) {
        method <- "tramoseats"
      }
      init_spec <- backend_spec_parameters(init_spec, method, self$backend)
      if(is.null(spec_list)) {
        # extract additional parameters from ...
        spec_list <- list(...) # extra arguments
      }
      if(length(spec_list) > 0) {
        spec_new <- backend_update_spec(spec = init_spec, method = method, freq = freq, spec_list = spec_list, backend = self$backend)
      } else {
        spec_new <- init_spec
      }
      if (self$backend == "native")
        backend_validate_native_spec(spec_new, method, private$ts_internal)
      # neue specs speichern
      private$params_internal <- spec_new
      return(spec_new)
    },
    runFun = function(...) {
      backend_fit(..., method = "tramoseats", backend = self$backend)
    }
  )
)
#' tramoseats class
#'
#' An R6 class that represents a tramoseats model.
#'
#' @section Inherits:
#' The returned object is an instance of the [`tramoseatsSingle`] class, which inherits from
#' [`persephoneSingle`] and ultimately from [`persephone`].
#' @param ts a time series.
#' @param template the name of the predefined specification, passed as the `name` argument to [rjd3tramoseats::tramoseats_spec()].
#' Must be one of:
#' `"rsafull"`, `"rsa0"`, `"rsa1"`, `"rsa2"`, `"rsa3"`, `"rsa4"`, `"rsa5"`.
#' Defaults to `"rsa3"`.
#' @param context a list of external regressors (calendar or other) to be used for estimation,
#' passed as the `context` argument of [rjd3tramoseats::tramoseats_fast()].
#' @param td trading day regressors to be used as user-defined regression
#' variables. Either a national calendar of class `JD3_CALENDAR` created with
#' [rjd3toolkit::national_calendar()], from which the regressors are computed
#' with [rjd3toolkit::calendar_td()] (default grouping; for other groupings
#' pass [td_context()] with `groups`, or the output of
#' [rjd3toolkit::calendar_td()] directly), the output of [genTd()] (the
#' centered day regressors `[[3]][, 1:6]` are then used), a precomputed
#' `mts` object, or a list as returned by [td_context()]. The regressors are
#' registered in
#' `context` and the trading days spec block is set to `option =
#' "UserDefined"`, see [perTd()]. Arguments `td.*` given in `...` or `speclist`
#' override the automatically generated ones. Regressors that are not
#' significant under the trading day pre-test (`td.test`, `"Joint_F"` by
#' default) are removed from the estimated model; `run()` warns when this
#' affects all regressors of `td`.
#' @param user further user-defined regressors for the regression model, e.g.
#' the leap year regressor `genTd()[[3]][, "lpYear", drop = FALSE]`. A
#' `ts`/`mts` object with one regressor per column or a named list of such
#' objects; the regressors are named by their column names (the name of a
#' list element is used when a regressor has none) and must have the frequency
#' of `ts` and cover its full span. Keep the column name by subsetting with
#' `drop = FALSE` or by naming the list element: an unnamed regressor is
#' called "user1", "user2", ... in the output and in `summary()`. They are registered in `context` and added to the regression model
#' with [rjd3toolkit::add_usrdefvar()], and their coefficients are shown by
#' [summary][summary.persephone()]. Can be combined with `td`, which then
#' estimates the trading day regressors and these regressors in one model.
#' @param userdefined a character vector of user-defined variables to be included in the output,
#' passed as the `userdefined` argument to [rjd3tramoseats::tramoseats_fast()].
#' @param speclist a list of additional arguments for customizing the model specifications,
#' passed to the rjd3 specification functions internally. As alternative input to `...`.
#' @param spec an existing model specification (`JD3_TRAMOSEATS_SPEC`, e.g. the
#' `params` of a run object or the result of [fixModel()]/[fixOutlier()]): it
#' replaces the `template` and is still updated by `speclist`/`...`.
#' @param ... additional arguments for customizing the model specifications,
#' passed to the rjd3 specification functions internally.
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
#' The function initializes an tramoseats model with the given time series and
#' template. Internally, it creates an [`tramoseatsSingle`] object, stores the
#' specification, and prepares the model for execution. To perform the
#' seasonal adjustment, call the `$run()` method on the returned object.
#'
#' @return An object of class [`tramoseatsSingle`] representing an tramoseats seasonal
#' adjustment model.
#'
#' @examples
#' data(AirPassengers, package = "datasets")
#'
#' # create an tramoseatsSingle object with the specifications settings of the rjd3 "rsa3" template
#' obj <- perTramo(AirPassengers, "rsa3")
#' obj$run()
#'
#' # access the ts object stored in the tramoseatsSingle object
#' obj$ts
#'
#' # inspect the rjd3 output
#' obj$output
#'
#' # set some additional parameters when initializing the object
#' # by using the persephone3 parameters for setting outliers
#' obj <- perTramo(AirPassengers, "rsa3", backend = "rjd3",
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
#' obj <- perTramo(AirPassengers, "rsa3", arima = "(1 2 0)(1 1 0)")
#' obj$run()
#'
#' # set some additional parameters when initializing the object
#' # by using the rjd3 parameters for setting outliers
#' obj2 <- perTramo(AirPassengers, "rsa3", backend = "rjd3",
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
#' @seealso [rjd3tramoseats::tramoseats_spec()], [rjd3tramoseats::tramoseats_fast()]
#' @references
#' For more details on tramoseats specifications and the underlying implementation,
#' see the rjd3tramoseats documentation:
#' \url{https://rjdverse.github.io/rjd3tramoseats/}
#' @param backend Backend name, or NULL to use option persephone.backend
#'   (defaulting to native when unset; rjd3 remains fully supported through
#'   explicit selection, Java optional).
#'   Native TRAMO-SEATS supports RSA0 through RSA5 and RSAfull on complete finite monthly or quarterly
#'   series with a decomposable fitted model. RSA3 fits automatic orders with seasonal-controller restarts, fourth-pass mean refits and subsequent identification rounds after a rejected reference comparison. RSAfull also selects stock trading-day, leap-year and Easter regressors. Set forecast and backcast via
#'   speclist or updateParams. Positive counts specify periods and negative counts
#'   specify years. By default, SEATS returns two years of forecasts and zero
#'   backcasts. The calendar forecast and original-series preprocessing forecast
#'   errors cover the first year. For native fits, an explicit forecast count
#'   sets the window for these two outputs as well.
#'   Native fits additionally record, in \code{result$provenance}, the integer
#'   period counts \code{effective_backcast} and \code{effective_forecast}: the
#'   horizons the SEATS kernel actually ran (rkalos >= 0.1.0.9040; pure
#'   pass-through, never recomputed from the request).
#'   The result includes fitted components, point forecasts and conditional
#'   SEATS standard errors. All four templates supply preprocessing forecast errors for the original series.
#' @export
perTramo <- function(ts,
                   template = c("rsa3","rsafull", "rsa0", "rsa1", "rsa2",  "rsa4", "rsa5"),
                   context = NULL,
                   userdefined = NULL,
                   speclist = NULL,
                   ..., td = NULL, user = NULL, spec = NULL, backend = NULL) {
  backend <- resolve_backend(backend)
  if (identical(backend, "native")) {
    if (missing(template)) template <- "rsa3"
    backend_native_check_template(template, "tramoseats")
  } else {
    template <- match.arg(template)
  }
  tramoseatsSingle$new(ts, template, context, userdefined, speclist, ..., td = td, user = user, spec = spec, backend = backend)
}
