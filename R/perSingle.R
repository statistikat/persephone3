#' Class for single time series
#'
#' A common class for the wrapper classes [x13Single] and [tramoseatsSingle]
#'
#' @details
#' In addition to the methods of [persephone], single series objects provide
#' a `summary()` method that prints a report of the model run, see
#' [summary.persephone()].
#'
#' @export
persephoneSingle <- R6::R6Class(
  "persephoneSingle",
  inherit = persephone,
  # ---- Public Methods ----
  public = list(
    #' @description create a new single object
    #' @param ts a time series object
    #' @param template passed as the `spec` argument of [x13_fast()] or
    #'   [tramoseats_fast()]
    #' @param context passed as the `context` argument of [x13_fast()] or
    #'   [tramoseats_fast()], a list of external regressors (calendar or other) to be used for estimation
    #' @param td trading day regressors for the regression model. Use a
    #'   calendar from [perCalendar()] or an existing `JD3_CALENDAR` object
    #'   to generate the regressors in R. Also accepted are a precomputed `mts` object
    #'   (e.g. `genTd()[[3]][, 1:6]`), or a list as returned by
    #'   [td_context()]. The regressors are added to `context` and the trading
    #'   days spec block is set to `"UserDefined"` (see [perTd()]). `td.*`
    #'   arguments in `...` or `speclist` override the generated defaults.
    #' @param user user-defined regressors for the regression model that are
    #'   not trading days, e.g. the leap year regressor
    #'   (`genTd()[[3]][, "lpYear", drop = FALSE]`). A `ts`/`mts` object with
    #'   one regressor per column, or a named list of such objects; the
    #'   regressors must have the frequency of `ts` and cover its full span.
    #'   They are added to `context` and to the regression model (with
    #'   [rjd3toolkit::add_usrdefvar()]) and shown in
    #'   [summary][summary.persephone()]. Together with `td` this estimates the
    #'   trading days and further regressors in one model.
    #' @param userdefined Character vector of additional output names. See
    #'   [native_userdefined] for the native backend and `$output$user_defined`.
    #' @param speclist a list of additional arguments for customizing the model specifications,
    #' passed to the rjd3 specification functions internally. As alternative input to `...`.
    #' @param spec an existing model specification (class `JD3_X13_SPEC` or
    #'   `JD3_TRAMOSEATS_SPEC`, e.g. the `params` of a run object or an
    #'   [fixModel()]/[fixOutlier()] result): it replaces the template and is
    #'   still updated by `speclist`/`...`
    #' @param ... passed to [x13_spec()] or [tramoseats_spec()] if no speclist parameter is set.
    #' @param backend Backend name, or NULL to use option persephone.backend
    #'   (defaulting to native when unset; rjd3 remains fully supported through
    #'   explicit selection, Java optional).
    initialize = function(ts, template = "rsa3", context = NULL, userdefined = NULL, speclist = NULL, ..., td = NULL, user = NULL, spec = NULL, backend = NULL) {
      private$backend_internal <- resolve_backend(backend)
      private$template_internal <- template
      private$ts_internal <- ts
      private$tsp_internal <- tsp(ts)
      changes <- specification_changes(speclist, list(...))
      request <- prepare_external_regressors(ts, self$method, self$backend,
        td, user, context, changes)
      private$context_internal <- request$context
      private$td_requested_internal <- !is.null(td)
      private$userdefined <- backend_userdefined(userdefined, self$backend)
      private$params_internal <- private$updateFun(name = template, freq = frequency(ts),
        init_spec = spec, spec_list = request$changes)
      if (self$backend == "native") private$template_internal <- private$params_internal$template
      if (length(request$vars))
        private$params_internal <- spec_add_usrdefvars(private$params_internal, request$vars)
    },
    #' @description run the model
    #' @param verbose wether to display outputs after the run
    run = function(verbose = FALSE) {
      output <- private$runFun(ts = private$ts_internal,
                               spec = private$params_internal,
                               context = private$context_internal,
                               userdefined = private$userdefined)
      output <- private$store_fit(output)
      if (verbose) output else invisible(output)
    },
    #' @description Prepare this object's native request for a batch. Returns
    #'   NULL for a route requiring its own model-selection workflow.
    prepareBatchFit = function() {
      if (!identical(self$backend, "native") || !is.null(private$context_internal) ||
          !inherits(private$params_internal, c("persephone_native_estimated_spec",
            "persephone_native_auto_spec", "persephone_native_tramo_spec"))) return(NULL)
      plan <- private$runFun(ts = private$ts_internal, spec = private$params_internal,
        context = NULL, userdefined = private$userdefined, batch = TRUE)
      signature <- private$current_signature()
      list(request = plan$request, accept = function(raw) {
        if (!identical(signature, private$current_signature()))
          stop("Series or specification changed while the fit was running.", call. = FALSE)
        private$store_fit(plan$finish(raw))
      })
    },
    #' @description print a summary of the model run,
    #'   see [summary.persephone()]
    #' @return `self`, invisibly
    summary = function() {
      summary.persephone(self)
    }
  ),
  private = list(
    store_fit = function(output) {
      if (self$backend == "rjd3") output <- check_td_output(output, private$td_requested_internal)
      normalized <- normalize_backend_result(output, self$method, self$backend,
                                              self$specification, private$ts_internal)
      private$output_internal <- output
      private$result_internal <- normalized
      private$fit_signature <- private$current_signature()
      invisible(output)
    }
  )
)
