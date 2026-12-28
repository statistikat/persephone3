#' R6 Class for a batch of time series
#'
#' @description Combine multiple objects of persephone objects into a new
#'   persephone object. On the resulting objects seasonal adjustment can
#'   be performed to all elements at once
#' @param ... one or more objects which are either of class persephone or
#'  can be coerced to persephone objects with asPersephone. If more than
#'  one element is supplied, the underlying time series must have the same
#'  time instances. All elements supplied in ... must be named.
#'
#'  In addition to the ts/mts/persephone objects,
#'  `...` accepts arguments for customizing the model specifications as alternative input to speclist.
#'  These are passed to the rjd3 specification functions internally.
#' @param list a list of persephone objects as alternative input to `...`. This
#'   argument can also handle mts objects.
#' @param method specifies the method to be used for the direct adjustment of
#'   the aggregate series, i.e. "tramoseats" or "x13".
#' @param template the name of the predefined specification template, passed
#' as the `name` argument to [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()].
#' Must be one of:
#' `"rsa0"`, `"rsa1"`, `"rsa2c"`, `"rsa3"`, `"rsa4"`, `"rsa5c"` for x13
#' `"rsafull"`, `"rsa0"`, `"rsa1"`, `"rsa2"`, `"rsa3"`, `"rsa4"`, `"rsa5"` for tramoseats.
#' Defaults to `"rsa3"`. Native X-13 also accepts `"restricted"` with fixed seasonal filters and trend length.
#' @param context a list of external regressors (calendar or other) to be used for estimation,
#' passed as the `context` argument of [rjd3x13::x13_fast()] or [rjd3tramoseats::tramoseats_fast()]..
#' @param userdefined a character vector of user-defined variables to be included in the output,
#' passed as the `userdefined` argument to [rjd3x13::x13_fast()] or
#' [rjd3tramoseats::tramoseats_fast()].
#' @param speclist a list of additional arguments for customizing the model specifications,
#' passed to the rjd3 specification functions internally. As alternative input to `...`.
#' @param backend Backend for newly created components; existing objects retain their backend.
#' The shorthands `outliers` and `arima` described in [perX13()] are accepted
#' as well and reach all components.
#' @param spec a model specification object of class JD3_X13_SPEC or JD3_TRAMOSEATS_SPEC
#' @examples
#' \dontrun{
#' objX13 <- perX13(AirPassengers, "rsa3")
#'
#' bt <- perBatch(a = objX13, b = objX13)
#' bt$run()
#'
#' # access the list of unadjusted series
#' bt$ts
#' # access the list of adjusted series
#' bt$adjusted
#'
#' bt$updateParams(easter.enabled = FALSE)
#'
#' bt$updateParams(component = "a", automdl.enabled = FALSE,
#'                 arima.p = 1, arima.d = 2, arima.q = 0,
#'                 arima.bp = 1, arima.bd = 1, arima.bq = 0)
#' bt$run()
#' bt
#' }
#'
#' @export
multipleTimeSeries <- R6::R6Class(
  "multipleTimeSeries",
  inherit = persephone,
  # ---- Public Methods ----
  public = list(
    #' @description create a new multiple time series object
    #' @param list a list of persephone objects as alternative input to `...`.
    #'   This argument can also handle mts objects
    #' @param method specifies the method to be used for the direct adjustment of
    #'   the aggregate series, i.e. "tramoseats" or "x13"
    #' @param template the name of the predefined specification template, passed
    #'   as the `name` argument to [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()]
    #'   Native X-13 also accepts `"restricted"` with fixed seasonal filters and trend length.
    #' @param context a list of external regressors (calendar or other) to be used for estimation,
    #'   passed as the `context` argument of [rjd3x13::x13_fast()] or [rjd3tramoseats::tramoseats_fast()]
    #' @param userdefined a character vector of user-defined variables to be included in the output,
    #'   passed as the `userdefined` argument to [rjd3x13::x13_fast()] or [rjd3tramoseats::tramoseats_fast()]
    #' @param speclist a list of additional arguments for customizing the model specifications,
    #'   passed to the rjd3 specification functions internally. As alternative input to `...`
    #' @param backend Backend for newly created components; existing objects retain their backend.
    #' @param spec a model specification object of class JD3_X13_SPEC or JD3_TRAMOSEATS_SPEC
    #' @details A batch has no aggregate series, so `method`, `template` and any spec
    #'   arguments in `...`/`speclist` always apply to all components.
    #' @param ... one or more objects which are either of class persephone or
    #'   can be coerced to persephone objects with asPersephone. If more than
    #'   one element is supplied, the underlying time series must have the same
    #'   time instances. All elements supplied in ... must be named.
    #'   In addition to the ts/mts/persephone objects,
    #'   `...` accepts arguments for customizing the model specifications as alternative input to speclist
    initialize = function(
      list = NULL,
      method = c("tramoseats", "x13"),
      template = NULL,
      context = NULL,
      userdefined = NULL,
      speclist = NULL,
      spec = NULL,
      ...,
      backend = NULL
    ) {
      #browser()
      private$method <- match.arg(method)
      private$backend_internal <- resolve_backend(backend)
      # A batch has no aggregate series, so there is no `iterate`: method,
      # template and spec arguments always apply to every component.
      if ("iterate" %in% names(list(...))) {
        stop(
          "'iterate' is not supported by 'perBatch'. A batch has no aggregate ",
          "series, so method, template and spec arguments always apply to all ",
          "components. Use perHts() if you need to separate aggregate and ",
          "sub-series.",
          call. = FALSE
        )
      }
      # template default and validation depending on method
      if (missing(template) || is.null(template)) {
        template <- "rsa3"
      }
      # A batch can contain already fitted objects from another backend.
      # New series validate their fit capability in the single-series constructor.
      if (self$backend == "native" && identical(template, "restricted")) {
        backend_native_check_template(template, private$method)
      } else {
        check_template(template, private$method)
      }
      private$template <- template
      # keep context and userdefined in private state for runDirect
      private$context_internal <- context
      # userdefined_default expected to be defined elsewhere in the package
      private$userdefined <- union(userdefined, userdefined_default)
      private$params_internal <- spec

      if (!is.null(list)) {
        components <- list
        if (is.null(names(components))) {
          names(components) <- paste0("ts", seq_along(components))
        }
        if (is.null(speclist)) {
          spec_list <- list(...)
        } else {
          spec_list <- speclist
        }
      } else {
        components <- list(...)
        if (is.null(names(components)) || "" %in% names(components)) {
          stop("all arguments must be named")
        }
        if (!is.null(speclist)) {
          spec_list <- speclist
        } else {
          # detect and separate potential spec arguments passed in dots via naming convention
          sel_spec <- integer(0)
          if (
            exists(
              "specfun_list",
              envir = asNamespace("persephone3"),
              inherits = FALSE
            )
          ) {
            for (cp in paste0(names(specfun_list), ".")) {
              sel_spec <- c(sel_spec, which(startsWith(names(components), cp)))
            }
            for (cp in p3_spec_names) {
              #p3_spec_names werden auch in helpers.R definiert
              sel_spec <- c(sel_spec, which(startsWith(names(components), cp)))
            }
          }
          # TO DO: Hier abfangen wenn falsche spec-Block-Namen!!!
          # Checken, ob dann eh alle components ts/mts/persephone Objekte
          sel_spec <- unique(sel_spec)
          spec_list <- list()
          if (length(sel_spec) > 0) {
            spec_list <- components[sel_spec]
            components <- components[-sel_spec]
          }
        }
      }

      # perBatch kennt keine Aggregatsreihe, daher gilt method fuer alle Reihen
      components <- lapply(
        components,
        as.persephone,
        method = private$method,
        template = private$template,
        backend = self$backend
      )
      check_component_method(components, private$method)
      private$check_classes(components)
      names(components) <- private$coerce_component_names(components)
      private$tsp_internal <- private$check_time_instances(components)
      self$components <- components

      # apply the same spec updates to all components
      if (exists("spec_list") && length(spec_list) > 0) {
        lapply(self$components, function(node) {
          #args_for_node <- c(list(iterate = TRUE), spec_list)
          # use do.call so we don't rely on ... inside this anonymous function
          # do.call(node$updateParams, args_for_node)
          do.call(node$updateParams, spec_list)
          invisible(NULL)
        })
      }
      invisible(NULL)
    },
    #' @description Fit the batch and record the outcome for each component.
    #' @param verbose Passed to each component's scalar run where applicable.
    #' @param resume If TRUE, reuse successful, current single-series fits from
    #'   the previous run. A changed or replaced component is fitted again.
    #' @param stop_on_error If TRUE, raise an error after all components have
    #'   been attempted. With FALSE, failed slots in the returned list are NULL.
    #' @return A named list of ordinary component outputs, invisibly. See
    #'   `$outcomes` for component-level status and error messages.
    run = function(verbose = FALSE, resume = FALSE, stop_on_error = TRUE) {
      nodes <- self$components
      ids <- names(nodes)
      if (anyDuplicated(ids)) stop("Batch component names must be distinct.", call. = FALSE)
      if (!is.logical(resume) || length(resume) != 1L || is.na(resume) ||
          !is.logical(stop_on_error) || length(stop_on_error) != 1L || is.na(stop_on_error))
        stop("resume and stop_on_error must be TRUE or FALSE.", call. = FALSE)
      stock_single <- vapply(nodes, function(node) {
        class(node)[1L] %in% c("x13Single", "tramoseatsSingle")
      }, logical(1))
      previous <- private$completed
      private$completed <- list()
      private$batch_outcomes <- data.frame(component = ids, status = rep("pending", length(ids)),
        error = rep("", length(ids)), reused = rep(FALSE, length(ids)), stringsAsFactors = FALSE)
      outputs <- plans <- stats::setNames(vector("list", length(nodes)), ids)
      on.exit({
        pending <- private$batch_outcomes$status == "pending"
        private$batch_outcomes$status[pending] <- "interrupted"
        private$batch_outcomes$error[pending] <- "Batch stopped before the result was collected."
      })
      store <- function(i, output, reused = FALSE) {
        force(output)
        batch_check_fitted(nodes[[i]], ids[i])
        private$batch_outcomes$reused[i] <- reused
        outputs[i] <<- list(output)
        private$batch_outcomes$status[i] <- "success"
        if (stock_single[i]) private$completed[[ids[i]]] <- nodes[[i]]
      }
      failed <- function(i, message) {
        private$batch_outcomes$status[i] <- "error"
        private$batch_outcomes$error[i] <- message
      }
      # Older rkalos installations keep their scalar path.
      available <- "fit_batch" %in% getNamespaceExports("rkalos")
      for (i in seq_along(nodes)) {
        node <- nodes[[i]]
        tryCatch({
          if (resume && stock_single[i] &&
              identical(previous[[ids[i]]], node) && !node$is_stale && !is.null(node$output)) {
            store(i, node$output, reused = TRUE)
            next
          }
          if (available && stock_single[i] &&
              is.function(node$prepareBatchFit))
            plans[i] <- list(node$prepareBatchFit())
          if (is.null(plans[[i]])) {
            if (identical(class(node)[1L], "multipleTimeSeries") && "resume" %in% names(formals(node$run))) {
              store(i, node$run(verbose = verbose, resume = resume))
            } else {
              store(i, node$run(verbose = verbose))
            }
          }
        }, error = function(e) failed(i, conditionMessage(e)))
      }
      queued <- which(!vapply(plans, is.null, logical(1)))
      if (length(queued)) {
        fits <- tryCatch(getExportedValue("rkalos", "fit_batch")(
          lapply(plans[queued], "[[", "request")), error = identity)
        for (j in seq_along(queued)) {
          i <- queued[j]
          tryCatch({
            if (inherits(fits, "error")) stop(fits)
            if (!is.null(fits[[j]]$error)) {
              backend_fit_error(simpleError(fits[[j]]$error), nodes[[i]]$ts,
                                nodes[[i]]$method, "native")
            }
            store(i, plans[[i]]$accept(fits[[j]]$value))
          }, error = function(e) failed(i, conditionMessage(e)))
        }
      }
      errors <- private$batch_outcomes$status == "error"
      if (stop_on_error && any(errors))
        stop(paste(ids[errors], private$batch_outcomes$error[errors], sep = ": ", collapse = "\n"),
             call. = FALSE)
      invisible(outputs)
    },
    #' @field components the series of the multiple time series
    components = NULL,
    #' @description print mutliple timeseries to screen
    print = function() {
      tbl <- private$printTable()
      if (all(!tbl$run)) {
        tbl <- tbl[, 1:3]
      }
      print(tbl, right = FALSE, row.names = FALSE)
    },
    #' @description iterate over all components
    #' @details this function is similar to `lapply()` in the sense that it
    #'   can be used to apply a function to several persephone objects
    #'   simultaniusely
    #' @param fun a function that takes a persephone object as a parameter
    #' @param asTable if true, the return value of this method will be coerced
    #'   to a data.frame
    #' @param component the id of the component
    #' @param unnest if `asTable = FALSE`, converts the return value from a
    #'   nested list into a flat list
    iterate = function(fun, asTable = FALSE, component = "", unnest = FALSE) {
      if (component != "") {
        root <- self$getComponent(component)
        return(root$iterate(fun, asTable))
      }
      comp <- lapply(
        self$components,
        function(component) {
          component$iterate(fun)
        }
      )

      private$convert_list(comp, asTable, unnest)
    },
    #' @description extract a component series
    #' @param componentId the id of a component
    getComponent = function(componentId) {
      if (!componentId %in% names(self$components)) {
        stop(componentId, " not found.")
      }
      self$components[[componentId]]
    },
    #' @description change all or some parameters of components
    #' @details this functions provides the possibility to update
    #' parameters of one or more persephone single objects
    #'
    #' @param component character vector with names of the components
    #' for which the parameters should be changed. If NULL (default) the
    #' parameters of all components will be changed
    #' @param ... named arguments to be changed
    updateParams = function(component = NULL, ...) {
      if (!is.null(component) && (!is.character(component) || !length(component) ||
          anyNA(component) || anyDuplicated(component) ||
          any(!component %in% names(self$components)))) {
        stop("'component' must name existing, distinct batch components.", call. = FALSE)
      }
      targets <- if (is.null(component)) self$components else self$components[component]
      for (node in targets) node$clone(deep = TRUE)$updateParams(...)
      for (node in targets) node$updateParams(...)
      invisible(NULL)
    },
    #' @description Generate a table for the eurostat quality report
    #' @param component (optional) a sub-component to create the report for
    #' @param ... additional arguments for the generate qr table function
    generateQrTable = function(component = "", ...) {
      if (component != "") {
        self$getComponent(component)$generateQrTable(...)
      } else {
        self$iterate(generate_Qr_List, asTable = TRUE)
      }
    }
  ),
  # ---- Active Bindings ----
  active = list(
    #' @field outcomes Component names, status, error messages and reuse indicators for the latest run.
    outcomes = function() private$batch_outcomes,
    #' @field specification Canonical specifications of the component series.
    specification = function() lapply(self$components, function(x) x$specification),
    #' @field result Canonical results of the component series.
    result = function() lapply(self$components, function(x) x$result),
    #' @field is_stale Whether any component's settings changed since fitting.
    is_stale = function() any(vapply(self$components, function(x) x$is_stale, logical(1))),
    #' @field ts the time series (inherited from persephone)
    ts = function() {
      lapply(self$components, function(x) x$ts)
    },
    #' @field adjusted results from the seasonal adjustment
    adjusted = function() {
      lapply(self$components, function(x) x$adjusted)
    },
    #' @field params of all components
    params = function() {
      lapply(self$components, function(x) x$params)
    },
    #' @field forecasts get forecasts
    forecasts = function() {
      lapply(self$components, function(x) x$forecasts)
    }
  ),
  # ---- Private Methods ----
  private = list(
    batch_outcomes = NULL,
    completed = list(),
    deep_clone = function(name, value) {
      # R6's default deep clone does not descend into lists of R6 objects.
      if (name == "components") return(lapply(value, function(x) x$clone(deep = TRUE)))
      if (name == "completed") return(list())
      if (inherits(value, "R6")) return(value$clone(deep = TRUE))
      value
    },
    template = NULL, # one of c("rsa3", "rsa0", "rsa1", "rsa2c", "rsa4", "rsa5c")
    method = NULL, # one of c("tramoseats","x13")
    spec_list = NULL,
    spec = NULL, # rjd3 spec object (if used directly)
    context_internal = NULL,
    userdefined = NULL,

    check_classes = function(components) {
      lapply(components, function(component) {
        stopifnot(is.persephone(component))
      })
    },
    printTable = function() {
      self$iterate(printDiagnostics, asTable = TRUE)
    },
    check_time_instances = function(components) {
      tsps <- lapply(components, function(component) {
        component$tsp
      })
      if (length(unique(tsps)) != 1) {
        stop("All components need to have the same time instances")
      }
      tsps[[1]]
    },
    coerce_component_names = function(components) {
      lapply(seq_along(components), function(i) {
        parname <- names(components)[i]
        if (!is.null(parname) && parname != "") {
          return(parname)
        } else {
          stop("all components in 'multipleTimeSeries' must be named")
        }
      })
    } #,
  )
)

# Inspect the fits that this node's run method actually requires. In grouped
# hierarchies the aggregate fits live alongside the leaf fits in components.
batch_check_fitted <- function(node, path) {
  check_result <- function(result, name) {
    code <- result$status$code
    if (!identical(code, "success"))
      stop(name, " returned seasonal adjustment status ", code %||% "unknown", ".", call. = FALSE)
  }
  if (inherits(node, "persephoneSingle")) {
    check_result(node$result, path)
  } else if (identical(class(node)[1L], "hierarchicalTimeSeries")) {
    mode <- node$adjustmentMode
    # Old serialized objects predate the public fitting-mode accessor.
    if (is.null(mode)) mode <- environment(node$run)$private$adjustment
    indirect_only <- identical(mode, "indirect")
    if (is.null(node$groups)) {
      if (!indirect_only) check_result(node$result, path)
      for (name in names(node$components))
        batch_check_fitted(node$components[[name]], paste(path, name, sep = "/"))
    } else {
      results <- node$result
      required <- names(results)
      if (indirect_only) required <- setdiff(required, node$getSeries(aggregates = TRUE))
      for (name in required) check_result(results[[name]], paste(path, name, sep = "/"))
    }
  }
  invisible(NULL)
}

#' Define a multiple time series
#'
#' Combine mutliple objects of persephone objects into a new persephone batch object.
#' On the resulting objects, you can perform seasonal adjustment.
#'
#' @param ... one or more objects which are either of class persephone or
#'  can be coerced to persephone objects with asPersephone. If more than
#'  one element is supplied, the underlying time series must have the same
#'  time instances. All elements supplied in ... must be named.
#'
#'  In addition to the ts/mts/persephone objects,
#'  `...` accepts arguments for customizing the model specifications as alternative input to speclist.
#'  These are passed to the rjd3 specification functions internally.
#' @param list a list of persephone objects as alternative input to `...`. This
#'   argument can also handle mts objects.
#' @param method specifies the method to be used for the direct adjustment of
#'   the aggregate series, i.e. "tramoseats" or "x13".
#' @param template the name of the predefined specification template, passed
#' as the `name` argument to [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()].
#' Must be one of:
#' `"rsa0"`, `"rsa1"`, `"rsa2c"`, `"rsa3"`, `"rsa4"`, `"rsa5c"` for x13
#' `"rsafull"`, `"rsa0"`, `"rsa1"`, `"rsa2"`, `"rsa3"`, `"rsa4"`, `"rsa5"` for tramoseats.
#' Defaults to `"rsa3"`. Native X-13 also accepts `"restricted"` with fixed seasonal filters and trend length.
#' @param context a list of external regressors (calendar or other) to be used for estimation,
#' passed as the `context` argument of [rjd3x13::x13_fast()] or [rjd3tramoseats::tramoseats_fast()]..
#' @param userdefined a character vector of user-defined variables to be included in the output,
#' passed as the `userdefined` argument to [rjd3x13::x13_fast()] or
#' [rjd3tramoseats::tramoseats_fast()].
#' @param speclist a list of additional arguments for customizing the model specifications,
#' passed to the rjd3 specification functions internally. As alternative input to `...`.
#' @param backend Backend for newly created components; existing objects retain their backend.
#' The shorthands `outliers` and `arima` described in [perX13()] are accepted
#' as well and reach all components.
#' @param spec a model specification object of class JD3_X13_SPEC or JD3_TRAMOSEATS_SPEC
#' @export
perBatch <- function(
  ...,
  list = NULL,
  method = c("tramoseats", "x13"),
  template = "rsa3",
  context = NULL,
  userdefined = NULL,
  speclist = NULL,
  spec = NULL,
  backend = NULL
) {
  multipleTimeSeries$new(
    ...,
    list = list,
    method = method,
    template = template,
    context = context,
    userdefined = userdefined,
    speclist = speclist,
    spec = spec,
    backend = backend
  )
}
