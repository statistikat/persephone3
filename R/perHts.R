#' R6 Class for hierarchical time series
#'
#' @description Combine mutliple objects of persephone objects into a new
#'   hierachical persephone object. On the resulting time series the user can perform direct and
#'   indirect seasonal adjustments.
#' @examples
#' \dontrun{
#' objX13 <- perX13(AirPassengers, "rsa3")
#'
#' # change parameters for all series (iterate = TRUE)
#' ht <- perHts(a = objX13, b = objX13, method = "x13", template = "rsa0",
#'             automdl.enabled = FALSE,
#'             arima.p = 1, arima.d = 2, arima.q = 0,
#'             arima.bp = 1, arima.bd = 1, arima.bq = 0,
#'             iterate = TRUE)
#'
#' ht$run()
#' ht
#'
#' # change parameters only for aggregate series (iterate = FALSE)
#' ht2 <- perHts(a = ht, b = objX13, method = "x13", template = "rsa0",
#'              transform.fun = "Log", transform.adjust = NA,
#'              easter.enabled = TRUE,
#'              outliers = c("AO1953.7", "LS1954.6"),
#'              iterate = FALSE)
#' ht2$run()
#' ht2
#' }
#' @export
hierarchicalTimeSeries <- R6::R6Class(
  "hierarchicalTimeSeries",
  inherit = multipleTimeSeries,
  # ---- Public Methods ----
  public = list(
    #' @description create a new hierarchical time series
    #' @param ... one or more objects which are either of class persephone or
    #'  can be coerced to persephone objects with asPersephone. If more than
    #'  one element is supplied, the underlying time series must have the same
    #'  time instances. All elements supplied in ... must be named.
    #'
    #'  In addition to the ts/mts/persephone objects,
    #'  `...` accepts arguments for customizing the model specifications as alternative input to speclist.
    #'  These are passed to the rjd3 specification functions internally.
    #' @param list a list of persephone objects as alternative input to `...`.
    #'   This argument can also handle mts objects
    #' @param method specifies the method to be used for the direct adjustment
    #'   of the aggregate series. tramoseats or x13
    #' @param template the name of the predefined specification template, passed
    #' as the `name` argument to [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()].
    #' Must be one of:
    #' `"rsa0"`, `"rsa1"`, `"rsa2c"`, `"rsa3"`, `"rsa4"`, `"rsa5c"` for x13
    #' `"rsafull"`, `"rsa0"`, `"rsa1"`, `"rsa2"`, `"rsa3"`, `"rsa4"`, `"rsa5"` for tramoseats.
    #' Defaults to `"rsa3"`.
    #' @param context passed as the `context` argument of [rjd3x13::x13_fast()] or
    #'   [rjd3tramoseats::tramoseats_fast()], a list of external regressors (calendar or other) to be used for estimation.
    #' @param userdefined passed as the userdefined argument to x13_fast() or
    #'   tramoseats_fast()
    #' @param speclist a list of additional arguments for customizing the model specifications,
    #' passed to the rjd3 specification functions internally. As alternative input to `...`.
    #' @param spec a model specification object of class JD3_X13_SPEC or JD3_TRAMOSEATS_SPEC
    #'   returned by [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()].
    #' @param backend Backend for the aggregate and new components; existing objects retain theirs.
    #' @param aggregate_name Optional nonblank display label for the top aggregate.
    #'   Use only without `groups`. Component paths and reconciliation keys stay unchanged.
    #' @param weights either a vector if the same weight is used for all time
    #'   points or a list of ts objects or a mts object if the weight varies
    #'   for different time points. They must have the same length as the
    #'   number of components. Without weights, components are summed. With
    #'   weights, aggregation is a weighted mean. Named inputs are aligned by
    #'   component name. A short weight series must cover the first observation;
    #'   its final value is carried forward only after its last supplied period.
    #'   Parent weights can be inherited as sums of weighted child groups.
    #' @param groups named list that defines the aggregation structure: one
    #'   entry per aggregate series with the names of its sub-series, e.g.
    #'   `list(C20_21 = c("C20", "C21"), C = c("C20", "C21", "C22"))`. All
    #'   series (the sub-series and the aggregates) have to be supplied in
    #'   `...`/`list`. Aggregates are always built from their leaf series, so
    #'   an aggregate that is itself a sub-series of another aggregate is
    #'   replaced by its own sub-series; pass only the series that should be
    #'   aggregated directly to get another structure.
    #' @param td trading day regressors, see [perTd()] and the `td` argument of
    #'   [perX13()]. Either a single regressor set (a calendar, precomputed
    #'   regressors, the output of [genTd()] or a [td_context()] list) that is
    #'   used for all series, or a named list of them with one entry per series.
    #'   Sub-series that are not named in the list are adjusted without
    #'   user-defined trading day regressors.
    #' @param user further user-defined regressors of the regression model (no
    #'   trading days), see the `user` argument of [perX13()]. Either a single
    #'   set of regressors (a `ts`/`mts` object or a named list of them) used
    #'   for the aggregate series and all sub-series, or a named list with one
    #'   set per series. As in `td`, the names of the list are read as series
    #'   names when one of them names a series.
    #' @param cl_weights chain linking factors of the chain linked series, an
    #'   `mts` object with one column per series (or a named list of `ts`
    #'   objects). The factors are the levels of the chain linking, i.e. the
    #'   chain linked series is the unchained series multiplied by its factor.
    #'   Series without a column are treated as not chain linked (factor 1).
    #' @param ref_year the base year the indirectly adjusted chain linked
    #'   aggregates are re-referenced to (their mean in this year is set to 100).
    #'   Required when `cl_weights` is given.
    #' @param adjustment how the aggregate series are adjusted: `"both"` (the
    #'   default) performs the direct and the indirect adjustment, `"direct"`
    #'   only the direct adjustment and `"indirect"` only the indirect one (the
    #'   seasonal adjustment of the aggregate series themselves is skipped,
    #'   which saves a lot of computing time for many aggregates).
    #' @param iterate logical, if TRUE apply the given ... spec/params also to all components.
    #'   For plain ts/mts components, method and template are inherited only if iterate is TRUE.
    initialize = function(
      ...,
      list = NULL,
      method = c("tramoseats", "x13"),
      template = NULL,
      context = NULL,
      userdefined = NULL,
      spec = NULL,
      weights = NULL, groups = NULL, td = NULL, user = NULL, cl_weights = NULL,
      ref_year = NULL, adjustment = c("both", "direct", "indirect"),
      iterate = TRUE,
      speclist = NULL,
      backend = NULL,
      aggregate_name = NULL
    ) {
      if (!is.null(aggregate_name)) {
        if (!is.null(groups))
          stop("Use the names in 'groups' instead of 'aggregate_name' for grouped hierarchies.",
               call. = FALSE)
        if (!is.character(aggregate_name) || length(aggregate_name) != 1L ||
            !is.null(dim(aggregate_name)) || is.na(aggregate_name) ||
            !nzchar(trimws(aggregate_name)))
          stop("'aggregate_name' must be one nonblank string or NULL.", call. = FALSE)
        private$aggregate_label <- unname(aggregate_name)
      }
      private$adjustment <- match.arg(adjustment)
      self$indirect <- switch(private$adjustment, direct = FALSE, indirect = TRUE, NA)
      if (stats::is.mts(list)) list <- setNames(lapply(seq_len(NCOL(list)), function(i) list[, i]), colnames(list))
      private$method <- match.arg(method)
      private$backend_internal <- resolve_backend(backend)
      # template default and validation depending on method
      if (missing(template) || is.null(template)) {
        template <- "rsa3"
      }
      if (self$backend == "native") backend_native_check_template(template, private$method)
      else check_template(template, private$method)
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

      # Nur wenn iterate = TRUE gilt die Konfiguration der Aggregatsreihe auch
      # fuer die Subreihen; sonst erhalten rohe ts-Objekte die Paket-Defaults.
      if (isTRUE(iterate)) {
        components <- lapply(
          components,
          as.persephone,
          method = private$method,
          template = private$template,
          backend = self$backend
        )
        check_component_method(components, private$method, iterate)
      } else {
        components <- lapply(components, as.persephone, backend = self$backend)
      }
      private$check_classes(components)
      names(components) <- private$coerce_component_names(components)
      if (!is.null(groups)) {
        if (any(vapply(components, inherits, logical(1), "hierarchicalTimeSeries")))
          stop("Grouped hierarchies require single series components.", call. = FALSE)
        private$init_groups(components, groups, weights, td, user, cl_weights, ref_year, spec_list, iterate)
        return(invisible(NULL))
      }
      private$tsp_internal <- private$check_time_instances(components)
      self$components <- components
      self$weights <- hts_prepare_weights(components, weights)
      private$ts_internal <- private$aggregate(components, self$weights)
      # Public fields remain readable for compatibility. Reconstruct a hierarchy
      # to change aggregation inputs; otherwise a cached direct fit can refer to
      # different data from the displayed indirect aggregate.
      private$aggregation_signature <- list(
        names = names(components), weights = self$weights,
        series = lapply(components, function(x) x$ts))

      series_ids <- c(names(components), "aggregate")
      td_values <- private$td_list(td, series_ids)
      user_values <- private$user_list(user, series_ids)
      private$apply_td(components, td_values, names(components))
      private$apply_user(components, user_values, names(components))
      request <- prepare_external_regressors(private$ts_internal, self$method, self$backend,
        td_values$aggregate, user_values$aggregate, context, spec_list)
      private$context_internal <- request$context
      # create/initialise spec for aggregate series using updateFun
      private$params_internal <- private$updateFun(
        name = private$template,
        freq = frequency(private$ts_internal),
        init_spec = private$params_internal,
        spec_list = request$changes
      )

      if (length(request$vars))
        private$params_internal <- spec_add_usrdefvars(private$params_internal, request$vars)
      # If requested, also apply the same ... updates to all components
      # if (isTRUE(iterate)) {
      #   lapply(self$components, function(node) {
      #     # call each component's updateParams with the same named args from ...
      #     # components are persephone objects and expected to accept updateParams(...)
      #     node$updateParams(...)
      #     invisible(NULL)
      #   })
      # }
      # If requested, also apply the same spec updates to all components
      if (isTRUE(iterate) && exists("spec_list") && length(spec_list) > 0) {
        lapply(self$components, function(node) {
          args_for_node <- c(list(iterate = TRUE), spec_list)
          # use do.call so we don't rely on ... inside this anonymous function
          do.call(node$updateParams, args_for_node)
          invisible(NULL)
        })
      }
      invisible(NULL)
    },

    #' @description run the model
    #' @param verbose if `FALSE` (the default), the results of the run will
    #'   be returned invisibly
    run = function(verbose = FALSE) {
      if (!is.null(private$struct)) return(private$run_groups(verbose))
      private$check_aggregation_inputs()
      ## indirect: run child components first (they fill their own outputs)
      lapply(self$components, function(component) {
        component$run(verbose = verbose)
      })
      ## direct: run aggregate using private$ts_internal (aggregated series)
      ts_to_run <- if (!is.null(self$ts)) self$ts else private$ts_internal
      if (private$adjustment != "indirect") private$runDirect(ts_to_run)
      invisible(NULL)
    },

    #' @field components The subseries. Reconstruct the hierarchy to replace
    #'   components; changing model settings or direct/indirect choices is allowed.
    components = NULL,
    #' @field groups Named list of aggregate definitions.
    groups = NULL,
    #' @field cl_weights Chain-link factors by series.
    cl_weights = NULL,
    #' @field ref_year Reference year for chain-linked aggregates.
    ref_year = NULL,
    #' @field weights Aligned weights for weighted means (NULL for sums).
    #'   Reconstruct the hierarchy to change weights after construction.
    weights = NULL,
    #' @field indirect whether to use direct or indirect adjustment
    indirect = NA,

    #' @description Return quality diagnostics for the hierarchy. When
    #'   `aggregate_name` is set, `label` gives the display names and
    #'   `component` retains the paths used by `getComponent()`.
    qualityTable = function() {
      tbl <- private$agg_table(self$iterate(printDiagnostics, asTable = TRUE))
      if (!is.null(self$aggregate_name)) {
        tbl$label <- hts_display_labels(tbl$component, self$aggregate_name)
        tbl <- tbl[c("component", "label", setdiff(names(tbl), c("component", "label")))]
      }
      tbl
    },
    #' @description Print the hierarchy.
    print = function() {
      tbl <- private$print_table()
      tbl$component <- hts_display_labels(tbl$component, self$aggregate_name)
      if (all(!tbl$run)) {
        tbl <- tbl[, 1:4]
      } # hier 1:3 wenn class statt method + type
      print(tbl, right = FALSE, row.names = FALSE)
    },

    #' @description iterate over all components
    #' @details this function is similar to `lapply()` in the sense that it
    #'   can be used to apply a function to several persephone objects
    #'   simultaneously
    #' @param fun a function that takes a persephone object as a parameter
    #' @param asTable if true, the return value of this method will be coerced
    #'   to a data.frame
    #' @param component the id of the component
    #' @param unnest if `asTable = FALSE`, converts the return value from a
    #'   nested list into a flat list
    iterate = function(fun, asTable = FALSE, component = "", unnest = FALSE) {
      # browser()
      if (component != "") {
        root <- self$getComponent(component)
        return(root$iterate(fun, asTable))
      }
      if (!is.null(private$struct)) {
        # groups mode: every series is a component and is visited exactly once
        res <- lapply(self$components, function(node) {
          list(value = fun(node))
        })
        return(private$convert_list(res, asTable, unnest))
      }
      # Ergebnisse der Komponenten (jede Komponente liefert ihre eigene iterate-Ausgabe)
      comp <- lapply(
        self$components,
        function(component) {
          component$iterate(fun)
        }
      )

      # Ergebnis für die Aggregatsreihe (fun applied to this HTS object)
      agg <- list(value = fun(self))

      # kombiniere Aggregate + Komponenten (keine doppelte Verwendung von super$iterate)
      res <- c(agg, comp)

      private$convert_list(res, asTable, unnest)
    },
    #' @description extract a component series
    #' @param componentId the id of a component
    #' @description names of the series of the object
    #' @param aggregates if TRUE, only the names of the aggregate series
    getSeries = function(aggregates = FALSE) {
      if (is.null(private$struct)) {
        return(names(self$components))
      }
      if (aggregates) {
        return(private$struct$aggregates)
      }
      names(self$components)
    },

    #' @description the directly adjusted aggregate series
    #' @param agg the name of an aggregate series (`groups` mode). If it is
    #'   omitted, the single aggregate of the object is returned.
    getAdjustedDirect = function(agg = NULL) {
      if (is.null(agg)) {
        return(self$adjustedDirect)
      }
      private$check_agg(agg)
      self$components[[agg]]$adjusted
    },

    #' @description the indirectly adjusted aggregate series (the chain linking
    #'   factors and the re-referencing are taken into account if they are given)
    #' @param agg the name of an aggregate series (`groups` mode). If it is
    #'   omitted, the single aggregate of the object is returned.
    getAdjustedIndirect = function(agg = NULL) {
      if (is.null(agg)) {
        return(self$adjustedIndirect)
      }
      private$check_agg(agg)
      private$indirect_agg(agg, "adjusted")
    },

    #' @description Reconcile observed directly adjusted levels in an additive
    #'   hierarchy. The least-squares adjustment minimizes the sum of squared
    #'   changes across all series in their original units at each period,
    #'   subject to the summation constraints and selected fixed totals.
    #' @param fixed Names of aggregates to keep at their directly adjusted
    #'   levels, or a named list of dated, published aggregate series to hold
    #'   fixed instead. The default fixes the root totals. Use `character()`
    #'   to let every series move. See `$directHierarchy` for the node names.
    #' @return A list with observed `direct` and `reconciled` level matrices,
    #'   signed `movement` (reconciled minus direct), the `fixed` aggregates,
    #'   `groups`, and `diagnostics` comparing residual seasonality before and
    #'   after reconciliation. Each matrix is a dated time series. The fitted
    #'   model objects keep their original direct and indirect estimates.
    reconcile = function(fixed = NULL) {
      hts_reconcile(self$directHierarchy, fixed)
    },

    #' @description the unchained indirectly adjusted aggregate series, i.e. the
    #'   indirectly adjusted aggregate before it is chain linked again (step 3 of
    #'   the indirect adjustment of chain linked series)
    #' @param agg the name of an aggregate series
    getUnchainedIndirect = function(agg = NULL) {
      if (is.null(agg)) {
        stop(
          "'agg' is needed: the unchained aggregate is only defined in ",
          "'groups' mode",
          call. = FALSE
        )
      }
      private$check_agg(agg)
      private$indirect_agg(agg, "unchained")
    },

    #' @description the indirectly adjusted forecasts of the aggregate series
    #' @param agg the name of an aggregate series (`groups` mode). If it is
    #'   omitted, the single aggregate of the object is returned.
    getForecastsIndirect = function(agg = NULL) {
      if (is.null(agg)) {
        return(self$forecastsIndirect)
      }
      private$check_agg(agg)
      private$indirect_agg(agg, "forecasts")
    },

    #' @description Extract the component at a path.
    #' @param componentId Path of the component.
    getComponent = function(componentId) {
      if (length(componentId) == 0 || componentId == "") {
        return(self)
      }
      if (!is.null(private$struct) && !componentId %in% names(self$components))
        stop("component not found: ", componentId, call. = FALSE)
      component_path <- strsplit(componentId, "/")[[1]]
      direct_child <- component_path[1]
      if (length(component_path) == 1) {
        return(self$components[[direct_child]])
      }
      rest <- paste(component_path[-1], collapse = "/")
      self$components[[direct_child]]$getComponent(rest)
    },

    #' @description change parameters of components or aggregate
    #' @param component character scalar name of the component to change; if empty, operate on aggregate
    #' @param iterate logical: if TRUE, apply parameter changes to all components recursively
    #' @param template Replacement template, or NULL for incremental changes.
    #' @param spec Complete replacement specification; mutually exclusive with template.
    #' @param context Replacement regressor/calendar context when supplied.
    #' @param userdefined Replacement additional output requests when supplied.
    #' @param speclist list with named arguments to be changed
    #' @param ... named arguments to be changed (spec options forwarded to updateFun)
    updateParams = function(
      component = "", iterate = TRUE, speclist = NULL, ...,
      template = NULL, spec = NULL, context = NULL, userdefined = NULL, td = NULL, user = NULL
    ) {
      if (!is.character(component) || length(component) != 1L || is.na(component)) {
        stop("'component' must be a single path.", call. = FALSE)
      }
      if (!is.logical(iterate) || length(iterate) != 1L || is.na(iterate)) {
        stop("'iterate' must be TRUE or FALSE.", call. = FALSE)
      }
      changes <- specification_changes(speclist, list(...))
      validate_update_context(context, userdefined)
      args <- list(template = template, spec = spec, speclist = changes, iterate = iterate)
      if (!missing(context)) args$context <- context
      if (!missing(userdefined)) args$userdefined <- userdefined
      # Keep explicit NULL values so contexts and optional outputs can be cleared.
      if (!missing(context) && is.null(context)) args["context"] <- list(NULL)
      if (!missing(userdefined) && is.null(userdefined)) args["userdefined"] <- list(NULL)
      args$td <- td
      args$user <- user
      if (nzchar(component)) {
        root <- self$getComponent(component)
        if (is.null(root)) stop("Unknown component: ", component, call. = FALSE)
        do.call(root$updateParams, args)
        return(invisible(NULL))
      }
      ids <- names(self$components)
      td_values <- private$td_list(td, c(ids, "aggregate"))
      user_values <- private$user_list(user, c(ids, "aggregate"))
      update_nodes <- function(nodes, preflight) {
        for (nm in names(nodes)) {
          node <- nodes[[nm]]
          opts <- args
          opts$td <- td_values[[nm]]
          opts$user <- user_values[[nm]]
          if (preflight) node <- node$clone(deep = TRUE)
          do.call(node$updateParams, opts)
        }
      }
      if (!is.null(private$struct)) {
        nodes <- if (iterate) self$components else self$components[private$root_aggregates()]
        update_nodes(nodes, TRUE)
        update_nodes(nodes, FALSE)
        private$agg_list <- NULL
        return(invisible(NULL))
      }
      request <- prepare_external_regressors(private$ts_internal, self$method, self$backend,
        td_values$aggregate, user_values$aggregate, if (missing(context)) private$context_internal else context, changes)
      proposed <- prepare_specification_update(
        private$params_internal, self$method, frequency(private$ts_internal),
        self$backend, template, spec, request$changes, series = private$ts_internal)
      # Preflight clones to avoid partially changing a hierarchy when a later
      # node rejects an option. Real component identities are preserved.
      if (iterate) update_nodes(self$components, TRUE)
      if (length(request$vars)) proposed <- spec_add_usrdefvars(proposed, request$vars)
      private$params_internal <- proposed
      if (!is.null(template)) private$template <- template
      if (!is.null(spec)) private$template <- NULL
      private$context_internal <- request$context
      if (!missing(userdefined)) private$userdefined <- union(userdefined, userdefined_default)
      if (iterate) update_nodes(self$components, FALSE)
      invisible(NULL)
    },

    #' @description Generate a table for the eurostat quality report
    #' @param component (optional) a sub-component to create the report for
    generateQrTable = function(component = "") {
      self$iterate(generate_Qr_List, asTable = TRUE, component = component)
    }
  ),

  # ---- Active Bindings ----
  active = list(
    #' @field aggregate_name Read-only display label for the top aggregate, or `NULL`.
    aggregate_name = function() private$aggregate_label,
    #' @field directHierarchy Observed directly adjusted series, summation
    #'   groups and root aggregate names for a fitted additive hierarchy.
    #'   Nested nodes use slash-separated paths. Weighted means and
    #'   chain-linked series require their own aggregation conventions.
    directHierarchy = function() {
      if (any(!vapply(private$group_weights, is.null, logical(1))) ||
          !is.null(self$weights) || !is.null(private$cl_factors))
        stop("Reconciliation requires sums in common units. This hierarchy uses weights or chain linking.",
             call. = FALSE)
      if (self$is_stale) stop("Run the hierarchy again after changing its model settings.", call. = FALSE)
      if (!is.null(private$struct)) {
        groups <- private$struct$reconciliation_groups
        return(list(series = lapply(self$components, hts_direct_observed),
                    groups = groups, roots = setdiff(names(groups), unlist(groups, use.names = FALSE))))
      }
      hts_direct_tree(self, self$components)
    },
    #' @field adjustmentMode The configured fitting mode ("both", "direct" or
    #'   "indirect"). Indirect-only hierarchies skip direct aggregate fits.
    adjustmentMode = function() private$adjustment,
    #' @field specification Canonical specification for the direct aggregate.
    specification = function() {
      new_backend_spec(self$method, private$template, frequency(private$ts_internal),
                       private$params_internal, self$backend)
    },
    #' @field result Canonical result of the direct aggregate fit.
    result = function() {
      if (!is.null(private$struct)) return(lapply(self$components, function(x) x$result))
      private$result_internal
    },
    adjustedDirect = function() {
      if (!is.null(private$struct)) return(lapply(self$components[private$struct$aggregates], function(x) x$adjusted))
      super$adjustedDirect
    },
    forecastsDirect = function() {
      if (!is.null(private$struct)) return(lapply(self$components[private$struct$aggregates], function(x) x$forecasts))
      super$forecastsDirect
    },
    #' @field is_stale Whether the direct aggregate or a component fit has stale settings.
    is_stale = function() {
      private$check_aggregation_inputs()
      (!is.null(private$output_internal) &&
         !identical(private$fit_signature, private$current_signature())) || super$is_stale
    },
    #' @field ts the aggregated time series
    ts = function() {
      if (!is.null(private$struct)) {
        roots <- private$root_aggregates()
        if (length(roots) == 1L) {
          return(self$components[[roots]]$ts)
        }
        return(do.call(
          "cbind",
          lapply(roots, function(r) self$components[[r]]$ts)
        ))
      }
      private$check_aggregation_inputs()
      private$ts_internal
    },
    #' @field params of all components and the aggregated series
    params = function() {
      if (!is.null(private$struct)) {
        return(lapply(self$components, function(node) node$params))
      }
      c(list(aggregate = private$params_internal), super$params)
    },
    # # ' @field methodDirect SA method used for the aggregated series
    # methodDirect = function() {
    #   private$method
    # },
    #' @field paramsDirect params of the aggregated series
    paramsDirect = function() {
      if (!is.null(private$struct)) {
        roots <- private$root_aggregates()
        if (length(roots) == 1L) {
          return(self$components[[roots]]$params)
        }
        return(lapply(roots, function(r) self$components[[r]]$params))
      }
      private$params_internal
    },

    #' @field adjustedIndirect results from the indirect adjustment where
    #'   all components are adjusted and then aggregated
    adjustedIndirect = function() {
      if (!is.null(private$struct)) {
        return(stats::setNames(
          lapply(
            private$struct$aggregates,
            function(agg) private$indirect_agg(agg, "adjusted")
          ),
          private$struct$aggregates
        ))
      }
      private$check_aggregation_inputs()
      if (!all(vapply(self$components, function(x) !is.null(x$adjusted), logical(1)))) return(NULL)
      private$aggregate(
        self$components,
        self$weights,
        which = "adjustedIndirect"
      )
    },

    #' @field adjusted results from the seasonal adjustment
    adjusted = function() {
      if (!is.null(private$struct)) {
        if (identical(private$adjustment, "direct")) {
          return(self$adjustedDirect)
        }
        return(self$adjustedIndirect)
      }
      private$check_aggregation_inputs()
      if (is.na(self$indirect)) {
        warning(
          "The decision between direct and indirect adjustment was not recorded yet. \nDirect adjustment is returned."
        )
      } else if (self$indirect) {
        return(private$adjusted_indirect_one_step())
      }
      return(self$adjustedDirect)
    },

    #' @field forecasts Forecast contract for the chosen direct/indirect result.
    #'   Indirect y/t/sa forecasts aggregate level series. s/i/cal are aggregated
    #'   only for additive decompositions. Cross-component uncertainty remains
    #'   unavailable without covariance; see the contract's availability table.
    forecasts = function() {
      private$check_aggregation_inputs()
      if (is.null(private$output_internal)) return(NULL)
      if (is.na(self$indirect)) {
        warning(
          "The decision between direct and indirect adjustment was not recorded yet. \nDirect forecasts are returned."
        )
      } else if (self$indirect) {
        return(private$forecasts_indirect_one_step())
      }
      return(self$forecastsDirect)
    },

    #' @field forecastsIndirect Forecast contract from fully indirect leaf
    #'   adjustment, preserving each hierarchy level's aggregation weights.
    forecastsIndirect = function() {
      if (!is.null(private$struct)) {
        return(lapply(
          private$struct$aggregates,
          function(agg) private$indirect_agg(agg, "forecasts")
        ))
      }
      private$check_aggregation_inputs()
      if (is.null(private$output_internal)) {
        return(NULL)
      }
      aggregate_component_forecasts(self$components, self$weights, fully_indirect = TRUE)
    }
  ),

  # ---- Private Methods ----
  private = list(
    aggregate_label = NULL,
    adjustment = "both", # one of c("both", "direct", "indirect")
    # groups mode
    struct = NULL, # list(aggregates = , leaves = ) of the groups argument
    group_weights = NULL, # list of weights, one entry per aggregate
    cl_factors = NULL, # list of chain linking factors, one entry per series
    ref_year_cl = NULL, # base year of the indirect aggregates
    agg_list = NULL, # cache of the indirect aggregates

    # -----------------------------------------------------------------------
    # groups mode
    # -----------------------------------------------------------------------
    init_groups = function(components, groups, weights, td, user, cl_weights,
                           ref_year, spec_list, iterate) {
      series <- names(components)
      if (anyDuplicated(series)) {
        stop("all series must have unique names", call. = FALSE)
      }
      struct <- cl_groups_structure(groups, series)
      struct$reconciliation_groups <- groups
      # cl_groups_structure() has checked that every aggregate and every
      # sub-series is one of the supplied series
      self$components <- private$topological_nodes(components, struct)
      private$struct <- struct
      self$groups <- groups
      private$ref_year_cl <- private$check_ref_year(ref_year, cl_weights)
      private$cl_factors <- cl_factor_list(cl_weights, series)
      self$cl_weights <- cl_weights
      self$ref_year <- ref_year
      private$group_weights <- private$check_group_weights(
        weights,
        struct,
        self$components
      )
      # for one single aggregate the weights are kept in the public field as
      # in the classic mode
      self$weights <- if (length(struct$aggregates) == 1L &&
                          !is.null(private$group_weights)) {
        private$group_weights[[1L]]
      } else {
        NULL
      }
      private$tsp_internal <- private$check_time_instances(self$components)
      # the base year must lie inside the span of the series (tsp_internal is
      # the tsp vector c(start, end, frequency))
      if (!is.null(private$ref_year_cl)) {
        years <- floor(private$tsp_internal[1]):floor(private$tsp_internal[2])
        if (!private$ref_year_cl %in% years) {
          stop(
            "ref_year ", private$ref_year_cl, " is outside the span of the ",
            "series (", years[1], "-", utils::tail(years, 1), ")",
            call. = FALSE
          )
        }
      }

      # trading day regressors and the specification for every series
      private$apply_td(self$components, private$td_list(td, series), series)
      private$apply_user(self$components, private$user_list(user, series), series)
      if (!is.null(spec_list) && length(spec_list) > 0) {
        # as in the classic mode, the specification changes reach all series
        # only if iterate is TRUE, otherwise they apply to the aggregates only
        targets <- if (isTRUE(iterate)) {
          self$components
        } else {
          self$components[struct$aggregates]
        }
        lapply(targets, function(node) {
          do.call(node$updateParams, c(list(iterate = TRUE), spec_list))
          invisible(NULL)
        })
      }
      invisible(NULL)
    },

    # the series ordered such that every aggregate comes before the aggregates
    # it is a sub-series of (which never happens: aggregates are built from
    # leaves only), so the order of the leaves of an aggregate is respected
    topological_nodes = function(components, struct) {
      aggs <- struct$aggregates
      # an aggregate may not be a sub-series of another aggregate (they are
      # built from their leaves), so the only ordering condition is that the
      # series of the structure are all present
      missing <- setdiff(aggs, names(components))
      if (length(missing) > 0) {
        stop(
          "the aggregate series ", paste(sQuote(missing), collapse = ", "),
          " must be supplied as a series as well",
          call. = FALSE
        )
      }
      unused <- setdiff(names(components), c(aggs, unlist(struct$leaves)))
      if (length(unused) > 0) {
        warning(
          "neither sub-series nor aggregates of 'groups', and adjusted on ",
          "their own: ", paste(sQuote(unused), collapse = ", "),
          call. = FALSE
        )
      }
      components
    },

    check_agg = function(agg) {
      if (is.null(private$struct)) {
        stop(
          "'agg' is only supported in 'groups' mode",
          call. = FALSE
        )
      }
      if (!agg %in% private$struct$aggregates) {
        stop(
          "'", agg, "' is not an aggregate series of this object. Aggregates ",
          "are: ", paste(private$struct$aggregates, collapse = ", "),
          call. = FALSE
        )
      }
      invisible(TRUE)
    },

    # the aggregates that are not a sub-series of another aggregate
    root_aggregates = function() {
      if (is.null(private$struct)) {
        return(character(0))
      }
      leaves <- unlist(private$struct$leaves, use.names = FALSE)
      roots <- setdiff(private$struct$aggregates, leaves)
      if (length(roots) == 0) {
        return(private$struct$aggregates)
      }
      roots
    },

    check_ref_year = function(ref_year, cl_weights) {
      if (is.null(ref_year)) {
        if (!is.null(cl_weights)) {
          stop(
            "'ref_year' is needed when 'cl_weights' is given: the indirectly ",
            "adjusted chain linked aggregates are re-referenced to their mean ",
            "in this year",
            call. = FALSE
          )
        }
        return(NULL)
      }
      if (!is.numeric(ref_year) || length(ref_year) != 1L || is.na(ref_year)) {
        stop("'ref_year' must be a single year (a number)", call. = FALSE)
      }
      as.integer(ref_year)
    },

    # weights for every aggregate: a named list with one entry per aggregate
    # (a vector, a ts or an mts with one column per sub-series), a single
    # vector/mts used for all aggregates, or NULL for equal weights
    check_group_weights = function(weights, struct, nodes) {
      aggs <- struct$aggregates
      if (is.null(weights)) {
        return(NULL)
      }
      per_agg <- is.list(weights) && !stats::is.ts(weights) &&
        !stats::is.mts(weights) && !is.null(names(weights)) &&
        any(names(weights) %in% aggs)
      if (!per_agg) {
        # one weight set for all aggregates (only sensible for equal numbers of
        # sub-series)
        return(stats::setNames(
          rep(list(weights), length(aggs)),
          aggs
        ))
      }
      missing <- setdiff(aggs, names(weights))
      if (length(missing) > 0) {
        warning(
          "no weights are given for the aggregate(s) ",
          paste(sQuote(missing), collapse = ", "),
          "; they are aggregated with equal weights",
          call. = FALSE
        )
      }
      w <- stats::setNames(lapply(aggs, function(a) weights[[a]]), aggs)
      for (a in aggs) {
        if (is.null(w[[a]])) {
          next
        }
        n <- length(struct$leaves[[a]])
        k <- n_weight_cols(w[[a]])
        if (k != n) {
          stop(
            "the weights of the aggregate '", a, "' have ", k,
            " columns/values, but it is built from ", n,
            " sub-series (", paste(struct$leaves[[a]], collapse = ", "),
            "); aggregates are always built from their leaf series, so the ",
            "weights are the weights of the leaves",
            call. = FALSE
          )
        }
        target <- nodes[[struct$leaves[[a]][1]]]$ts
        if (stats::is.mts(w[[a]]) && !is.null(colnames(w[[a]]))) {
          cn <- unname(colnames(w[[a]]))
          leaves <- struct$leaves[[a]]
          if (identical(cn, leaves)) {
            # the columns are already in the order of the sub-series
          } else if (all(cn %in% leaves)) {
            # the columns are named by the sub-series, but in another order
            w[[a]] <- w[[a]][, leaves, drop = FALSE]
          } else if (all(grepl("^V[0-9]+$", cn))) {
            # generic column names, the order of the columns is used
          } else {
            stop(
              "the columns of the weights mts of the aggregate '", a,
              "' must be named by its sub-series (",
              paste(leaves, collapse = ", "), ")",
              call. = FALSE
            )
          }
        }
        wm <- suppressWarnings(cl_weight_matrix(w[[a]], n, target))
        rs <- if (is.null(wm)) rep(1, length(target)) else rowSums(wm)
        if (any(abs(rs - 1) > 0.02, na.rm = TRUE)) {
          warning(
            "the weights of the aggregate '", a,
            "' do not sum to 1 for all periods (range ",
            paste(round(range(rs, na.rm = TRUE), 4), collapse = "-"),
            "); they are used as given",
            call. = FALSE
          )
        }
      }
      w
    },

    # a single td input, or a named list of them, as a named list of the series
    td_list = function(td, series) {
      if (is.null(td)) {
        return(NULL)
      }
      if (is.list(td) && !is.null(names(td)) && !stats::is.ts(td) &&
          !inherits(td, "JD3_CALENDARDEFINITION")) {
        if (any(names(td) %in% series)) {
          unknown <- setdiff(names(td), series)
          if (length(unknown) > 0) {
            stop(
              "'td' refers to series that are not provided: ",
              paste(sQuote(unknown), collapse = ", "),
              call. = FALSE
            )
          }
          return(td)
        }
        # no name of the list is a series: it can only be one regressor set for
        # all series, which is a td_context() list or the output of genTd()
        is_single <- all(c("td", "context", "speclist") %in% names(td)) ||
          (length(td) == 3L && all(vapply(td, stats::is.ts, TRUE)))
        if (!is_single) {
          stop(
            "the names of the list 'td' must be the names of the series; ",
            "unknown: ", paste(sQuote(setdiff(names(td), series)),
                               collapse = ", "),
            call. = FALSE
          )
        }
      }
      stats::setNames(rep(list(td), length(series)), series)
    },

    # the `user` argument of perHts() as a named list with one set of
    # regressors per series: one set (a ts/mts object or a list of such objects)
    # is used for every series, a named list of sets only for the series it
    # names. As in td_list(), a name that names a series is read as a series
    # name, so a set of regressors whose names are series names has to be
    # passed as a ts/mts object with those column names instead.
    user_list = function(user, series) {
      if (is.null(user)) {
        return(NULL)
      }
      is_set <- function(u) {
        stats::is.ts(u) ||
          (is.list(u) && length(u) > 0 &&
             all(vapply(u, stats::is.ts, TRUE)))
      }
      if (!stats::is.ts(user) && any(names(user) %in% series)) {
        unknown <- setdiff(names(user), series)
        if (length(unknown) > 0) {
          stop(
            "'user' refers to series that are not provided: ",
            paste(sQuote(unknown), collapse = ", "),
            call. = FALSE
          )
        }
        if (!all(vapply(user, is_set, TRUE))) {
          stop(
            "every entry of the list 'user' must be a ts/mts object or a ",
            "list of such objects",
            call. = FALSE
          )
        }
        return(user[names(user) %in% series])
      }
      if (!is_set(user)) {
        stop(
          "'user' must be a ts/mts object, a list of such objects (one set of ",
          "regressors for all series) or a named list of those with one entry ",
          "per series",
          call. = FALSE
        )
      }
      stats::setNames(rep(list(user), length(series)), series)
    },

    # apply the trading day regressors of the named list `td` to the matching
    # nodes; `td` must be a named list of the series (see td_list), anything
    # else is ignored
    apply_td = function(nodes, td, names = names(nodes)) {
      private$apply_regressors(nodes, td, names, "td")
    },

    # the further user-defined regressors of the named list `user` to the
    # matching nodes; `user` must be a named list of the series (see user_list)
    apply_user = function(nodes, user, names = names(nodes)) {
      private$apply_regressors(nodes, user, names, "user")
    },

    # the regressors of one kind (`arg` is "td" or "user") from a named list of
    # the series to the nodes that the list names; a node gets them through its
    # own updateParams(), which registers them in its context and specification
    apply_regressors = function(nodes, values, names = names(nodes), arg) {
      if (is.null(values) || !is.list(values) || is.null(names(values))) {
        return(invisible(NULL))
      }
      if (!any(names(values) %in% names(nodes))) {
        return(invisible(NULL))
      }
      for (nm in intersect(names(values), names(nodes))) {
        if (is.null(values[[nm]])) {
          next
        }
        args <- list(values[[nm]])
        names(args) <- arg
        do.call(nodes[[nm]]$updateParams, args)
      }
      invisible(NULL)
    },

    run_groups = function(verbose = FALSE) {
      private$agg_list <- NULL
      indirect_only <- identical(private$adjustment, "indirect")
      for (nm in names(self$components)) {
        if (indirect_only && nm %in% private$struct$aggregates) {
          # the aggregate series do not need to be adjusted themselves
          next
        }
        self$components[[nm]]$run(verbose = verbose)
      }
      invisible(NULL)
    },

    # the indirect aggregate `agg`, `which` one of "adjusted", "forecasts" or
    # "unchained". The result is cached until the object is run or changed
    # again.
    #
    #   1. the seasonally adjusted sub-series (already computed by run())
    #   2. unchained: sa_i / factor_i
    #   3. weighted sum of the unchained sub-series
    #   4. chain linked again: * factor_agg
    #   5. re-referenced to ref_year (= 100)
    indirect_agg = function(agg, which = "adjusted") {
      key <- paste(agg, which, sep = "|")
      if (!is.null(private$agg_list[[key]])) {
        return(private$agg_list[[key]])
      }
      leaves <- private$struct$leaves[[agg]]
      src <- if (identical(which, "forecasts")) "forecasts" else "adjusted"
      sa <- lapply(leaves, function(nm) {
        out <- self$components[[nm]][[src]]
        if (inherits(out, "persephone_forecasts")) out <- out$points$sa
        if (is.null(out)) {
          stop(
            "the series '", nm, "' has no ", src,
            " series; call $run() first",
            call. = FALSE
          )
        }
        out
      })
      names(sa) <- leaves
      unchained <- Map(
        function(x, nm) cl_unchain(x, private$cl_factors[[nm]]),
        sa,
        leaves
      )
      w <- private$group_weights[[agg]]
      agg_ul <- cl_weighted_sum(
        unchained,
        w,
        warn_prefix = paste0("the weights of the aggregate '", agg, "'")
      )
      if (identical(which, "unchained")) {
        private$agg_list[[key]] <- agg_ul
        return(agg_ul)
      }
      out <- cl_rechain(agg_ul, private$cl_factors[[agg]])
      if (!is.null(private$ref_year_cl) && !is.null(private$cl_factors)) {
        out <- cl_rereference(out, private$ref_year_cl)
      }
      private$agg_list[[key]] <- out
      out
    },

    template = NULL, # one of c("rsa3", "rsa0", "rsa1", "rsa2c", "rsa4", "rsa5c") for x13, others for tramoseats
    method = NULL, # one of c("tramoseats","x13")
    spec_list = NULL, # specification parameters
    spec = NULL, # rjd3 spec object (if used directly)
    context_internal = NULL, # list of external regressors (calendar or other) for
    userdefined = NULL, # additional output values from rjd3
    ts_internal = NULL, # aggregate series (sum or weighted mean)
    aggregation_signature = NULL,
    check_aggregation_inputs = function() {
      if (!is.null(private$struct)) return(invisible(NULL))
      if (is.null(private$aggregation_signature)) return(invisible(NULL))
      snapshot <- private$aggregation_signature
      if (!identical(names(self$components), snapshot$names) ||
          !identical(self$weights, snapshot$weights) ||
          !all(vapply(self$components, is.persephone, logical(1))) ||
          !identical(lapply(self$components, function(x) x$ts), snapshot$series)) {
        stop("Aggregation inputs changed: reconstruct the hierarchy to change weights or component series.",
             call. = FALSE)
      }
      invisible(NULL)
    },
    output_internal = NULL, # output for direct aggregate
    params_internal = NULL, # spec for aggregate series

    forecasts_indirect_one_step = function() {
      private$check_aggregation_inputs()
      if (is.null(private$output_internal)) {
        return(NULL)
      }
      aggregate_component_forecasts(self$components, self$weights)
    },

    adjusted_indirect_one_step = function() {
      if (!all(vapply(self$components, function(x) !is.null(x$adjusted), logical(1)))) {
        return(NULL)
      }
      private$aggregate(self$components, self$weights, which = "adjusted")
    },

    agg_table = function(tbl) {
      aggs <- directAggIds(self)
      only_indirect <- identical(private$adjustment, "indirect")
      tbl$agg <- ifelse(
        tbl$component %in% aggs,
        if (only_indirect) "indirect" else "direct",
        "none"
      )
      tbl$type[tbl$component %in% aggs] <- "aggregate"
      series <- directSeriesMap(self)
      idx <- match(tbl$component, names(series))
      tests <- lapply(idx, function(i) {
        if (is.na(i)) {
          return(c(seasTest = NA_real_, tdTest = NA_real_))
        }
        adjustedTests(series[[i]])
      })
      tbl$seasTest <- vapply(tests, function(t) unname(t[["seasTest"]]), 0)
      tbl$tdTest <- vapply(tests, function(t) unname(t[["tdTest"]]), 0)
      tbl <- tbl[, c(
        "component", "run", "method", "type", "agg", "seasonality",
        "logTransform", "arimaMdl", "nOutliers", "nAutoout", "nRecentout",
        "Q", "Q2", "TotalQ",
        "seasTest", "tdTest"
      ), drop = FALSE]
      if (identical(private$adjustment, "direct")) {
        return(tbl)
      }
      ind_series <- indirectSeriesMap(self)
      jdx <- match(tbl$component, names(ind_series))
      rows <- lapply(seq_len(nrow(tbl)), function(i) {
        row <- tbl[i, , drop = FALSE]
        s <- if (is.na(jdx[i])) NULL else ind_series[[jdx[i]]]
        if (is.null(s)) {
          # the indirect aggregate is not available (the sub-series are not
          # run yet): keep the direct row
          return(row)
        }
        ind <- indirectAggDiagnostics(tbl$component[i], s)
        if (only_indirect) {
          return(ind)
        }
        rbind(row, ind)
      })
      do.call(rbind, rows)
    },

    check_classes = function(components) {
      lapply(components, function(component) {
        stopifnot(is.persephone(component))
      })
    },

    print_table = function() {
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

    aggregate = function(components, weights, which = "ts") {
      # Each hierarchical child owns its aggregation rule. In particular,
      # 'adjusted' respects its selected direct/indirect fit; 'adjustedIndirect'
      # recursively asks for the fully indirect child result.
      tss <- lapply(components, function(component) {
        if (inherits(component, "persephoneSingle")) {
          if (which == "adjustedIndirect") return(component$adjusted)
          if (which == "forecastsIndirect") return(component$forecasts)
        }
        component[[which]]
      })
      if (all(vapply(tss, is.null, logical(1)))) return(NULL)
      hts_aggregate_series(tss, weights)
    },

    coerce_component_names = function(components) {
      component_names <- names(components)
      if (!length(components) || is.null(component_names) || anyNA(component_names) ||
          any(!nzchar(component_names)) || anyDuplicated(component_names)) {
        stop("all components in 'hierarchicalTimeSeries' must have distinct nonempty names",
             call. = FALSE)
      }
      component_names
    },

    # update specification helper: centralizes spec creation / update logic
    updateFun = function(
      name = NULL,
      freq,
      init_spec = NULL,
      spec_list = NULL,
      ...
    ) {
      # if init_spec is NULL, fall back to saved params
      if (is.null(init_spec)) {
        init_spec <- private$params_internal
      }
      # if still NULL -> create a new spec using template
      if (is.null(init_spec)) {
        tmpl <- if (!is.null(name)) name else private$template
        init_spec <- backend_default_spec(private$method, tmpl, freq, self$backend)
      }
      init_spec <- backend_spec_parameters(init_spec, private$method, self$backend, freq)
      # if spec_list not provided, construct from ... to allow passing named spec args
      if (is.null(spec_list)) {
        spec_list <- list(...)
      }
      if (length(spec_list) > 0) {
        spec_new <- backend_update_spec(
          spec = init_spec,
          method = if (private$method == "x13") "x13" else "tramoseats",
          freq = freq,
          spec_list = spec_list,
          backend = self$backend
        )
      } else {
        spec_new <- init_spec
      }
      if (self$backend == "native")
        backend_validate_native_spec(spec_new, private$method, private$ts_internal, allow_unset_filters = TRUE)
      private$params_internal <- spec_new
      return(spec_new)
    },
    # TO DO: Funktion irgendwo verwenden?
    updateParamsDirect = function(...) {
      # kept for compatibility; forwards to updateFun
      freq <- frequency(private$ts_internal)
      private$updateFun(
        name = private$template,
        freq = freq,
        init_spec = private$params_internal,
        spec_list = if (exists("spec_list")) spec_list else NULL,
        ...
      )
      invisible(NULL)
    },

    runDirect = function(ts) {
      if (is.null(private$params_internal)) {
        private$params_internal <- backend_default_spec(
          private$method, private$template, frequency(private$ts_internal), self$backend)
      }
      output <- backend_fit(
        ts = private$ts_internal, spec = private$params_internal,
        userdefined = private$userdefined, context = private$context_internal,
        method = private$method, backend = self$backend)
      normalized <- normalize_backend_result(output, private$method, self$backend,
                                              self$specification, private$ts_internal)
      private$output_internal <- output
      private$result_internal <- normalized
      private$fit_signature <- private$current_signature()
    }
  )
)

#' Define a hierarchical time series
#'
#' Combine mutliple objects of persephone objects into a new persephone object.
#' The resulting time series can perform direct and indirect adjustments.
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
#' Defaults to `"rsa3"`.
#' @param context a list of external regressors (calendar or other) to be used for estimation,
#' passed as the `context` argument of [rjd3x13::x13_fast()] or [rjd3tramoseats::tramoseats_fast()]..
#' @param userdefined a character vector of user-defined variables to be included in the output,
#' passed as the `userdefined` argument to [rjd3x13::x13_fast()] or
#' [rjd3tramoseats::tramoseats_fast()].
#' @param speclist a list of additional arguments for customizing the model specifications,
#' passed to the rjd3 specification functions internally. As alternative input to `...`.
#' @param spec a model specification object of class JD3_X13_SPEC or JD3_TRAMOSEATS_SPEC
#'   returned by [rjd3x13::x13_spec()] or [rjd3tramoseats::tramoseats_spec()].
#' @param backend Backend for the aggregate and newly created components. Existing
#'   component objects retain their recorded backend, independently of iterate.
#' @param weights  either a vector if the same weight is used for all time
#'   points or a list of ts objects or a mts object if the weight varies for
#'   different time points. They must have the same length as the number of
#'   components. Unweighted aggregation sums components; weighted aggregation
#'   computes a weighted mean. Named weights are matched to component names.
#'   Weight histories must cover the first observation. Values after the last
#'   supplied weight use its final value, preserving earlier variation.
#'   For nested weighted groups, omitted group weights are their child-weight
#'   sums. Explicit weights for all immediate components override those group
#'   totals; weights for only the non-hierarchical children retain inherited
#'   group totals. Mixed weighted/unweighted groups need explicit weights for
#'   all immediate components. Reconstruct the object to change weights or
#'   component series after construction.
#' @param groups named list that defines the aggregation structure: one
#'   entry per aggregate series with the names of its sub-series, e.g.
#'   `list(C20_21 = c("C20", "C21"), C = c("C20", "C21", "C22"))`. All
#'   series (the sub-series and the aggregates) have to be supplied in
#'   `...`/`list`. Aggregates are always built from their leaf series, so
#'   an aggregate that is itself a sub-series of another aggregate is
#'   replaced by its own sub-series; pass only the series that should be
#'   aggregated directly to get another structure.
#' @param td trading day regressors, see [perTd()] and the `td` argument of
#'   [perX13()]. Either a single regressor set (a calendar, precomputed
#'   regressors, the output of [genTd()] or a [td_context()] list) that is
#'   used for all series, or a named list of them with one entry per series.
#'   Sub-series that are not named in the list are adjusted without
#'   user-defined trading day regressors.
#' @param user further user-defined regressors of the regression model (no
#'   trading days), see the `user` argument of [perX13()]. Either a single
#'   set of regressors (a `ts`/`mts` object or a named list of them) used
#'   for the aggregate series and all sub-series, or a named list with one
#'   set per series. As in `td`, the names of the list are read as series
#'   names when one of them names a series.
#' @param cl_weights chain linking factors of the chain linked series, an
#'   `mts` object with one column per series (or a named list of `ts`
#'   objects). The factors are the levels of the chain linking, i.e. the
#'   chain linked series is the unchained series multiplied by its factor.
#'   Series without a column are treated as not chain linked (factor 1).
#' @param ref_year the base year the indirectly adjusted chain linked
#'   aggregates are re-referenced to (their mean in this year is set to 100).
#'   Required when `cl_weights` is given.
#' @param adjustment how the aggregate series are adjusted: `"both"` (the
#'   default) performs the direct and the indirect adjustment, `"direct"`
#'   only the direct adjustment and `"indirect"` only the indirect one (the
#'   seasonal adjustment of the aggregate series themselves is skipped,
#'   which saves a lot of computing time for many aggregates).
#' @param iterate logical, if TRUE apply the given spec/params also to all components recursively
#'   (only takes effect when a spec/parameter is supplied). Plain ts/mts components inherit
#'   method and template only if iterate is TRUE; otherwise they are created with the
#'   method-specific defaults of [perTramo()] / [perX13()].
#' @param aggregate_name Optional nonblank display label for the top aggregate
#'   in printed summaries, plots and dashboards. When supplied, `qualityTable()`
#'   adds a `label` column. The root component ID remains `""`, child paths
#'   and reconciliation keys stay unchanged. With `groups`, use the aggregate
#'   names in that list. The default `NULL` keeps the original labels.
#' @details After running the direct fits on an additive hierarchy, call
#'   `ht$reconcile()` to keep its root totals fixed and make the adjusted
#'   components sum to them. Supply aggregate names via `fixed` to choose
#'   other totals, or a named list of published series to fix those levels.
#'   The result includes signed movements in the original units and Qs and
#'   Friedman residual-seasonality checks for each series before and after.
#'   A p-value below 0.05 on either test flags residual seasonality.
#' @examples
#' deaths <- perHts(male = mdeaths, female = fdeaths, method = "x13",
#'                  template = "rsa3", backend = "native", aggregate_name = "All deaths")
#' deaths$run()
#' totals <- deaths$reconcile()
#' totals$diagnostics
#' head(totals$movement)
#'
#' \dontrun{
#' objX13 <- perX13(AirPassengers, "rsa3")
#'
#' # change parameters for all series (iterate = TRUE)
#' ht <- perHts(a = objX13, b = objX13, method = "x13", template = "rsa0",
#'             automdl.enabled = FALSE,
#'             arima.p = 1, arima.d = 2, arima.q = 0,
#'             arima.bp = 1, arima.bd = 1, arima.bq = 0,
#'             iterate = TRUE)
#'
#' ht$run()
#' ht
#'
#' # change parameters only for aggregate series (iterate = FALSE)
#' ht2 <- perHts(a = ht, b = objX13, method = "x13", template = "rsa0",
#'              transform.fun = "Log", transform.adjust = NA,
#'              easter.enabled = TRUE,
#'              outliers = c("AO1953.7", "LS1954.6"),
#'              iterate = FALSE)
#' ht2$run()
#' ht2
#' ht2$adjustedDirect
#' ht2$adjustedIndirect
#' }
#' @export
perHts <- function(
  ...,
  list = NULL,
  method = c("tramoseats", "x13"),
  template = "rsa3",
  context = NULL,
  userdefined = NULL,
  speclist = NULL,
  spec = NULL,
  weights = NULL, groups = NULL, td = NULL, user = NULL, cl_weights = NULL,
  ref_year = NULL, adjustment = c("both", "direct", "indirect"),
  iterate = TRUE,
  backend = NULL,
  aggregate_name = NULL
) {
  hierarchicalTimeSeries$new(
    ...,
    method = method,
    template = template,
    context = context,
    userdefined = userdefined,
    speclist = speclist,
    spec = spec,
    list = list,
    weights = weights, groups = groups, td = td, user = user, cl_weights = cl_weights,
    ref_year = ref_year, adjustment = match.arg(adjustment),
    iterate = iterate,
    backend = backend,
    aggregate_name = aggregate_name
  )
}

# TO DO: für Quartalsdaten erweitern - mit freq parameter statt 12 hardcoded
# startEndAsDecimal <- function(x){
#   x[1] + (x[2] - 1) / 12
# }
# generalisierte start/end -> Dezimal-Position (funktioniert für beliebige Frequenz)
startEndAsDecimal <- function(x, freq = 12) {
  # x: numeric vector like end(ts) or start(ts) -> c(year, period)
  if (is.null(x) || length(x) < 2) {
    stop(
      "startEndAsDecimal: 'x' must be a numeric vector of length >= 2 (as returned by start()/end())."
    )
  }
  if (!is.numeric(freq) || length(freq) != 1 || is.na(freq) || freq <= 0) {
    stop(
      "startEndAsDecimal: 'freq' must be a single positive number (e.g. 12 for monthly, 4 for quarterly)."
    )
  }
  year <- as.numeric(x[1])
  period <- as.numeric(x[2])
  year + (period - 1) / freq
}

# Internal aggregation primitives. Keeping these independent of a computation
# engine lets calendar alignment and weighted values be checked without Java.
hts_series_domain <- function(series) {
  if (!length(series) || any(vapply(series, function(x) {
    !stats::is.ts(x) || !is.numeric(x) || !NROW(x)
  }, logical(1)))) {
    stop("Every component must provide a nonempty numeric time series.", call. = FALSE)
  }
  domains <- lapply(series, tsp)
  if (!all(vapply(domains, function(x) {
    isTRUE(all.equal(x, domains[[1]], tolerance = 1e-9))
  }, logical(1)))) {
    stop("All components need the same time instances and frequency.", call. = FALSE)
  }
  dimensions <- vapply(series, NCOL, integer(1))
  if (any(dimensions != dimensions[1])) {
    stop("All component series must have the same number of columns.", call. = FALSE)
  }
  if (dimensions[1] > 1 && !all(vapply(series, function(x) {
    identical(colnames(x), colnames(series[[1]]))
  }, logical(1)))) {
    stop("Multivariate component column names must match.", call. = FALSE)
  }
  domains[[1]]
}

hts_order_named <- function(values, expected, supplied_names = names(values)) {
  if (is.null(supplied_names)) return(values)
  if (anyNA(supplied_names) || any(!nzchar(supplied_names)) ||
      anyDuplicated(supplied_names) || !setequal(supplied_names, expected)) {
    stop("Weight names must match the intended component names exactly.", call. = FALSE)
  }
  values[match(expected, supplied_names)]
}

hts_weight_list <- function(weights) {
  if (stats::is.ts(weights) && is.matrix(weights)) {
    result <- lapply(seq_len(ncol(weights)), function(i) weights[, i])
    if (!identical(colnames(weights), paste0("Series ", seq_len(ncol(weights)))))
      names(result) <- colnames(weights)
    return(result)
  }
  if (stats::is.ts(weights)) return(list(weights))
  if (is.list(weights)) return(weights)
  if (is.numeric(weights) && is.null(dim(weights))) return(as.list(weights))
  stop("Weights must be a numeric vector, a list of ts weights, or an mts object.",
       call. = FALSE)
}

hts_weight_values <- function(weight, target, component) {
  if (!is.numeric(weight) || !length(weight) || any(!is.finite(weight))) {
    stop("Weights for '", component, "' must be nonempty, finite and nonmissing.",
         call. = FALSE)
  }
  if (!stats::is.ts(weight)) {
    if (length(weight) != 1L || !is.null(dim(weight))) {
      stop("Varying weights for '", component, "' must be a univariate ts.", call. = FALSE)
    }
    return(rep(as.numeric(weight), NROW(target)))
  }
  if (NCOL(weight) != 1L || frequency(weight) != frequency(target)) {
    stop("Weight frequency and dimensions must match component '", component, "'.",
         call. = FALSE)
  }
  shift <- (tsp(target)[1] - tsp(weight)[1]) * frequency(target)
  if (abs(shift - round(shift)) > 1e-6) {
    stop("Weight time indices must align with component '", component, "'.", call. = FALSE)
  }
  if (shift < -1e-6) {
    stop("Weights for '", component, "' are missing the beginning of the component history.",
         call. = FALSE)
  }
  positions <- seq_len(NROW(target)) + round(shift)
  # Preserve every supplied historic value and extend only beyond its tail.
  as.numeric(weight)[pmin(positions, length(weight))]
}

hts_align_weights <- function(weights, target, component_names) {
  if (is.null(weights)) return(NULL)
  weights <- hts_weight_list(weights)
  if (length(weights) != length(component_names)) {
    stop("Weight count must equal the number of immediate components.", call. = FALSE)
  }
  weights <- hts_order_named(weights, component_names)
  values <- lapply(seq_along(weights), function(i) {
    hts_weight_values(weights[[i]], target, component_names[i])
  })
  values <- do.call(cbind, values)
  totals <- rowSums(values)
  if (any(!is.finite(totals)) || any(totals == 0)) {
    stop("Total component weight must be finite and nonzero in every period.", call. = FALSE)
  }
  result <- ts(values, start = stats::start(target), frequency = frequency(target))
  colnames(result) <- component_names
  result
}

hts_prepare_weights <- function(components, weights) {
  series <- lapply(components, function(x) x$ts)
  hts_series_domain(series)
  component_names <- names(components)
  nested <- vapply(components, inherits, logical(1), "hierarchicalTimeSeries")
  group_weights <- lapply(components[nested], function(x) x$weights)
  weighted_groups <- !vapply(group_weights, is.null, logical(1))
  if (is.null(weights) && !any(weighted_groups)) return(NULL)

  supplied <- if (is.null(weights)) list() else hts_weight_list(weights)
  if (!is.null(weights) && length(supplied) == length(components)) {
    # Explicit weights refer to immediate nodes, even if a node is a group.
    supplied <- hts_order_named(supplied, component_names)
  } else {
    if (length(supplied) != sum(!nested)) {
      stop("Weight count must match all immediate components or just the non-hierarchical children.",
           call. = FALSE)
    }
    if (any(!weighted_groups)) {
      stop(paste0("Mixed weighted/unweighted components require explicit weights for all ",
                  "immediate components; inherited group weights require every group to be weighted."),
           call. = FALSE)
    }
    leaf_weights <- hts_order_named(supplied, component_names[!nested])
    supplied <- vector("list", length(components))
    supplied[!nested] <- leaf_weights
    for (i in which(nested)) {
      child <- components[[i]]$weights
      supplied[[i]] <- ts(rowSums(as.matrix(child)), start = stats::start(child),
                          frequency = frequency(child))
    }
  }
  names(supplied) <- component_names

  # Retain explicitly supplied future weights for later forecast aggregation.
  # Shorter series are aligned/extended independently, without cbind's NA fill.
  reference <- series[[1]]
  for (i in seq_along(supplied)) {
    hts_weight_values(supplied[[i]], reference, component_names[i])
  }
  last <- max(c(tsp(reference)[2], vapply(supplied, function(x) {
    if (stats::is.ts(x)) tsp(x)[2] else tsp(reference)[2]
  }, numeric(1))))
  count <- round((last - tsp(reference)[1]) * frequency(reference)) + 1
  target <- ts(rep(0, count), start = stats::start(reference), frequency = frequency(reference))
  hts_align_weights(supplied, target, component_names)
}

hts_aggregate_series <- function(series, weights = NULL) {
  domain <- hts_series_domain(series)
  component_names <- names(series)
  if (is.null(component_names)) component_names <- paste0("component", seq_along(series))
  aligned <- hts_align_weights(weights, series[[1]], component_names)
  columns <- NCOL(series[[1]])
  result <- lapply(seq_len(columns), function(column) {
    values <- do.call(cbind, lapply(series, function(x) {
      if (is.null(dim(x))) as.numeric(x) else x[, column]
    }))
    if (is.null(aligned)) return(rowSums(values))
    weights_matrix <- as.matrix(aligned)
    terms <- values * weights_matrix
    # Match weighted.mean: a zero-weight missing component contributes nothing.
    terms[weights_matrix == 0] <- 0
    rowSums(terms) / rowSums(weights_matrix)
  })
  if (columns == 1L) {
    return(ts(result[[1]], start = domain[1], frequency = domain[3]))
  }
  result <- ts(do.call(cbind, result), start = domain[1], frequency = domain[3])
  colnames(result) <- colnames(series[[1]])
  result
}
