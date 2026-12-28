#' Fix ARIMA model orders
#'
#' @description Keeps the fitted ARIMA orders and disables automatic order
#'   selection. This does not fix free coefficient values; they can be
#'   re-estimated on the next run. Existing fixed-coefficient constraints remain.
#'
#' @details For automatic templates this copies all six fitted orders into
#' the specification. TRAMO drops the default mean when given explicit orders.
#' Estimated X-13 templates already retain their orders.
#' Restricted X-13 receives preprocessing inputs from the caller.
#'
#' @param x a persephone object
#' @param verbose if TRUE the changed parameters will be reported
#'
#' @export
fixModel <- function(x, verbose = FALSE) {
  if (is.null(x$output)) {
    warning("not run yet.")
    return(invisible(NULL))
  }
  if (identical(x$result$backend, "native")) {
    if (inherits(x$result, "persephone_native_estimated_fit")) {
      if (verbose) message(toupper(x$result$specification$template), " already fixes the ARIMA orders.")
      current <- if (inherits(x, "hierarchicalTimeSeries")) x$paramsDirect else x$params
      return(invisible(current))
    }
    if (inherits(x$result, "persephone_native_restricted_fit"))
      stop("The restricted X-13 fit has no estimated ARIMA orders to fix.", call. = FALSE)
    keys <- c("p", "d", "q", "bp", "bd", "bq")
    model <- x$result$model
    values <- if (inherits(x$result, "persephone_native_tramo_fit")) model$orders[keys] else model[keys]
    orders <- stats::setNames(as.list(values), paste0("arima.", keys))
  } else orders <- x$output$user_defined
  if (verbose) {
    message(sprintf("Fixing ARIMA orders (%d %d %d)(%d %d %d).", orders$arima.p,
      orders$arima.d, orders$arima.q, orders$arima.bp, orders$arima.bd, orders$arima.bq))
  }
  x$updateParams(arima.p = orders$arima.p, arima.d = orders$arima.d, arima.q = orders$arima.q,
                 arima.bp = orders$arima.bp, arima.bd = orders$arima.bd, arima.bq = orders$arima.bq,
                 automdl.enabled = FALSE)
}
