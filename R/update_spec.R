#' Parse the arima shortcut into the six order arguments
#'
#' Accepts the orders as a numeric vector `c(p, d, q, bp, bd, bq)` or as a
#' string, so that the model of a `summary()` output can be copied back
#' directly: `"(0 1 1)(0 1 1)"` (also `"0 1 1 0 1 1"` or `"0,1,1,0,1,1"`).
#'
#' @keywords internal
#' @param x numeric vector of length 6 or character scalar
#' @return A named integer vector with the elements p, d, q, bp, bd and bq.
parse_arima_orders <- function(x) {
  nm <- c("p", "d", "q", "bp", "bd", "bq")
  if (is.character(x) && length(x) == 1) {
    if (!grepl("^[0-9, ()]+$", x)) {
      stop("'arima' must be the orders as a vector (e.g. c(0, 1, 1, 0, 1, 1)) ",
           "or as a string (e.g. \"(0 1 1)(0 1 1)\")", call. = FALSE)
    }
    orders <- as.integer(regmatches(x, gregexpr("[0-9]+", x))[[1]])
  } else {
    if (!is.numeric(x) || !all(x == as.integer(x))) {
      stop("'arima' must be the orders as a vector (e.g. c(0, 1, 1, 0, 1, 1)) ",
           "or as a string (e.g. \"(0 1 1)(0 1 1)\")", call. = FALSE)
    }
    orders <- as.integer(x)
  }
  if (length(orders) != 6 || any(orders < 0)) {
    stop("'arima' must hold exactly the six non-negative orders ",
         "p, d, q, bp, bd and bq (e.g. \"(0 1 1)(0 1 1)\")", call. = FALSE)
  }
  # numeric, like the literals of the explicit arima.* arguments
  stats::setNames(as.numeric(orders), nm)
}

#' Update rjd3-spec object for seasonal adjustment
#'
#' Internal specification dispatching for rjd3x13/rjd3tramoseats.
#'
#' @keywords internal
#' @param spec   an rjd3-specification object.
#' @param method the seasonal adjustment method to be used, i.e. one of the characters "x13" oder "tramoseats".
#' @param freq   the frequency of the time series, i.e. one of the integers 12 (months) or 4 (quarters).
#' Used for parsing outlier dates.
#' @param backend Effective backend name.
#' @param spec_list  a list containing the additional arguments for customizing the model specifications.
#' Passed to the rjd3 specification functions internally. See [`perX13`] or [`perTramo`] for more details.
#' @return  An updated specification object (JD3_*_SPEC).
update_spec <- function(spec = NULL, method = c("x13","tramoseats"), freq, spec_list, backend = NULL) {
  # browser()  # Debugger startet hier
  method <- match.arg(method)
  backend <- resolve_backend(backend)
  if (is.null(spec_list)) spec_list <- list()
  if (!is.list(spec_list) || (length(spec_list) &&
      (is.null(names(spec_list)) || anyNA(names(spec_list)) ||
       any(!nzchar(names(spec_list))) || anyDuplicated(names(spec_list))))) {
    stop("Specification changes must be a uniquely named list.", call. = FALSE)
  }
  if (!length(spec_list)) return(spec)
  # spec_list <- list(...)
  spec_new <- spec
  # exists("specfun_list", envir = asNamespace("persephone3"))
  # change persephone specific parameter names to rjd3 names
  # persephone specific parameters aber evt irgendwo aufheben?
  if("outliers" %in% names(spec_list)) {
    if(!is.null(spec_list[["outliers"]])) {
      rjd3otl.cp <- rjd3otl <- spec_list[["outliers"]]
      spec_list[["outliers"]] <- NULL
      type <- substr(rjd3otl, 1,2)
      stopifnot(all(type %in% c("AO", "LS", "TC")))
      date <- gsub("AO|LS|TC", "", rjd3otl)
      if(freq == 12) {
        date <- sub("\\.", "-", date)
        date <- paste0(date, "-01")
        date <- as.Date(date, format = "%Y-%m-%d")
      } else if (freq == 4) {
        date <- strsplit(date, "\\.")
        year <- sapply(date, `[`, 1)
        quarter <- as.integer(sapply(date, `[`, 2))
        month <- (quarter - 1) * 3 + 1
        date <- as.Date(paste(year, sprintf("%02d", month), "01", sep = "-"))
      }
      spec_list[["addout.type"]] <- type
      spec_list[["addout.date"]] <- date
    }
  }

  # the ARIMA orders as one shortcut: a vector or the "(0 1 1)(0 1 1)" string
  # of the summary output (see parse_arima_orders()); the explicit arima.*
  # arguments are kept as an alternative, but not mixed with the shortcut
  if("arima" %in% names(spec_list)) {
    if(!is.null(spec_list[["arima"]])) {
      orders <- parse_arima_orders(spec_list[["arima"]])
      spec_list[["arima"]] <- NULL
      individual <- paste0("arima.", names(orders))
      if(any(individual %in% names(spec_list))) {
        stop("specify the ARIMA orders either through 'arima' or through the ",
             "individual 'arima.p' ... 'arima.bq' arguments, not both",
             call. = FALSE)
      }
      if(isTRUE(spec_list[["automdl.enabled"]])) {
        warning("arima orders have no effect while automdl.enabled is TRUE",
                call. = FALSE)
      } else if(is.null(spec_list[["automdl.enabled"]])) {
        # explicit orders only win over the automatic model selection when
        # it is disabled (rjd3 drops them silently otherwise); automdl is
        # put first, so that its block is dispatched before the arima one
        spec_list <- c(list(automdl.enabled = FALSE), spec_list)
      }
      spec_list[individual] <- as.list(orders)
    } else {
      spec_list[["arima"]] <- NULL
    }
  }

  # Match a complete block prefix; e.g. arima.p must not select unrelated keys.
  blocks <- sub("\\..*$", "", names(spec_list))
  for (block in unique(blocks)) {
    setter <- backend_spec_setter(block, method, backend)
    selected <- which(blocks == block)
    spec_sublist <- spec_list[selected]
    prefix <- paste0(block, ".")
    if (any(!startsWith(names(spec_sublist), prefix))) {
      stop("Specification parameters must use 'block.parameter' names: ", block,
           call. = FALSE)
    }
    names(spec_sublist) <- substring(names(spec_sublist), nchar(prefix) + 1L)
    if (any(!nzchar(names(spec_sublist)))) {
      stop("Missing parameter name in specification block: ", block, call. = FALSE)
    }
    spec_new <- do.call(setter, c(list(x = spec_new), spec_sublist))
  }
  spec_new
}
