# Run from a checkout with persephone3 installed in the active R library.
# Rscript tools/run-perauto-panel.R panel.rds decisions.csv [--calendar=test] [--fallback=validated] [--backend=native]
# panel.rds contains a named list of univariate ts objects, one per unique ID.
# Each fit uses the full span of its series. Defaults match a native perAuto()
# call with calendar = "unspecified". Set --calendar=test when working-day and
# Easter effects are plausible across the panel. Use a separate run for series
# with a different calendar assumption. A failed series gets an error row.
usage <- paste("Rscript tools/run-perauto-panel.R INPUT.rds OUTPUT.csv",
               "[--calendar=unspecified|none|test]",
               "[--fallback=validated|none|with_reference_log] [--backend=native|rjd3]")

assess <- function(id, series, options) {
  row <- data.frame(id, frequency = NA_real_, observations = NA_integer_,
                    start = NA_character_, end = NA_character_, calendar = options$calendar,
                    fallback_mode = options$fallback, requested_backend = options$backend,
                    status = "error", reasons = "", method = NA_character_,
                    template = NA_character_, backend = NA_character_,
                    selected_fallback = NA_character_, attempted_fallbacks = "",
                    baseline_reasons = "", review_months = NA_integer_, policy_version = NA_integer_,
                    stringsAsFactors = FALSE)
  tryCatch({
    if (is.ts(series)) {
      row$frequency <- frequency(series)
      row$observations <- NROW(series)
      row$start <- paste(start(series), collapse = "/")
      row$end <- paste(end(series), collapse = "/")
    }
    fit <- perAuto(series, calendar = options$calendar, fallback = options$fallback,
                   backend = options$backend)
    row$status <- fit$status
    row$reasons <- paste(fit$reasons, collapse = " | ")
    if (!is.null(fit$fit)) {
      row$method <- fit$policy$method
      row$template <- fit$policy$template
      row$backend <- fit$policy$backend
    }
    if (!is.null(fit$fallback$selected)) row$selected_fallback <- fit$fallback$selected
    row$attempted_fallbacks <- paste(names(fit$fallback$attempts), collapse = " | ")
    row$baseline_reasons <- paste(fit$fallback$baseline_reasons, collapse = " | ")
    row$review_months <- fit$policy$review_months
    row$policy_version <- fit$policy$version
    row
  }, error = function(e) {
    row$status <- "error"
    row$reasons <- conditionMessage(e)
    row
  })
}

main <- function(args) {
  if (identical(args, "--help")) {
    cat(usage, "\n")
    return(invisible())
  }
  if (length(args) < 2L) stop(usage, call. = FALSE)
  choices <- list(calendar = c("unspecified", "none", "test"),
                  fallback = c("validated", "none", "with_reference_log"),
                  backend = c("native", "rjd3"))
  options <- lapply(choices, `[[`, 1L)
  for (arg in args[-c(1, 2)]) {
    name <- sub("^--([^=]+)=.*$", "\\1", arg)
    value <- sub("^[^=]+=", "", arg)
    if (!name %in% names(choices) || !value %in% choices[[name]]) {
      stop("Invalid option ", arg, "\n", usage, call. = FALSE)
    }
    options[[name]] <- value
  }

  input <- normalizePath(args[1L], mustWork = TRUE)
  output_dir <- normalizePath(dirname(args[2L]), mustWork = TRUE)
  output <- file.path(output_dir, basename(args[2L]))
  if (file.exists(output) && identical(input, normalizePath(output)))
    stop("Provide separate input and output paths.", call. = FALSE)
  library(persephone3)
  if (!"fallback" %in% names(formals(perAuto)))
    stop("The installed persephone3 needs perAuto() with fallback support.", call. = FALSE)
  panel <- readRDS(input)
  ids <- names(panel)
  if (!is.list(panel) || is.data.frame(panel) || !length(panel) || is.null(ids) ||
      anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids))
    stop("INPUT.rds must contain a nonempty list with unique, nonempty series IDs.", call. = FALSE)

  rows <- lapply(seq_along(panel), function(i) assess(ids[i], panel[[i]], options))
  decisions <- do.call(rbind, rows)
  temporary <- tempfile(".perauto-", tmpdir = output_dir)
  on.exit(unlink(temporary), add = TRUE)
  write.csv(decisions, temporary, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (!file.rename(temporary, output)) stop("Unable to write ", output, call. = FALSE)
  print(table(decisions$status))
  invisible(decisions)
}
main(commandArgs(trailingOnly = TRUE))
