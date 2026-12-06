# The frozen design includes dates outside the estimation span so the same
# calendar is available when restoring original-series forecasts at each refit.
auto_country_td <- function(x, country) {
  if (is.null(country) || stats::frequency(x) != 4L) return(NULL)

  path <- system.file("extdata", "quarterly-country-td.csv", package = "persephone3",
                      mustWork = TRUE)
  data <- utils::read.csv(path, colClasses = c("character", "character", rep("numeric", 6L)))
  rows <- data[data$geo == country, , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  start <- as.integer(strsplit(rows$period[1L], "-Q", fixed = TRUE)[[1L]])
  td <- stats::ts(as.matrix(rows[c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat")]),
                  start = start, frequency = 4L)

  spec <- backend_native_default_spec("x13", "rsa5c", 4L)
  # Native horizons are expressed in periods or, for negative values, years.
  years <- function(horizon) if (horizon < 0L) -horizon else horizon / 4
  if (stats::tsp(x)[1L] - years(spec$backcast) < stats::tsp(td)[1L] ||
      stats::tsp(x)[2L] + years(spec$forecast) > stats::tsp(td)[2L]) return(NULL)
  td
}
