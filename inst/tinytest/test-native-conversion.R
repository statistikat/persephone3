message("Converting saved specifications without loading a reference engine")
# Serialized specification snapshots and results from the reference engine.
for (method in c("x13", "tramoseats")) {
  for (freq in c(4, 12)) {
    for (kind in c("automatic", "fixed", "manual")) {
      name <- paste0(method, "-", freq, "-", kind, ".rds")
      fixture <- readRDS(system.file("tinytest", "fixtures", "backend", name, package = "persephone3"))
      copy <- asNative(fixture$specification, ts = fixture$input, context = fixture$context)
      expected <- fixture$raw_result$user_defined$sa
      expect_identical(copy$method, method)
      expect_equal(tsp(copy$adjusted), tsp(expected))
      expect_true(all(abs(copy$adjusted - expected) < 2e-8 * (1 + abs(expected))))
    }
  }
}
new_spec <- function(template = "rsa3") persephone3:::native_jd_reference("x13", template)
snapshot <- function(values) structure(values, class = "JD3_X13_SPEC")
src <- new_spec()
src$x11$nfcasts <- 6L
src$regarima$transform$fn <- "LOG"
src$regarima$automodel$enabled <- FALSE
src$regarima$arima$phi <- src$regarima$arima$theta
src$regarima$arima$bphi <- NULL
src$regarima$regression$outliers <- list(list(name = "AO (1953-02-01)",
  pos = as.Date("1953-02-01"), code = "AO", coef = NULL))
raw <- snapshot(src)
saved <- serialize(raw, NULL)
fit <- asNative(raw, ts = AirPassengers, run = FALSE)
expect_identical(fit$backend, "native")
expect_identical(fit$ts, AirPassengers)
expect_true(is.null(fit$output))
expect_equal(fit$params$forecast, 6)
expect_equal(unname(fit$params$control$orders), c(1, 1, 1, 0, 1, 1))
expect_equal(fit$params$control$transform, "log")
expect_equal(fit$params$control$outliers$date, as.Date("1953-02-01"))
expect_identical(serialize(raw, NULL), saved)
expect_error(asNative(raw), "single input series")
expect_error(asNative(raw, ts = AirPassengers, run = 1), "run must be")
bad <- src
bad$benchmarking$enabled <- TRUE
expect_true(attr(asNative(snapshot(bad), ts = AirPassengers, run = FALSE)$params,
                 "benchmarking")$enabled)
bad$benchmarking$rho <- 1.5
expect_error(asNative(snapshot(bad), ts = AirPassengers), "benchmarking.rho")
bad <- src
bad$regarima$automodel$newOption <- TRUE
expect_error(asNative(snapshot(bad), ts = AirPassengers), "automodel.newOption")

# A template name can be absent, for example after replacing a whole spec.
# A default native conversion must not silently relabel a JD3 specification.
for (method in c("x13", "tramoseats")) {
  spec <- persephone3:::native_jd_reference(method, "rsa3")
  class(spec) <- if (method == "x13") "JD3_X13_SPEC" else "JD3_TRAMOSEATS_SPEC"
  converted <- asNative(spec, ts = AirPassengers)
  expect_true(inherits(converted$params, "persephone_native_spec"))
  expect_identical(converted$backend, "native")
  expect_equal(length(converted$adjusted), length(AirPassengers))
  clone <- asNative(converted, run = FALSE)
  expect_true(is.null(clone$output))
  expect_identical(clone$params, converted$params)
  clone$updateParams(forecast = 6)
  expect_true(converted$params$forecast != clone$params$forecast)
  copy <- asNative(converted$specification, ts = AirPassengers, run = FALSE)
  expect_identical(copy$params, converted$params)
}

# Calendars saved by name are usable for forecast expansion. Stored dated
# variables retain the original dates and their labels.
series <- AirPassengers
calendar <- perCalendar(c("NEWYEAR", "EasterMonday"))
other <- perCalendar("12-24")
combined <- structure(list(calendars = c("A", "B"), weights = c(0.75, 0.25)),
                      class = c("JD3_WEIGHTEDCALENDAR", "JD3_CALENDARDEFINITION"))
chain <- structure(list(calendar1 = "A", calendar2 = "B", break_date = "1955-01-01"),
                   class = c("JD3_CHAINEDCALENDAR", "JD3_CALENDARDEFINITION"))
context <- list(calendars = list(A = calendar, B = other, combined = combined, chain = chain),
                variables = list())
saved <- new_spec()
saved$regarima$regression$td$td <- "TD2"
saved$regarima$regression$td$holidays <- "A"
groups <- c(1, 1, 1, 1, 1, 0, 0)
baseline <- td_context(series, calendar = calendar, groups = groups)$td[, 1]
alternate <- td_context(series, calendar = other, groups = groups)$td[, 1]
expect_error(asNative(snapshot(saved), ts = series, run = FALSE), "Missing saved calendar")
named <- asNative(snapshot(saved), ts = series, context = context, run = FALSE)
expect_equal(named$context$td[[1]], baseline)
expect_identical(named$context$calendar_design$calendar, calendar)
saved$regarima$regression$td$holidays <- "combined"
weighted <- asNative(snapshot(saved), ts = series, context = context, run = FALSE)
expect_equal(weighted$context$td[[1]], 0.75 * baseline + 0.25 * alternate)
saved$regarima$regression$td$holidays <- "chain"
chained <- asNative(snapshot(saved), ts = series, context = context, run = FALSE)
expect_equal(window(chained$context$td[[1]], end = c(1954, 12)), window(baseline, end = c(1954, 12)))
expect_equal(window(chained$context$td[[1]], start = 1955), window(alternate, start = 1955))
saved <- new_spec()
saved$regarima$regression$td$users <- "r.work"
saved$regarima$regression$users <- list(list(id = "r.other", name = "Other",
  lag = 0L, coef = NULL, regeffect = "Undefined"))
context$variables <- list(r = list(work = baseline, other = alternate))
columns <- asNative(snapshot(saved), ts = series, context = context, run = FALSE)
expect_identical(columns$context$td$work, baseline)
expect_identical(columns$context$user$Other, alternate)
expect_error(asNative(snapshot(saved), ts = series, run = FALSE), "Missing saved regressor")

message("Rebuilding independent batches and hierarchy nodes")
parts <- list(A = perX13(series, "rsa1", backend = "native"),
              B = perX13(series * 1.05, "rsa3", backend = "native"))
batch <- perBatch(list = parts, method = "x13", backend = "native")
hts <- perHts(list = parts, weights = c(0.25, 0.75), method = "x13", backend = "native",
              aggregate_name = "Combined")
grouped <- perHts(list = c(parts, list(Total = series * 2.05)), method = "x13",
                  groups = list(Total = c("A", "B")), backend = "native")
for (obj in list(batch, hts, grouped)) {
  converted <- asNative(obj, run = FALSE)
  expect_identical(class(converted), class(obj))
  expect_identical(names(converted$components), names(obj$components))
  expect_identical(converted$params, obj$params)
  expect_true(!identical(converted$components$A, obj$components$A))
  expect_identical(converted$aggregate_name, obj$aggregate_name)
  expect_identical(converted$weights, obj$weights)
  expect_identical(converted$groups, obj$groups)
}
