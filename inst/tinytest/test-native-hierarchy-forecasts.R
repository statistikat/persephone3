# A choice on a classic hierarchy is separate from the set of fitted models.
# Round-trip through serialization before rebuilding the component tree.
local({
  inputs <- list(x = AirPassengers, y = 0.2 * AirPassengers + 15)
  backends <- "native"
  if (all(vapply(c("rjd3toolkit", "rjd3x13", "rjd3tramoseats"),
                 requireNamespace, logical(1), quietly = TRUE))) {
    backends <- c(backends, "rjd3")
  }
  for (method in c("x13", "tramoseats")) {
    for (backend in backends) {
      inner <- perHts(list = inputs, method = method, backend = backend)
      h <- perHts(group = inner, z = AirPassengers / 2, method = method,
                  backend = backend)
      expect_identical(asNative(h, run = FALSE)$indirect, NA)
      h$indirect <- TRUE
      h$components$group$indirect <- FALSE
      h$run()
      saved <- unserialize(serialize(h, NULL))
      rebuilt <- asNative(saved, run = FALSE)
      expect_true(rebuilt$indirect)
      expect_false(rebuilt$components$group$indirect)
      expect_null(rebuilt$forecasts)
      rebuilt$run()
      expect_true(rebuilt$indirect)
      expect_identical(rebuilt$components$group$indirect, FALSE)
      expect_equal(rebuilt$adjusted, rebuilt$components$group$adjustedDirect +
                     rebuilt$components$z$adjusted, tolerance = 0)
      expect_equal(rebuilt$forecasts$points$y,
                   rebuilt$components$group$forecastsDirect$points$y +
                     rebuilt$components$z$forecasts$points$y, tolerance = 0)
      if (backend == "native") expect_identical(rebuilt$adjusted, h$adjusted)
      saved$indirect <- FALSE
      saved$components$group$indirect <- TRUE
      copy <- asNative(saved)
      expect_false(copy$indirect)
      expect_true(copy$components$group$indirect)
      expect_identical(copy$adjusted, copy$adjustedDirect)
      expect_identical(copy$components$group$adjusted, copy$components$group$adjustedIndirect)
      expect_identical(saved$backend, backend)

      # Each child supplies a dated horizon, even though no direct model ran.
      ind <- perHts(list = inputs, method = method, backend = backend,
                    adjustment = "indirect", weights = c(y = 3, x = 1))
      expect_null(ind$forecasts)
      expect_null(ind$forecastsIndirect)
      ind$run()
      expect_null(ind$forecastsDirect)
      chosen <- ind$forecasts
      full <- ind$forecastsIndirect
      expect_identical(chosen$aggregation, "selected_children")
      expect_identical(full$aggregation, "fully_indirect")
      for (field in c("y", "sa", "t")) {
        expected <- (ind$components$x$forecasts$points[[field]] +
                       3 * ind$components$y$forecasts$points[[field]]) / 4
        expect_true(length(expected) > 0L)
        expect_equal(chosen$points[[field]], expected, tolerance = 0)
        expect_equal(full$points[[field]], expected, tolerance = 0)
      }
      expect_true(all(vapply(full$standard_errors, is.null, logical(1))))
      expect_identical(ind$getForecastsIndirect(), full)
    }
  }

  # An indirect-only parent honours a child's chosen direct forecast.
  # The fully indirect view still goes through that child's leaves.
  child <- perHts(list = inputs, method = "x13", backend = "native")
  child$indirect <- FALSE
  parent <- perHts(group = child, z = AirPassengers / 2, method = "x13",
                   backend = "native", adjustment = "indirect")
  parent$run()
  z <- parent$components$z$forecasts$points$y
  group <- parent$components$group
  expect_equal(parent$forecasts$points$y, group$forecastsDirect$points$y + z, tolerance = 0)
  expect_equal(parent$forecastsIndirect$points$y, group$forecastsIndirect$points$y + z,
               tolerance = 0)
  expect_true(any(parent$forecasts$points$y != parent$forecastsIndirect$points$y))

  none <- perHts(list = inputs, method = "x13", backend = "native",
                 adjustment = "indirect", speclist = list(forecast = 0L))
  none$run()
  expect_null(none$forecasts)
  expect_null(none$forecastsIndirect)
})

# Grouped hierarchies expose an adjusted series for each aggregate. Chain
# linking must use the observed reference year, even for future-only output.
local({
  inputs <- list(x = AirPassengers, y = 0.2 * AirPassengers + 15,
                 total = 1.2 * AirPassengers + 15)
  factors <- list(x = ts(rep(2, 144), start = 1949, frequency = 12),
                  total = ts(c(rep(3, 144), rep(4, 12)), start = 1949, frequency = 12))
  for (linked in c(FALSE, TRUE)) {
    h <- perHts(list = inputs, method = "x13", backend = "native",
                groups = list(total = c("x", "y")), adjustment = "indirect",
                cl_weights = if (linked) factors, ref_year = if (linked) 1950)
    expect_null(h$forecasts)
    h$run()
    x <- h$components$x
    y <- h$components$y
    expected <- x$forecasts$points$sa + y$forecasts$points$sa
    if (linked) {
      history <- (x$adjusted / 2 + y$adjusted) * 3
      base <- mean(stats::window(history, start = 1950, end = c(1950, 12)))
      expected <- (x$forecasts$points$sa / 2 + y$forecasts$points$sa) * 4 / base * 100
    }
    expect_equal(h$forecasts[[1]], expected, tolerance = 0)
    expect_identical(h$forecastsIndirect, h$forecasts)
    expect_identical(h$getForecastsIndirect("total"), h$forecasts[[1]])
  }
})

# With a partial final reference year, forecast months must not move the base.
local({
  x <- stats::window(AirPassengers, end = c(1960, 6))
  h <- perHts(x = x, y = 0.2 * x + 15, total = 1.2 * x + 15, method = "x13",
              groups = list(total = c("x", "y")), adjustment = "indirect",
              backend = "native", cl_weights = list(x = x * 0 + 2, total = x * 0 + 3),
              ref_year = 1960)
  h$run()
  a <- h$components$x
  b <- h$components$y
  level <- (a$adjusted / 2 + b$adjusted) * 3
  base <- mean(stats::window(level, start = 1960))
  future <- (a$forecasts$points$sa / 2 + b$forecasts$points$sa) * 3
  expect_equal(h$forecasts[[1]], future / base * 100, tolerance = 0)
  expect_equal(h$adjustedIndirect[[1]], level / base * 100, tolerance = 0)
})
