# The order of the input series, leaves and weights can all differ.
local({
  x <- AirPassengers
  y <- 0.2 * x + 15
  grouped <- function(weights = NULL, adjustment = "both", method = "x13", ...) {
    perHts(y = y, x = x, total = x + y, groups = list(total = c("x", "y")),
           weights = weights, adjustment = adjustment, method = method, backend = "native", ...)
  }
  reversed <- c(y = 0.8, x = 0.2)
  # Keep a different weight for future dates, including all 24 forecast months.
  wx <- ts(c(rep(0.2, length(x)), rep(0.4, 24)), start = 1949, frequency = 12)
  wy <- ts(c(rep(0.8, length(y)), rep(0.6, 24)), start = 1949, frequency = 12)
  varying <- cbind(y = wy, x = wx)
  for (w in list(reversed, list(total = reversed), varying, list(total = varying),
                 list(y = wy, x = wx))) {
    h <- grouped(weights = w, adjustment = "indirect")
    h$run()
    a <- h$getComponent("x")
    b <- h$getComponent("y")
    actual <- h$getAdjustedIndirect("total")
    future <- h$getForecastsIndirect("total")
    expect_equal(actual, 0.2 * a$adjusted + 0.8 * b$adjusted, tolerance = 0)
    wf <- if (identical(w, reversed) || identical(w, list(total = reversed))) {
      c(0.2, 0.8)
    } else c(0.4, 0.6)
    expected <- wf[1] * a$forecasts$points$sa + wf[2] * b$forecasts$points$sa
    expect_equal(future, expected, tolerance = 0)
    rebuilt <- asNative(unserialize(serialize(h, NULL)))
    expect_identical(rebuilt$getAdjustedIndirect("total"), actual)
    expect_identical(rebuilt$getForecastsIndirect("total"), future)
  }
  expect_identical(grouped(c(0.2, 0.8))$weights, c(0.2, 0.8))
  expect_identical(grouped(reversed)$weights, c(x = 0.2, y = 0.8))
  expect_identical(colnames(grouped(varying)$weights), c("x", "y"))
  # A history missing only its first year must still end on the target date.
  shorter <- stats::window(wy, start = 1950, end = c(1960, 12))
  aligned <- persephone3:::cl_align(shorter, x)
  expect_identical(length(aligned), length(x))
  expect_identical(stats::end(aligned), stats::end(x))
  expect_identical(as.numeric(aligned), rep(0.8, length(x)))
  expect_error(grouped(c(x = 0.2, z = 0.8)), "Weight names")
  expect_error(grouped(c(x = 0.2, 0.8)), "Weight names")
  expect_error(grouped(list(total = c(x = 0.2, x = 0.8))), "Weight names")
  expect_error(grouped(cbind(x = wy, x = 1 - wy)), "Weight names")
  expect_error(grouped(list(total = reversed, other = reversed)), "aggregate")
  expect_error(perHts(x = x, y = y, total = stats::lag(x + y, 1),
                      groups = list(total = c("x", "y")), backend = "native"),
               "same time instances")

  for (method in c("x13", "tramoseats")) {
    for (mode in c("direct", "both", "indirect")) {
      h <- grouped(adjustment = mode, method = method)
      expect_null(h$forecasts)
      h$run()
      expected <- if (mode == "direct") h$forecastsDirect else h$forecastsIndirect
      expect_identical(h$forecasts, expected)
      expect_identical(names(h$forecasts), "total")
      future <- if (mode == "direct") h$forecasts$total$points$sa else h$forecasts$total
      expect_identical(length(future), if (method == "x13") 12L else 24L)
    }

    # Read each view before a refit, then update only one leaf. Exercise both
    # parent-driven updates and changes made directly on the component.
    h <- grouped(method = method)
    a <- h$getComponent("x")
    b <- h$getComponent("y")
    h$run()
    for (via_parent in c(TRUE, FALSE)) {
      previous <- h$adjusted$total
      previous_forecast <- h$forecasts$total
      expect_identical(h$getUnchainedIndirect("total"), previous)
      if (via_parent) h$updateParams(component = "x", template = "rsa0")
      else a$updateParams(template = "rsa3")
      expect_true(h$is_stale)
      a$run()
      expect_false(h$is_stale)
      actual <- a$adjusted + b$adjusted
      future <- a$forecasts$points$sa + b$forecasts$points$sa
      expect_false(identical(previous, actual))
      expect_false(identical(previous_forecast, future))
      expect_equal(h$adjusted$total, actual, tolerance = 0)
      expect_equal(h$getUnchainedIndirect("total"), actual, tolerance = 0)
      expect_equal(h$forecasts$total, future, tolerance = 0)
    }
  }

  for (mode in c("direct", "both", "indirect")) {
    none <- grouped(adjustment = mode, forecast = 0L)
    none$run()
    expect_null(none$forecasts)
  }
})

# Excluded observations may coincide with some or all of a forecast horizon.
local({
  x <- AirPassengers
  y <- 0.2 * x + 15
  build <- function(n, ...) {
    perHts(x = x, y = y, total = x + y, groups = list(total = c("x", "y")),
           method = "x13", backend = "native", basic.type = "Excluding",
           basic.n0 = 0L, basic.n1 = n, ...)
  }
  h <- build(12L)
  h$run()
  a <- h$components$x
  b <- h$components$y
  expected <- a$forecasts$points$sa + b$forecasts$points$sa
  expect_equal(h$forecasts$total, expected, tolerance = 0)
  expect_equal(stats::start(h$forecasts$total), c(1960, 1))
  expect_equal(stats::end(h$forecasts$total), c(1960, 12))

  # One leaf forecasts May through October. Exclude both the earlier months
  # and the longer tail forecast only by the other leaf.
  b$updateParams(basic.n1 = 8L, forecast = 6L)
  b$run()
  common <- stats::window(a$forecasts$points$sa, start = c(1960, 5), end = c(1960, 10))
  overlap <- h$forecasts$total
  expect_equal(stats::start(overlap), c(1960, 5))
  expect_equal(stats::end(overlap), c(1960, 10))
  expect_equal(as.numeric(overlap), as.numeric(common + b$forecasts$points$sa), tolerance = 0)
  b$updateParams(basic.n1 = 0L)
  b$run()
  expect_null(h$forecasts)

  # The 1960 reference mean must use only the four observed months.
  linked <- build(8L, cl_weights = list(total = x * 0 + 2), ref_year = 1960)
  linked$run()
  a <- linked$components$x
  b <- linked$components$y
  base <- mean(stats::window((a$adjusted + b$adjusted) * 2, start = 1960))
  expected <- (a$forecasts$points$sa + b$forecasts$points$sa) * 2 / base * 100
  expect_equal(linked$forecasts$total, expected, tolerance = 0)
})

# Root membership uses immediate children, even when a group is nested and
# another root shares one of its leaves.
local({
  x <- AirPassengers
  y <- 0.2 * x + 15
  z <- x / 2
  inputs <- list(x = x, y = y, z = z, sub = x + y, total = x + y + z)
  groups <- list(total = c("sub", "z"), sub = c("x", "y"))
  h <- perHts(list = inputs, groups = groups, method = "x13", backend = "native")
  h$run()
  expect_identical(h$directHierarchy$roots, "total")
  expect_identical(h$ts, inputs$total)
  expect_identical(h$paramsDirect, h$components$total$params)
  expect_identical(names(h$forecasts), names(groups))
  h$updateParams(template = "rsa0", iterate = FALSE)
  expect_identical(h$components$total$specification$template, "rsa0")
  expect_identical(h$components$sub$specification$template, "rsa3")

  inputs$other <- x + z
  groups$other <- c("x", "z")
  multi <- perHts(list = inputs, groups = groups, method = "x13", backend = "native")
  multi$run()
  expect_identical(multi$directHierarchy$roots, c("total", "other"))
  expect_identical(colnames(multi$ts), multi$directHierarchy$roots)
  expect_identical(names(multi$paramsDirect), multi$directHierarchy$roots)
  expect_identical(multi$ts[, "other"], inputs$other)
  expect_identical(multi$paramsDirect$other, multi$components$other$params)
  expect_identical(names(multi$forecasts), names(groups))
})
