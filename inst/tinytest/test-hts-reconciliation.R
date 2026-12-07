local({
  a <- ts(as.numeric(AirPassengers), start = 1949, frequency = 12)
  b <- a
  b[] <- as.numeric(BJsales)[seq_along(a)]
  h <- perHts(a = a, b = b, method = "x13", template = "rsa0")
  expect_error(h$reconcile(), "Run direct adjustments")
  h$run()
  direct <- h$getAdjustedDirect()
  r <- h$reconcile()
  expect_identical(r$fixed, "aggregate")
  expect_equal(r$reconciled[, "aggregate"], direct)
  expect_equal(r$reconciled[, "a"] + r$reconciled[, "b"], direct)
  expect_equal(r$movement[, "a"], r$movement[, "b"])
  expect_true(any(abs(r$movement[, "a"]) > 0.1))
  expect_equal(as.numeric(r$movement), as.numeric(r$reconciled - r$direct))
  expect_equal(h$getAdjustedDirect(), direct)
  expect_equal(r$diagnostics$reconciled_qs_p[2],
               unname(persephone3:::auto_seasonality_tests(r$reconciled[, "a"])["qs"]))

  published <- direct + 3
  anchored <- h$reconcile(list(aggregate = published))
  expect_equal(anchored$reconciled[, "aggregate"], published)
  expect_equal(anchored$reconciled[, "a"] + anchored$reconciled[, "b"], published)
  free <- h$reconcile(character())
  expect_equal(free$movement[, "aggregate"], -free$movement[, "a"])
  expect_equal(free$movement[, "a"], free$movement[, "b"])
  expect_error(h$reconcile("a"), "distinct aggregates")
  expect_error(h$reconcile(list(aggregate = window(published, start = 1950))), "observed calendar")

  c <- 2 * a + b
  nested <- perHts(region = h, other = c, method = "x13", template = "rsa0")
  nested$run()
  n <- nested$reconcile(c("aggregate", "region"))
  expect_equal(n$reconciled[, "aggregate"], n$direct[, "aggregate"])
  expect_equal(n$reconciled[, "region"], n$direct[, "region"])
  expect_equal(n$reconciled[, "region/a"] + n$reconciled[, "region/b"], n$reconciled[, "region"])
  expect_equal(n$reconciled[, "region"] + n$reconciled[, "other"], n$reconciled[, "aggregate"])

  # Two published classifications may encode the same sum. Redundant
  # constraints are valid only when their fixed levels agree at every date.
  group <- perHts(list = list(T = a + b, U = a + b, A = a, B = b),
                  groups = list(T = c("A", "B"), U = c("A", "B")),
                  method = "x13", template = "rsa0")
  group$run()
  g <- group$reconcile(list(T = published, U = published))
  expect_equal(g$reconciled[, "A"] + g$reconciled[, "B"], published)
  expect_error(group$reconcile(list(T = published, U = published + 1)), "inconsistent")
  # Retain the supplied relationships and both fixed totals in grouped mode.
  q <- function(x) stats::aggregate(x, nfrequency = 4, FUN = sum)
  groups <- list(T = c("Sub", "C"), Sub = c("A", "B"))
  grouped <- perHts(list = list(T = q(a + b + c), Sub = q(a + b),
    A = q(a), B = q(b), C = q(c)), groups = groups, method = "x13", template = "rsa0")
  copied <- grouped$clone(deep = TRUE)
  copied$run()
  expect_null(grouped$getComponent("A")$result)
  expect_null(grouped$result$A)
  expect_identical(copied$result$A, copied$getComponent("A")$result)
  expect_equal(copied$reconcile()$direct[, "A"], copied$getComponent("A")$adjusted)
  grouped$run()
  constrained <- grouped$reconcile(c("T", "Sub"))
  expect_identical(constrained$groups, groups)
  x <- constrained$reconciled
  expect_equal(x[, "T"], x[, "Sub"] + x[, "C"])
  expect_equal(x[, "Sub"], x[, "A"] + x[, "B"])
  expect_equal(constrained$movement[, c("T", "Sub")], x[, c("T", "Sub")] * 0)
  expect_true(all(is.finite(constrained$diagnostics$reconciled_qs_p)))
  weighted <- perHts(a = a, b = b, weights = c(2, 1), method = "x13", template = "rsa0")
  expect_error(weighted$reconcile(), "weights")
})
