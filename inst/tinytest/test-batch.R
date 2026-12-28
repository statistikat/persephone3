if (!all(backend_capabilities("rjd3")$packages_available))
  exit_file("Reference checks require the optional rjd3 packages.")

# Test batch/multipleTimeSeries functionality
# M7 default-backend cutover (item 27, decision 397cfe8): this file compares
# rjd3 reference behavior, so the rjd3 backend is pinned at every construction.

message("Test batch - basic functionality")

# Create batch object
objX13 <- perX13(AirPassengers, "rsa3", backend = "rjd3")

bt <- perBatch(a = objX13, b = objX13, backend = "rjd3")

# Before run, adjusted should be NULL
expect_true(is.null(bt$components$a$adjusted))
expect_true(is.null(bt$components$b$adjusted))

bt$run()

# After run, adjusted should exist
expect_true(!is.null(bt$components$a$adjusted))
expect_true(!is.null(bt$components$b$adjusted))
expect_inherits(bt$components$a$adjusted, "ts")
expect_inherits(bt$components$b$adjusted, "ts")

# Since both components are identical, adjusted should be identical too
expect_identical(bt$components$a$adjusted, bt$components$b$adjusted)

message("Test batch - different series with same time instances")

# Use two different series from the same time period
obj1 <- perX13(AirPassengers, "rsa3", backend = "rjd3")
# Create a modified version of AirPassengers
AirPassengers2 <- AirPassengers * 1.1

obj2 <- perX13(AirPassengers2, "rsa3", backend = "rjd3")

bt2 <- perBatch(series1 = obj1, series2 = obj2, backend = "rjd3")
bt2$run()

expect_true(!is.null(bt2$components$series1$adjusted))
expect_true(!is.null(bt2$components$series2$adjusted))

message("Test batch - print method")

expect_silent(print(bt))
