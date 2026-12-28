if (!all(backend_capabilities("rjd3")$packages_available))
  exit_file("Reference checks require the optional rjd3 packages.")

# Test single series (x13Single) functionality
# M7 default-backend cutover (item 27, decision 397cfe8): rjd3 reference
# behavior; the rjd3 backend is pinned at every construction.

message("Test single series - basic functionality")

# Create single series object
objX13 <- perX13(AirPassengers, "rsa3", backend = "rjd3")
objX13$run()

# Test that run() worked
expect_true(!is.null(objX13$output))
expect_inherits(objX13, "x13Single")
expect_inherits(objX13$ts, "ts")

# Test accessor methods
expect_true(
  inherits(objX13$params, "JD3_X13_SPEC") || inherits(objX13$params, "SA_spec")
)
expect_equal(objX13$method, "x13")

local({
  short <- stats::window(AirPassengers, end = c(1950, 6))
  for (factory in list(perX13, perTramo)) {
    fit <- factory(short, "rsa0", backend = "rjd3")
    expect_error(fit$run(), "preliminary check requires at least 36 observations")
  }
})

message("Test single series - different templates")

# Test with different templates
obj_rsa1 <- perX13(AirPassengers, "rsa1", backend = "rjd3")
obj_rsa1$run()
expect_true(!is.null(obj_rsa1$output))

obj_rsa0 <- perX13(AirPassengers, "rsa0", backend = "rjd3")
obj_rsa0$run()
expect_true(!is.null(obj_rsa0$output))

message("Test single series - fixModel")

# Test fixModel
objX13_test <- perX13(AirPassengers, "rsa3", backend = "rjd3")
expect_warning(objX13_test$fixModel(), "not run yet")

objX13_test$run()
# fixModel may produce warnings, so we don't expect silence
objX13_test$fixModel()
objX13_test$run()

# After fixModel, check that params structure is still valid
expect_true(!is.null(objX13_test$params))

message("Test single series - print method")

# Test print method
expect_silent(print(objX13))
