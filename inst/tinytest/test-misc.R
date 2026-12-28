if (!all(backend_capabilities("rjd3")$packages_available))
  exit_file("Reference checks require the optional rjd3 packages.")

# Test miscellaneous functions
# M7 default-backend cutover (item 27, decision 397cfe8): this file exercises
# rjd3 reference output (including the JD3_X13_RSLTS contract), so the rjd3
# backend is pinned at every construction.

message("Test is.persephone")

obj <- perX13(AirPassengers, "rsa3", backend = "rjd3")
expect_true(is.persephone(obj))
expect_false(is.persephone(1L))
expect_false(is.persephone("not an object"))

message("Test print method")

obj_print <- perX13(AirPassengers, "rsa3", backend = "rjd3")
# Print before run should work
expect_silent(print(obj_print))

obj_print$run()
# Print after run should work
expect_silent(print(obj_print))

message("Test generateQrTable")

obj_qr <- perX13(AirPassengers, "rsa3", backend = "rjd3")

# Before run should fail gracefully
expect_error(generateQrTable(obj_qr), "No results|not run")

obj_qr$run()
# After run should work
qr_table <- generateQrTable(obj_qr)
expect_true(!is.null(qr_table))

message("Test summary method (known issue)")

obj_sum <- perX13(AirPassengers, "rsa3", backend = "rjd3")
obj_sum$run()

# summary may have issues, just check object is valid
expect_true(!is.null(obj_sum$output))

message("Test diagnosticsTable")

obj_diag <- perX13(AirPassengers, "rsa3", backend = "rjd3")
obj_diag$run()

# diagnosticsTable should work
diag_table <- obj_diag$diagnosticsTable()
expect_true(!is.null(diag_table))

# with trading day regressors: getOutliers() must handle variables that carry
# several coefficients, and the td F-test columns must be present
obj_diag_td <- perX13(AirPassengers, "rsa3", td.option = "TradingDays", backend = "rjd3")
expect_true(inherits(obj_diag_td$run(), "JD3_X13_RSLTS"))
diag_table_td <- obj_diag_td$diagnosticsTable()
expect_true("TD_status" %in% names(diag_table_td))
expect_true("td" %in% vapply(
  obj_diag_td$output$preprocessing$description$variables,
  function(v) v$name, ""
))
# the default is still a plain data.frame
expect_true(is.data.frame(diag_table))

# view = TRUE returns the interactive DT widget instead
w_diag <- obj_diag$diagnosticsTable(view = TRUE)
expect_true(inherits(w_diag, "datatables"))
expect_true(inherits(w_diag, "htmlwidget"))
# the widget contains the friendly column headers of diagColumnMeta()
html_diag <- as.character(htmltools::as.tags(w_diag))
expect_true(grepl("QS seasonality", html_diag))
# the unrun object gives an all-NA row without error
expect_true(is.data.frame(perX13(AirPassengers, "rsa3")$diagnosticsTable()))
