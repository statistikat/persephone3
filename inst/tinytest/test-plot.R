if (!all(backend_capabilities("rjd3")$packages_available))
  exit_file("Reference checks require the optional rjd3 packages.")

# Test plotting functions
# M7 default-backend cutover (item 27, decision 397cfe8): rjd3 reference
# output drives the charts; the rjd3 backend is pinned at every construction.

message("Test plot - single series before run")

data(AirPassengers, package = "datasets")
obj <- perX13(AirPassengers, "rsa1", backend = "rjd3")

# Plot before run should work (shows original series)
expect_silent(plot(obj, drawPoints = TRUE))
expect_silent(plot(obj, annualComparison = 1))

message("Test plot - single series after run")

obj$run()
expect_silent(obj$plot(drawPoints = TRUE))
expect_silent(plot(obj))

expect_silent(plot(obj, annualComparison = 1))

message("Test plot - quarterly data")

jj <- JohnsonJohnson
jj[7] <- 100
obj_q <- perX13(jj, "rsa1", backend = "rjd3")
obj_q$run()
expect_silent(plot(obj_q, annualComparison = 1))

message("Test plotSeasIrrCal")

obj_seas <- perX13(AirPassengers, "rsa1", backend = "rjd3")
obj_seas$run()

expect_silent(obj_seas$plotSeasIrrCal())
expect_silent(plotSeasIrrCal(obj_seas, annualComparison = 1))

# A backend can supply a forecast for just one effect. Both chart engines
# should keep that forecast and the observed effects on their own calendars.
ud <- obj_seas$output$user_defined
partial <- list(output = list(user_defined = list(s = ud$s, i = ud$i, s_f = ud$s_f)))
dy <- plotSeasIrrCalDygraph(partial)
expected <- c("Seasonal Component", "Irregular Component", "Forecasts Seasonal Comp.")
expect_identical(dy$x$attrs$labels[-1L], expected)
expect_identical(plotSeasIrrCalDygraph(partial, forecasts = FALSE)$x$attrs$labels[-1L],
                 expected[1:2])
hc <- plotSeasIrrCalHc(partial)$x$hc_opts$series
expect_identical(vapply(hc, "[[", character(1), "name"), expected)
expect_identical(hc[[3L]]$linkedTo, "s")
expect_identical(vapply(hc[[3L]]$data, "[[", numeric(1), 2L), as.numeric(ud$s_f))

message("Test plotResiduals")

obj_res <- perX13(AirPassengers, "rsa1", backend = "rjd3")
obj_res$run()
expect_silent(obj_res$plotResiduals())

message("Test plotSiRatios")

obj_si <- perX13(AirPassengers, "rsa1", backend = "rjd3")
obj_si$run()
expect_silent(obj_si$plotSiRatios())

message("Test plotSpectrum")

obj_spec <- perX13(AirPassengers, "rsa1", backend = "rjd3")
obj_spec$run()
expect_silent(obj_spec$plotSpectrum())
