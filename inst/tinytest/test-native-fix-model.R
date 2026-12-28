rsa0 <- perTramo(AirPassengers, "rsa0", backend = "native")
expect_warning(rsa0$fixModel(), "not run")
rsa0$run()
spec <- rsa0$params
result <- rsa0$result
rsa0$fixModel()
expect_equal(unname(rsa0$params$control$orders), c(0, 1, 1, 0, 1, 1))
spec <- rsa0$params
expect_identical(rsa0$fixOutlier(timespan = 0), rsa0)
expect_identical(rsa0$params, spec)
expect_identical(rsa0$result, result)
expect_true(rsa0$is_stale)
rsa0$run()
expect_false(rsa0$result$model$mean_correction)

fixed <- perX13(AirPassengers, "restricted", backend = "native",
  speclist = list(trend_length = 13L, seasonal = rep("s3x3", 12L)))
fixed$run()
expect_error(fixed$fixModel(), "no estimated ARIMA orders")
expect_identical(fixed$fixOutlier(timespan = 0), fixed)
expect_false(fixed$is_stale)

input <- AirPassengers
input[70L] <- input[70L] * 3
rsa3 <- perX13(input, "rsa3", backend = "native")
rsa3$run()
expect_true(nrow(rsa3$getOutliers()) > 0L)
before <- list(params = rsa3$params, result = rsa3$result)
expect_identical(rsa3$fixOutlier(timespan = length(input)), rsa3)
expect_identical(list(params = rsa3$params, result = rsa3$result), before)
expect_false(rsa3$is_stale)
rsa3$fixModel()
expect_true(rsa3$is_stale)
expect_equal(rsa3$params$control$orders, unlist(before$result$model[c("p", "d", "q", "bp", "bd", "bq")]))
rsa3$fixOutlier(timespan = 12)
saved <- rsa3$params
expect_identical(saved$control$span$d0, "1960-01-01")
expect_true(as.Date("1954-10-01") %in% saved$control$outliers$date)
rsa3$fixOutlier(timespan = 12)
expect_identical(rsa3$params, saved)
rsa3$run()
expect_false(rsa3$is_stale)
expect_false(any(rsa3$getOutliers()$autoout & rsa3$getOutliers()$date < as.Date("1960-01-01")))
expect_true(all(rsa3$getOutliers()$coef.type == "ESTIMATED"))
rsa3$fixOutlier(timespan = 0)
rsa3$run()
expect_false(any(rsa3$getOutliers()$autoout))
