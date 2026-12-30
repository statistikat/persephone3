for (constructor in list(perX13, perTramo)) {
  basic <- constructor(AirPassengers, "rsa3", backend = "native",
                       basic.type = "Excluding", basic.n0 = 11L, basic.n1 = 8L)
  basic$run()
  subset <- window(AirPassengers, start = c(1949, 12), end = c(1960, 4))
  direct <- constructor(subset, "rsa3", backend = "native")
  direct$run()
  expect_equal(basic$ts, AirPassengers)
  expect_equal(basic$adjusted, direct$adjusted)
  expect_equal(basic$getOutliers(), direct$getOutliers())
  expect_equal(basic$forecasts$points$y, direct$forecasts$points$y)
  limited <- constructor(AirPassengers, "rsa3", backend = "native",
                         estimate.type = "Between", estimate.d0 = "1949-12-01",
                         estimate.d1 = "1960-05-01")
  limited$run()
  expect_equal(tsp(limited$adjusted), tsp(AirPassengers))
  expect_equal(stats::end(limited$output$residuals$tsres), c(1960, 4))
  expect_equal(stats::start(limited$forecasts$points$y), c(1961, 1))
  expect_error(constructor(AirPassengers, "rsa3", backend = "native", basic.type = "Between"),
               "required dates")
  expect_error(constructor(AirPassengers, "rsa3", backend = "native", estimate.type = "Last",
                          estimate.n1 = 1.5), "whole number")
}
local({
  for (template in c("rsa0","rsa1","rsa2","rsa3","rsa4","rsa5","rsafull")) {
    series <- stats::window(UKgas, end = c(1965, 2))  # first 22 quarters
    x <- perTramo(series, template, backend = "native")
    x$run()
    expect_equal(tsp(x$adjusted), tsp(series))
    expect_true(all(is.finite(x$adjusted)))
    if (template == "rsa3")
      expect_equal(as.numeric(x$adjusted[c(1, 10, 22)]),
                   c(122.009056518826, 132.451467629631, 141.561097581824), tolerance = 1e-8)
  }
})
