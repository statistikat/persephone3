# Master/JDemetra+ 3.9 endpoint references for monthly calls that formerly failed.
cases <- read.table(header = TRUE, text = "
input method   template first            last             tolerance
Air   perTramo rsa2     122.659298184429 487.216660745102 1e-8
Air   perTramo rsa4     122.671332965725 487.228743440951 1e-8
Air   perTramo rsa5     123.822596638314 490.588135111712 1e-8
AT    perX13   rsa3      61.436306443269 102.784267640523 1e-3
AT    perTramo rsa3      63.523344596651 103.454918683541 1e-6
AT    perTramo rsa2      66.073952262335 108.653553714089 1e-8
AT    perTramo rsa4      66.052594327848 108.412909384595 1e-8
AT    perTramo rsa5      66.039548599627 107.636568787593 1e-8
AT    perTramo rsafull   66.051610964705 108.406025909731 1e-8")
for (i in seq_len(nrow(cases))) {
  row <- cases[i, ]
  series <- if (row$input == "AT") pi_unadj[, "AT"] else AirPassengers
  fit <- do.call(row$method, list(series, template = row$template, backend = "native"))
  fit$run()
  sa <- fit$result$components$sa
  expect_identical(tsp(sa), tsp(series))
  expect_true(all(abs(c(head(sa, 1), tail(sa, 1)) - c(row$first, row$last)) <= row$tolerance),
              info = paste(row$input, row$method, row$template))
  expect_true(all(is.finite(fit$result$forecasts$standard_errors$y)))
}
