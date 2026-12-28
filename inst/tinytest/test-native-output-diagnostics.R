# The frozen test statistics are from JDemetra+ 3.9.0, AirPassengers RSA0.
local({
  keys <- c(paste0("residuals.", c("type", "mean", "skewness", "kurtosis", "bp", "lb2", "bp2",
    "seaslb", "seasbp", "nruns", "lruns", "nudruns", "ludruns")),
    "diagnostics.seas-sa-ac1", paste0("diagnostics.seas-lin-", c("qs", "f", "periodogram", "spectralpeaks")),
    as.vector(outer(paste0("diagnostics.seas-", c("lin", "sa", "i", "res"), "-"),
                    c("friedman", "kw", "combined", "stable", "evolutive"), paste0)),
    paste0("diagnostics.seas-", c("sa", "i", "res"), "-combined3"))
  for (method in c("x13", "tramoseats")) {
    construct <- if (method == "x13") perX13 else perTramo
    for (x in list(AirPassengers, UKgas, persephone3::pi_unadj[, "BE"])) {
      template <- if (length(x) > 200L) "rsa3" else "rsa0"
      fit <- construct(x, template, backend = "native", userdefined = keys)
      fit$run()
      values <- fit$output$user_defined
      expect_true(all(keys %in% names(values)))
      if (identical(x, AirPassengers)) {
        expected <- if (method == "x13") c(0.351779320857012, 4.97870311506682, 97.7034087288945)
                    else c(0.03946466630482, 0.587761790066565, 97.9703915950334)
        expect_equal(c(values$residuals.mean$value, values[["diagnostics.seas-sa-kw"]]$value,
                       values[["diagnostics.seas-lin-friedman"]]$value), expected, tolerance = 1e-6)
        expect_equal(values$residuals.nruns$pvalue, 0.460115208579297, tolerance = 1e-6)
      }
      if (requireNamespace(paste0("rjd3", method), quietly = TRUE) &&
          persephone3:::oracle_domain_allows("bridge", "test-native-output-diagnostics.R")) {
        ref <- construct(x, template, backend = "rjd3", userdefined = keys)
        ref$run()
        for (key in keys) {
          expect_equal(values[[key]], ref$output$user_defined[[key]], tolerance = 1e-6,
                       info = paste(method, template, key))
        }
      }
    }
  }
})
