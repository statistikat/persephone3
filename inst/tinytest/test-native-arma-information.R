local({
  keys <- c("regression.ml.pcovar", "regression.ml.pcovar-ml", "regression.ml.pcorr",
            "regression.ml.pscore", "arima.theta(*)", "arima.btheta(1)",
            "arima.bphi", "arima.phi(*)")
  for (method in c("x13", "tramoseats")) {
    construct <- if (method == "x13") perX13 else perTramo
    for (x in list(AirPassengers, UKgas, persephone3::pi_unadj[, "BE"])) {
      template <- if (length(x) > 200L) "rsa3" else if (frequency(x) == 4L) "rsa0" else "rsa4"
      fit <- construct(x, template, backend = "native", userdefined = keys)
      fit$run()
      values <- fit$output$user_defined
      table <- persephone3:::sumArimaTable(fit)
      expect_equal(table$stderr^2, diag(values$regression.ml.pcovar))
      expect_equal(table$t, table$coef / table$stderr)
      expect_true(all(is.finite(table$p)))
      expect_equal(values$regression.ml.pcorr, stats::cov2cor(values$regression.ml.pcovar))
      expect_true(any(grepl("ARIMA parameters", capture.output(summary(fit)))))
      expect_silent(invisible(persephone3:::getArimaCoef(fit)))
      if (requireNamespace(paste0("rjd3", method), quietly = TRUE) &&
          persephone3:::oracle_domain_allows("bridge", "test-native-arma-information.R")) {
        ref <- construct(x, template, backend = "rjd3", userdefined = keys)
        ref$run()
        expect_equal(table, persephone3:::sumArimaTable(ref), tolerance = 1e-6)
        expect_equal(persephone3:::getArimaCoef(fit), persephone3:::getArimaCoef(ref),
                     tolerance = 1e-6)
        for (key in keys) {
          expect_equal(values[[key]], ref$output$user_defined[[key]], tolerance = 1e-6,
                       info = paste(method, template, key))
        }
      }
    }
  }
})
