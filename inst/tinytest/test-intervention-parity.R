if (requireNamespace("rjd3x13", quietly = TRUE) &&
    requireNamespace("rjd3tramoseats", quietly = TRUE)) {
  message("Compare ramp and intervention columns with JDemetra+")
  for (frequency in c(4, 12)) {
    domain <- stats::ts(seq_len(20 * frequency), start = c(2001, 3), frequency = frequency)
    starts <- c("2000-12-01", "2005-04-04", "2005-06-07", "2006-03-12")
    ends <- c("2001-02-01", "2005-07-14", "2005-08-12", "2006-06-30")
    spans <- Map(function(start, end) list(start = start, end = end), starts, ends)
    for (span in spans) {
      rule <- c(list(type = "RAMP"), span)
      reference <- rjd3toolkit::ramp_variable(s = domain, range = c(span$start, span$end))
      expect_equal(persephone3:::native_event_column(rule, domain), reference, tolerance = 1e-14)
    }
    for (delta in c(0, .63, -.35)) for (seasonal in c(0, .31)) {
      rule <- list(type = "IV", sequences = spans, delta = delta, seasonaldelta = seasonal)
      reference <- rjd3toolkit::intervention_variable(s = domain, starts = starts, ends = ends,
                                                      delta = delta, seasonaldelta = seasonal)
      expect_equal(persephone3:::native_event_column(rule, domain), reference, tolerance = 1e-14)
    }
  }

  message("Rebuild fitted JD3 ramps and interventions, including fixed coefficients")
  # In JD+ 3.10.0, ramps precede interventions in the regression and X-13
  # passes their uncorrected observations to X-11. Recreate the 3.9 design
  # using JD+'s own columns in the original order and with the original
  # component assignments. Keep converting the actual saved specification.
  ordered_event_fit <- function(constructor, spec, beta) {
    regression <- spec[[1]]$regression
    iv <- regression$interventions[[1L]]
    ramp <- regression$ramps[[1L]]
    pulse <- rjd3toolkit::intervention_variable(
      s = AirPassengers, starts = vapply(iv$sequences, `[[`, "", "start"),
      ends = vapply(iv$sequences, `[[`, "", "end"), delta = iv$delta,
      seasonaldelta = iv$seasonaldelta)
    rise <- rjd3toolkit::ramp_variable(s = AirPassengers, range = c(ramp$start, ramp$end))
    context <- list(calendars = list(), variables = list(r = list(pulse = pulse, rise = rise)))
    spec[[1]]$regression[c("interventions", "ramps")] <- list(NULL)
    spec <- rjd3toolkit::add_usrdefvar(spec, name = "pulse", coef = 0, regeffect = iv$regeffect)
    spec <- rjd3toolkit::add_usrdefvar(spec, name = "rise", coef = beta, regeffect = "Undefined")
    obj <- constructor(AirPassengers, template = "rsa0", spec = spec, context = context,
                       backend = "rjd3", userdefined = "decomposition.y_cmp")
    obj$run()
    obj
  }
  for (constructor in list(perX13, perTramo)) {
    for (beta in c(0, 0.03)) {
      reference <- constructor(AirPassengers, template = "rsa0", backend = "rjd3",
          addramp.start = "1952-03-01", addramp.end = "1953-08-01", addramp.name = "rise",
          addramp.coef = beta)
      spec <- reference$params
      spec[[1]]$regression$interventions <- list(list(name = "pulse",
        sequences = list(list(start = "1954-02-01", end = "1954-05-01"),
                         list(start = "1956-11-02", end = "1956-12-24")),
        delta = 0, seasonaldelta = 0, coef = NULL, regeffect = "Irregular"))
      reference <- constructor(AirPassengers, template = "rsa0", spec = spec, backend = "rjd3",
                               userdefined = "decomposition.y_cmp")
      invisible(reference$run())
      native <- asNative(reference)
      components <- reference
      terms <- reference$getRegressors()
      coefficients <- terms$value
      if (utils::packageVersion("rjd3toolkit") == "3.10.0") {
        expect_identical(tail(terms$type, 2L), c("RAMP", "IV"))
        ordered <- ordered_event_fit(constructor, spec, beta)
        labels <- sub("^r[.]", "", ordered$getRegressors()$name)
        expect_identical(sort(labels), sort(terms$name))
        terms <- terms[match(labels, terms$name), ]
        coefficients <- ordered$getRegressors()$value
        if (identical(constructor, perX13)) {
          expect_equal(reference$output$user_defined$decomposition.y_cmp, AirPassengers)
          pulse <- ordered$context$variables$r$pulse
          corrected <- AirPassengers - pulse * coefficients[labels == "pulse"]
          expect_equal(ordered$output$user_defined$decomposition.y_cmp, corrected, tolerance = 2e-8)
          expect_equal(native$output$user_defined$decomposition.y_cmp, corrected, tolerance = 2e-8)
          components <- ordered
        }
      }
      expect_equal(native$adjusted, components$adjusted, tolerance = 2e-8)
      expect_equal(native$result$components$t, components$result$components$t, tolerance = 2e-8)
      expect_equal(native$result$components$i, components$result$components$i, tolerance = 2e-8)
      expect_equal(native$getRegressors()$name, terms$name)
      expect_equal(native$getRegressors()$type, terms$type)
      expect_equal(native$getRegressors()$value, coefficients, tolerance = 2e-8)
    }
  }

  message("Future observations outside the supplied regressor domain")
  promo <- AirPassengers * 0
  promo[c(62:65, 95:96)] <- 1
  context <- list(calendars = list(), variables = list(r = list(promo = promo)))
  for (constructor in list(perX13, perTramo)) {
    for (beta in c(0, .1)) {
      spec <- constructor(AirPassengers, template = "rsa0", backend = "rjd3")$params
      spec <- rjd3toolkit::add_usrdefvar(spec, name = "promo", coef = beta, regeffect = "Irregular")
      reference <- constructor(AirPassengers, backend = "rjd3", spec = spec, context = context)
      invisible(reference$run())
      native <- asNative(reference)
      expected <- reference$output$user_defined$y_f
      points <- as.numeric(native$result$forecasts$points$y)
      expect_true(all(is.finite(points)))
      expect_equal(points[seq_along(expected)], as.numeric(expected), tolerance = 2e-8)
    }
  }

  message("Fixed TRAMO interventions extending into the forecast period")
  for (effect in c("Undefined", "Irregular", "Trend")) {
    spec <- perTramo(AirPassengers, template = "rsa3", backend = "rjd3")$params
    spec[[1]]$regression$interventions <- list(list(name = "pulse",
      sequences = list(list(start = "1953-02-01", end = "1954-05-01"),
                       list(start = "1960-11-02", end = "1961-12-24")),
      delta = 0, seasonaldelta = 0, coef = list(value = .1, type = "FIXED"), regeffect = effect))
    reference <- perTramo(AirPassengers, backend = "rjd3", spec = spec)
    invisible(reference$run())
    native <- asNative(reference)
    for (key in c("y", "sa", "t", "i")) {
      expected <- reference$output$user_defined[[paste0(key, "_f")]]
      actual <- native$result$forecasts$points[[key]]
      expect_equal(as.numeric(actual)[seq_along(expected)], as.numeric(expected), tolerance = 2e-8)
    }
    expected <- reference$output$user_defined$y_ef
    errors <- native$result$forecasts$standard_errors$y
    expect_equal(as.numeric(errors)[seq_along(expected)], as.numeric(expected), tolerance = 2e-8)
  }
}
