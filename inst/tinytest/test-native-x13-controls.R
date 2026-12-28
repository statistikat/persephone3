# JDemetra+ 3.9.0 reference observations, including the two different
# estimation domains and outliers competing for the same date.
check_x13 <- function(template, options, expected, context = NULL) {
  fit <- perX13(AirPassengers, template, backend = "native", speclist = options, context = context)
  fit$run()
  expect_equal(as.numeric(fit$adjusted[c(1, 43, 51, 144)]), expected, tolerance = 1e-9)
  fit
}

fixed <- list(transform.fun = "Log", addout.type = "AO", addout.date = "1954-02-01", addout.coef = 0.1)
fit <- check_x13("rsa1", fixed, c(124.41333561677, 193.395256123228, 226.803028653173, 488.970159634627))
events <- fit$getOutliers()
expect_equal(events$type, c("AO", "TC", "TC"))
expect_equal(events$autoout, c(FALSE, TRUE, TRUE))
expect_equal(events$coef.value[1L], 0.1)
fit <- check_x13("rsa5c", fixed, c(124.706036828333, 193.789422152615, 227.867820113383, 488.934959047493))
expect_equal(fit$getOutliers()$type, "AO")

promo <- AirPassengers * 0
promo[c(62:65, 95:96)] <- 1
ctx <- list(calendars = list(), variables = list(r = list(u = promo)))
fit <- check_x13("rsa4", list(transform.fun = "Log", usrdefvar.name = "u", usrdefvar.label = "Promo",
    usrdefvar.coef = 0.1, usrdefvar.regeffect = "Irregular"),
    c(123.886024267417, 192.397647513403, 231.813829511879, 492.344418013954), ctx)
expect_true("Promo" %in% fit$getRegressors()$name)
expect_true(all(is.finite(fit$forecasts$points$y)))
expect_error(perX13(AirPassengers, backend = "native", context = ctx, usrdefvar.name = "missing"),
             "Missing saved regressor")

fit <- check_x13("rsa4", list(estimate.type = "Last", estimate.n1 = 121L),
    c(121.224864644023, 194.727131502542, 228.186846544468, 491.098594847479))
expect_equal(tsp(fit$adjusted), tsp(AirPassengers))
expect_equal(tsp(fit$output$residuals$tsres), c(1952, 1960 + 11/12, 12))
expect_equal(nrow(fit$getOutliers()), 0L)
fit <- check_x13("rsa0", list(basic.preprocessing = FALSE),
    c(127.41654356301, 188.470932661684, 229.910439590032, 477.613977525229))
expect_null(fit$forecasts)
expect_null(fit$output$residuals)
expect_null(fit$output$model)
fit <- check_x13("rsa4", list(td.leapyear = "LengthOfPeriod"),
    c(122.029728523801, 194.466613577885, 228.191144556804, 491.596475784017))
fit <- check_x13("rsa4", list(easter.enabled = TRUE, easter.julian = TRUE, easter.test = "None"),
    c(123.395550644963, 194.441348217733, 228.421556697792, 491.093070965449))

# Fixed calendar coefficients, including the LP column in a free TD block.
fit <- check_x13("rsa4", list(td.option = "WorkingDays", td.test = "None",
    td.leapyear = "LeapYear", td.leapyear.coef = 0.02, td.leapyear.coef.type = "Fixed"),
    c(122.665771326152, 194.427780226775, 227.83289091385, 491.3849254974))
fit <- check_x13("rsa4", list(td.option = "WorkingDays", td.test = "None",
    td.coef = 0.02, td.coef.type = "Fixed"),
    c(127.630579673, 188.266021182456, 230.025541431411, 484.957075076867))
fit <- check_x13("rsa4", list(easter.enabled = TRUE, easter.test = "None",
    easter.coef = 0.02, easter.coef.type = "Fixed"),
    c(121.852279590749, 194.242021847665, 227.355225804305, 491.735382071424))
fit <- check_x13("rsa4", list(td.automatic = "Aic"),
    c(123.602817538802, 193.860236041329, 227.601957880783, 488.180365405643))
fit <- check_x13("rsa4", list(td.automatic = "Bic"),
    c(121.720228162072, 194.435201388635, 228.24174391031, 491.878648677768))
fit <- check_x13("rsa4", list(td.automatic = "WaldTest"),
    c(124.560224752258, 193.719545221895, 227.785430955959, 489.060288434163))
