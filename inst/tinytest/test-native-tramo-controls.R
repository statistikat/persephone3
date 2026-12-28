# Public setter combinations and four adjusted observations from JDemetra+
# 3.9.0. These run without a Java installation.
check_tramo <- function(template, options, expected) {
  fit <- perTramo(AirPassengers, template, backend = "native", speclist = options)
  fit$run()
  values <- fit$adjusted[c(1, 43, 51, 144)]
  max(abs(values - expected)) < 1e-7
}
expect_true(check_tramo("rsa4", list(td.option = "TD3c"),
  c(122.865760600122, 196.068711088044, 226.362519618529, 485.548931588475)))
expect_true(check_tramo("rsa3", list(easter.enabled = TRUE),
  c(123.846106590393, 193.633357966547, 227.043225766371, 490.576235324749)))
expect_true(check_tramo("rsa3", list(addout.type = "SO", addout.date = "1952-01-01"),
  c(124.501613163888, 193.497843410031, 227.715969981566, 490.469875562685)))
expect_true(check_tramo("rsafull", list(arima = c(0, 1, 1, 0, 1, 1),
  arima.coef = c(-0.42, -0.6), arima.coef.type = "Fixed"),
  c(122.479716534737, 194.512594612315, 227.247994994349, 487.883630779919)))
expect_true(check_tramo("rsa1", list(seats.bias = FALSE),
  c(122.714286049028, 191.878530429917, 225.506660001403, 486.19869876609)))
expect_true(check_tramo("rsa4", list(td.autoadjust = TRUE),
  c(122.780106915694, 195.587014834429, 226.155785115396, 488.221610176229)))
expect_true(check_tramo("rsa3", list(transform.adjust = "LengthOfPeriod"),
  c(123.915696366877, 193.711424415182, 227.293785208888, 490.157854383763)))
expect_true(check_tramo("rsa4", list(td.automatic = "Aic"),
  c(123.136143175076, 197.036936201035, 226.105404811896, 485.476029428382)))
expect_true(check_tramo("rsa3", list(td.automatic = "Bic"),
  c(122.895442315924, 195.860135002875, 223.647483236394, 489.876387949231)))
expect_true(check_tramo("rsa3", list(td.stocktd = 3L),
  c(122.832407602227, 194.933927548051, 226.431279442339, 489.391925686513)))
expect_true(check_tramo("rsa3", list(estimate.type = "First", estimate.n0 = 132L),
  c(123.826548880448, 193.514502779841, 227.514988589977, 490.467223782064)))
expect_true(check_tramo("rsa3", list(estimate.type = "Last", estimate.n1 = 132L),
  c(124.041653791684, 193.088402764369, 228.610008122802, 493.465491324198)))
expect_true(check_tramo("rsa4", list(estimate.type = "Excluding", estimate.n0 = 12L, estimate.n1 = 12L),
  c(122.793470070269, 195.694205484926, 226.525338792112, 487.256651955767)))
expect_true(check_tramo("rsa3", list(td.option = "WorkingDays", td.test = "None",
  td.coef = 0.02, td.leapyear = "LeapYear", td.leapyear.coef = 0.04,
  easter.enabled = TRUE, easter.test = "None", easter.coef = 0.1),
  c(131.493255003087, 182.703109686326, 228.79381582865, 502.915697512659)))
expect_true(check_tramo("rsa4", list(td.option = "TradingDays", td.test = "None",
  td.coef = (1:6) * 0.001), c(124.718596572054, 190.320501286961, 232.912767428571, 488.228095358269)))

snapshot <- persephone3:::native_jd_reference("tramoseats", "rsa3")
class(snapshot) <- "JD3_TRAMOSEATS_SPEC"
snapshot$tramo$regression$td$td <- "TD3"
snapshot$tramo$regression$td$tdcoefficients <- matrix(list(0.02, "ESTIMATED", -0.01, "FIXED"), nrow = 2L)
converted <- asNative(snapshot, ts = AirPassengers)
reg <- converted$getRegressors()
expect_identical(reg$name, c("week", "sat"))
expect_identical(is.na(reg$stde), c(FALSE, TRUE))
expect_true(max(abs(reg$value - c(-0.00110736000353234, -0.01))) < 1e-10)

snapshot$seats$approximation <- "APP_NOISY"
noisy <- asNative(snapshot, ts = AirPassengers)
expect_equal(noisy$adjusted, converted$adjusted)
expect_true(check_tramo("rsa4", list(td.option = "td3c", setout.method = "AddOne",
  automdl.balanced = FALSE, transform.aicdiff = 4),
  c(122.865760600122, 196.068711088044, 226.362519618529, 485.548931588475)))

kalman <- c(125.041381385253, 196.890547173525, 224.245124769869, 488.754932469809)
expect_true(check_tramo("rsa0", list(seats.algorithm = "KalmanSmoother"), kalman))
snapshot <- persephone3:::native_jd_reference("tramoseats", "rsa0")
class(snapshot) <- "JD3_TRAMOSEATS_SPEC"
snapshot$seats$algorithm <- "ALG_KALMANSMOOTHER"
converted <- asNative(snapshot, ts = AirPassengers)
expect_true(max(abs(converted$adjusted[c(1, 43, 51, 144)] - kalman)) < 1e-7)
