# The frozen values below were captured with rjd3x13 and rjd3tramoseats 3.9.0.
local({
  java <- function() intersect(c("rJava", "rjd3toolkit", "rjd3x13", "rjd3tramoseats"), loadedNamespaces())
  before <- java()
  plain <- perX13(AirPassengers, "rsa0", backend = "native")
  plain$run()
  expect_null(plain$output$user_defined)
  keys <- c("sa", "decomposition.d8", "decomposition.x11-all", "likelihood.aicc", "period",
            "cal_f(12)", "y_f(6)", "y_ef(-1)", "m-statistics.m1", "sa")
  a <- perX13(AirPassengers, "rsa0", backend = "native", userdefined = keys)
  output <- a$run()
  ud <- output$user_defined
  expect_identical(class(ud), "user_defined")
  expect_identical(names(ud), union(keys, persephone3:::userdefined_default))
  expect_identical(ud, a$result$raw$user_defined)
  expect_identical(ud$sa, plain$adjusted)
  expect_identical(ud$decomposition.d8, output$selection$d$tables$D8)
  expect_identical(dim(ud[["decomposition.x11-all"]]), c(156L, 38L))
  expect_identical(ud[["decomposition.x11-all"]][, 33L], as.numeric(ud$decomposition.d8))
  expect_identical(ud[["cal_f(12)"]], ud$cal_f)
  expect_identical(ud[["y_f(6)"]], stats::window(ud$y_f, end = c(1961, 6)))
  expect_identical(ud[["y_ef(-1)"]], ud$y_ef)
  expect_identical(ud[["m-statistics.m1"]], output$x11_mstats$m1)
  expect_equal(ud$likelihood.aicc, 1021.19194657318, tolerance = 1e-6)
  expect_identical(ud$quality.summary, "Severe")
  expect_identical(ud[["diagnostics.seas-res-spectralpeaks"]], "At.At.--.--.--.--")
  expect_identical(ud[["diagnostics.seas-si-combined3"]], "Present")
  expect_identical(class(ud[["diagnostics.seas-sa-f"]]), c("JD3_TEST", "JD3"))
  expect_equal(ud[["diagnostics.seas-sa-f"]]$pvalue, 0.5452582, tolerance = 1e-5)
  expect_true("regression.td(*)" %in% names(ud))
  expect_null(ud[["regression.td(*)"]])

  # A nonseasonal X-11 fit shortens three tables by one year. All
  # slices, including the two B1 extensions, must retain their dates.
  dated <- perX13(AirPassengers, "rsa0", backend = "native",
    speclist = list(backcast = 3L, forecast = 6L, x11.seasonal.comp = FALSE),
    userdefined = paste0("decomposition.", c("y_cmp_b", "y_cmp_f", "b5", "c5", "d5", "x11-all")))
  dated$run()
  tables <- dated$output$user_defined
  b1 <- dated$output$selection$b$tables$B1
  expect_identical(tables$decomposition.y_cmp_b, stats::window(b1, end = c(1948, 12)))
  expect_identical(tables$decomposition.y_cmp_f, stats::window(b1, start = c(1961, 1)))
  for (stage in c("b", "c", "d")) {
    full <- dated$output$selection[[stage]]$tables[[paste0(toupper(stage), "5")]]
    expect_identical(tables[[paste0("decomposition.", stage, "5")]],
                     stats::window(full, end = c(1960, 6)))
  }
  expect_identical(dim(tables[["decomposition.x11-all"]]), c(153L, 38L))

  # An explicit request for a default field must still create the projection.
  a$updateParams(userdefined = "sa")
  a$run()
  expect_identical(a$output$user_defined$sa, plain$adjusted)
  expect_false("decomposition.d8" %in% names(a$output$user_defined))
  a$updateParams(userdefined = NULL)
  a$run()
  expect_identical(a$output, plain$output)

  # The explicitly indexed forecast comes from preprocessing. This series
  # distinguishes that value from the merged SEATS forecast.
  keys <- c("decomposition.sa_lin", "decomposition.t_lin_ef", "y_f(3)", "cal_f(8)", "y_ef(8)")
  b <- perTramo(UKgas, "rsa0", backend = "native", userdefined = keys)
  b$run()
  v <- b$output$user_defined
  expect_identical(names(v), union(keys, persephone3:::userdefined_default))
  expect_equal(as.numeric(v[["y_f(3)"]]), c(1208.258580349, 657.868515930, 392.452601669), tolerance = 1e-6)
  expect_equal(v$y_f[1L], 1207.693266013, tolerance = 1e-6)
  expect_identical(v$y_f, b$forecasts$points$y)
  expect_equal(v$decomposition.sa_lin[1L], 123.529923201, tolerance = 1e-6)
  expect_identical(length(v$decomposition.t_lin_ef), 8L)
  expect_identical(length(v[["cal_f(8)"]]), 8L)
  expect_identical(length(v$cal_f), 4L)
  expect_identical(length(v[["y_ef(8)"]]), 8L)
  expect_identical(v[["diagnostics.seas-res-spectralpeaks"]], "-T.--")
  expect_identical(v[["diagnostics.seas-si-combined3"]], "ProbablyNone")
  expect_identical(unserialize(serialize(b, NULL))$output$user_defined, v)
  expect_null(v$decomposition.d9)

  x <- persephone3::pi_unadj[, "BE"]
  fit <- perX13(x, "rsa4", backend = "native",
                userdefined = c("regression.outlier(1)", "regression.outlier(2)", "regression.td(*)"))
  fit$run()
  u <- fit$output$user_defined
  expect_identical(u[["regression.outlier(*)"]], u[["regression.outlier(1)"]])
  expect_identical(rownames(u[["regression.outlier(2)"]]), "AO (2009-05)")
  expect_equal(u[["regression.td(*)"]][1L, 1:2], c(0.0078252434145, 0.0005145272430),
               check.attributes = FALSE, tolerance = 1e-5)
  expect_identical(u[["diagnostics.seas-si-combined3"]], "ProbablyNone")

  # Exercise the deferred batch and hierarchy paths as well as a scalar fit.
  inputs <- list(a = AirPassengers, b = AirPassengers)
  batch <- perBatch(list = inputs, method = "x13", backend = "native", userdefined = "period")
  batch$run()
  for (node in batch$components) expect_identical(node$output$user_defined$period, 12)
  tree <- perHts(list = inputs, method = "tramoseats", backend = "native",
                 userdefined = "period", iterate = TRUE)
  tree$run()
  expect_identical(tree$output$user_defined$period, 12)
  for (node in tree$components) expect_identical(node$output$user_defined$period, 12)
  grouped <- perHts(list = c(inputs, list(total = 2 * AirPassengers)), method = "x13",
                    groups = list(total = c("a", "b")), backend = "native",
                    iterate = FALSE, userdefined = "period")
  grouped$run()
  expect_identical(grouped$components$total$output$user_defined$period, 12)
  expect_null(grouped$components$a$output$user_defined)

  # Dated regressor names and standard errors are available through the
  # same descriptor interface as stock calendar groups.
  td <- genTd(firstYear = 1949, lastYear = 1962, hd = character())[[3]][, 1:6]
  for (constructor in list(perX13, perTramo)) {
    custom <- constructor(AirPassengers, "rsa0", backend = "native", td = td, td.test = "None",
                          userdefined = c("regression.td(2)", "regression.td-ftest"))
    custom$run()
    extra <- custom$output$user_defined
    expect_identical(extra$regression.ntd, 6)
    expect_identical(rownames(extra[["regression.td(2)"]]), "REGS_TD.Tuesday")
    expect_equal(extra[["regression.td(2)"]][1L, 2L], custom$output$external_regression$table$stde[2L])
    expect_identical(extra[["regression.td-ftest"]]$value, custom$output$external_regression$joint$value)
    expect_null(extra[["regression.td-derived"]])

    bad <- constructor(AirPassengers, "rsa0", backend = "native", userdefined = "unknown.name")
    expect_error(bad$run(), "unknown.name")
    expect_null(bad$output)
    bad$updateParams(userdefined = "cal_f(90)")
    expect_error(bad$run(), "cal_f", fixed = TRUE)
  }
  expect_identical(java(), before)
})

# With a reference installation, check every default descriptor including
# empty slots, dated components, coefficient labels and test distributions.
local({
  for (method in c("x13", "tramoseats")) {
    if (!requireNamespace(paste0("rjd3", method), quietly = TRUE)) next
    constructor <- if (method == "x13") perX13 else perTramo
    for (x in list(UKgas, persephone3::pi_unadj[, "BE"])) {
      keys <- c("period", "span.start", "log", "likelihood.aic", "arima.p", "regression.nout",
                "ylin", "l", "det", "ycal", "seasonal", "regression.ml.parameters",
                "y_f(3)", "cal_f(4)", "y_ef(4)",
                if (method == "x13") c("decomposition.d8", "decomposition.x11-all", "finals.d11")
                else c("decomposition.sa_lin", "decomposition.i_lin_ef"))
      extract <- function(backend) {
        obj <- constructor(x, "rsa4", backend = backend, userdefined = keys)
        obj$run()
        obj$output$user_defined
      }
      actual <- extract("native")
      expected <- extract("rjd3")
      expect_identical(names(actual), names(expected))
      if (utils::packageVersion("rjd3toolkit") == "3.10.0") {
        # 3.10.0 leaves the integrated mean in ylin and includes it in
        # det. The 3.9 contract removes the mean from both. Recover each
        # from the complementary JD+ series on these complete samples.
        expect_null(expected[["l"]])
        remove <- function(effect) if (expected$log) expected$y / effect else expected$y - effect
        linear <- remove(expected$det)
        expected$det <- remove(expected$ylin)
        expected$ylin <- linear
        expected$l <- if (expected$log) log(linear) else linear
      }
      for (key in names(expected)) {
        expect_equal(actual[[key]], expected[[key]], tolerance = 1e-6,
                     info = paste(method, frequency(x), key))
      }
    }
  }
})
