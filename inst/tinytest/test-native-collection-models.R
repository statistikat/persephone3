# Reusing a model should be equivalent to constructing each series separately.
# Already configured component objects must keep their own model and context.
local({
  td <- genTd(firstYear = 1949, lastYear = 1962, hd = character())[[3]][, 1:6]
  for (method in c("x13", "tramoseats")) {
    construct <- if (method == "x13") perX13 else perTramo
    seed <- construct(AirPassengers, "rsa0", td = td, td.test = "None", backend = "native")
    prebuilt <- construct(AirPassengers, "rsa1", td = td[, 1, drop = FALSE],
                          td.test = "None", backend = "native")
    seed$run()
    opts <- list(method = method, backend = "native", spec = seed$specification, context = seed$context)
    inputs <- list(a = AirPassengers, b = prebuilt)
    batch <- do.call(perBatch, c(list(list = inputs), opts))
    hierarchy <- do.call(perHts, c(list(list = inputs), opts))
    grouped_opts <- list(list = c(inputs, list(total = 2 * AirPassengers)),
                         groups = list(total = c("a", "b")))
    group <- do.call(perHts, c(grouped_opts, opts))
    for (obj in list(batch, hierarchy, group)) {
      expect_identical(obj$components$a$specification, seed$specification)
      expect_identical(obj$components$a$context, seed$context)
      expect_identical(obj$components$b$specification, prebuilt$specification)
      expect_identical(obj$components$b$context, prebuilt$context)
      obj$run()
      expect_identical(obj$components$a$adjusted, seed$adjusted)
      expect_identical(nrow(getTradingDaysTable(obj$components$b)), 2L)
      expect_null(prebuilt$result)
    }
    expect_identical(hierarchy$specification, seed$specification)
    expect_identical(group$specification$total, seed$specification)
    expect_identical(group$components$total$context, seed$context)
    top <- do.call(perHts, c(grouped_opts, opts, list(iterate = FALSE)))
    expect_identical(top$specification$total, seed$specification)
    expect_identical(top$components$total$context, seed$context)
    expect_null(top$components$a$context)
    expect_identical(top$components$b$context, prebuilt$context)
    regular <- do.call(perHts, c(list(list = inputs, iterate = FALSE), opts))
    expect_identical(regular$specification, seed$specification)
    expect_identical(regular$context, seed$context)
    expect_null(regular$components$a$context)
    expect_identical(regular$components$b$context, prebuilt$context)
    mixed <- do.call(perHts, c(list(a = AirPassengers, b = AirPassengers,
                                    td = list(a = td[, 1, drop = FALSE])), opts))
    expect_identical(length(mixed$components$a$context$td), 1L)
    expect_identical(mixed$components$b$context, seed$context)
    expect_identical(mixed$context, seed$context)
    if (requireNamespace(paste0("rjd3", method), quietly = TRUE)) {
      ref <- construct(AirPassengers, "rsa0", td = td, td.test = "None", backend = "rjd3")
      ref$run()
      ref_batch <- perBatch(a = AirPassengers, b = AirPassengers, method = method, backend = "rjd3",
                            spec = ref$specification, context = ref$context)
      ref_batch$run()
      expect_identical(ref_batch$components$a$adjusted, ref$adjusted)
      expect_equal(batch$components$a$adjusted, ref$adjusted, tolerance = 1e-6)
    }
  }

  # Dotted options and count overrides in ... must remain distinguishable
  # from named inputs. Matrix time series are split by column.
  for (constructor in list(perBatch, perHts)) {
    obj <- constructor(td.sales = AirPassengers, arima = AirPassengers,
                       forecast = 5L, method = "x13", template = "rsa0", backend = "native")
    expect_identical(names(obj$components), c("td.sales", "arima"))
    expect_identical(obj$components$arima$params$forecast, 5L)
    obj <- constructor(list = cbind(a = AirPassengers, b = 2 * AirPassengers),
                       method = "x13", template = "rsa0", backend = "native")
    expect_identical(names(obj$components), c("a", "b"))
    expect_equal(obj$components$a$ts, AirPassengers)
  }
})
