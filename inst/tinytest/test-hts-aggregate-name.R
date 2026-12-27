# The top-level label must never become part of a hierarchy path.
local({
  app <- new.env()
  sys.source(system.file("app", "helpers.R", package = "persephone3"), envir = app)
  branch <- perHts(a = mdeaths, b = fdeaths, method = "x13", template = "rsa0",
                   adjustment = "direct", aggregate_name = "Child total", backend = "native")
  make_tree <- function(...) {
    perHts(region = branch, other = mdeaths, method = "x13", template = "rsa0",
           backend = "native", ...)
  }
  plain <- make_tree()
  expect_null(plain$aggregate_name)
  expect_false("label" %in% names(plain$qualityTable()))
  ids <- c("", "region", "region/a", "region/b", "other")
  expect_identical(plain$qualityTable()$component, ids)

  label <- "Total / <A & B>"
  tree <- make_tree(aggregate_name = label)
  expect_identical(tree$aggregate_name, label)
  expect_error(tree$aggregate_name <- "Changed")
  expect_true(any(grepl(label, capture.output(print(tree)), fixed = TRUE)))
  expect_identical(tree$qualityTable()$label, c(label, ids[-1]))
  expect_identical(tree$qualityTable()$component, ids)
  expect_identical(tree$getComponent(""), tree)
  expect_identical(tree$getComponent("region/a")$ts, mdeaths)
  expect_identical(names(tree$params), names(plain$params))
  expect_identical(tree$specification, plain$specification)

  tree$run()
  quality <- tree$qualityTable()
  expect_identical(quality$label[quality$component == ""], rep(label, 2L))
  expect_identical(quality$agg[quality$component == ""], c("direct", "indirect"))
  expect_identical(quality$label[quality$component != ""],
                   quality$component[quality$component != ""])
  expect_identical(tree$directHierarchy$roots, "aggregate")
  expect_identical(tree$reconcile()$fixed, "aggregate")
  expect_true(any(grepl(label, capture.output(print(tree)), fixed = TRUE)))
  restored <- unserialize(serialize(tree, NULL))
  expect_identical(restored$aggregate_name, label)
  expect_identical(restored$adjustedDirect, tree$adjustedDirect)
  expect_identical(restored$qualityTable(), quality)
  registry <- app$dashboard_registry(restored)
  expect_identical(registry$label, c(label, "region", "a", "b", "other"))
  expect_identical(registry$id, c("node_0", "node_1", "node_1_1", "node_1_2", "node_2"))
  expect_identical(app$dashboard_series(restored, "node_0", registry), restored)

  # A duplicate label is harmless because routing uses the path.
  quarterly <- perHts(total = UKgas, other = UKgas, aggregate_name = "total",
                      adjustment = "direct", method = "x13", template = "rsa0",
                      backend = "native")
  quarterly$run()
  expect_identical(quarterly$qualityTable()$label, c("total", "total", "other"))
  expect_identical(quarterly$getComponent("total")$ts, UKgas)
  expect_identical(app$dashboard_registry(quarterly)$id, c("node_0", "node_1", "node_2"))

  for (bad in list(NA_character_, "", "  ", 42, character(), c("x", "y"), matrix("x"))) {
    expect_error(make_tree(aggregate_name = bad), "aggregate_name")
  }
  expect_error(perHts(a = mdeaths, b = fdeaths, sum = mdeaths + fdeaths,
                      groups = list(sum = c("a", "b")), aggregate_name = "Total"),
               "groups")
})
