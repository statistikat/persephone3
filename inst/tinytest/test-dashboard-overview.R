local({
  app <- new.env(parent = asNamespace("shiny"))
  here <- getwd()
  setwd(system.file("app", package = "persephone3"))
  tryCatch(source("server.R", local = app), finally = setwd(here))

  # Saved monthly and quarterly fits require neither refits nor a Java backend.
  monthly <- perX13(AirPassengers, "rsa3", backend = "native")
  quarterly <- perTramo(UKgas, "rsa0", backend = "native")
  monthly$run()
  quarterly$run()
  group <- list(components = list(a = monthly, b = quarterly))
  registry <- app$dashboard_registry(group)
  facts <- app$overview_facts(group, registry)
  expect_identical(facts$id, c("node_1", "node_2"))
  expect_identical(facts$observations, c(144L, 108L))
  expect_identical(facts$log, c(TRUE, FALSE))
  expect_identical(facts$mode, c("Multiplicative", "Additive"))
  expect_identical(facts$model, rep("(0 1 1)(0 1 1)", 2))
  expect_identical(facts$quality, rep("good", 2))
  expect_identical(app$overview_facts(unserialize(serialize(group, NULL)), registry), facts)
  if (all(vapply(c("rjd3toolkit", "rjd3x13", "rjd3tramoseats"),
                 requireNamespace, logical(1), quietly = TRUE))) {
    reference <- perX13(AirPassengers, "rsa3", backend = "rjd3")
    reference$run()
    ref <- app$overview_facts(reference, app$dashboard_registry(reference))
    expect_identical(ref$mode, facts$mode[1])
    expect_identical(ref$log, facts$log[1])
    expect_identical(ref$model, facts$model[1])
    expect_identical(ref$quality, tolower(reference$output$user_defined$quality.summary))
    expect_identical(ref$quality, facts$quality[1])
  }

  # Two detected outliers count once. A supplied regressor is not a detection.
  automatic <- list(ts = monthly$ts, output = monthly$output, result = monthly$result)
  automatic$result$model$variables <- data.frame(
    name = c("AO", "LS"), type = c("AO", "LS"), coefficient = c(1, 2), position = c(5, 6))
  fixed <- list(ts = quarterly$ts, output = list(mode_effective = "pseudo_additive"),
    result = list(backend = "native", provenance = list(mode_effective = "pseudo_additive"),
      specification = list(variables = list(list(class = "outlier", coefficient = 3)))))
  missing <- list(ts = UKgas, diagnostics = list(quality = "<b>bad</b>"))
  tree <- list(ts = monthly$ts, output = list(user_defined = list(quality.summary = " Good ")),
               components = list(duplicate = automatic, more = list(components = list(
                 duplicate = fixed, missing = missing))))
  reg <- app$dashboard_registry(tree)
  rows <- app$overview_facts(tree, reg)
  expect_identical(rows$id, c("node_0", "node_1", "node_2", "node_2_1", "node_2_2"))
  expect_identical(rows$automatic, c(NA, TRUE, NA, FALSE, NA))
  expect_identical(rows$mode[4], "Pseudo-additive")
  expect_identical(rows$quality[1], "good")
  html <- as.character(app$overview_panel(rows, FALSE))
  for (label in c("Airline", "20.0%", "Unavailable", "Detected", "None detected", "&lt;")) {
    expect_true(grepl(label, html, fixed = TRUE))
  }
  expect_false(grepl("<b>", html, ignore.case = TRUE))
  empty <- list(components = list())
  no_rows <- app$overview_facts(empty, app$dashboard_registry(empty))
  expect_true(grepl("No series available", as.character(app$overview_panel(no_rows, FALSE))))

  old <- options(persephone.dashboard.object = tree)
  on.exit(options(old), add = TRUE)
  app$dashboard_single <- function(obj) shiny::div("Series detail")
  shiny::testServer(app$server, {
    session$setInputs(overview_scope = "selected")
    expect_true(grepl("No series selected", output$overview$html))
    session$setInputs("table-row_event" = list(id = "node_1", checked = TRUE))
    expect_true(grepl("Airline", output$overview$html))
    expect_true(grepl("100.0%", output$overview$html, fixed = TRUE))
    session$setInputs("table-row_event" = list(id = "node_2_1", checked = TRUE))
    expect_true(grepl("50.0%", output$overview$html, fixed = TRUE))
    session$setInputs(close_tab = "node_1")
    expect_false(grepl("Airline", output$overview$html))
    session$setInputs(overview_scope = "all")
    expect_true(grepl("20.0%", output$overview$html, fixed = TRUE))
    expect_identical(open_tabs(), "node_2_1")
  })
})
