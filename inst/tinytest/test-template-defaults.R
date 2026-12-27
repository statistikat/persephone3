# Check the effective specifications, including the underlying rjd3 defaults.
local({
  backends <- "native"
  if (all(vapply(c("rjd3toolkit", "rjd3x13", "rjd3tramoseats"),
                 requireNamespace, logical(1), quietly = TRUE))) {
    backends <- c(backends, "rjd3")
  }
  for (backend in backends) {
    for (series in list(AirPassengers, UKgas)) {
      for (method in c("x13", "tramoseats")) {
        single <- if (method == "x13") perX13 else perTramo
        specs <- function(...) {
          one <- single(series, backend = backend, ...)
          batch <- perBatch(a = series, b = series, method = method, backend = backend, ...)
          tree <- perHts(a = series, b = series, method = method, backend = backend, ...)
          c(list(one$specification, tree$specification), batch$specification,
            lapply(tree$components, function(node) node$specification))
        }
        defaults <- specs()
        expect_identical(defaults, specs(template = "rsa3"))
        expect_identical(unname(vapply(defaults, `[[`, "", "template")), rep("rsa3", 6L))
        other <- specs(template = "rsa0")
        expect_identical(unname(vapply(other, `[[`, "", "template")), rep("rsa0", 6L))
      }
    }
  }
})
