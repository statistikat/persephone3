# Run at the repository root with the candidate package installed.
suppressPackageStartupMessages(library(persephone3))
path <- file.path("tools", "seats-quality")
panel <- read.delim(file.path(path, "series.tsv"), header = FALSE)
kosovo <- read.csv("inst/tinytest/fixtures/kosovo-air.csv")
cases <- list(Kosovo = ts(kosovo$passengers, start = 2025, frequency = 12))
prefixes <- function(id, x, sizes) {
  n <- sizes[sizes <= length(x)]
  setNames(lapply(n, function(i) window(x, end = time(x)[i])), paste(id, n))
}
cases <- c(cases, prefixes("Air", AirPassengers, 17:37), prefixes("Gas", UKgas, 11:24))
for (i in seq_len(nrow(panel))) {
  x <- ts(scan(text = panel$V4[i], quiet = TRUE), start = c(panel$V2[i], panel$V3[i]), frequency = 12)
  cases <- c(cases, prefixes(panel$V1[i], x, c(18, 19, 24, 25, 35, 36, 37, 84, 85)))
}
n <- lengths(cases)
short <- n < 3 * vapply(cases, frequency, numeric(1))
stopifnot(length(cases) == 678L, !anyDuplicated(names(cases)))
fits <- lapply(cases, function(x) {
  obj <- tryCatch({
    fit <- perTramo(x, "rsa0", backend = "native")
    fit$run()
    fit
  }, error = identity)
  if (length(x) < 18) {
    stopifnot(inherits(obj, "error"), grepl("at least 18", conditionMessage(obj)))
    return(NULL)
  }
  if (inherits(obj, "error")) stop(obj)
  original <- diagnosticsTable(obj)
  d <- diagnosticsTable(obj, history = TRUE)
  stopifnot(identical(tsp(obj$adjusted), tsp(x)), all(is.finite(obj$adjusted)),
            identical(d[names(original)], original),
            d$nObserved == length(x), d$nPeriods == length(x),
            startsWith(d$historyAdvice, "Review before use") == (length(x) < 3 * frequency(x)))
  list(sa = obj$adjusted, grade = d$TotalQ)
})
ok <- !vapply(fits, is.null, logical(1))
stopifnot(all(ok == (n >= 18)))
cat(sum(ok & short), "short fits,", sum(vapply(fits[ok & short],
    function(fit) fit$grade == "Good", logical(1))), "graded Good\n")

# Revision of the previous endpoint when one more observation becomes available.
for (size in c(18, 24, 35, 36, 84)) {
  ids <- panel$V1[paste(panel$V1, size + 1) %in% names(fits)]
  revised <- vapply(ids, function(id) {
    key <- paste(id, size)
    delta <- fits[[paste(id, size + 1)]]$sa[size] - fits[[key]]$sa[size]
    abs(delta) / mean(abs(cases[[key]])) * 100
  }, numeric(1))
  cat(sprintf("%d months, %d series, median %.3f%%\n", size, length(ids), median(revised)))
}

if ("--java" %in% commandArgs(TRUE)) {
  input <- tempfile()
  lines <- vapply(names(cases), function(id) {
    x <- cases[[id]]
    paste(c(id, start(x), frequency(x), paste(sprintf("%.17g", x), collapse = " ")), collapse = "\t")
  }, character(1))
  writeLines(lines, input)
  reference <- system2("java", c(file.path(path, "ShortHistory.java"), shQuote(input)), stdout = TRUE)
  unlink(input)
  stopifnot(is.null(attr(reference, "status")))
  jd <- read.delim(text = reference, header = FALSE, colClasses = "character")
  valid <- jd$V2 != "unavailable"
  stopifnot(identical(jd$V1, names(cases)), all(valid == !short))
  paired <- which(ok & valid)
  errors <- vapply(paired, function(i) {
    y <- scan(text = jd$V2[i], quiet = TRUE)
    stopifnot(length(y) == n[i])
    max(abs(y - fits[[i]]$sa)) / max(1, max(abs(y)))
  }, numeric(1))
  stopifnot(max(errors) < 1e-8)
  cat(length(errors), "paired, maximum scaled difference", max(errors), "\n")
}
