# From the repository root, with the pinned rkalos and this package installed.
# Java is used only to regenerate the reference files, never to grade a fit.
suppressPackageStartupMessages(library(persephone3))
path <- file.path("tools", "seats-quality")
inputs <- read.delim(file.path(path, "series.tsv"), header = FALSE,
                     col.names = c("id", "year", "month", "values"),
                     stringsAsFactors = FALSE)
expected <- read.delim(file.path(path, "grades.tsv"), stringsAsFactors = FALSE)
stopifnot(nrow(inputs) == 72L, !anyDuplicated(inputs$id),
          nrow(expected) == 936L, !anyDuplicated(expected$case))
tramo <- c(paste0("rsa", 0:5), "rsafull")
x13 <- c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c")
wk <- c("wk_seasonal_variance", "wk_irregular_variance", "wk_cross_correlation")
n.total <- n.wk <- 0L
max.error <- 0
for (i in seq_len(nrow(inputs))) {
  row <- inputs[i, ]
  y <- ts(scan(text = row$values, quiet = TRUE),
          start = c(row$year, row$month), frequency = 12L)
  for (method in c("perTramo", "perX13")) {
    seats <- method == "perTramo"
    presets <- if (seats) tramo else x13
    for (preset in presets) {
      id <- paste(row$id, method, preset, sep = "/")
      fit <- if (seats) perTramo(y, preset, backend = "native") else
        perX13(y, preset, backend = "native")
      fit$run()
      quality <- persephone3:::diagnostic_metrics(fit)$quality
      ref <- expected[match(id, expected$case), ]
      if (!identical(quality$source, "native") || !identical(quality$value, ref$total))
        stop(id, " expected ", ref$total, ", got ", quality$value)
      n.total <- n.total + 1L
      if (seats) {
        grades <- unname(quality$grades[wk])
        target <- c(ref$seasonal, ref$irregular, ref$cross)
        if (!identical(grades, target))
          stop(id, " expected ", toString(target), ", got ", toString(grades))
        p <- persephone3:::native_wk_pvalues(fit)
        delta <- abs(p - c(ref$p_seasonal, ref$p_irregular, ref$p_cross))
        if (length(delta) != 3L || any(!is.finite(delta)) || max(delta) > 2e-6)
          stop(id, " absolute WK p-value errors ", toString(delta))
        max.error <- max(max.error, delta)
        n.wk <- n.wk + length(grades)
      } else if (any(wk %in% names(quality$grades))) {
        stop(id, " unexpected WK grades on an X-13 fit")
      }
    }
  }
  if (i %% 12L == 0L) message(i, " of ", nrow(inputs), " series checked")
}
stopifnot(n.wk == 1512L, n.total == 936L,
          !any(c("rJava", "rjd3toolkit", "rjd3tramoseats", "rjd3x13") %in% loadedNamespaces()))
cat(sprintf("%d WK grades and %d overall grades matched JDemetra+ 3.9.0.\n", n.wk, n.total))
cat(sprintf("Largest absolute WK p-value difference %.10g\n", max.error))
