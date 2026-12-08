# Frozen JDemetra+ captures used by the adapter tests, copied unchanged from
# fixtures/native inside tests/fixtures.tar.xz in statistikat/rkalos 0.1.1
# (21d4c89eec73a102378edd831a327c654dc3bf88). Member paths are relative to
# that directory. The decimal, binary64 and case readers below come from
# tests/suite/helpers/fixtures.R in the same revision.
directory <- tempfile("persephone3-jvm-")
dir.create(directory)
archive <- system.file("tinytest/fixtures/native/jvm-bridge.tar.xz",
                       package = "persephone3", mustWork = TRUE)
utils::untar(archive, exdir = directory, tar = "internal")

# The frozen decimal strings encode binary64 values. On platforms where long
# double == double, R's decimal conversion can round these one ULP away.
fixture_doubles <- function(values) {
  result <- rep(NA_real_, length(values))
  result[values %in% c("Inf", "+Inf")] <- Inf
  result[values %in% "-Inf"] <- -Inf
  finite <- !is.na(values) & !values %in% c("NA", "NaN", "", "Inf", "+Inf", "-Inf")
  if (any(finite)) {
    json <- paste0("[", paste(values[finite], collapse=","), "]")
    result[finite] <- jsonlite::fromJSON(json)
  }
  result
}

fixture_hex_doubles <- function(tokens) {
  b <- vapply(seq(1L, 15L, 2L), function(i) strtoi(substr(tokens, i, i + 1L), 16L),
              integer(length(tokens)))
  stream <- if (length(tokens) == 1L) b else t(b)
  readBin(as.raw(stream), double(), n = length(tokens), endian = "big")
}

fixture_named_rsa0_cases <- function(path) {
  lines <- readLines(path)
  blocks <- split(lines, cumsum(startsWith(lines, "case ")))
  ids <- vapply(blocks, function(x) sub("^case ", "", x[1L]), character(1))
  stats::setNames(blocks, ids)
}
