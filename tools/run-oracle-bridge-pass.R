# Compare native fits, converted models and their diagnostics using the JVM
# math settings of the reference captures. On x86-64, export
#   JAVA_TOOL_OPTIONS="-XX:+UnlockDiagnosticVMOptions -XX:DisableIntrinsic=_dexp,_dlog"
# in the shell (or CI step) BEFORE R starts; R cannot change a running JVM's
# flags. The script pins PERSEPHONE_ORACLE_PASS=bridge; the capture-domain
# guard in R/helpers.R verifies the live JVM. R CMD check runs the default
# pass separately. On aarch64 both passes use the same math implementation.
files <- c("test-native-forecasts.R", "test-native-tramoseats-rsa1.R",
           "test-native-tramoseats-rsa3.R", "test-native-tramoseats-rsafull.R",
           "test-native-x13-estimated.R", "test-native-x11-mstats.R",
           "test-conversion-parity.R", "test-native-arma-information.R",
           "test-native-output-diagnostics.R")
Sys.setenv(PERSEPHONE_ORACLE_PASS = "bridge")
library(persephone3)
library(tinytest)
stopifnot(requireNamespace("rjd3x13", quietly = TRUE),
          requireNamespace("rjd3tramoseats", quietly = TRUE),
          persephone3:::oracle_domain_allows("bridge", "run-oracle-bridge-pass.R"))
fails <- 0L
total <- 0L
for (f in files) {
  res <- run_test_file(file.path("inst", "tinytest", f))
  stopifnot(length(res) > 0L)
  st <- as.matrix(summary(res))["Total", c("Results", "fails", "passes")]
  if (st[["fails"]] > 0L) print(res)
  total <- total + st[["Results"]]
  fails <- fails + st[["fails"]]
  cat(sprintf("FILE %s expectations=%d failing=%d\n", f, st[["Results"]], st[["fails"]]))
}
cat(sprintf("BRIDGE-PASS TOTAL files=%d expectations=%d fails=%d\n",
            length(files), total, fails))
quit(save = "no", status = if (fails > 0L) 1L else 0L)
