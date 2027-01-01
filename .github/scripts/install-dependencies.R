# A cached rkalos can satisfy the package version while predating the fixes
# in DESCRIPTION. Check the revision before and after restoring dependencies.
pin <- trimws(unname(read.dcf("DESCRIPTION", fields = "Remotes")[1, 1]))
stopifnot(!is.na(pin), grepl("^github::statistikat/rkalos@[0-9a-f]{40}$", pin))
sha <- sub(".*@", "", pin)
installed <- function() {
  if (!length(find.package("rkalos", quiet = TRUE))) return(NULL)
  utils::packageDescription("rkalos")$RemoteSha
}
if (!identical(installed(), sha)) {
  message("Installing pinned rkalos ", sha)
  remotes::install_github(sub("^github::", "", pin), force = TRUE, upgrade = "never")
}
remotes::install_deps(dependencies = TRUE, upgrade = "never")
stopifnot(identical(installed(), sha))
message("Verified rkalos ", sha)
