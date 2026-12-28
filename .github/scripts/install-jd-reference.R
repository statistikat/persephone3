# The saved examples, model outputs and quality grades use JDemetra+ 3.9.0.
# Run in a fresh R process after installing dependencies, before loading Java.
versions <- c(rjd3jars = "0.0.6", rjd3toolkit = "3.9.1",
              rjd3x13 = "3.9.0", rjd3tramoseats = "3.9.0")
sha256 <- c(
  rjd3jars = "70f2e9c405a1ca1b44cfc3d98816da226096c8198a54e011f0adcd906376d80b",
  rjd3toolkit = "940b77b17433f7f9bd734082a7aaaa2aef57bd86ab9e82ee9b74484fe49a0aa5",
  rjd3x13 = "2e0efeb682cc9d59fecea55b71da8504f810204d8b3e90fe22c68c997d257c20",
  rjd3tramoseats = "1c99478aa0c469bfb798aa4fd67b0eb56c91eeed1d3cd2f191b282d4a4ca3832"
)

for (pkg in names(versions)) {
  version <- versions[[pkg]]
  if (!nzchar(system.file(package = pkg)) || as.character(packageVersion(pkg)) != version) {
    filename <- sprintf("%s_%s.tar.gz", pkg, version)
    url <- paste("https://cloud.r-project.org/src/contrib/Archive", pkg, filename, sep = "/")
    archive <- file.path(tempdir(), filename)
    download.file(url, archive, mode = "wb", quiet = TRUE)
    if (!identical(digest::digest(file = archive, algo = "sha256"), sha256[[pkg]]))
      stop("Unexpected archive checksum for ", filename)
    install.packages(archive, lib = .libPaths()[1L], repos = NULL, type = "source")
  }
  stopifnot(identical(as.character(packageVersion(pkg)), version))
  message("Reference package ", pkg, " ", version)
}
