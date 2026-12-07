# A refusal in the middle must preserve successful siblings and must be retried.
make <- function(y) perX13(y, template = "rsa3", backend = "native")
b <- perBatch(first = make(AirPassengers), bad = make(AirPassengers * 0),
              last = make(AirPassengers + 1), method = "x13")
expect_error(b$run(), "bad:.*unsupported")
expect_identical(b$outcomes$status, c("success", "error", "success"))
expected <- make(AirPassengers + 1)
expected$run()
expect_identical(b$components$last$result, expected$result)
out <- b$run(resume = TRUE, stop_on_error = FALSE)
expect_identical(out$last, expected$output)
expect_identical(out$bad, NULL)
expect_identical(b$outcomes$reused, c(TRUE, FALSE, TRUE))

# An input replacement and a settings change each invalidate one saved fit.
b$components$bad <- make(AirPassengers + 2)
b$updateParams(component = "last", template = "rsa0")
out <- b$run(resume = TRUE)
expect_identical(b$outcomes$status, rep("success", 3L))
expect_identical(b$outcomes$reused, c(TRUE, FALSE, FALSE))
expect_identical(names(out), c("first", "bad", "last"))
expect_identical(b$components$last$specification$template, "rsa0")

# A saved and restored batch still recognizes successful components by identity.
path <- tempfile()
saveRDS(b, path)
saved <- readRDS(path)
saved$run(resume = TRUE)
expect_true(all(saved$outcomes$reused))
unlink(path)

# A custom scalar subclass can return an incomplete seasonal adjustment.
# It must be called through its ordinary run method and remain retryable.
incomplete <- R6::R6Class("batchIncompleteTest", inherit = x13Single,
  public = list(attempts = 0L, run = function(verbose = FALSE) {
    self$attempts <- self$attempts + 1L
    list()
  }), active = list(result = function() list(status = list(code = "incomplete"))))
node <- incomplete$new(AirPassengers, backend = "native")
extension <- perBatch(custom = node, method = "x13")
extension$run(stop_on_error = FALSE)
extension$run(resume = TRUE, stop_on_error = FALSE)
expect_identical(extension$components$custom$attempts, 2L)
expect_identical(extension$outcomes$status, "error")
expect_true(grepl("incomplete", extension$outcomes$error))


nested <- perBatch(group = perBatch(a = make(AirPassengers), b = make(AirPassengers * 0),
                                    method = "x13"), c = make(AirPassengers + 1), method = "x13")
nested$run(stop_on_error = FALSE)
group <- nested$components$group
expect_identical(group$outcomes$status, c("success", "error"))
group$components$b <- make(AirPassengers + 2)
nested$run(resume = TRUE)
expect_identical(group$outcomes$status, c("success", "success"))
expect_identical(group$outcomes$reused, c(TRUE, FALSE))
expect_identical(nested$outcomes$reused, c(FALSE, TRUE))


audit <- R6::R6Class("batchAuditTest", inherit = x13Single,
  public = list(run = function(verbose = FALSE) {
    super$run(verbose = verbose)
    list(audit = "reviewed", value = self$output)
  }))
b <- perBatch(custom = audit$new(AirPassengers, template = "rsa0", backend = "native"),
              method = "x13")
first <- b$run()
expect_identical(first$custom$audit, "reviewed")
expect_identical(b$run(resume = TRUE), first)
expect_false(b$outcomes$reused)


for (mode in c("both", "indirect")) {
  h <- perHts(a = incomplete$new(AirPassengers, backend = "native"), b = AirPassengers,
              adjustment = mode, method = "x13", backend = "native")
  batch <- perBatch(group = h, method = "x13")
  batch$run(stop_on_error = FALSE)
  expect_identical(batch$outcomes$status, "error")
  expect_true(grepl("group/a.*incomplete", batch$outcomes$error))
}
h <- perHts(list = list(total = AirPassengers * 2, a = AirPassengers, b = AirPassengers),
            groups = list(total = c("a", "b")), adjustment = "indirect", method = "x13",
            template = "rsa0", backend = "native")
batch <- perBatch(group = h, method = "x13")
batch$run()
expect_identical(batch$outcomes$status, "success")
expect_null(batch$components$group$result$total)
