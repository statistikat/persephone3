# The archived JD3 fits contain two user terms, a separate future-only
# change, and a known level shift with an estimated temporary change.
local({
  path <- system.file("tinytest", "fixtures", "backend", "extended-v1", package = "persephone3")
  for (method in c("x13", "tramoseats")) {
    for (kind in c("external-context", "external-future-shift", "mixed-ls-tc")) {
      saved <- readRDS(file.path(path, paste0(method, "-12-", kind, ".rds")))
      x <- asNative(saved$specification, ts = saved$input, context = saved$context)
      jd <- saved$raw_result$user_defined
      compare <- function(series, expected) {
        expect_true(length(series) >= length(expected) && length(expected) > 0L)
        actual <- as.numeric(series)[seq_along(expected)]
        expect_true(all(abs(actual - as.numeric(expected)) <= 1e-9 * (1 + abs(as.numeric(expected)))))
      }
      for (part in c("y", "t", "sa", "s", "i", "cal")) {
        compare(x$result$components[[part]], jd[[part]])
        compare(x$result$forecasts$points[[part]], jd[[paste0(part, "_f")]])
      }
      compare(x$result$forecasts$standard_errors$y, jd$y_ef)
      compare(x$output$residuals$tsres, jd$residuals.tsres)
      if (kind == "mixed-ls-tc") {
        terms <- x$getOutliers()
        expect_identical(terms$type, c("LS", "TC"))
        expect_identical(terms$coef.type, c("FIXED", "ESTIMATED"))
        expect_identical(terms$autoout, c(FALSE, FALSE))
        expect_equal(terms$coef.value, c(20, if (method == "x13") 31.1165187561021 else 31.2092479227026))
        expect_true(is.na(terms$stde[1]) && terms$stde[2] > 0)
      } else {
        terms <- x$output$external_regression$table
        expect_equal(terms$value, c(3, if (method == "x13") 11.8062368733882 else 11.8070948581631))
        expect_true(is.na(terms$stde[1]) && terms$stde[2] > 0)
        if (kind == "external-context") {
          original <- x
        } else {
          expect_identical(terms, original$output$external_regression$table)
          expect_false(identical(x$forecasts$points$y, original$forecasts$points$y))
        }
      }
      copy <- unserialize(serialize(x, NULL))
      copy$run()
      expect_identical(x$adjusted, copy$adjusted)
      expect_identical(x$getRegressors(), copy$getRegressors())
    }
  }
})
