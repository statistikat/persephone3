# The parent's choice must not remove a child's direct grade or substitute
# diagnostics for a fully indirect series when a direct child was selected.
local({
  for (method in c("x13", "tramoseats")) {
    set.seed(if (method == "x13") 5 else 2)
    t <- seq_len(144)
    x <- ts(100 + 12 * sin(2 * pi * t / 12) + rnorm(144, sd = 5), 1949, frequency = 12)
    y <- ts(100 + 18 * cos(2 * pi * t / 12) + rnorm(144, sd = 3), 1949, frequency = 12)
    z <- ts(20 + 2 * sin(2 * pi * t / 12) + rnorm(144, sd = 2), 1949, frequency = 12)
    child <- perHts(x = x, y = y, method = method, adjustment = "direct",
                    backend = "native")
    h <- perHts(sub = child, z = z, method = method, adjustment = "indirect",
                aggregate_name = "All", backend = "native")
    before <- h$qualityTable()
    expect_identical(before$agg, c("indirect", "direct", "none", "none", "none"))
    expect_false(any(before$run))
    h$run()
    q <- h$qualityTable()
    expect_identical(q$component, c("", "sub", "sub/x", "sub/y", "z"))
    expect_identical(q$label, c("All", "sub", "sub/x", "sub/y", "z"))
    expect_identical(q$agg, before$agg)
    expect_true(all(q$run))
    expect_true(is.na(q$TotalQ[1L]))
    expect_false(is.na(q$TotalQ[2L]))
    own <- h$getComponent("sub")$qualityTable()
    fields <- setdiff(names(own), "component")
    expect_equal(as.list(q[2:4, fields]), as.list(own[fields]), tolerance = 0)
    tests <- persephone3:::adjustedTests(h$adjusted)
    expect_false(identical(tests, persephone3:::adjustedTests(h$adjustedIndirect)))
    expect_identical(q$tdTest[1L], tests[["tdTest"]])
    expect_identical(q$seasTest[1L], tests[["seasTest"]])
  }
})

# A direct root can contain an indirect-only child and a grandchild with both
# fits. The child's own rows must also appear at their full paths in the root.
local({
  inner <- perHts(x = mdeaths, y = fdeaths, method = "x13", template = "rsa0",
                  backend = "native")
  inner$indirect <- FALSE
  child <- perHts(pair = inner, other = mdeaths, method = "x13", template = "rsa0",
                  adjustment = "indirect", backend = "native")
  h <- perHts(branch = child, other = fdeaths, method = "x13", template = "rsa0",
              adjustment = "direct", backend = "native")
  expect_identical(h$qualityTable()$agg,
                   c("direct", "indirect", "direct", rep("none", 4L)))
  h$run()
  q <- h$qualityTable()
  expect_identical(q$agg, c("direct", "indirect", "direct", "indirect", rep("none", 4L)))
  expect_identical(q$component, c("", "branch", "branch/pair", "branch/pair",
                                  "branch/pair/x", "branch/pair/y", "branch/other", "other"))
  expect_true(all(q$run))
  expect_identical(is.na(q$TotalQ), q$agg == "indirect")
  expect_identical(unserialize(serialize(h, NULL))$qualityTable(), q)
})
