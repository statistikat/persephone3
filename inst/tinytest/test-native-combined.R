# Reference grades from JD+ 3.9 GenericSaTests and the default strict
# CombinedSeasonalityDiagnostics. No reference packages are needed here.
local({
  grade <- persephone3:::native_combined_grades
  series <- function(period) {
    t <- seq_len(7L * period)
    1 + 0.2 * (sin(t^2) + 0.9 * sin(2 * pi * t / period)) * sqrt(t / length(t))
  }
  q <- series(4)
  expected <- c(sa = "Good", sa_recent = "Uncertain",
                irregular = "Uncertain", irregular_recent = "Uncertain")
  expect_identical(grade(q, q, 4L, 1L), expected)
  # A partial start changes the complete calendar years of the moving test.
  expected["irregular_recent"] <- "Good"
  expect_identical(grade(q, q, 4L, 2L), expected)
  m <- series(12)
  expect_identical(grade(m, m, 12L, 1L), expected)
  expect_identical(grade(m, m, 12L, 2L, multiplicative = TRUE), expected)
  # Multiplicative irregulars use distance from one on the original scale.
  expected["irregular"] <- "Good"
  expect_identical(grade(m, m, 12L, 1L, multiplicative = TRUE), expected)

  # Stable seasonality with constant absolute deviations gives a 0/0 moving
  # F. The seasonal ranks still distinguish the full and recent windows.
  y <- rep(c(1, -1), 24L)
  expected <- c(sa = "Severe", sa_recent = "Uncertain",
                irregular = "Severe", irregular_recent = "Uncertain")
  expect_identical(grade(y, y, 12L, 2L), expected)
  expect_identical(grade(y, 1 + y / 2, 12L, 2L, multiplicative = TRUE), expected)
  expected["irregular"] <- "Uncertain"
  expect_identical(grade(y, c(y[1:44], 1, 1, -1, -1), 12L, 2L), expected)
  expect_true(all(grade(rep(1, 40), rep(0, 40), 4L, 2L) == "Uncertain"))

  # SA loses a quarter before the three-year minimum is assessed. A missing
  # component never contributes a positive grade.
  short <- grade(y[1:36], y[1:36], 12L, 1L)
  expect_identical(unname(short), c("Undefined", "Undefined", "Uncertain", "Uncertain"))
  expect_true(all(grade(NULL, rep(NA_real_, 48L), 12L, 1L) == "Undefined"))
  expect_true(all(grade(y, y, 4L, 5L) == "Undefined"))
})
