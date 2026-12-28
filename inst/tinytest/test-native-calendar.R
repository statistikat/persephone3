message("Native holiday rules, groups and long-run corrections")

series <- ts(seq_len(24), start = 2023, frequency = 12)
counts <- function(days, s = series) {
  td_context(s, calendar = perCalendar(days), contrasts = FALSE)$td
}
base <- counts(list())
expect_equal(as.numeric(rowSums(base))[c(1, 2, 14)], c(31, 28, 29))

# Coincident declarations on a Monday transfer the largest weight to Sunday.
jan <- list(perHoliday("NEWYEAR"), perHoliday("01-01", weight = 0.5))
observed <- counts(jan) - base
expect_equal(as.numeric(observed[13, ]), c(1, -1, 0, 0, 0, 0, 0))
expect_equal(sum(abs(observed[-13, ])), 0)
# The mean of every recurring rule is included, even on coincident dates.
raw <- td_context(series, calendar = perCalendar(jan, FALSE))$td
centered <- td_context(series, calendar = perCalendar(jan))$td
expect_equal(as.numeric(centered[13, ] - raw[13, ]), rep(1.5, 6))
expect_equal(as.numeric(centered[1, ] - raw[1, ]), rep(1.5, 6))
expect_identical(td_context(series, calendar = perCalendar(jan, FALSE),
                            contrasts = FALSE)$td, counts(jan))

# Easter Monday can fall from March 23 to April 26. JDemetra+ uses a
# 29.53059-day lunation and the first nine probability masses in March.
easter <- perCalendar("EasterMonday")
march <- (sum(1:6) + 3 * 7) / (7 * 29.53059)
correction <- td_context(series, calendar = easter)$td -
  td_context(series, calendar = perCalendar(easter$days, FALSE))$td
expect_equal(as.numeric(correction[3, ]), march * c(2, 1, 1, 1, 1, 1))
expect_equal(as.numeric(correction[4, ]), (1 - march) * c(2, 1, 1, 1, 1, 1))
expect_equal(sum(abs(correction[-c(3, 4, 15, 16), ])), 0)

# In 2024 Easter Mondays were April 1 (Gregorian) and May 6 (Julian).
# May's first Monday overlaps the Julian holiday. May 27 was the last.
rules <- list(
  perHoliday("easter+1", validity = list(start = "2024-04-01")),
  perHoliday("JULIANEASTER", offset = 1, validity = list(start = "2024-01-01")),
  perHoliday(month = 5, week = 1, dayofweek = 1, weight = 0.5),
  perHoliday(month = 5, week = -1, dayofweek = 1, weight = 0.25),
  perHoliday(date = as.Date("2024-05-08"), weight = 0.5),
  perHoliday("05-09", validity = list(end = "2024-05-09"))
)
delta <- counts(rules) - base
expect_equal(as.numeric(delta[16, ]), c(1, -1, 0, 0, 0, 0, 0))
expect_equal(as.numeric(delta[17, ]), c(1.75, -1.25, 0, -0.5, 0, 0, 0))
expect_equal(as.numeric(delta[5, ]), c(1.75, -0.75, -1, 0, 0, 0, 0))
expect_equal(sum(abs(delta[-c(5, 16, 17), ])), 0)
cal <- perCalendar(rules)
expect_identical(td_context(series, calendar = unserialize(serialize(cal, NULL)))$td,
                 td_context(series, calendar = cal)$td)
quarter <- ts(1, start = c(2024, 2), frequency = 4)
expect_equal(as.numeric(counts(rules, quarter)), as.numeric(colSums(counts(rules)[16:18, ])))
workdays <- c(1, 1, 1, 1, 1, 0, 0)
grouped <- td_context(series, calendar = perCalendar(rules, FALSE), groups = workdays)$td
expect_equal(as.numeric(grouped), rowSums(counts(rules)[, 2:6]) -
               2.5 * rowSums(counts(rules)[, c(1, 7)]))
expect_warning(td_context(series, calendar = cal, holiday = 6), "Sundays")
expect_error(td_context(series, calendar = cal, groups = c(0, 2:7)), "groups")
expect_error(td_context(series, calendar = cal, contrasts = NA), "contrasts")
expect_error(perHoliday(month = 2, day = 30), "dates")
expect_error(perHoliday(date = "2024-01-01", event = "Easter"), "one holiday")
expect_error(perHoliday("NEWYEAR", validity = list(start = "2020-01-01", end = "2019-01-01")),
             "end must follow")
expect_error(perHoliday(), "Supply")
expect_error(perHoliday(weight = Inf), "weight")
expect_error(perCalendar(list(3)), "Invalid holiday")

# genTd preserves its own centering and applies rule weights before any
# extra weights supplied in the call. Its uncentered counts use the same days.
generated <- genTd(firstYear = 2023, lastYear = 2024, hd = cal)
expect_equal(as.numeric(generated[[2]]),
             as.numeric(counts(rules)[, -1] - counts(rules)[, 1]))
expect_identical(genTd(firstYear = 2023, lastYear = 2024,
                       hd = perHoliday("12-24", weight = 0.5), weight = 0.5),
                 genTd(firstYear = 2023, lastYear = 2024, hd = "12-24", weight = 0.25))
expect_identical(genTd(firstYear = 2023, lastYear = 2024,
                       hd = perHoliday(offset = 1, julian = TRUE)),
                 genTd(firstYear = 2023, lastYear = 2024,
                       hd = perHoliday("JULIANEASTER", offset = 1)))

message("Native calendar extension yields the same fit as explicit trading days")
cal <- perCalendar(list("01-01", "EasterMonday", perHoliday("12-24", weight = 0.5),
                        perHoliday(month = 5, week = -1, dayofweek = 1),
                        perHoliday(date = "1953-06-02")))
for (method in c("x13", "tramoseats")) {
  fit <- perTd(AirPassengers, calendar = cal, method = method, template = "rsa3",
               backend = "native", test = "None")
  invisible(fit$run())
  horizon <- fit$output$effective_forecast
  expect_true(horizon > 0)
  domain <- window(AirPassengers, end = tsp(AirPassengers)[2] + horizon / 12,
                   extend = TRUE)
  full <- td_context(domain, calendar = cal, method = method)$td
  columns <- fit$output$external_regression$columns
  expect_identical(names(columns), colnames(full))
  for (j in seq_len(NCOL(full))) expect_equal(columns[[j]], full[, j])
  explicit <- perTd(AirPassengers, td = full, method = method, template = "rsa3",
                    backend = "native", test = "None")
  invisible(explicit$run())
  expect_identical(fit$output$finalSA, explicit$output$finalSA)
}
