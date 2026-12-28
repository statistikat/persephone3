# The companion test-native-calendar.R exercises the same public path
# when no JDemetra+ installation is available.
if (requireNamespace("rjd3toolkit", quietly = TRUE)) {
  message("Native grouped holiday regressors agree with live JDemetra+")
  holidays <- list(
    perHoliday("NEWYEAR", weight = 0.75, validity = list(start = "2010-01-01")),
    perHoliday("01-01", weight = 0.5),
    perHoliday(month = 4, week = -1, dayofweek = 1),
    perHoliday(month = 10, week = 4, dayofweek = 4),
    perHoliday("GOODFRIDAY"),
    perHoliday("easter+1", validity = list(end = "2015-04-30")),
    perHoliday("JULIANEASTER", offset = 1),
    perHoliday(offset = 1, julian = TRUE, weight = 0.7),
    perHoliday(date = "2024-02-01"),
    perHoliday("05-01"), perHoliday("ASCENSION")
  )
  for (frequency in c(1, 2, 3, 4, 6, 12)) {
    series <- ts(seq_len(34 * frequency + 1), start = c(1993, min(3, frequency)),
                 frequency = frequency)
    for (center in c(TRUE, FALSE)) {
      cal <- perCalendar(holidays, mean_correction = center)
      for (groups in list(c(1:6, 0), c(1, 1, 1, 1, 1, 0, 0), c(1, 0, 0, 2, 2, 3, 0))) {
        for (contrasts in c(TRUE, FALSE)) {
          live <- rjd3toolkit::calendar_td(calendar = cal, s = series,
                                           groups = groups, contrasts = contrasts)
          native <- td_context(series, calendar = cal, groups = groups,
                               contrasts = contrasts)$td
          expect_identical(native, live)
        }
      }
    }
  }
}
