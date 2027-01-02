---
output: github_document
---

<!-- README.md is generated from README.Rmd. Please edit that file -->


# persephone3

[![R-CMD-check](https://github.com/statistikat/persephone3/actions/workflows/check-full.yaml/badge.svg?branch=rkalos_backend)](https://github.com/statistikat/persephone3/actions/workflows/check-full.yaml?query=branch%3Arkalos_backend)
[![Native integration](https://github.com/statistikat/persephone3/actions/workflows/native-foundations.yaml/badge.svg?branch=rkalos_backend)](https://github.com/statistikat/persephone3/actions/workflows/native-foundations.yaml?query=branch%3Arkalos_backend)
[![Experimental lifecycle](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Code size](https://img.shields.io/github/languages/code-size/statistikat/persephone3.svg)](https://github.com/statistikat/persephone3)
[![Last commit on rkalos_backend](https://img.shields.io/github/last-commit/statistikat/persephone3/rkalos_backend.svg)](https://github.com/statistikat/persephone3/commits/rkalos_backend)


Persephone3 fits, compares and reviews seasonal adjustments for individual
time series, batches and hierarchies. By default, `perX13()` and `perTramo()`
use the compiled Kalos engine through `rkalos`. Each fitted object records its
backend. Choose `backend = "rjd3"` to fit with the JDemetra+ reference engine.

## Installation

Install the `rkalos_backend` branch for the native workflows described here.
It requires R 4.1 or later and rkalos 0.9.1 or later. The
[package metadata](DESCRIPTION) pins the rkalos source revision directly.
Version 0.9.1 is untagged. Building rkalos from source requires
a C++17 toolchain and Rcpp. By default it uses the LP64 BLAS and LAPACK
configured by R. A separate OpenBLAS installation with CBLAS and LAPACKE
is needed only for the optional OpenBLAS build.

```r
remotes::install_github("statistikat/persephone3", ref = "rkalos_backend")
```

The native engine and all six guides run without Java. Building the guides
requires Pandoc and the R packages knitr, rmarkdown and prettydoc. Only
the optional reference backend (`backend = "rjd3"`) needs Java 21 or newer
and the rjd3toolkit, rjd3x13 and rjd3tramoseats packages.

## Fit a series

Fit a monthly or quarterly series with `perX13()` or `perTramo()`, then
call `$run()` to calculate the adjustment. For example, the following
native X-13 fit returns monthly passenger counts in thousands.


``` r
library(persephone3)
fit <- perX13(AirPassengers, "rsa2c")
fit$run()
round(tail(fit$adjusted, 3), 2)
#>         Oct    Nov    Dec
#> 1960 489.49 490.67 491.88
```

Use `fit$plot()` to explore the series or `createDashboard(fit)` to
inspect the adjustment and its diagnostics. For a fit constructed with
`backend = "rjd3"`, `fit$output$preprocessing` exposes the reference
engine's preprocessing results.

![Monthly airline passengers rise from 1949 to 1960. The adjusted series tracks the trend, and forecasts for 1961 include an uncertainty band.](man/figures/README-unnamed-chunk-1-1.png)

## Use a custom specification without Java

Pass model settings to the constructor or change them with
`$updateParams()`. For example, estimate on the final ten years and adjust
the full series. Request additional output by name.

```r
fit <- perX13(AirPassengers, "rsa3", transform.fun = "Log",
              estimate.type = "Last", estimate.n1 = 120L,
              userdefined = c("likelihood.aicc", "decomposition.d8"))
fit$run()
fit$output$user_defined$likelihood.aicc
```

Use `$fixModel()` to retain the selected orders and `$fixOutlier()` to
retain detected outliers. Both engines estimate internal gaps in monthly
and quarterly data. Define a holiday calendar with
`perCalendar(list("01-01", "EasterMonday", "12-25"))` and pass it to
`td`. See `?native_userdefined` for output names and `?perAuto` for the
optional `fallback = "with_reference_log"` decision log.

To refit a saved reference series, batch or hierarchy without Java, use
`native_fit <- asNative(saved_fit)`. The original stays unchanged. For a
detached specification, also supply `ts` and any required `context`.
The two engines have different raw output structures. Use `$adjusted`,
`$forecasts`, `$getRegressors()` and `$getOutliers()` across both.

## Read the quality grade

Use `fit$diagnosticsTable()` to see the overall grade in `TotalQ` alongside
the individual tests. For successful native X-13 and TRAMO/SEATS fits,
Persephone3 derives the grade from the available diagnostics, including
residual checks, outliers, seasonal effects and component consistency.
For TRAMO/SEATS, `getQualityTable(fit)` also shows three Wiener–Kolmogorov
tests of seasonal variance, irregular variance and their lag-zero correlation.
Each available test contributes to `TotalQ`. Older fits without these tests
keep their previous grade. Native reports read the saved fit without
refitting or starting Java.

Use `fit$diagnosticsTable(history = TRUE)` to check how much of each
input series was observed. The extra columns show the number of months or
quarters, the number of finite values and advice on reviewing the history.
Forecasts and backcasts do not count as observations.

A Good grade can accompany a short history. For example, native TRAMO/SEATS
RSA0 returns an adjustment for the 18 monthly Kosovo air passenger counts
from January 2025 to June 2026. JDemetra+ 3.9 and 3.10 require three years
for this decomposition. Review short histories before use. `perAuto()`
already refers series under three years for review without fitting.

On a fitted hierarchy, `$qualityTable()` reports seasonal and trading-day
p-values for the directly and indirectly adjusted series. An indirect
aggregate has no fitted model of its own, so its `TotalQ` is missing.
See the [diagnostics guide](vignettes/persephone-diagnostics.Rmd) for
the individual tests.

## Review an automatic adjustment

`perAuto()` screens monthly or quarterly series for seasonality. By default
it uses individual checks for native fits. The optional monthly
`fallback = "with_reference_log"` also rejects a fixed-log trial if its
overall grade is Bad, Severe or Error on the full sample or either
earlier sample. See the [fallback rules](AUTOMATIC_SEASONAL_ADJUSTMENT.md).

The function reports one of three decisions.
An `adjusted` series passed the checks,
an `unadjusted` series retains its input, and a `review` series needs an
analyst's decision. A review result can still contain candidate adjusted
levels. Set `calendar = "test"` when calendar effects are plausible or
`"none"` when they are inapplicable. The default asks for a calendar
decision when a fit is needed.

```r
result <- perAuto(AirPassengers, calendar = "test")
result$status
result$fallback$attempts
evidence <- reviewEvidence(list(passengers = result))
cat(reviewSummary(evidence)$text)
```

The summary includes every recorded initial trigger and the outcome at
each tested endpoint. Use `createDashboard(evidence)` to inspect the
cited records and ask follow-up questions. The default report runs locally.
An optional reviewer configured with `reviewLLM()` can select evidence
for a question.

For eligible native X-13 fits, a fallback must pass the full sample and
two shorter fits, including a growth-sign check. On quarterly series whose
only quality flag is a residual trading-day effect, the first fallback is
X-13 RSA5c. If that flag persists on the full sample, supplying a supported
`country` enables a national calendar. AICc must retain its trading-day
terms together on all three fits.

For a panel, save a named list of time series, for example
`saveRDS(list(passengers = AirPassengers), "panel.rds")`. From this checkout run

```sh
Rscript tools/run-perauto-panel.R panel.rds decisions.csv --calendar=test
```

The CSV records the observation span, decision, reasons and selected
specification for each series. The policy describes the diagnostic thresholds,
fallback order and endpoint checks. [Automatic adjustment policy](AUTOMATIC_SEASONAL_ADJUSTMENT.md)

## Replay a release and explain a revision

In this example the first release ends in December 1959. The next release
adds a year, illustrates a correction of 60 thousand passengers in June 1959,
and changes the X-13 preset.

```r
previous <- perX13(window(AirPassengers, end = c(1959, 12)), "rsa0")
previous$run()
revised <- AirPassengers
revised[126L] <- revised[126L] + 60  # Illustrative correction to June 1959
current <- perX13(revised, "rsa2c")
current$run()

old <- releaseSnapshot(previous, date = "1960-01-15")
new <- releaseSnapshot(current, date = "1961-01-15")
createDashboard(old, new)
```

In **Release replay**, select July 1959 in the chart or period menu. Its
month-on-month growth changed sign. The dashboard shows how much of the
revision, in percentage points, came from new observations, corrected
history and changed settings or engine, in that order. The June correction
contributes −11.67 percentage points to the July growth revision, the largest
of the three effects. Any unexplained remainder appears under **Unattributed**.
In R, `compareReleases(old, new)` returns the same reversals and contributions. Use `growth_lag = 12` for
year-on-year monthly growth or `4` for quarterly growth.

The worked vignette follows the automatic decision and the release comparison
in R. Open it with `vignette("release-review", package = "persephone3")`.
[Release review vignette](vignettes/release-review.Rmd)

## Other production workflows

- **Compare model choices.** With two fitted native automatic X-13 objects,
  `createDashboard(x, y, decision_refits = TRUE)` refits decisions on the
  same input and displays their effects on adjusted levels and growth.
- **Test a refresh policy.** `backtestRefresh()` compares full X-13
  reselection with refitting the initial model structure over successive
  vintages. A dated archive can include published adjusted levels. A single
  series supplies truncated histories for testing endpoint sensitivity.
- **Resume a batch.** On a `perBatch()` object, `$run(resume = TRUE)`
  reuses successful, current component fits and retries the remaining work.
  Its `$outcomes` table records each component's status.
- **Review a batch or hierarchy.** Open `createDashboard(fit)` after
  running the fits. The Start tab summarizes series lengths, transformations,
  decomposition modes, ARIMA models, quality and automatic outliers. Select
  rows and choose **Selected only** to compare a subset without refitting.
- **Name the top aggregate.** In a classic hierarchy, use
  `perHts(a = mdeaths, b = fdeaths, aggregate_name = "All deaths")`.
  The label appears in printed summaries, plots and the dashboard.
  `$qualityTable()` adds a display label and retains the original component
  paths. Grouped hierarchies already use the names supplied in `groups`.
- **Read grouped forecasts.** With `groups`, named weights follow the
  leaf names. After a child refit, indirect results use the updated fits.
  In direct mode, `$forecasts` contains each aggregate's forecast result.
  In both and indirect modes, it contains adjusted forecast series.
  Use `$forecastsDirect` to inspect the direct models separately.
- **Reconcile a hierarchy.** For a fitted additive `perHts()` hierarchy,
  `$reconcile()` returns adjusted component levels that add up to the
  directly adjusted root totals.

## Native X-13

Use `perX13(series, template)` on a monthly or quarterly series
and call `$run()`. The default template is `"rsa3"`.

- `"rsa0"`, `"rsa1"` and `"rsa2c"` estimate the airline coefficients and
  select X-11 filters. RSA1 also selects the transformation and outliers.
  RSA2c tests working days, leap year and Easter. The fitted object includes
  one year of forecasts.
- `"rsa3"`, `"rsa4"` and `"rsa5c"` select SARIMA orders automatically.
  RSA4 tests working days and RSA5c tests individual weekday contrasts.
- `"restricted"` accepts fixed coefficients, specified filters and zero
  forecast and backcast horizons.

See `backend_capabilities("native")` for the supported options.

## Native TRAMO-SEATS

Use `perTramo(series, template)` for monthly or quarterly RSA0 through
RSA5 and RSAfull. The default is `"rsa3"`. RSA2 adds working-day and
holiday tests to RSA1. RSA4 and RSA5 add calendar testing to RSA3 using
working days and individual weekday contrasts, respectively.

The native RSA1 route estimates the log or level transformation and
detects outliers before SEATS decomposition. Use
`perTramo(series, "rsa1", backend = "native")` and call `$run()`.
Its `$result$model$outliers` lists the fitted coefficients and positions.
The original-series forecast intervals use its fitted TR1 standard errors.

The native RSA3 route identifies SARIMA orders and returns components, point
forecasts, dated original-series forecast errors, residuals and estimated
outliers. Identification supports seasonal restarts, fourth-pass mean
refits, reduced outlier thresholds and repeated reference comparisons.
When the fitted model has no stochastic seasonal component, its final
seasonal factor is neutral and conditional seasonal uncertainty is unavailable.

Use `perTramo(series, "rsafull", backend = "native")` to select trading days,
leap year and Easter effects alongside the SARIMA model and outliers.
The fitted object’s `$getRegressors()` method reports the calendar coefficients. The result
contains the observed and forecast calendar effects on the original
series scale, and the quality report identifies the selected calendar terms.

Pass a dated trading-day matrix to either native method. The six columns
below contrast Monday through Saturday with Sunday. The series ends in 1960,
so generating regressors through 1962 also covers the two-year forecast.

```r
td <- genTd(12, 1949, 1962, hd = c("12-25", "easter+1"))[[3]][, 1:6]
fit <- perTramo(AirPassengers, "rsa0", td = td, td.test = "None")
fit$run()
getTradingDaysTable(fit)
```

`td.test = "None"` retains all supplied columns. Native X-13 compares the models with and without the trading-day block by
AICc at the fitted SARIMA covariance. TRAMO uses a joint F test or
individual t tests with `"Separate_T"`. Calendar definitions passed to `perTd()`
extend through the requested forecast. For a supplied matrix, both engines use zero
for regressor values beyond its span. Extend the matrix to include known
future effects.

For monthly data, the native RSA0 route estimates the airline model
and decomposes it with SEATS. It runs without Java and defaults to 24 forecast
months.

```r
x <- perTramo(AirPassengers, "rsa0", backend = "native")
x$run()
x$adjusted
x$forecasts$points$t
x$forecasts$standard_errors$y
x$result$seats_forecast_standard_errors$t
```

The original-series chart uses the TRAMO model forecast standard errors. The
last field gives the conditional SEATS standard errors for the trend.
The dated preprocessing residuals and their standard error are available in
`x$result$diagnostics$residuals`. Use `x$plotResiduals("acf")` to inspect their
autocorrelation.

## Further reading

- [Package guide](vignettes/persephone3.Rmd)
- [Plotting seasonal adjustments](vignettes/persephone-plotting.Rmd)
- [Diagnostics](vignettes/persephone-diagnostics.Rmd)
- [Hierarchical time series](vignettes/persephone-hierarchical.Rmd)
