---
output: github_document
---

<!-- README.md is generated from README.Rmd. Please edit that file -->


# persephone3

[![R-CMD-check](https://github.com/statistikat/persephone3/workflows/R-CMD-check/badge.svg)](https://github.com/statistikat/persephone3/actions)
[![](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://www.tidyverse.org/lifecycle/#experimental)
[![](https://img.shields.io/github/languages/code-size/statistikat/persephone3.svg)](https://github.com/statistikat/persephone3)
[![](https://img.shields.io/github/last-commit/statistikat/persephone3.svg)](https://github.com/statistikat/persephone3/commits/master)
[![R test coverage workflow](https://github.com/statistikat/persephone3/actions/workflows/test-coverage.yaml/badge.svg?branch=master)](https://github.com/statistikat/persephone3/actions/workflows/test-coverage.yaml?query=branch%3Amaster)


Object oriented seasonal adjustment with two engines: the default backend is
the compiled native engine provided by `rkalos` (no Java required); the reference backend built on the
[rjdverse](https://github.com/rjdverse/) packages `rjd3x13` and `rjd3tramoseats` (java library
[JDemetra+](https://jdemetra-new-documentation.netlify.app/)) remains fully supported through explicit
`backend = "rjd3"`. The package focuses on batch processing, hierarchical time series and analytic charts.

As of 2026-11-25 (item 27, decision 397cfe8) `native` is the default backend: objects constructed
without a `backend` argument run without Java. Every fit records its engine, so objects created before
the cutover keep their recorded `rjd3` engine.

## Installation

The following commands install `persephone3`; the default native backend needs no Java.
The [rjdverse](https://github.com/rjdverse/) packages that talk with the java interface are optional
and only needed for the reference backend (`backend = "rjd3"`).

``` r
# install the package from GitHub
remotes::install_github("statistikat/persephone3")

# optional, only for the reference backend backend = "rjd3" (all on CRAN)
install.packages(c("rjd3toolkit", "rjd3x13", "rjd3tramoseats"))
```

## Usage

Objects can be constructed with `perX13()` or `perTramo()`; without a `backend`
argument they use the default native backend. Subsequently, the `run()` method runs the
model. With `backend = "rjd3"` the `output` field gives access to the output object from
`rjd3x13::x13_fast()` or `rjd3tramoseats::tramoseats_fast()`.


``` r
library(persephone3)
```

``` r
# reference-backend object: the example below prints the rjd3 output slots
obj <- perX13(AirPassengers, backend = "rjd3")

# run the model
obj$run()

# access the preprocessing slot of the rjd3 output object
obj$output$preprocessing
#> Log-transformation: yes 
#> SARIMA model: (0,1,1) (0,1,1)
#> 
#> SARIMA coefficients:
#>  theta(1) btheta(1) 
#>   -0.4018   -0.5569 
#> 
#> No regression variables
#> 
#> For a more detailed output, use the 'summary()' function.
```


``` r
# visualize the results
obj$plot()
```

![](man/figures/README-unnamed-chunk-1-1.png)

## Automatic adjustment and panel testing

`perAuto()` accepts one monthly or quarterly numeric `ts`. Its status is
`adjusted`, `unadjusted` or `review`. For a pilot, inspect the reasons and
any fallback attempts alongside the adjusted levels.

```r
result <- persephone3::perAuto(AirPassengers, calendar = "test")
result$status
result$reasons
result$fallback$attempts
```

To test a panel, install the package from this checkout with `R CMD INSTALL .`
after installing its dependencies. Save your inputs as a named list of time
series, for example `saveRDS(list(passengers = AirPassengers), "panel.rds")`.
From the same checkout run:

```sh
Rscript tools/run-perauto-panel.R panel.rds decisions.csv --calendar=test
```

Each CSV row identifies the series, its observation span, decision, reasons and
selected specification. Use `--calendar=test` when stock calendar effects are
plausible across the panel, `--calendar=none` when they are inapplicable, or
omit the option to leave the choice for review. The [adjustment policy](AUTOMATIC_SEASONAL_ADJUSTMENT.md)
describes the diagnostic thresholds, fallback order and endpoint checks.

## Native X-13

The native backend is the default since 2026-11-25, so the `backend = "native"`
argument in the examples below is optional.

For stock monthly X-13 estimation, use
`perX13(series, template, backend = "native")` with `"rsa0"`, `"rsa1"`
or `"rsa2c"` and call `$run()`. All three estimate the airline coefficients and select X-11 filters.
RSA1 also selects the transformation and outliers. RSA2c additionally tests working days, leap year and Easter. The fitted object
returns its likelihood, dated residuals, independence and normality tests,
final components and twelve-month original-series forecast intervals.

## Native TRAMO-SEATS

The native monthly RSA1 route estimates the log or level transformation and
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
extend through the requested forecast. For a supplied matrix, forecasts
that depend on missing future regressor values are returned as `NA`.

For a complete monthly series, the native RSA0 route estimates the airline model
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

This section still needs an update to persephone3.

More information can be found on the [github-pages site] for persephone.

* An overview of the package is available in the [useR!2019 slides].
* The [plotting vignette] contains examples of interactive plots htat can be
  created with `persephone`.
* More information about hierarchical time series can be found in the
  [hierarchical timeseries vignette].

[rjdverse]: https://github.com/rjdverse
[github-pages site]: https://statistikat.github.io/persephone3/
[plotting vignette]: https://statistikat.github.io/persephone3/articles/persephone-plotting.html
[hierarchical timeseries vignette]: https://statistikat.github.io/persephone3/articles/persephone-hierarchical.html
