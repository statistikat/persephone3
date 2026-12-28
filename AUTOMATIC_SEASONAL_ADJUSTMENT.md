# Automatic seasonal adjustment in Persephone3

## Purpose and policy

`perAuto()` reviews an initial adjustment or an existing specification for
one regular monthly or quarterly indicator. It records whether seasonality
was identifiable, whether the adjustment removed it and which observations
or model decisions need attention. The fitted object remains available for
plots, diagnostics and release comparisons. The decision rules are
deterministic. An LLM has no role in estimating a seasonal component,
choosing a holiday calendar or resolving contradictory tests.

The policy below translates the [2024 ESS Guidelines on Seasonal Adjustment](https://doi.org/10.2785/705102) into actions, using the [2018 Handbook on Seasonal Adjustment](https://doi.org/10.2785/279605) for methods. Guideline references refer to sections. The Handbook covers calendar regressors in chapter 5, outliers in chapter 7, transformations in chapter 9 and operational practice in chapter 30. The numerical test thresholds and the choice of default engine are local policy.

## Decision steps

1. **Check eligibility.** Accept a single numeric R time series. Return a review decision for unsupported frequencies, nonfinite observations or fewer than three full cycles. Keep the dates and raw data. Defer imputation and construction of historical backcasts to the producer. Flag 3 to under 7 years for six-monthly specification review, and over 20 years for inspection of breaks and changing seasonality. For ordinary spans recommend annual review. See ESS §§4.2, 8.3–8.6, 9.1 and Handbook §30.8.
2. **Test raw seasonality before fitting.** Check seasonal-lag autocorrelation and differences across seasons after differencing away trend. Report both tests and probabilities. For flat series and constant increments use an explicit deterministic result. If both tests detect seasonality at 5%, proceed. If both are valid and neither detects it, return the original series with a no-adjustment decision. Disagreement or unavailable evidence goes to review. These screens have limited power under breaks or changing seasonal patterns. See ESS §5.1 and Handbook §§30.4–30.5.
3. **Fit a documented specification.** Default to X-13, with TRAMO-SEATS selectable. Use the existing automatic transform, outlier and ARIMA modules. Choose RSA3 when calendar adjustment is economically inappropriate, and a calendar-testing preset only when the caller identifies calendar effects as plausible. A supplied national trading-day design goes through the existing external-regressor interface. Allow subject-matter intervention regressors. Record what was actually requested and fitted. Preserve engine refusals and warn about unexamined economic assumptions. Validated fallback fits use the calendar-testing assumption of the initial fit. The caller must explicitly enable the optional fixed-log fit. See ESS §§4.1–4.8, 5.2, 8.1–8.2 and Handbook chapters 5, 7 and 9.
4. **Validate the candidate.** Require a successful fit and finite adjusted levels across the observed span. Use residual seasonality, residual autocorrelation and residual trading-day evidence, inspect estimated outliers including recent interventions, and record available method-specific diagnostics. Flag adverse or missing required evidence, unusual negative adjusted levels from nonnegative data and short/long spans for human review. Keep a candidate available for inspection when it exists. Define adjusted, unadjusted and review outcomes distinctly. See ESS §§3.7, 7.1–7.3, 8.7 and Handbook §30.7.
5. **Record and revisit decisions.** Return the input, screen, policy version, specification choices, fitted object, diagnostics, reasons, observed-span adjusted series and review cadence. Accept an optional previous fitted release or snapshot to measure revisions and growth sign reversals using the existing release comparison. Distinguish a failed comparison from zero revisions. Report whether the comparison warrants inspection. This function performs a full specification review. For routine production between reviews, retain the approved specification under the producer's partial-concurrent policy. Major revisions warrant a new review. Calendar approval, holiday significance in economic context, endpoint shocks, aggregate coherence and institutional publication decisions need analyst input. Annual-total constraints and hierarchy reconciliation belong to the separate aggregation workflow. See ESS §§5.3–5.6, 6.1–6.4, 10.1–10.3 and Handbook §§30.5–30.7.
6. **Verify the public workflow.** Exercise real monthly and quarterly fits, both methods, calendar choices and a two-vintage comparison. Test deterministic/no-seasonality inputs, conflicting tests, short and long histories, missing observations, unsupported frequency, invalid arguments and unavailable diagnostics. Check that returned levels retain the observed dates and that a failed engine or revision step cannot silently pass. Document a runnable example in the package help.

## Decision record and analyst workflow

```r
library(persephone3)
assessment <- perAuto(AirPassengers, calendar = "test")
assessment                         # decision and its reasons
assessment$screen$tests            # original-series Qs and Friedman p-values
assessment$diagnostics$residual_seasonality
if (!is.null(assessment$fit)) plot(assessment$fit)
```

The monthly screen reuses the TRAMO tests in rkalos. The quarterly screen uses positive seasonal autocorrelations at lags four and eight and a Friedman test on complete blocks of four first differences. The adjusted-series check prefers the backend's Qs and seasonal F tests. If the backend omits either test, the report identifies the corresponding Qs or Friedman check on adjusted observations. Diagnostic sources and probabilities stay visible. A normality warning alone has no veto.

The default native policy reports `TotalQ` and makes decisions from individual
checks. The optional fixed-log trial retains the reference policy's extra
overall quality check. The reference backend uses its own overall quality
assessment. A failed fit, including an X-13 refusal on constant year-on-year
changes, goes to `review`.

Set `calendar = "test"` for stock RSA4 working-day and Easter testing, `td` for a producer-supplied calendar design, or `calendar = "none"` when calendar effects are economically inapplicable. The default `"unspecified"` keeps an RSA3 candidate for inspection. For a fitted series, use `assessment$fit$getRegressors()` to inspect estimated effects and `assessment$fit$getOutliers()` to inspect dated interventions. An analyst can examine problematic periods on the plot, investigate the source data, and rerun with a documented intervention or corrected calendar. A no-adjustment decision concerns seasonality only. A producer seeking a calendar-only series should assess that effect separately.

On a later specification review, supply the archived fitted release through `previous`. Inspect `assessment$revision$periods` for changes in levels and growth and `assessment$revision$drivers` for attribution. A sign reversal triggers review. Use the publishing institution's own materiality threshold for a change that keeps the same growth sign. The function returns observed-span estimates and never writes to the released history.

## Validated fallback policy (version 4)

For a flagged monthly native X-13 RSA4 fit using stock calendar testing, try X-13 RSA5c if the adjusted series retains trading-day effects, then TRAMO-SEATS RSA4. For a quarterly fit, try X-13 RSA5c when a significant residual trading-day test (p < 0.05) is the sole reason for review. RSA5c lets the engine test six weekday contrasts.

If stock quarterly RSA5c still has that same sole flag on the full sample and the caller supplies a supported `country`, retry RSA5c with six national holiday-adjusted weekday contrasts. AICc selects the entire block separately at each fit. Require all six terms, the usual quality checks, and growth of the same sign at both earlier cutoffs. A failure at an endpoint of stock RSA5c ends the search. With no matching national calendar covering the observed series and its forecasts, the stock decision stands.

A candidate must pass the full-sample quality checks before endpoint testing. Refit it with the last year removed, then with the last half-year removed. These cutoffs omit 12 and 6 months for monthly series, or 4 and 2 quarters for quarterly series. At each cutoff the shorter fit must pass its own seasonality screen and quality checks. Compare growth from the preceding period at that cutoff in the shorter and full fits. Both growth rates must be finite and have the same sign, including when either is zero. The audit reports revisions in percentage points.

Retain the first qualifying fit, its adjusted levels and diagnostics. Apply any supplied previous-release comparison to that fit. If every alternative fails, return the original candidate for expert review. Missing calendar decisions, short or long spans, recent baseline outliers, failed fits and supplied regressors retain their original safeguards.

Use `fallback = "none"` for the initial specification alone. For monthly series,
`fallback = "with_reference_log"` adds a final native X-13 RSA4 trial when
strictly positive data produced a negative adjusted level. The option keeps
its historical name and runs without Java. It fixes `transform.fun = "Log"`
on the full sample and both earlier fits. Each fit must confirm the log
transformation, pass both the model-scale and local residual seasonality
checks and avoid an overall grade of Bad, Severe or Error. Adjusted levels
and growth rates stay on the original scale.

Both fallback-enabled modes use native RSA5c for eligible quarterly series.
Inspect `$fallback$baseline_reasons`, `$fallback$selected` and
`$fallback$attempts` for the decision record. The shorter fits use truncated
current data and measure the effect of additional observations and re-estimation.

## Historical verification outcomes

These are decisions on the recorded panels. The review counts identify
series for analysts to inspect.

* With native X-13, AirPassengers passes with `calendar = "test"`. With the calendar unspecified, the procedure returns a candidate for review. Comparing calendar-free fits ending in December 1959 and December 1960 flags one reversal in previously observed growth.
* On the local Eurostat panel of 58 national air-passenger and industrial-production series, a common January 2011 to December 2025 window and initial native X-13 with stock calendar testing yielded 20 adjusted and 38 review decisions before fallbacks. The most frequent flag was negative adjusted levels in 26 nonnegative series. This exercise measures how the rules behave on those inputs. An official release would also need the producer's calendar and domain review.
* The package regression cases cover both frequencies, both methods, the native and reference backends, custom calendars, nonpositive inputs, interventions, missing evidence, refusal paths and vintage comparisons.
* With validated fallbacks enabled on the same panel, 25 series passed and 33 remained in expert review. TRAMO-SEATS RSA4 passed for Norwegian air passengers and German industrial production. X-13 RSA5c passed for industrial production in Latvia, North Macedonia and the Netherlands. Each selected fit passed both historical endpoint checks.
* In the 2011 Q1–2025 Q4 EU27 panel, ten quarterly RSA4 fits had residual trading-day effects as their sole flag. Finnish gross fixed capital formation passed RSA5c on the full sample and at both cutoffs. French investment exceeded the outlier threshold in the 2024 Q4 fit, Hungarian investment growth changed sign at that cutoff, and seven other cases retained significant trading-day effects on the full sample.
* With country codes supplied, Czech GDP was the only one of those seven cases to pass with national trading-day regressors. All six terms survived AICc selection in the full fit and at both cutoffs. Four full fits dropped the regressors and two retained them but reached the outlier limit. Across all 108 quarterly cases, 47 passed on the first fit, two passed with a fallback, 53 required review, five were returned unadjusted and one had no observations.
