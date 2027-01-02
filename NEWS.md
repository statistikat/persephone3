# persephone3 (development version)

## Native modelling

* `diagnosticsTable(history = TRUE)` adds counts and review advice for
  short or incomplete input histories. The default table, fitted values
  and quality grades are unchanged.
* Building results and forecasts now takes less time. Component and
  forecast availability tables keep the same columns and row names.
* `backtestRefresh()` requires exact X-13 template names. Use `rsa2c`
  and `rsa5c` for the calendar presets. TRAMO/SEATS names are unchanged.
* Dashboard refits use the updated rkalos dependency to preserve fixed
  SARIMA coefficients, estimation periods and temporary-change decay.
  Refit older constrained objects that did not save their restrictions.

* TRAMO/SEATS keeps successful fits when a component has a forecast
  but no standard errors. See `$forecasts$availability` for details.
* Single-series plots show one-period forecasts as points and connect
  short forecasts in both plotting engines. Forecasts remain visible
  after the prediction band ends.

* Refit saved reference models, batches and hierarchies with `asNative()`.
  The six guides now run without Java.
* Both methods support custom ARIMA orders, outlier settings, estimation
  spans, internal missing observations, joint estimation with external
  regressors and Cholette benchmarking. Use `perCalendar()` and
  `perHoliday()` to create calendars locally.
* Request additional fit outputs through `userdefined` and inspect
  coefficients, standard errors and regression tests in R. The optional
  `perAuto(fallback = "with_reference_log")` records the alternative fits.
* On R 4.1, X-11 forecasts and backcasts retain their dates. Fits without
  seasonal adjustment also retain the B5, C5 and D5 tables.

## Native diagnostics

* `getQualityGrades()` returns the individual grades used to compute
  overall quality for a native fit. Use it alongside `getQualityTable()`
  to distinguish dashboard warnings from contributing grades.
* Native TRAMO/SEATS grades now include the Wiener–Kolmogorov tests of
  seasonal variance, irregular variance and their lag-zero correlation.
  `getQualityTable()` displays each p-value and grade. Older fits keep
  their previous grade. The `perAuto()` selection rules are unchanged.
* Successful monthly and quarterly fits report overall quality in summaries,
  tables, Eurostat reports and dashboards. Native grades use the available
  saved diagnostics. See `vignette("persephone-diagnostics")` for the
  thresholds and the differences from the reference backend.
* Hierarchy quality tables compute seasonality and trading-day probabilities
  for directly and indirectly adjusted series without loading Java.
* Restricted X-13 accepts quarterly series with four fixed filters on
  qualified rkalos builds. The monthly route still uses twelve filters.
* If X-13 estimation fails on a series with constant year-on-year changes,
  the two known variance and conversion errors now raise a
  `persephone_degenerate_series` condition. Other fitting errors retain
  their original messages.

## Hierarchies and dashboards

* `$qualityTable()` respects each nested aggregate's adjustment mode.
  Tests for a selected indirect result now use the same series as
  `$adjusted`, including direct choices made by child aggregates.

* Grouped hierarchies match named weights to their leaves and derive
  indirect adjustments and forecasts from current component fits.
  Updating only the roots leaves nested aggregates unchanged.
* Grouped `$forecasts` now follows `$adjusted`. Direct mode returns
  direct forecast results by aggregate. Both other modes return
  indirectly adjusted forecasts.
* Hierarchy plots can show the selected aggregate's direct forecasts
  with either plotting engine and either smoothing option. Prediction
  intervals cover the dates with available standard errors.
* `asNative()` keeps each classic aggregate's recorded direct or indirect
  choice when rebuilding a saved hierarchy.
* Indirect-only hierarchies now return forecasts from their child series.
  Classic hierarchies retain nested selections and weights. Grouped forecasts
  use the observed reference year for chain linking.

* The Start tab summarizes all series or the rows selected in the dashboard.
  It uses saved fits and shows unavailable results separately.
* `perHts()` accepts an optional `aggregate_name` display label for a classic
  hierarchy. Existing component IDs, paths and reconciliation keys are unchanged.
* Aggregate plots now mark the selected aggregate's outliers even with explicit
  smoothing or Plotly. Highcharts SI-ratio plots use smaller dots.
* Source installation requires rkalos 0.9.1 or later. Its default build uses
  the BLAS and LAPACK configured by R.

## Native X-13

* Kalos speeds up automatic X-13 estimation, outlier detection and
  calculation of forecast standard errors. The wrapper protects decision
  records and the sigma policy from garbage collection when constructing
  R results.

* Non-log pseudo-additive fits now restore level effects without zeroing
  adjusted, trend and irregular components. Residual trading-day diagnostics
  still use the raw X-11 tables.

## Automatic adjustment and analyst review

* `perAuto()` screens monthly and quarterly indicators and reports its
  decision as `"adjusted"`, `"unadjusted"` or `"review"`. For eligible
  monthly native X-13 calendar fits, it can try a finer weekday model or
  TRAMO-SEATS. A fallback must pass the full sample and refits ending
  12 and 6 months earlier, with the growth sign preserved at each cutoff.
  Inspect `$fallback$attempts` for the evidence, or use `fallback = "none"`
  to reproduce the first fit. Supply `previous` to check growth revisions.

* For quarterly native X-13 fits with `calendar = "test"`, a residual
  trading-day effect as the sole RSA4 quality flag triggers a stock RSA5c
  fit. If the full-sample fit still has that single flag, `country` can enable a
  second RSA5c fit with national holiday calendars for CZ, DE, HR, IT, MT
  or RO. AICc must retain the national regressors together on the full
  sample and at the cutoffs 4 and 2 quarters earlier. Both quarterly
  fallbacks also require the fit checks and stable growth signs.

* `reviewEvidence()` turns named `perAuto()` results into citable records.
  `reviewSummary()` and the review dashboard show every recorded initial
  trigger and each fallback's endpoint history for the selected series.
  Ask follow-up questions locally with `reviewAnswer()`. An optional
  `reviewLLM()` callback selects records from the scoped evidence, and
  the dashboard displays the saved facts and citation IDs.

## Release replay and model comparisons

* Save fitted vintages with `releaseSnapshot()` and compare them in
  publication order with `compareReleases()`. The comparison dashboard
  highlights periods where growth switched between positive and negative.
  Select a chart bar or choose a period in the menu to see the old and new
  growth rates and the revision in percentage points. The bridge applies
  new observations, revised historical inputs, then changes to settings
  or engine, in that order. Any unexplained remainder is shown as
  `unattributed`. Snapshots open in replay mode automatically. For two
  fitted objects, use `createDashboard(previous, current, release_replay = TRUE)`.
  For a worked example, open `vignette("release-review", package = "persephone3")`.

* The comparison dashboard shows AICc margins for calendar choices and
  changes in dated outliers. With two fitted native automatic X-13 models,
  `decision_refits = TRUE` shows how changing a decision on the same input
  affects adjusted levels and period-on-period growth.

* `backtestRefresh()` compares full native X-13 reselection with
  re-estimating the coefficients of the first release's model structure.
  It reports revisions and residual seasonality for each policy.
  Truncating one series measures endpoint sensitivity. An archive with
  enough published first and later estimates also yields empirical ranges
  for growth revisions at each requested horizon.

## Batches and hierarchies

* `perBatch()$run()` schedules independent native fits together. Inspect
  `$outcomes` for each series. Use `$run(resume = TRUE)` to keep successful
  fits that are still current and refit failed or changed series.

* `perHts()$reconcile()` makes directly adjusted components sum to their
  totals for additive hierarchies. Hold selected published totals fixed
  and inspect how far each series moved in its original units. Qs and
  Friedman tests report residual seasonality before and after reconciliation.

## Native backend and earlier changes

* The native backend now requires rkalos 0.1.1. GitHub installations use
  the same rkalos revision checked with this version of Persephone3.

* rkalos 0.1.0.9059 estimates supplied coefficients with its native Kalos
  RegARIMA likelihood. Native X-13 and TRAMO-SEATS accept dated regressors through
  `perX13()`, `perTramo()`, and `perTd()`. Pass a monthly or quarterly
  time-series matrix, the output of `genTd()`, or a prepared `td_context()`.
  Supply future regressor values for forecasts that include their effects.
  Forecast standard errors are conditional on fitted regression coefficients.
  With external trading days, the stock X-13 RSA2c and TRAMO calendar
  presets use their calendar-free pilot model and carry forward the Easter
  profile selected by the stock fit.

* Updated the native seasonal-adjustment backend to rkalos 0.1.0.9058 and
  Kalos `70826de`, including parallel X-13 calendar and ARMA candidate fitting
  and parallel scoring for eligible X-13 and TRAMO outlier scans.

* 2026-11-30 (m33 admission ruling): `rsa2c` stands formally ADMITTED on
  the native X-13 menu, and `rsa2` is DECLINED as an X-13 template name --
  by ruling, not by omission. X-13 has no RSA2 preset: the reference
  answers that name only through partial matching to `rsa2c` (wrapper
  `match.arg`, rjd3x13's gate, and the JVM's `X13Spec.fromString`,
  reflection-proven identical to `rsa2c`), and neither side's
  `sa_templates()$x13` ever contained it. Both exact-match gates now
  refuse `rsa2` WITH a hint naming `rsa2c` and the TRAMO/SEATS route
  (`perTramo()` keeps its own genuine `rsa2`); the reference backend
  keeps the reference's `match.arg` fold, pinned as a disclosure in
  `test-rsa2-refusal.R`. The JDemetra+ GUI's metadata-built "RSA2"
  selection remains a classified spec-surface gap (maintainer-discretion
  class), not a preset the native menu may alias.

* 2026-11-29 (m31 consumer slice): the residual trading-day F-tests
  (`diagnostics.td.ftest.sa`/`td.ftest.i`) now test the reference's OWN
  input series. The pre-9041 native X-13 routes handed the shared machine
  the delivered `finalSA`/`finalIrregular` -- components WITH the fitted-
  outlier fold-back -- while the JVM reference tests X-11's RAW final
  tables restricted to the observed domain
  (`TsData.fitToDomain(X11Results.getD11()/getD13(), x11.getActualDomain())`).
  The two conventions are bit-identical on every outlier-free fit (all
  existing parity pins carry over verbatim, now backed by a structural
  zero-delta witness) and differ exactly where an AO/TC folds: on RSA2c
  the automatic AO(1951-05-01) moved `td.ftest.sa` by a full order of
  magnitude (0.3508 vs 1.3898 -- the m30 slice's OPEN finding, CLOSED
  this round). rkalos >= 0.1.0.9041 selects the RAW observation-span
  slice (calendar-anchored via the `effective_backcast` echo) and the
  native words land at the live JVM at measured class-2 margins (sa F
  3.65e-08 / sa p 1.45e-08, i F 3.78e-09 / i p 2.68e-09 -- inside the
  2e-8 * (1 + |ref|) convention; the 1e-12 class-2 tuples are
  live-recorded). One honest edge changes: the degenerate
  pseudo-additive request previously published a collapsed zero composition, but
  its RAW tables are a real decomposition, so the td fields are now
  PRESENT there (live-recorded F 3.7271401952117116, p
  0.0018323733135097459, quality report "Yes"); the former absence arms
  retire into positive assertions. See `IMPLEMENTATION_STATUS.md`.

* 2026-11-29 (m28 mirror slice): the native TRAMO-SEATS envelopes now
  state the horizons that actually ran. rkalos >= 0.1.0.9040 exposes the
  effective-horizon echo pair `effective_backcast`/`effective_forecast`
  (integer month counts: defaults `0`/`24`; a negative year request arrives
  already converted, e.g. `3`/`-1` -> `3`/`12`; error rows are fail-closed
  `0`/`0`) on every TRAMO-path result, and `normalize_native_tramo_result()`
  passes the pair through verbatim into `result$provenance` -- pure
  pass-through, never recomputed from the request. This retires the M12
  sentence "The TRAMO-SEATS lane echoes nothing" for the native lane (it is
  annotated in place below); the rjd3 JVM result publishes no effective
  horizons (live probe: no echo node anywhere in the result tree, no post-fit
  spec node), so the reference-envelope absence stays pinned and honestly
  stated. The TRAMO echo arms move from honesty pins to positive presence,
  value (`0L`/`24L`, `3L`/`12L`, `3L`/`0L` -- all live-recorded) and
  pass-through-identity assertions across the four native routes; see
  `IMPLEMENTATION_STATUS.md`.

* 2026-11-29 (m26 consumer slice): the native forecast contract's irregular
  slot `$forecasts$points$i` is populated. The published X-13 irregular
  forecast pair (`irregular_forecast`: `status`, `values`) already travelled
  on the native fit envelopes (rkalos >= 0.1.0.9035); the wrapper now maps it
  onto the public slot by pure pass-through -- the entry's words flow
  untouched, dated only by the finals trend-forecast (D12a) timestamp --
  mirroring the reference backend, where rjd3 feeds `points$i` from
  `user_defined$i_f` (the constant placeholder: 1.0 under the JVM
  DecompositionMode predicate for Multiplicative/LogAdditive fits, +0.0
  otherwise). The native slot is a dim-less ts identical to the live jvm slot
  at the qualified parity sites; the zero horizon keeps returning `NULL`
  (the reference lane shows no `i_f` there either); refusals carry no pair.
  The effects chart (`plotSeasIrrCal`) consequently gains the irregular
  forecast extension series on the native automatic lane -- the reference
  lane's long-standing chart surface. The honesty pins recording the wrapper
  gap (slot NULL, availability `i_f` `"unavailable"`) retire into presence,
  shape and bit-tier value assertions; see `IMPLEMENTATION_STATUS.md`.

* 2026-11-28 (21-I stage 3, maintainer ruling (c)): the pinned automatic
  templates `rsa4` and `rsa5c` are admitted to the native automatic backend
  (rkalos >= 0.1.0.9039, core 27db83f; DESCRIPTION Imports/Remotes raised
  accordingly -- the new Remotes pin resolves once the rkalos maintainer
  pushes 41e8514). Both decode from PINNED tables of the paired JDemetra+
  template dumps: the rsa3 module state plus the measured detector keys
  `trading_days` (CEDM ATD machine; `td_clustering` 0 = TD2 for rsa4, 8 = TD7
  for rsa5c -- the only rsa4 -> rsa5c delta) and `easter`
  (EasterDetectionModule battery) at the core's pinned defaults. Calendar and
  user-variable detection stay 21-I deferred and are never requested, so the
  wrapper ships no stripped-calendar and no full-calendar rsa4/rsa5c. The
  rsa3 decode table and its request fingerprint are unchanged bit-for-bit;
  rsa4/rsa5c extend the canonical request text with the template name and
  their detector keys. Honesty pins recording the deferral
  (test-backend.R, test-backend-reinitialization.R, test-parity.R,
  test-native-x11-mstats.R, test-native-x13-iforecast.R,
  tools/verify-nojava.R) are retired into presence pins; the new
  `test-native-auto-admission.R` owns the admission contract (atd0/eas0 chain
  records firing, td2-vs-td7 clustering distinction, template-visible
  provenance, in-process determinism and the exact-match-only rsa5c/air
  oracle decision-bit arm). Recorded known divergence: air/rsa4 fires the
  borderline AO(1954-02) (scan t = -3.90149 against cv = 3.88984, a 0.3 %
  margin) where the live JVM does not -- pinned as a record, not swept; see
  `kalos/docs/item21-stage3-admission-package-2026-11-28.md` section 4.

* 2026-11-27 (M12): the reference-backend canonical envelope now mirrors the
  native envelope's `effective_backcast`/`effective_forecast` provenance
  fields (x13 only; positive counts are months, negative counts years x
  frequency), so the horizons actually executed are visible on both
  backends' result objects under one name pair. The TRAMO-SEATS lane echoes
  nothing; its horizons are explicit `forecast`/`backcast` fields in each
  lane's own specification. [Closed 2026-11-29 (m28) for the native lane:
  rkalos >= 0.1.0.9040 echoes the pair on every TRAMO-path fit and the
  wrapper passes it through; the JVM lane publishes no echo (live-probed),
  so its absence stays pinned.]

* 2026-11-27 (M12 rsa3 lane): the native automatic rsa3 route now sends the
  horizons measured on the JDemetra+ template — `forecast = -1` (twelve
  months) and `backcast = 0` — so the effective X-11 request matches the rjd3
  reference (`x11.nfcasts = -1`, `x11.nbcasts = 0`, live-measured on all six
  X-13 templates of the pinned 3.9.0 spec). `perX13(AirPassengers, "rsa3")`
  now agrees across backends at ulp class: final X-11 tables max abs
  <= 5.12e-12 (<= 1e-14 rel), preadjustment tables, model residuals and the
  calendar D18 bit-exact, the split forecast tables (A1a, D11a/D12a/D16a/D18a)
  published and matching (<= 5.34e-12). Zero-horizon requests stay fully
  supported (`speclist = list(forecast = 0L)`) and the zero-horizon-qualified
  layers (parity-m4 captures, TD F-test bit-exact claims) are untouched. A
  same-day re-measurement confirmed the native TRAMO default (`forecast = -2`,
  24 months) against the TRAMO templates' measured horizons
  (`seats.nfcasts = -2` / `seats.nbcasts = 0` — 24 months, zero backcasts):
  already aligned, nothing changed.

* 2026-11-25 (item 27, decision 397cfe8): the default backend is now `native`.
  `perX13()`, `perTramo()`, `perBatch()`, `perHts()` and `as.persephone()`
  construct on the native engine when neither a `backend` argument nor the
  `persephone.backend` option is set; objects run without Java or any rjd3
  package by default. The rjd3 reference backend is retained and unchanged —
  it stays fully supported through explicit `backend = "rjd3"` (or the option)
  and is never removed. Migration: every fit records its engine, so objects
  created before this cutover keep their recorded `rjd3` engine after
  serialization and reload; only objects from before the engine was ever
  recorded (which were rjd3-only) fall back to `rjd3` when their engine is
  read. `backend_capabilities()` reports the same contracts for both backends.

* Native monthly RSA3 now identifies SARIMA orders and returns dated SEATS
  components and forecasts for fits accepted at the first reference comparison.

* Native RSA3 original-series forecast intervals now use the selected monthly
  TR3 model on both level and log scales.

* Native monthly RSA3 reports the residual standard error, model-adjusted
  Ljung–Box independence and Doornik–Hansen normality tests.

* Native RSA3 now supports seasonal-controller restarts and the fourth
  estimation pass after the fast regression test removes a mean.

* Native RSA1 original-series forecast intervals use the fitted TR1
  model on both level and log scales.

* Native RSA1 exposes the residual standard error and reports residual
  normality and independence in the dashboard, diagnostics table and quality report.

* Native RSA1 now restores automatically estimated monthly transitory changes
  on both model scales in components and forecasts.

* Extended native RSA1 to level-scale AO and LS estimation and restoration.

* Added native RSA1 adjustment for complete monthly series with automatic
  transformation and outlier estimation, dated SEATS components and forecasts.

* Native monthly RSA0 fits report the public Doornik–Hansen residual
  normality test in the dashboard, diagnostics table and Eurostat report.

* The automodel-OFF templates rsa0/rsa1/rsa2c were re-decoded live from the
  pinned JDemetra+ jars (double-JVM byte-identical captures) and evaluated
  against the restricted fixed-coefficient route in addition to the automatic
  one. They remain refused - by evidence, on both routes: the decoded
  specifications state estimated (non-fixed) ARIMA/regression coefficients
  and request SEASONAL_FILTER_MSR filters with the automatic Henderson 0 and
  nfcasts = -1 (12 forecast months), which the qualified core refuses
  verbatim ("unsupported:x13 fit fixed seasonal requests only", "... fixed
  Henderson trend length", "... requires zero horizons"); the candidate fixed
  values are series-dependent run outputs, so no fixed-spec mapping exists to
  pin. The refusals now name the violated scope fields and measured facts of
  both envelopes; the pinned decode/demand fixtures are re-verified against
  the live reference stack in the test suite. The rsa4/rsa5c refusals
  (calendar deferral) are unchanged.
* The native backend now also qualifies the automatic X-13 fit for the pinned
  template: `perX13(ts, "rsa3", backend = "native")` runs the rkalos
  automatic pipeline (`capabilities()$native_x13_fit_automatic`) without Java.
  The specification is the pinned JDemetra+ rsa3 decode table - the sigma
  policy is the only adjustable field, horizons stay zero, monthly series
  only; the other rsa templates refuse by name (automodel disabled, or
  calendar/Easter/trading-day detection deferred). Decisions are bit-exact
  against the reference implementation at the qualification tiers.
* The native backend (at the time `backend = "rjd3"` was still the default;
  the default moved to `native` on 2026-11-25, see the cutover entry above)
  now provides the
  restricted fixed-coefficient X-13 fit without Java through
  `perX13(ts, template = "restricted", speclist = ..., backend = "native")`:
  fixed coefficients, fixed seasonal/Henderson requests, zero horizons,
  monthly series; the sigma policy defaults to "legacy" (the pinned
  JDemetra behavior, maintainer decision 2026-11-17) and "accurate" stays
  selectable; every other native
  request fails explicitly and never falls back silently.

* Hierarchical plots show forecasts with prediction intervals and aggregate
  outlier markers, with independent display switches and consistent colors.
* Dashboard startup works from any working directory for installed and
  development packages. Headless startup, startup timeouts, and the local URL
  are available through `createDashboard()`.
* Dashboards validate unfitted inputs, preserve default/custom titles, render
  aggregate panels, and refresh selected series without stale cached output.
  Plot cards adapt to the available width.
* Direct dependency declarations, README examples, and user guides are updated.
* Supported Java policy: reference-backend fits require a JVM 21 or newer
  because the rjd3 3.9.0 jars are compiled for Java 21; loading the package
  and reporting backend capabilities still work without Java. CI now installs
  Java 21 consistently and pinned rjd3 release tags.
* Regression coverage includes dashboard exports and lifecycle behavior. Manual
  notation is portable to PDF generation.
* The quality overview of a hierarchical object (`$qualityTable()` of
  `perHts()`): the `agg = "indirect"` rows no longer report the number of
  unique outliers of the sub-series in `nOutliers`; an indirect aggregate
  has no model of its own, so the outlier counts of these rows are `NA`.
* `genTd()` accepts the holidays in the notation of rjd3toolkit: the `hd`
  list can contain the names of the pre-specified holidays of
  `rjd3toolkit::special_day()` (such as `"ASCENSION"`, equivalently to
  `"easter+39"`) and its holiday objects (`special_day()`, `fixed_day()`,
  `easter_day()`, with their offsets, weights and validity periods), and
  `hd` can be a `rjd3toolkit::national_calendar()` itself, so that the
  trading day regressors and the calendar correction of the estimation can
  share one and the same calendar definition. The effective weight of a
  holiday is the `weight` argument times the weight of the holiday object.
* In `summary()`, the joint F test of the trading day regressors is now
  printed directly below the table of the trading day coefficients (before
  the "Mean / Leap year" table); the joint F test of the user-defined
  regressors keeps its section at the end. The residual diagnostics of
  `plotResiduals()` use open circles in the normal Q-Q plot and unfilled
  bars (frame only) in the histogram of the standardized residuals.
* The single series dashboard (`createDashboard()` / `dashboard_single()`)
  is now organised in tabs (Overview, Plots, Trading days, Outliers,
  Quality); the plots use the plotly engine and omit their own titles
  (`main = ""` now suppresses a plot title) because the cards above the
  plots carry the titles, the spectra of the original and
  the seasonally adjusted series are overlaid and the residual diagnostics
  use `plotResiduals(which = "overview")`. The tables of the new tabs are
  built by the new exported functions `getTradingDaysTable()` (trading day
  coefficients with the joint F test), `getOutlierTable()` (outlier, mean
  and leap year coefficients) and `getQualityTable()` (quality indicators);
  none of the two coefficient tables has a `Group` column and only the
  joint F test of the trading days is reported, not one with the outliers
  together. The four combined calendar tests of the Quality tab carry the
  names they have in JDemetra+ ("Combined test on SA", "Combined test on
  irregular", each for all observations and for the last year) and show
  their p-values. A significant trading day F test is now classified as
  "Good" (significant trading day effects are the expected result). The
  derived Sunday effect (`Sunday (derived)` in `summary()` and in
  `getTradingDaysTable()`) takes the parameterisation of the trading day
  regressors into account: minus the sum of the six day effects for
  contrasts against Sunday (the JDemetra+ defaults), minus one seventh of
  the sum for centered regressors.
  The overview table of the Shiny dashboard (`createDashboard()` for
  `perHts()` objects) shows the quality indicators (TotalQ, Q, Q2,
  Normality, Independence, Seasonality, Outliers) for every series.
  After every redraw of that table (sorting, paging, filtering) the server
  now sends the set of selected series back to the browser, so unchecking a
  row always closes the corresponding tab again.
* `perHts()` can now handle many aggregates and sub-aggregates at once and
  adjusts chain linked series indirectly in the correct way:
  + New `groups` argument: a named list with one entry per aggregate series
    giving the names of its sub-series, e.g.
    `groups = list(C20_21 = c("C20", "C21"), C = c("C20", "C21", "C22"))`.
    All series (the sub-series and the aggregates) are supplied at one level
    and every series is adjusted exactly once; aggregates are always built
    from their leaf series. `weights` is a named list with one weight set
    (vector, `ts` or `mts`) per aggregate; weights of a lower frequency are
    repeated within their periods and weights that do not cover the whole
    span are extended by their first and last value. Without `groups`
    everything works as before.
  + New `cl_weights` and `ref_year` arguments for chain linked series: the
    indirect adjustment is computed in the unchained space (the adjusted
    sub-series are divided by their chain linking factors, weighted
    together, chain linked again with the factor of the aggregate and
    re-referenced to their mean in `ref_year`), instead of summing up the
    adjusted chain linked sub-series, which does not give the aggregate.
    `$getUnchainedIndirect()` returns the aggregate before it is chain
    linked again.
  + New `adjustment` argument (`"both"`, `"direct"` or `"indirect"`) to
    choose which adjustments are computed; with `"indirect"` the aggregate
    series are not adjusted themselves, which saves a lot of computing time
    for many aggregates.
  + New `td` argument: trading day regressors for the individual series,
    either one regressor set for all series or a named list with one entry
    per series. The new `user` argument works in the same way for further
    user-defined regressors of the regression model (see the `user` argument
    of `perX13()`); without `groups` a single set of regressors is also used
    for the aggregate series itself, which is estimated on its own there.
  + In `groups` mode `$adjustedDirect`, `$adjustedIndirect` (and
    `$forecastsIndirect`) are named lists with one element per aggregate,
    and `$getSeries(aggregates = TRUE)`, `$getAdjustedDirect(agg)`,
    `$getAdjustedIndirect(agg)` and `$getComponent(agg)` address individual
    aggregates. `plot()` and `plot(plotEngine = "plotly")` gained a `series`
    argument which aggregate to plot.
  + The quality overview printed for a hierarchical object (also available as
    a data.frame via the new `$qualityTable()` method) gained an `agg` column:
    series that are no aggregates have `agg = "none"`, an aggregate gets a
    row with `agg = "direct"` for its own adjustment and, if the indirect
    adjustment is computed, a second row with `agg = "indirect"` (with
    `adjustment = "indirect"` only the indirect row is shown). The new
    columns `seasTest` and `tdTest` give the p-values of the tests on
    residual seasonality (Qs) and on trading day effects of the adjusted
    series of the row, which allows choosing between the direct and the
    indirect adjustment for every aggregate. The `nOutliers` column of an
    indirect row shows the number of the unique outliers of the sub-series
    the aggregate is built from (an outlier present in several sub-series
    is counted once).
* New `summary()` method for single series objects (`summary(obj)` and
  `obj$summary()`): frequency, span and number of observations, the model
  definition (ARIMA model, transformation, leap year, number of trading day
  regressors, Easter effect, number of outliers), the regression
  coefficients with standard error, t value and p-value in one table per
  group (one row per outlier, per trading day regressor and for the mean
  and leap year), the estimates of the ARIMA parameters (one row per
  estimated AR/MA and seasonal AR/MA parameter), the joint F tests of the
  trading days and of the trading days with the outliers, the decomposition
  (additive or multiplicative, final moving average and trend-cycle filter)
  and, at the end, the M-statistics (Q and Q-M2) and the overall quality
  indicator.
* In `summary()`, the trading day regressors are now labelled by their
  names instead of the generic calendar group names: the regressors are
  shown as Monday to Saturday (the `group_*` names of
  `rjd3toolkit::calendar_td()` map to the days of the default grouping),
  and when the regression consists of the six day regressors the effect of
  the reference day Sunday is derived as minus the sum of the six effects
  and added as a row "Sunday (derived)".
* New `td_labels` argument of `perTd()` and `td_context()`: a character
  vector naming the trading day regressors (e.g.
  `c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday")`);
  the labels are registered with the regressors in the modelling context
  and shown in `summary()`.
* The leap year effect (the "Leap year" line of `summary()`) counts as
  included if a dedicated leap year regressor is part of the regression or
  if the series is log transformed with a leap year or length-of-month
  adjustment (`transform.adjust = "leapyear"` or `"lom"`, which include the
  leap day effect implicitly); a user-defined leap year regressor is now
  shown in the Mean / Leap year table as well. The `LeapYear` column of the
  eurostat quality report table (`$generateQrTable()`) follows the same
  rule.
* `diagnosticsTable()` and the `$diagnosticsTable()` method gained a `view`
  argument: with `view = TRUE` the diagnostics are shown as an interactive
  table (DT) in the viewer pane, with readable column headers and
  explanatory tooltips and the quality classes in coloured fonts (green,
  orange, red) on a black page (`dark`, the default, = TRUE; `dark = FALSE`
  for a light page); the default (`view = FALSE`) still returns the plain
  data.frame.
* New function `perTd()`: seasonal adjustment with user-defined trading day
  regressors (from a `rjd3toolkit` national calendar or from precomputed
  regressors such as `genTd()[[3]]`), for both x13 and tramoseats.
* `perX13()`, `perTramo()` and `$updateParams()` gained a `td` argument that
  takes a calendar, precomputed trading day regressors or a `td_context()`
  list and wires them up like `perTd()`. The full output of `genTd()` can
  now be passed directly (`td = genTd(...)`), its centered day regressors
  are used then. A regressor span not covering the series is rejected with
  an error showing both spans.
* `perX13()`, `perTramo()` and `$updateParams()` gained a `user` argument for
  user-defined regressors of the regression model that are no trading days,
  e.g. the leap year regressor `genTd()[[3]][, "lpYear", drop = FALSE]`. It
  takes a `ts`/`mts` object with one regressor per column or a named list of
  such objects, registers the regressors in the modelling context and adds
  them to the regression model (`rjd3toolkit::add_usrdefvar()`). Together
  with `td` this estimates the trading days and the further regressors in one
  model: `perX13(ts, td = tdAT, user = lpY)`. `summary()` shows their
  coefficients (a regressor named like a leap year is reported as the leap
  year effect, others in a table of their own with a joint F test);
  tramoseats does not estimate both kinds of regressors at once and warns
  when they are given together. A `context` of one's own now keeps the
  regressors that are already in it when `td` or `user` adds further ones
  (they used to be replaced by the new ones).
* The `td.test` argument is validated against the specification's valid
  values (`"Add"`, `"Remove"` or `"None"`, optionally with `"Joint_F"`, for
  x13; `"Separate_T"`, `"Joint_F"` or `"None"` for tramoseats); previously,
  an invalid value such as `td.test = "Joint_F"` for x13 failed with the
  unhelpful java error `'arg' should be one of "REMOVE", "ADD", "NONE"`.
* The default of the `contrasts` argument of `perTd()`/`td_context()` is now
  `TRUE` (centered regressors, as in `rjd3toolkit::calendar_td()` and
  `genTd()`); the previous uncentered regressors were nearly collinear with
  the regression constant, which made x13 often estimate the model in logs
  with the trend and s.a. series returned on the log scale.
* Highcharter is no longer used by the package: `plot()`,
  `plotSeasIrrCal()`, `plotSiRatios()` and `plotSpectrum()` now draw their
  interactive plots with dygraphs and/or plotly (`plotEngine` argument,
  dygraphs is the default for the time series plots, plotly for the SI-ratio
  and spectral plots; `hchart()` and the `plotSeasIrrCalHc()`,
  `plotSiRatiosHc()` and `plotSpectrumHc()` functions are no longer
  available). The plots keep the style of the former highcharter plots:
  smoothed lines and the default Highcharts colours.
* Time series plots (`plot()`) are drawn with smoothed lines by default; the
  new arguments `smooth` and `rangeSelector` control the smoothing and the
  range selector. The range selector is now off by default. The smoothing
  uses a monotone piecewise cubic interpolation, which cannot overshoot the
  data or oscillate between the observations (the previous not-a-knot cubic
  spline produced small ripples, especially in wide plots; it is still
  available with `smooth = "spline"`). The smoothed series are no longer
  extrapolated beyond their observations, which previously blew up at the
  end of the plot when forecasts were shown and ruined the scaling of the
  y-axis. The widgets resize with their container instead of keeping the
  fixed 960px width.
* The series of the time series plots (`plot()`) are drawn in the default
  Highcharts colours (blue, dark grey, light green, grey dashed forecast)
  and the forecast is shown with its 95% confidence band, like in
  `plotSeasIrrCal()`; the time axis of the monthly and quarterly series
  shows the exact month/quarter starts.
* Outliers in the time series plots are marked with coloured dots and a
  discreet dashed vertical line in a lighter shade of the same colour, and
  the legend (explaining the outlier colours) stays visible, instead of
  dashed vertical lines and labels that overlapped the title in small
  windows.
* The SI-ratio dots of `plotSiRatios()` are drawn smaller (both engines) so
  that the underlying seasonal factor lines remain visible.
* `plotSpectrum()` (both engines) accepts several series types
  (`tsType = c("original", "sa", "irregular")`) and several plot types
  (`plotType = c("arSpec", "periodogram")`): the spectra of several series
  types are overlaid in a single plot (with a legend), and for several plot
  types a named list with one such plot per plot type is returned.
* `plotResiduals()` gained `which = "overview"`: the residuals over time
  with the Q-Q plot of the standardized residuals beside them (the
  residuals are twice as wide as the Q-Q plot), and the acf, the pacf and
  the histogram of the standardized residuals (with the normal curve, its
  bars now in the colour of the series lines) in a second row, in one
  plotly figure. The panels are identified by their y-axis labels
  ("Residuals", "Standardized Residuals", "ACF", "PACF" and "Density").
  The points of the Q-Q plots (`which = "nqq"` as well) are drawn in the
  colour of the series lines instead of black.
* The interactive plots fill the plot pane of RStudio and Positron: a plot
  shown on its own uses the whole pane and is redrawn whenever the pane is
  resized, so a small pane gives a small plot instead of a plot that has to be
  scrolled. Previously the plotly plots kept their fixed 400px height and the
  plots did not follow the size of the pane at all (neither programme applies
  the sizing policy of htmlwidgets to a widget shown on its own). The height is
  measured in the page of the widget itself and travels with the widget, so it
  works in both programmes. In knitr documents (reports, vignettes) and in the
  dashboards the plots keep their own size as before,
  `options(persephone3.plotFill = FALSE)` switches the filling off, and
  `options(persephone3.plotHeight = 300)` (and `persephone3.plotWidth`) gives a
  plot a size of its own instead.
* Moving the mouse over an interactive plot draws a vertical line at its
  position (as the crosshair of the former highcharter plots) and shows the
  values of all plotted series at this date together; the dots at the hovered
  point of every series are no longer drawn. In the dygraphs plots the
  highlight point at the cursor is gone as well, its cursor line marks the
  position.
* Repeated dates in the fine time grid of the smoothed plots (which made
  dygraphs and plotly draw vertical lines at the month/quarter boundaries
  when zooming in) are fixed.
* `getOutliers()` now handles regression variables with more than one
  coefficient (e.g. a trading day variable with one coefficient per group);
  previously `print()` failed on models with user-defined trading days.
* The interactive plots highlight the series the cursor is on: the hovered
  line is drawn bold and all other series fade, while the tooltip still
  shows the values of all series at the cursor position. In the plotly
  plots (`plot(plotEngine = "plotly")`, `plotSeasIrrCal()`,
  `plotSiRatios()`, `plotSpectrum()` and the residual plots) a click on a
  series fixes its highlighting until a click on another series or on
  empty space lifts it; the dygraphs plots (`plot()`, `plotSeasIrrCal()`)
  highlight the hovered series as well.
* `plotSeasIrrCal(plotEngine = "plotly")` no longer shows the range slider
  below the plot; `rangeSelector` is `NULL` by default now, which keeps the
  range selector of the dygraphs plot and hides the slider of the plotly
  plot. Both can still be switched on and off explicitly.
* `plotSpectrum()` gained a `layout` argument: `"overplot"` (the default)
  overlays all spectra in one plot as before, `"panels"` places every
  combination of `plotType` and `tsType` in a framed panel of its own
  (a single plot object is returned). The panels form a grid of at most
  two equally wide columns and as many rows as needed - two spectra side
  by side, three in two rows, six in three rows - and every panel keeps
  the height:width ratio a plot of its own would have, whatever their
  number.
  The spectral lines are now coloured from a fixed palette (the first
  series in blue), and the plotly engines mark the seasonal frequencies in
  blue and the trading day frequencies in red as the ggplot2 engine does.
* The confidence lines of the acf, pacf and acf2 plots of `plotResiduals()`
  are drawn in red like the other limit lines of the package; in the
  `"overview"` figure the panels are further apart and their y-axis titles
  are drawn in a small font, so that the titles no longer reach into the
  panel on their left.
* The blue of all plots (the lines of the original series and of the
  seasonal component, the confidence band of the forecasts, the spectrum
  lines and the mean lines of the SI-ratio plots) is now a darker blue
  (dodgerblue3, `#1874CD`) instead of the bright Highcharts blue `#7cb5ec`.

# persephone3 0.1.0
* First working version with minimally functional dashboard
