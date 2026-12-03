# persephone3 (development version)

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
  pseudo-additive request publishes a collapsed zero composition, but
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

# persephone3 0.1.0
* First working version with minimally functional dashboard
