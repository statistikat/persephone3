# Persephone3 release checklist

## Current development branch

The native engine is the default on `rkalos_backend`. The branch requires
R 4.1 or later and rkalos 0.9.1 or later. [DESCRIPTION](DESCRIPTION) pins
the rkalos source revision. Version 0.9.1 is untagged. Java 21 or newer is
required for the optional rjd3 backend and examples that use it.

## Local checks for the updated pin, 2027-01-02

The candidate uses rkalos `b5cb9c4` and Kalos `2f22d41`. On R 4.6.2 with
R BLAS and OpenBLAS, run the [forecast tests](inst/tinytest/test-forecasts.R)
to check availability table values, names and serialization. Check the
[short-history examples](inst/tinytest/test-diagnostics-history.R) with
and without `diagnosticsTable(x, history = TRUE)`. Requesting advice must
leave the fitted object, default table and quality grades unchanged. Confirm that
the [dashboard regressions](inst/tinytest/test-dashboard-decisions.R)
preserve both fully and partially fixed MA terms, including a temporary
change with a decay rate of 0.5. The [backtest tests](inst/tinytest/test-backtest-refresh.R)
must accept `rsa2c` and `rsa5c` and reject the abbreviated X-13 names.
Before publishing, confirm that both source revisions are available
from the declared remotes.

## Latest merged baseline, 2027-01-01

[PR 26](https://github.com/statistikat/persephone3/pull/26) added quarterly
regressions for Croatia, Malta and Luxembourg. On `19c7947`, all nine Linux
and Windows checks passed across
[native integration](https://github.com/statistikat/persephone3/actions/runs/53215453287),
[package checks](https://github.com/statistikat/persephone3/actions/runs/53215453153),
[coverage](https://github.com/statistikat/persephone3/actions/runs/53215453223)
and [site preview](https://github.com/statistikat/persephone3/actions/runs/53215453162).
That baseline uses rkalos `5ab9e2e` with Kalos `aacaffd`.

## Earlier quality grading baseline, 2027-01-01

[PR 23](https://github.com/statistikat/persephone3/pull/23) added
`getQualityGrades()`. On `b1faa2c`, all nine Linux and Windows checks passed
across [native integration](https://github.com/statistikat/persephone3/actions/runs/53078651745),
[package checks](https://github.com/statistikat/persephone3/actions/runs/53078651741),
[coverage](https://github.com/statistikat/persephone3/actions/runs/53078651684)
and [site preview](https://github.com/statistikat/persephone3/actions/runs/53078651739).
Local macOS checks used R 4.6.2 and included a clean package check with the
then-pinned rkalos `8d6e0fe`. That pin predates the refresh corrections.
For a release candidate, verify the actual installed revision in addition
to its package version and repeat the [dashboard refit tests](inst/tinytest/test-dashboard-decisions.R).

## Native SEATS quality verification

From the repository root, run `Rscript tools/verify-seats-quality.R` with
the candidate packages installed. Require exact agreement with JDemetra+
3.9.0 on all 1,512 Wiener–Kolmogorov grades across 504 TRAMO/SEATS fits
and all 936 overall grades, including 432 X-13 fits. Check that the 15
previously different overall grades now agree. Compare unrounded p-values
separately from the grades. Run [the regression tests](inst/tinytest/test-native-quality.R)
for threshold boundaries, quarterly data, saved fits and older objects.

## Local grouped hierarchy checks, 2026-12-30

On Apple Silicon with R 4.6.2, rkalos `8b6d09f` and Kalos `75d7b8b`,
all 8,588 Java-free checks and 41 lifecycle steps passed. The new
[grouped results](inst/tinytest/test-native-grouped-results.R) and
[forecast plot](inst/tinytest/test-hierarchical-forecast-plot.R) tests cover
named weights, component refits, root selection, overlapping forecast
periods and both plotting engines. The source package passed
`R CMD check --as-cran --no-tests` with incoming checks disabled.

The application suite passed 14,037 checks with JDemetra+ 3.9.0 and
14,055 with 3.10.0. Both bridge runs passed 6,739 checks. On the 936
shared Eurostat fits, all 17,736 individual and 936 overall grades matched
the 3.9.0 reference. The 12 shared rejections and the one extra native
fit all came from the same 18-observation series.

## Local hierarchy and reference checks, 2026-12-29

On Apple Silicon with R 4.6.2 and rkalos `de0366f`, the hierarchy branch
based on `4159cef` passed 8,342 application checks without Java and all
41 lifecycle steps. The [hierarchy regression tests](inst/tinytest/test-native-hierarchy-forecasts.R)
cover saved choices, nested weights, missing horizons and chain-linked
aggregate forecasts with complete and partial reference years.
The Eurostat comparison matched all 17,736 individual
grades and 936 overall grades, including the 1,512 SEATS grades.

With Java 21, the full application suite passed 13,791 checks on JDemetra+
3.9.0 and 13,809 on 3.10.0. Both bridge runs passed 6,739 checks. The
[version-specific comparisons](IMPLEMENTATION_STATUS.md#current-development-scope)
distinguish changes in the reference definitions from native regressions.

The local coverage run measured 87.64% of R lines, including all 26
changed executable lines in the hierarchy fixes. Coverage excluded
four child processes that did not return measurements. The documentation
preview built locally. The package check ran examples, all six vignettes
and both manuals. It reported two notes about clock verification and Java
startup options, with no errors or warnings. The suites ran separately.

The browser review used saved native X-13 and TRAMO/SEATS fits. The Start
tab showed two Good series and one Severe series. Selecting the Severe
series and switching to the selection summary showed one Severe series
at 100% on both desktop and narrow displays.

## Local verification before the SEATS changes, 2026-12-27 to 2026-12-28

Persephone3 `efcdd4a` with rkalos `b492b0d` and Kalos `02e9ddf` ran on
Apple Silicon macOS with R 4.5.2. The reference used JD+ 3.9.0.

- With each of Highcharter 0.9.5 and 12.6.0 the application suite passed
  11,315 assertions in 75 files and the separate JVM comparison passed
  5,923 assertions in six files. The 14 existing warnings were unchanged.
- In an isolated library without Java, 1,020 assertions in 15 files and
  all 41 lifecycle steps passed. The direct and indirect hierarchy tests
  returned the same p-values with and without the reference packages.
  The regressions cover quarterly fixed X-13 and the two backend errors
  on the 48-month example with constant year-on-year changes.
- The source archive passed `R CMD check --as-cran --no-manual --no-tests`
  with incoming checks disabled, including examples and six vignettes.
  The application tests ran separately.
- Accelerate and OpenBLAS each reproduced the previous 937 successful
  Eurostat fits byte for byte after excluding the core revision. The same
  12 requests failed on short series. All 937 received an overall grade
  on both providers, with identical outcomes.
- On the 936 fits available from both engines, all 16,224 individual
  grades and all 936 overall grades agreed for the shared tests. With
  the full JD+ diagnostics, 432 of 432 X-13 and 489 of 504 TRAMO/SEATS
  grades agreed. The three SEATS variance and cross-correlation tests
  unavailable from saved native fits explain all 15 differences between
  Good and Uncertain. See the [grading rules](vignettes/persephone-diagnostics.Rmd).

## Backend verification on 2026-12-30

After [PR 20](https://github.com/statistikat/persephone3/pull/20) merged,
all nine Linux and Windows jobs passed on `e83b7da`. These covered the
[native backend including R 4.1.0](https://github.com/statistikat/persephone3/actions/runs/52664463710),
[package and reference tests](https://github.com/statistikat/persephone3/actions/runs/52664463721),
[coverage](https://github.com/statistikat/persephone3/actions/runs/52664463859)
and [site preview](https://github.com/statistikat/persephone3/actions/runs/52664463625).
The local Apple Silicon run on the same sources passed 8,348 Java-free
checks, 13,797 checks with JDemetra+ 3.9.0 and 13,815 with 3.10.0.
The hosted results above predate the grouped hierarchy changes. Repeat
the hosted checks on the release candidate. Domain review and
publication decisions remain open.

## Checks for the release candidate

| Area | Evidence to collect |
| --- | --- |
| Installation | Build and install from a clean library. Confirm the rkalos revision matches `Remotes` and record the R, provider and package versions. |
| Native operation | Run [the Java-free checks](tools/verify-nojava.R) in isolation. Inspect both methods, monthly and quarterly data, direct and indirect hierarchy p-values, serialization and recovery from errors. |
| Numerical comparisons | Run the application and reference suites, including the [separate JVM comparison](tools/run-oracle-bridge-pass.R) on x86-64. Compare models, components, forecasts and existing review decisions. Record differences and missing diagnostics. |
| Quality and review | Compare grades and their contributing diagnostics on representative series. Check that ordinary native selection uses individual tests. For the optional monthly fixed-log trial, verify the [overall-grade veto](AUTOMATIC_SEASONAL_ADJUSTMENT.md) on all three samples. Inspect the Start tab, aggregate labels, plots and selected rows without refitting. |
| Package and platforms | Record package checks, rendered vignettes, examples and PDF manual. Retain Linux and Windows results and the local macOS checks for the same revision. Track warnings, skips and failed or cancelled jobs separately. |
| Compatibility and coverage | Record the [R 4.1.0 native check](.github/workflows/native-foundations.yaml), the [pinned and current CRAN comparisons](.github/workflows/check-full.yaml), the [coverage report](.github/workflows/test-coverage.yaml) and the [site preview](.github/workflows/pkgdown.yaml) for the candidate commit. The backend branch builds a preview only. |
| Domain review | Obtain and record reviewer, date, revision, cases, findings and disposition for weighting, calendars, uncertainty and quality grades. No sign-off for these changes is recorded here. |
| Release decision | Review [NEWS](NEWS.md), support requirements and migration notes, then record the version and publication decision separately. |

## Previous baseline, 2026-12-27

[PR 16](https://github.com/statistikat/persephone3/pull/16) merged into
`rkalos_backend` as [`8c50520`](https://github.com/statistikat/persephone3/commit/8c505209a83b5a8ac14edba70c349c985de54719).
The [package](https://github.com/statistikat/persephone3/actions/runs/52079288532)
and [native integration](https://github.com/statistikat/persephone3/actions/runs/52079288492)
checks passed on Linux and Windows for the pull request. The macOS
evidence came from local Apple Silicon runs with R 4.5.2.

- The application suite passed 11,187 assertions in 73 files with each
  of Highcharter 0.9.5 and 12.6.0. The separate JVM comparison passed
  5,922 assertions with each version. The 14 pre-existing warnings remained.
- The Java-free suite passed 911 assertions in 13 files and the lifecycle
  check completed 41 steps. The source archive passed its package check
  with all six vignettes and examples. The suites ran separately.
- Browser inspection covered the Start tab, a selected aggregate on a
  narrow display, and plotted outliers. See the 2026-12-29 inspection above
  for the native grade display.

## Historical interim review, 2026-11-15 to 2026-11-17

The original review below predates the native cutover. Its gate labels,
release actions and runtime requirements describe the interim reference
implementation.

Scope: first pass of item 15 for an **interim release of the rjd3 reference
implementation** on branch `rkalos_backend`. No version bump and no release
are made by this document. Gate states refer to this repository only;
numerical engine qualification belongs to Kalos/rkalos.

Legend: **green** = verified on the Linux qualification host (Ubuntu 24.04,
R 4.5.3, JVM 21); **amber** = partially evidenced, stale, or configured but
unrun; **red** = known open defect or missing gate.

### Historical gate states

| Gate | State | Evidence and gap |
| --- | --- | --- |
| Source build + install (Linux) | green | `R CMD build`/`R CMD INSTALL` clean in M0 and M1 (private libraries `/tmp/opencode/rlib-d`, `/tmp/opencode/rlib-d1`); 2026-11-16 re-verified from branch head `ae37687`. |
| `R CMD check --no-manual --no-vignettes --no-build-vignettes` | green | No dependency NOTE/WARNING; `shinycssloaders` verified as declared in `Imports` with `importFrom(shinycssloaders,withSpinner)` (the M0 note referred to the machine-wide installation, not DESCRIPTION; `git log -S` dates the Imports entry to `7fda51c`, 2026-07-15). |
| Application test suite (installed package, JVM 21) | green | 21 files, 0 failures/errors/skips; per-file assertion distribution recorded in `IMPLEMENTATION_STATUS.md` as the local baseline (total **1,330** after `ae37687` made the gated `test-extraction.R` assertion unconditional; pre-fix total 1,329). Re-run twice on 2026-11-16 against a fresh `ae37687` build: 1,330/0/0/0 both times. M3 finale (2026-11-16): **1,459 assertions, 0 failures/errors/skips** at the restricted-native-fit commit (flipped parity harness 129). Sigma-default cascade (2026-11-17): **1,476/0** (parity harness 146). |
| Java-free loading + native status | green | `tools/verify-nojava.R --native` passes (re-run 2026-11-16 in a fully isolated library farm without rJava/rjd3*/RProtoBuf); rjd3/rJava stay unloaded; `backend_capabilities("native")` delegates to rkalos 0.1.0. Since M3 finale the script additionally runs the restricted native fit through `perX13(..., backend = "native")$run()` and asserts an out-of-domain refusal, both PASS. `inst/tinytest/test-parity.R` runs green JVM-free (53/53 native-lane assertions, no Java namespace loaded). Java-disabled matrix run (config B): 11 files complete with 594/594 assertions passing, 9 files abort at their first unguarded `$run()` with the explicit no-Java-fallback error — honest, but a future Java-free CI lane needs file-level gates (item 14 finding). |
| Restricted native X-13 fit (Java-free product path) | green | 2026-11-16: `perX13(ts, template = "restricted", ..., backend = "native")$run()` fits via rkalos (schema_version 2, gated on `native_x13_fit_restricted`, never `fit`); scope refusals name violated fields with no Java fallback. Dual-lane parity vs rjd3 on the pinned fixed spec: all final-series max diffs **0.000e+00** (bit-exact) at the pinned 1e-8 policy; envelope is an honest `persephone_native_restricted_fit` (no faked rjd3 shape). 2026-11-17: sigma defaults to `legacy` (= pinned JDemetra behavior) per the maintainer decision, `accurate` selectable; bit-exactness re-measured under the default path, still 0.000e+00. See the M3-finale and sigma-default sections in `IMPLEMENTATION_STATUS.md`. |
| Supported Java policy | green (documentation), amber (CI evidence) | Policy: rjd3 3.9.0 jars require JVM >= 21; documented in README, NEWS and the rjd3 first-use error. Local matrix evidence (2026-11-16): JVM-17 (the site `ldpaths` pin) fails the first jar-class call with `UnsupportedClassVersionError` class-file 65.0 vs 61.0; all JVM-21 runs pass. All Java-using workflows set up Java 21 and the check/coverage workflows install pinned rjd3 tags, **but the workflow edits are declared configuration only — no workflow run has been executed from this branch**. |
| Full `R CMD check` incl. vignettes + PDF manual | green (local Linux), amber (cross-platform) | 2026-11-16: `R CMD build` renders all five vignettes; `R CMD check --as-cran` under JVM 21 with all Suggests present gives **1 WARNING + 3 NOTEs**, all understood and documented in `IMPLEMENTATION_STATUS.md` (CRAN-incoming "New submission"+`Remotes` field — not applicable off-CRAN; LICENSE-not-mentioned relicensing NOTE + `RELEASE_CHECKLIST.md`; `createDashboard` example CPU NOTE; no `tidy` for HTML validation). Tests, vignette build/rebuild and PDF manual OK. macOS/Windows lanes not re-run. |
| Numerical reference evidence (Kalos fixtures, X-11 timing report) | amber | Recorded from the macOS split validation; not reproduced on Linux. A Linux re-run is assigned to the M1 numerical track. |
| P1 product findings F1–F8 | green (Linux re-verified 2026-11-16) | All original `dd38e10` minimal reproductions re-run at HEAD `1ceb6f0` no longer reproduce; see "Linux P1 re-verification F1–F9 — 2026-11-16 (M2)" in `IMPLEMENTATION_STATUS.md`. macOS/Windows re-runs remain part of item 15 CI evidence. |
| F9 dashboard identity hardening | green | `Aggregate` child, duplicate and hostile labels route through unique `node_*` identities; 101 assertions pass; live registry probe confirms deterministic non-root routing. |
| F10 CI and dependency hygiene | amber | Done here: Java 21 across check-full/test-coverage/pkgdown, pinned rjd3 tags in check-full/test-coverage, tinytest log upload. Open: minimum-R (4.1) lane, an upstream-drift lane beside the pinned lane, measured coverage, and a guard that CI cannot silently skip tests. |
| Browser/dashboard manual checks | amber | Headless httpuv start/stop tests pass; interactive browser checks against the installed package have not been repeated on Linux. |
| Domain review of representative outputs | red | No seasonal-adjustment domain reviewer has signed off on this branch. |
| Difficult-model backend robustness | amber | New Linux observation (2026-11-16): a degenerate series makes rjd3toolkit's NA test-statistic conversion throw inside `perX13()$run()` (`.jd2r_test -> statisticaltest`). Backend-side; item-14 lane, follow-up slice. |

### Release actions recorded at that time (item 15)

1. ~~Resolve or explicitly waive every reproduced P1 finding (F1–F8); then F9.~~
   Re-verified fixed on Linux at `1ceb6f0` (2026-11-16); no open reproduced
   P1 finding on this platform. Cross-platform re-runs arrive with the CI
   evidence of action 2.
2. Execute the edited CI workflows on a branch push (authorized action) and
   attach the Linux/macOS/Windows results; add the still-open item-14 lanes.
3. Re-run the Linux numerical comparison evidence for the Kalos/rkalos
   fixtures and the timing protocol, or re-record the macOS evidence.
4. Repeat browser checks against the installed source package. (Full
   `R CMD check` with rendered vignettes and PDF manual completed on Linux on
   2026-11-16; macOS/Windows check lanes remain open.)
5. Domain review of weighting, calendars, uncertainty and quality classes.
6. Version bump + NEWS + support requirements (Java >= 21 for rjd3 fits) as a
   deliberate, separately authorized release decision.

A local green check alone is not release approval; merge/publish only within
the user's authorization.
