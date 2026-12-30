# Persephone3 implementation status

## Current development scope

The `rkalos_backend` branch uses Kalos through rkalos by default. The
[package metadata](DESCRIPTION) requires rkalos 0.9.1 or later and pins
the development revision in `Remotes`.
Version 0.9.1 is untagged. See the [installation instructions](README.md#installation)
for the branch and the optional Java reference backend.

- Monthly and quarterly X-13 support the six stock templates and the
  restricted fixed-coefficient route. TRAMO/SEATS supports RSA0 through
  RSA5 and RSAfull at both frequencies. See `backend_capabilities("native")`
  for supported options.
- `asNative()` refits saved specifications, series, batches and hierarchies
  using their original inputs. Both engines accept custom settings for
  estimation, outliers, calendars, external regressors and benchmarking.
  `perCalendar()`, `perHoliday()`, the six guides and the modelling
  workflows run without Java. The optional reference backend and live
  comparisons still require Java. For the native output names, see
  `?native_userdefined`.
- Cross-platform comparisons use [JDemetra+ 3.9.0](.github/scripts/install-jd-reference.R).
  A [separate Linux job](.github/workflows/check-full.yaml) checks current CRAN packages.
  JDemetra+ 3.10.0 changed regressor order and the X-11 input for combined
  ramps and interventions. The [event tests](inst/tinytest/test-intervention-parity.R)
  check those changes directly and use JDemetra+ regressors in the original
  order to compare equivalent components. The [output tests](inst/tinytest/test-native-userdefined.R)
  check that 3.10.0 omits `l` and recover the original definitions of `l`,
  `ylin` and `det` from the reference effects. These adjustments apply only
  to the comparisons. The public native outputs retain the 3.9 definitions.
- Classic hierarchies preserve each aggregate's selection through `asNative()`.
  Indirect forecasts use fitted children, including when the aggregate has
  no direct fit. Grouped hierarchies identify roots from immediate children,
  align named weights with leaves and use the latest component fits for
  indirect results. Forecasts retain their historical chain-link base.
  Plots show direct forecasts and intervals for the selected aggregate
  when the corresponding data are available.
- Successful native fits report overall quality from the saved diagnostics.
  For TRAMO/SEATS these include Wiener–Kolmogorov tests of seasonal and
  irregular variance and their lag-zero correlation. Older fits without
  these tests retain their previous grade. The dashboard reads existing
  results without refitting or loading Java. The
  [automatic decision policy](AUTOMATIC_SEASONAL_ADJUSTMENT.md)
  continues to use the individual checks for native fits.
- Hierarchy quality tables compute seasonal and trading-day tests on the
  adjusted levels for direct and indirect rows. Indirect rows have no
  separate model grade. Aggregate display names preserve saved component IDs.
- If X-13 fails on a series with constant year-on-year changes, the two
  known backend errors are reported as `persephone_degenerate_series`.
  A successful fit on such data remains usable.

The [release checklist](RELEASE_CHECKLIST.md) distinguishes evidence from
previous revisions, checks to repeat and outstanding review. The milestone
records below retain the dependency versions, measurements and plans of
their respective dates.

## The rsa2c admission is confirmed and 'rsa2' is declined for the X-13 menu as a refusal WITH a hint (2026-11-30, m33 ruling round)

Maintainer ruling (2026-11-30, on the proposed disposition table, quoted
decision: "take it"): (1) rsa2c ADMISSION CONFIRMED on its own merits --
the m30 profile (at-or-better-than every recorded class; ll/AICc/a1/
a6-a9/residuals/theta/beta-theta/AO coefficient/D18/D18a/i_f/cal
bit-exact, tables <= 3.638e-12, finals <= 6.82e-13, y_ef 1.030e-13) plus
the m31 TD closure discharge the gate the m30 entry set ("may now
proceed on its own merits"); zero surface change -- rsa2c has been in
the menu, the fixed-structure backend, the auto-admission suite and the
reports since the M4-gap/M5b/M6 eras. (2) 'rsa2' DECLINED for the X-13
menu with reasons pinned: X-13 HAS NO RSA2 preset; the reference answers
the name only through three layers of partial matching (wrapper
match.arg, rjd3x13's gate, the JVM's X13Spec.fromString, reflection-
proven identical() to fromString("rsa2c") -- m30), and sa_templates()$x13
never contained it on EITHER side, so parity means refusing, not
aliasing; the TRAMO/SEATS menu legitimately carries its own rsa2
(perTramo, unchanged). (3) The refusals become refusal-WITH-HINT
(option taken). (4) The JDemetra+ GUI's metadata-built RSA2 selection is
CLASSIFIED as a spec-surface gap (rsa4/rsa5c maintainer-discretion
class, deferred; revisit only with demand or a raw-spec channel).

Code (this commit, p3-only; no rkalos/pykalos/kalos chain, no DESCRIPTION
move -- the 9041 floor and the eb19829 Remotes stay as certified at m31):
`R/helpers.R` gains `template_rsa2_hint()` (fires only on the exact pair
template == "rsa2" && method == "x13"), appended AFTER the message in
`check_template`'s stop and into the trailing detail slot of
`backend_native_check_template`'s final qualified-routes refusal --
appended, never inserted: every substring pinned verbatim by
test-backend.R ("outside the qualified X-13 routes"),
test-native-auto-admission.R and test-specification-updates.R
("Invalid template") stays in place ahead of the hint. The reference
backend's own match.arg fold (perX13 rjd3 path) is deliberately KEPT --
it reproduces the reference's behavior; it is now disclosed by pin, not
silence.

New `inst/tinytest/test-rsa2-refusal.R`, pre-registered at +11
expectations (the initial +10 was corrected to +11 when the fold
disclosure pin was added, before execution): menus exact on both sides
(3), generic-gate refusal with hint wording (3), return contract for the
exact names (2), native-ladder refusal with hint (2), reference-fold
disclosure (1). DISCRIMINATION WITNESSED BOTH WAYS: wired lane 11/0;
baseline (git archive HEAD, same file, same rkalos 9041) fails EXACTLY
at expectations 5, 6, 10 (file lines 32/33/45; 11/3) -- and the first
draft was caught NON-discriminating during this very witness (matching
bare "rsa2c" passes on baseline because both refusal messages already
list the menu; the pins now match the hint's own wording
"is not an X-13 preset"/"perTramo"). Lane records:
`tmp_opencode/m33-rsa2hint/{base-pin-witness.log,full-suite-wired2.log,
full-suite-base.log}`.

Suite (default-domain lane with the bridge capture flags exported, rkalos
0.1.0.9041 lane + stub shinycssloaders rebuilt with the caption formal
per the m25 disclosure; the certified trio harness was not re-run this
round -- the change is wrapper-message-only and the wired-vs-baseline
suite comparison is the equivalence witness): WIRED 37 files / 3063
expectations / fail 0 vs BASELINE 37 / 3063 / fail 3 -- per-file diff
(mv-wired.txt vs mv-base.txt) EXACTLY one mover, the new file
(identical 11-expectation row shape; fail 0 wired, fail 3 baseline by
construction), every other row byte-equal across the two lanes.
Harness disclosure: the six pass-B bridge-roster files (forecasts,
tramoseats rsa1/rsa3/rsafull, x11-mstats, x13-estimated) HARD-STOP the
oracle capture-domain guard under this single-pass driver exactly as
designed (the certified split-pass invocation via
tools/run-oracle-bridge-pass.R owns them; the guard refused a
cross-domain comparison LOUDLY on both lanes -- symmetric exclusion,
not a silent skip, and none of the six consumes either refusal message;
test-parity.R, which does hold td and envelope arms, ran clean in the
default domain on both lanes).

Disclosure (host environment, this round): the first p3 install attempt
ran WITHOUT an explicit --library while Rprofile.site force-overrode the
library path, so it removed the previously installed
`/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5/persephone3` copy
before failing on dependencies; the removal is install-script collateral
(`* removing` is R CMD INSTALL's rollback of the failed staged install),
no data or repo state was lost. Repair executed with this round: the
stub `shinycssloaders` (caption formal, identity spinner) installed into
the user library -- the host itself lacks the real package since the
purge the m25 entry disclosed -- and persephone3 at THIS commit
installed into the user library with an explicit --library (verified
loadable, version 0.1.0, core 3d49bcd via rkalos 9041 visible there).
Two misplaced scratch artifacts were moved back out of the repo (a stray
install log; an empty `lib-base/` directory that git does not track --
the empty dir remains, untracked, for manual removal).

## The TD F-test learns the reference's input series: rkalos 9041's RAW-table attach reaches the product, the m30 RSA2c OPEN finding closes at measured class-2 margins, and the pseudo_additive fail-soft retires to presence (2026-11-29, m31-p3tdfix consumer lane)

Closes the OPEN finding recorded at bc257da (entry 'rsa1 / rsa2
master-vs-branch re-measurement (2026-11-29, m30 slice)', end of file):
"OPEN FINDING (NOT a classified acceptance): td.ftest.sa value/p differ
by 1.0391/0.6854 and td.ftest.i by 0.4939/0.3778 ... attribution ordered
(reference-definition probe)." Attribution (quoted at that bullet with a
dated CLOSED pointer, sentence kept verbatim): the m31 dossier
`tmp_opencode/m31-tdftest/m31-tdftest-REPORT.md` localized the divergence
to the INPUT SERIES the pre-9041 attach handed the shared machine -- the
delivered `finalSA`/`finalIrregular` with the fitted-outlier fold-back --
instead of the reference's own input, X-11's RAW final tables over the
observed domain; the RSA2c automatic AO(1951-05-01), log
+0.10015618899535607 at observation 29, is the whole gap; on
outlier-free fits the two conventions are the identical doubles. Fix:
rkalos `0.1.0.9041` (commit `eb19829`), consumed by this round; the
consumer-side closure lives in this entry.

Backend qualification (ISOLATION DISCLOSURE, the m28-p3echo pattern):
rkalos `eb198290e23c05b985530fcdd88642dc1848fb25` (version `0.1.0.9041`,
core `3d49bcdf1b4f19fdefbd4ba0584e8363321d6b0c` -- IDENTICAL to the 9040
core: the fix is R-only, kalos untouched) is NOT ON GITHUB at this round
-- ls-remote witness 2026-11-29 (logs/m31-p3tdfix-lsremote.log, both
states): rkalos `origin/main = 5487ca1fe717a5f2ced954e8c2dc98a8f60683a9`,
local `main = eb19829` (ahead 1). The lane therefore installed from a
FRESH CLONE OF THE LOCAL repository at eb19829 -- the identical tree
remotes-installation will resolve once the maintainer pushes; the
DESCRIPTION `Remotes` pin to the eb19829 sha becomes GitHub-resolvable
at the maintainer's next rkalos push (this is the ONLY place that
dependency is disclosed: DESCRIPTION stays a single clean entry, the
fe3b049 rule). PERSEPHONE3 PUSH STATE (recorded, live): branch
`rkalos_backend` HEAD `bc257da` vs `origin/rkalos_backend = 0ab2b37` --
fe3b049 and bc257da UNPUSHED at round start; this entry's commit adds a
third unpushed commit (never push per brief). Clone -> tarball sha256
`5704a9659840c3f33ea544f8506af620d88c681fd4bda43b0339c3a6c4ad652a` ->
TRANSPLANT gate `TRANSPLANT-IDENTICAL fail=0` (paths=14, the same gate
the GitHub chain gets) -> lane install (nice -n 10, MAKEFLAGS=-j4).
Lane probe: rkalos 0.1.0.9041, core 3d49bcd; the slicot/td_tests
capability bits are identical to the 9040 lane. Driver disclosure: the
m28-copied install script's closing lane probe carries a latent cosmetic
flaw (`R --vanilla -e expr path` drops the trailing argument --
commandArgs(TRUE) is empty -- the same "no package called 'rkalos'" the
m28 resume log shows); the probe was re-run through the trio runner's
own Rscript/TRIO_LIBS pattern and passed.

Live enumeration of the consumer-side td.ftest surface (all sites at
bc257da). The work order's "test-parity.R td blocks" probe returns
NOTHING: grep `td\.ftest` over `inst/tinytest` hits exactly two files --
`test-native-td-parity.R` (the only file with td expectations: the
envelope-flow block, the bit-for-bit attach-definition block, the
presentation block, the honest-edges block, and the guarded live-JVM
block with the rsa0/rsa3/rsafull parity arms and the M12 measured-facts
block) and `test-diagnostic-values.R` (lines 45/55: metric-plumbing
RELATIVE pins against the STORED rjd3 fixture `x13-12-automatic.rds`,
whose `raw$diagnostics$td.ftest.sa` is the JVM-published F 0.5177375 /
p 0.7943685 on F(6,172) -- a reference-side row, immune to any rkalos
change; fixture untouched). `test-parity.R`'s rsa2c appearances (lines
279, 363, 1047, 1120, 1144) are template-construction, demand-dispatch
and refusal-contract arms with no td surface. R/: `diagnostic_rules.R`
123-127 maps `metric("diagnostics.td-sa-all",
c("diagnostics","td.ftest.sa"))` (the backend-consistency this fix
completes), `diagnosticsTable.R:148` (`fTestSA_td =
metrics$td_sa_f$status`), `generate_Qr_List.R` / `get_functions.R`
consumption, `result_schema.R:92` schema pattern, `persephone.R:388`
JVM user-defined name list; the separate `regression.td-ftest` /
`tdJointFTest` surface (the regression joint-F of the TD columns, JVM
user_defined) is a different machine, untouched. `tools/`:
verify-lifecycle.R carries the diagnose-td consumption step and the
fail-soft step whose absence pin this round retires; verify-nojava.R has
ZERO td references. Fixtures: `fixtures/backend/field-tolerances.csv`
rows 112-115 (`/diagnostics/td.ftest.*`, 1e-10/1e-07) and 154-159
(`/user_defined/diagnostics.td-*`), all
`provisional_requires_native_calibration_and_domain_review` --
capture-corpus metadata with no live consumer in tests/ or tools/
(grep-enumerated); the re-flag decision is maintainer-owned per the m31
dossier section 7 and was NOT taken here. No p3 file stored the DEFECT
WORDS (grep for 0.3507543/0.4223306/1.3898108/0.9162413 and the p-partners
across the repo: zero hits -- the words lived only in the m30/m31
scratch reports); what p3 DID store was the defect's fail-soft BEHAVIOR
(the pseudo_additive absence arms), retired below to positive
assertions with the fix citation, never silently.

Pre-state transcript (live on the BACKEND 9040 lane REUSED READ-ONLY,
pristine bc257da tree, single-thread; logs/m31-p3tdfix-probe-pre.log):
product rsa2c `td.ftest.sa` `0.35075430246518402` / `0.9084416693128966`
and `td.ftest.i` `0.42233068738463631` / `0.86313094455179107` --
BIT-IDENTICAL to the m30 defect words; the raw d11 slice under 9040
(local transcription; `.x13_td_components` absent on that lane, probed)
differs from the delivered finals at exactly observation 29 (max log
0.10015618899535639), and the primitive on that slice already gives the
post-fix words `1.3898107886997033` / `0.22304479360698168` /
`0.91624132500260125` / `0.48535056939981425`; calendar-free structural
witnesses rsa0/rsa1/rsa3(fc0): slice == finals BIT for BIT; the
degenerate pseudo_additive fit: td fields absent (the pin then in force),
raw tables present (n 144), collapsed finals.

JVM reference probe (once per domain, guarded by the package's own
RuntimeMXBean domain probe with a hard stop on mismatch -- the two-pass
convention of the parity file): the rjd3 rsa2c published family
(`diagnostics.td-sa-all/-last`, `td-i-all/-last` share the pair at
flast = 0) -- BRIDGE domain reproduces the PUBLISHED master words BIT
for BIT (`1.3898108243501468` / `0.2230447794069747` sa,
`0.9162413250026421` / `0.48535056939978694` i; the m31 dossier section
5 row 1), DEFAULT domain moves by 8.6e-10 (sa F) / 3.78e-09 (i F):
`1.3898108252125576` / `0.22304477906346459` / `0.91624132122533242` /
`0.48535057208251409`. The rsa2c X-11 spec runs without a forecast
extension, so this template does NOT show the rsa3 default-horizon
domain sensitivity (1.33e-07); the live parity arms therefore price the
domain movement exactly.

Post-state capture (live on the 9041 candidate, pristine bc257da tree;
logs/m31-p3tdfix-probe-capture.log): the product rsa2c attach moves to
`1.3898107886997033` / `0.22304479360698168` sa and
`0.91624132500260125` / `0.48535056939981425` i -- the m31-predicted
post-fix native tuple DIGIT FOR DIGIT, wiring `identical()` to the
primitive on the RAW slice, fold witness intact (position 29, log
contribution within 3.2e-16 of the pinned 0.10015618899535607 at a
1e-12 budget); the superseded delivered-finals input still reproduces
the defect words BIT for BIT on this machine; the degenerate
pseudo_additive corner now PUBLISHES the pair (`3.7271401952117116` /
`0.0018323733135097459` sa, `2.445666006229994` / `0.028140083719929682`
i; status Severe, QR "Yes", -last variants honestly missing); every
calendar-free word carried over UNCHANGED digit-for-digit (rsa3 fc0
2.919299467916046 / 0.01039020933615779 / 2.6186880194091335, rsa0
4.3445623106420719 / ..., tramo rsafull 1.578676535944719 /
1.9357851363043403 -- identical to the pre-state and to every stored
pin), and the two calendar-free ENVELOPES (rsa3 default, rsa0) keep
slice == delivered finals BIT for BIT.

Capture table (old defect words -> new words, native vs JVM reference;
all live-recorded this round):

| field | pre (9040, defect input) | post (9041, RAW slice) | JVM bridge (= published) | JVM default (live arm) | measured native-vs-JVM |
|---|---|---|---|---|---|
| sa value | 0.35075430246518402 | 1.3898107886997033 | 1.3898108243501468 | 1.3898108252125576 | 3.65e-08 default / 3.57e-08 bridge |
| sa pvalue | 0.9084416693128966 | 0.22304479360698168 | 0.2230447794069747 | 0.22304477906346459 | 1.45e-08 / 1.42e-08 |
| i value | 0.42233068738463631 | 0.91624132500260125 | 0.9162413250026421 | 0.91624132122533242 | 3.78e-09 / 4.09e-14 |
| i pvalue | 0.86313094455179107 | 0.48535056939981425 | 0.48535056939978694 | 0.48535057208251409 | 2.68e-09 / 2.73e-14 |

The sa pair is the documented input-conditioning class (maTest's F
amplifies the engines' ~5.7e-13 table noise ~10^8; the native value sits
4.1e-14 off the BRIDGE-domain JVM i word and 3.6e-08 off the JVM sa word
-- 76% of the 2e-8*(1+|ref|) convention, the same shape the rkalos 9041
suite pins as measured class-2 tuples, not a floor); the i pair in the
live default-domain arm is dominated by the JVM's own 3.8e-09 domain
movement. All four distances are inside the file's scaled convention.

Per-site retirement table (old -> new; honesty arms retire into positive
assertions, nothing deleted into silence):

| site | old | new |
|---|---|---|
| parity file header, fail-soft sentence | "leaves the td fields absent" | sentence quoted in place + dated 9041 retirement bracket |
| parity file definition note, X-13 bullet | "tests log(finalSA/finalIrregular) when it is set" | sentence quoted in place + dated SUPERSEDED bracket carrying the m31 attribution and the m30 OPEN-finding closure pointer |
| parity file definition block | (comment only) | dated annotation + `x13_raw_td_input` envelope-side transcription of the reference selection + structural zero-delta loop (4 arms: slice == finals bit-for-bit on auto and stock) |
| parity file envelope-flow block | 3 routes | +rsa2c identity arm (1) |
| parity file, NEW rsa2c native section (unguarded) | none | 14 arms: fold witness x3 (position 29 both components, log contribution), wiring identical() x2, class-2 tuple pins x4 (1e-12*(1+|ref|) over the live-recorded words), RETIRED DEFECT WORDS as positive assertions x2 (the superseded input still lands 0.35075430246518402 / 0.42233068738463631 BIT for BIT) + whole-gap distance pins x2 (> 0.1, the m30 1.0391/0.4939 gaps) |
| parity file honest-edges block | 8 absence arms (fields absent, "missing", "Undefined", QR/dashboard NA) | RETIRED to 19 positive arms (presence x3 incl. the collapsed-finals witness, wiring x2, live-recorded tuple x4, availability/finite/status/table/QR-identity/QR-"Yes"/dashboard-card x7, -last honesty x2) |
| parity file guarded live-JVM block | rsa0/rsa3/rsafull arms | +rsa2c block 12 arms: near() x6, measured class-2 margins x4 (4e-08 / 1.6e-8 / 4.2e-9 / 3.1e-9 -- the bridge-domain m31 margins plus the live default-domain JVM movement, ~10% headroom, NOT the convention floor), QR classification x2 ("No" both lanes -- the fix moves the native p 0.908 -> 0.223 without crossing the 0.05 gate, the m31 display-semantics statement); bridge-domain qualification recorded in the block comment |
| `tools/verify-lifecycle.R` fail-soft step | `td-absent` FAIL-soft presence of absence ("td.ftest.sa absent from the raw fit and the envelope; fTestSA_td stays Undefined ...") | step RETIRED in place to `td-computed` positive assertion with the quoted retired sentence in the dated comment; witnesses live-recorded (fTestSA_td=Severe, QR Yes, card p=0.0018323733135097459) |
| `DESCRIPTION` | floor 9040, Remotes 5487ca1 | floor `rkalos (>= 0.1.0.9041)`, Remotes `github::statistikat/rkalos@eb198290e23c05b985530fcdd88642dc1848fb25` -- single clean entry (read.dcf: 1 entry, full 40-hex sha, no comments), push-dependency disclosed ONLY here |
| m30 OPEN bullet | OPEN FINDING ... attribution ordered | sentence kept VERBATIM + dated [CLOSED 2026-11-29 ...] bracket (this entry as the closure pointer; the admission-decision gate discharged) |

Every pin value is LIVE-recorded (probe-pre/probe-jvm-*/probe-capture
logs on the two lanes + the pass A smoke transcript); no hand-types.
Calendar-free td pins stayed VERBATIM (the final diff's deletion set is
19 lines: header comments and the eight retired absence arms -- no
numeric calendar-free pin line moved; trio byte-identity below).

Trio (wired tree; FRESH local-clone 9041 lane; single-thread native;
`nice -n 10`; loadavg START 2.44/3.38/3.76 -> lane exits 4.24/4.77/4.28,
DONE 4.28/4.14/4.01; per-file logs `out/{native,passA,passB}-final.log`;
harness = m26 `run-trio.R` copied VERBATIM (sha `39f9bd7b...` matched)
incl. the dashboard `startup.timeout` 200 s accommodation):

| lane | m28 certified (9040) | m31 FINAL (wired, 9041) |
|---|---|---|
| native | 20 files / 4718 / fail 0 | 20 / 4748 / fail 0 |
| pass A | 42 / 6783 / fail 0 | 42 / 6825 / fail 0 |
| pass B | 6 / 5914 / fail 0 | 6 / 5914 / fail 0 |

Movers audit (`m31-p3tdfix-compare-trio.py` vs the certified
`m28-p3echo/out/*-final.log`, saved `out/m31-p3tdfix-movers-audit.txt`):
movers = EXACTLY the authorized edit set, ZERO extras -- native
{test-native-td-parity.R 101->131} (19 identical); pass A
{test-native-td-parity.R 159->201} (41 identical); pass B zero movers
(6 identical). The backend 9040->9041 swap moved ZERO non-mover
expectation counts -- the downstream witness of the
zero-delta-by-construction proof (core 3d49bcd identical on both lanes;
only outlier-fold fits and the collapsed-composition corner move, and
those are exactly this file's authorized arms). PRE-REGISTRATION MET
EXACTLY (`out/PRE-REGISTRATION.txt` written before the trio: 4748 /
6825 / 5914; single-file smokes 131/0 native and 201/0 pass A preceded
the trio); no correction file needed. SUPERSESSION: this m31 trio is the
new certified baseline; the m28 trio is superseded by
`m31-p3tdfix/out/{native,passA,passB}-final.log`.

Verifies (isolated Java-free union libraries, 471 entries, six forbidden
packages absent, m25-era topology; base = `git archive bc257da` ->
`base-tree`, final = the wired working tree; BOTH eras ran the INSTALLED
package against the FRESH 9041 lane): `verify-nojava --native` exit 0
BOTH eras, 3 PASS lines each, transcripts BYTE-IDENTICAL base->final
(`bb83be6858e2094ab052e26ed76d4a824ef97446555778461c9ce539eb6efa89` --
the same sha the m26/m28 entries certified; the tool carries zero td
references and its routes are calendar-free, zero-delta by
construction). `verify-lifecycle` FINAL era exit 0, `LIFECYCLE
STEPS=41 GAPS=0`, the fail-soft step now the positive `td-computed`
line. BASE era exit 1 AS PRE-REGISTERED AND DISCLOSED: the PRE-fix tool
(the verbatim absence pin) meeting the FIXED backend STOPS at
`fail-soft/td-absent` with evidence "raw_td TRUE, availability
'available', status/column 'Severe', qr 'Yes', card 0.00183" -- that
stop is itself the witness of the semantics move, and the base->final
diff is exactly 12 lines: the environment header line (library path),
the fail-soft site (FAIL+halt -> PASS), and the four transcript lines
behind the halt (dashboard child-isolation/single/shiny-launcher with
its own environment echoes -- launcher path x2, ephemeral port 42453,
HTML 157315 bytes -- plus DEFAULT-RESOLUTION and the summary). No
render movement beyond the authorized fail-soft site; a base-era PASS
would have been the anomaly. Transcripts
`out/verify-{nojava,lifecycle}-{base,final}.log`. Wired-tree tarball
`out/tree-final.tar.xz` sha256
`e3dc7f51bb2a7dbb9df24547b169437f971c25d5463c3df3834b36ba6ea14890`
(306 tracked files; built BEFORE this ledger entry and the NEWS entry
were written; those two recording files join at the same commit).

Scratch disclosures: (1) the 9040 pre-state and the JVM reference probes
ran on the m28 lanes REUSED READ-ONLY (no writes); the 9041 lane, the
9041-era verify libraries and all scratch live under
`tmp_opencode/m31-p3tdfix` (m31-p3tdfix-prefixed files + the standard
clone/unpacked/lane/out/logs layout). (2) The install driver's closing
lane-probe flaw (shared with the m28 script it was copied from) is
disclosed above; the install itself, the transplant gate and the trio
lane probe are clean. (3) The degenerate-corner words captured here
(3.7271401952117116) are the p3 restricted-route words; the rkalos
suite's own 'quick'-request corner (1.4013874070094325) is a different
request and both are pinned where they belong.

## The TRAMO lane learns to echo: rkalos 9040's effective-horizon pair reaches the native envelopes and the M12 'echoes nothing' asymmetry retires (2026-11-29, m28-p3echo consumer lane)

Maintainer authorization (quoted, slice brief of 2026-11-29, chain of
"continue with the queued optimal items"): consume the rkalos 9040
TRAMO effective-horizon echo — "the persephone3 ledger line 'the
TRAMO-SEATS [backend] echoes nothing' (rsa3-gap era) retires in THIS
round, at the sites rkalos's ledger already enumerated", with the retired
honesty arms becoming positive presence/value assertions, native-only
presence stated honestly if the JVM reference publishes nothing. Consumer
lane `tmp_opencode/m28-p3echo`.

Backend qualification (ISOLATION DISCLOSURE, the m26-p3pointsi precedent
runs the other way this time): rkalos `5487ca1fe717a5f2ced954e8c2dc98a8f
60683a9` (version `0.1.0.9040`, core `3d49bcdf1b4f19fdefbd4ba0584e83633
21d6b0c`) is NOT YET ON GITHUB — ls-remote witness 2026-11-29: rkalos
`origin/main = f12159ebe3c8af81b44b107471cada5bcfcc818c` (both states
recorded). The lane therefore installed from a FRESH CLONE OF THE LOCAL
repository at 5487ca1 — the identical tree remotes-installation will
resolve once the maintainer pushes; the DESCRIPTION `Remotes` bump to the
9040 sha carries the push-dependency note. Clone -> tarball sha256
`c5576285b4a0ce05f2a0316545b4c7f8dbc68598d0d82fff454a43f187b7fa06` ->
TRANSPLANT gate `TRANSPLANT-IDENTICAL fail=0` (paths=14, the same gate the
GitHub chain gets) -> lane install (nice -n 10, `MAKEFLAGS=-j4`). Lane
probe: rkalos 0.1.0.9040, core 3d49bcd, backend echo pair live
(`native_tramoseats_fit(AirPassengers, "rsa0")` -> `0/24`, typeof
integer/integer). PERSEPHONE3 PUSH STATE (recorded, live): branch
`rkalos_backend` HEAD `89ef994` (points$i commit) vs
`origin/rkalos_backend = 72e6e46` — 89ef994 UNPUSHED at round start;
this entry's commit adds a second unpushed commit (never push per brief).

Live enumeration of the asymmetry surface (all sites at 89ef994):
`R/result_schema.R:31-39` (the `effective_horizon()` comment; body
`if (!identical(method, "x13")) return(list())` — the rjd3 envelope
builder); `inst/tinytest/test-backend.R:123-133` (the rjd3 adapter-parity
arm `else { expect_null(canonical$provenance$effective_forecast) }`);
`IMPLEMENTATION_STATUS.md` M12 entry ("...TRAMO-SEATS echoes nothing), so
both backends' result objects state what ran."); `NEWS.md` M12 bullet
("The TRAMO-SEATS lane echoes nothing; its horizons are explicit
`forecast`/`backcast` fields in each lane's own specification."). Docs
enumeration: `man/perX13.Rd` documents only the x13 REQUEST horizons
(accurate, untouched); no Rd mentioned the echo pair before this round —
the TRAMO documentation surface is `perTramo.Rd` (backend argument),
where the pair is now documented. No fixture or oracle corpus stores a
native-TRAMO canonical object (the extended-v1/oracle fixtures are rjd3
outputs), so the provenance extension breaks no stored snapshot.

Pre-state transcript (live on the 9040 lane, pristine 89ef994 tree;
`out/probe-pre.log`): the BACKEND returns the pair — "names contain
pair: TRUE | pair position: 2,3 of 20 ... values: 0 / 24 | typeof:
integer integer | hex: 00000000 00000018"; override 3/-1 -> "values:
3 / 12 ... hex: 00000003 0000000c"; all four templates echo 0/24 — while
the WRAPPER carries nothing: "wrapper fit (`x$output`) pair present: TRUE |
values: 0 / 24" against "canonical provenance names: template,mode_
effective,core_commit,request_fingerprint" and
"`canonical$provenance$effective_backcast` is NULL: TRUE"; `result$raw` identical to the backend
list TRUE. Fail-closed shapes: non-integer horizons THROW at the rkalos R
guard and at the wrapper's "whole number" wall (no envelope, hence no
echo row); the 0/0 error rows live on the supplied-model bridge route and
are pinned upstream in rkalos `test-native-tramo-horizon-echo.R` — every
envelope reaching `normalize_native_tramo_result` passed the status wall.

JVM-side finding (the brief's open question, live probe
`out/probe-jvm.log` on rjd3toolkit 3.9.1 / rjd3tramoseats 3.9.0): the
JVM TRAMO lane publishes NO effective horizons. rjd3toolkit exports no
effective/backcast/horizon getter; the full-tree walk of a `tramoseats_
fast` result (`JD3_TRAMOSEATS_RSLTS`) finds exactly one name matching the
pattern — `preprocessing/estimation/likelihood/neffectiveobs` (an
estimation observation count, not a horizon); the result carries NO
post-fit spec node — the `seats.nfcasts = -2 / nbcasts = 0` REQUEST lives
on the caller's spec alone; the observable 24-month horizon is DERIVED
from series lengths, published nowhere as an echo. Native-only presence
is therefore the honest mirror, and the `effective_horizon()` builder
keeps returning `list()` for JVM tramoseats (now justified by probe, not
assumption).

Mirror (pure pass-through, integers, nothing recomputed):
`normalize_native_tramo_result` extends the provenance with
`fit[c("effective_backcast", "effective_forecast")]` — the same
name-pair/position convention as the automatic envelope
(`R/backend_native.R:736`); identical()-witnesses per case in the pins.
Per-site pin retirement (old -> new; honesty arms retire into positive
assertions, nothing deleted into silence):

| site | old | new |
|---|---|---|
| `R/backend_native_tramo.R` provenance | no pair | `fit[c("effective_backcast","effective_forecast")]` pass-through + dated comment (rkalos ledger POINTER site 2) |
| `R/result_schema.R:31-39` | "...so that lane echoes nothing." | sentence KEPT verbatim + dated RETIRED bracket (native lane retires; JVM absence re-grounded by probe) |
| `test-backend.R` rjd3 TRAMO arm | `expect_null(...$effective_forecast)` with the "echo nothing" comment | comment retired in place (retired sentence quoted); BOTH names pinned NULL (new +1 `expect_null(backcast)`, lands twice: monthly+quarterly loop) |
| `test-native-tramoseats.R` | no echo arms | +13: per-case pass-through identity to the backend list (6), defaults 0L/24L (2, hex 00000000/00000018), zero-forecast/backcast-3 arm 3L/0L (2), override 3/-1 arm 3L/12L + identity (3) |
| `test-native-tramoseats-rsa1/rsa3/rsafull.R` | no echo arms | +1/+12/+20/+29 per-case combined `list(effective_backcast = 0L, effective_forecast = 24L)` |
| `R/perTramo.R` roxygen + `man/perTramo.Rd` | TRAMO docs silent on the echo | provenance pair documented (Rd hand-synced per the recorded roxygen-8.1.1 host crash, M7 entry) |
| `IMPLEMENTATION_STATUS.md` M12 sentence + `NEWS.md` M12 bullet | "TRAMO-SEATS echoes nothing" | annotated in place with dated closure brackets (sentences kept verbatim) |
| `DESCRIPTION` | floor 9039, Remotes 41e8514 | floor `rkalos (>= 0.1.0.9040)`, Remotes `github::statistikat/rkalos@5487ca1fe717a5f2ced954e8c2dc98a8f60683a9` + push-dependency note |

Every pin value is LIVE-recorded (capture `out/probe-capture.log`, wired
tree on the 9040 lane): 67 default route cases (6/12/20/29 across the
routes) echo 0L/24L with the wrapper/backend identity TRUE per case; the
zero-forecast arm echoes 3L/0L with `forecasts` NULL; the override arm
echoes 3L/12L (hex 00000003/0000000c). No hand-types.

Trio (wired tree; FRESH local-clone 9040 lane; single-thread native;
`nice -n 10`; loadavg START 4.63 -> lane exits 4.23/5.29/4.49; per-file
logs `out/{native,passA,passB}-final.log`; harness = m26 `run-trio.R`
copied VERBATIM (sha `39f9bd7b...` matched) incl. the dashboard
`startup.timeout` 200 s formals accommodation):

| lane | m26 certified (89ef994, 9039) | m28 FINAL (wired, 9040) |
|---|---|---|
| native | 20 files / 4644 / fail 0 | 20 / 4718 / fail 0 |
| pass A | 42 / 6707 / fail 0 | 42 / 6783 / fail 0 |
| pass B | 6 / 5853 / fail 0 | 6 / 5914 / fail 0 |

Movers audit (`m28-p3echo-compare-trio.py` vs the certified
`m26-p3pointsi/out/*-final.log`): movers = EXACTLY the authorized edit
set, ZERO extras — native {tramoseats 187->200, rsa1 810->822, rsa3
1311->1331, rsafull 1029->1058} (16 identical); pass A {same four +
backend 112->114} (37 identical); pass B {rsa1 1182->1194, rsa3
1933->1953, rsafull 1872->1901} (3 identical). The backend 9039->9040
swap moved ZERO non-mover expectation counts — the downstream witness of
the upstream vbuf byte-identity certification. PRE-REGISTRATION
CORRECTION (disclosed): `out/PRE-REGISTRATION.txt` pre-registered
test-backend.R 112->113 / passA 6782; the arm lands TWICE because the
rjd3 parity loop iterates freq in {12, 4} — measured 112->114 / 6783,
same authorized site (`out/PRE-REGISTRATION-CORRECTION.txt`).
SUPERSESSION: this m28 trio is the new certified baseline; the m26 trio
is superseded by `m28-p3echo/out/{native,passA,passB}-final.log`.

Verifies (isolated Java-free union libraries, 471 entries, six forbidden
packages absent, m25-era topology; base = `git archive 89ef994` ->
`base-tree`, final = the wired working tree; BOTH eras ran the INSTALLED
package): `verify-nojava --native` exit 0 BOTH eras, 3 PASS lines each,
transcripts BYTE-IDENTICAL base->final
(`bb83be6858e2094ab052e26ed76d4a824ef97446555778461c9ce539eb6efa89` —
the same sha the m26 entry certified: the verify tools carry no TRAMO-echo
pin and the probe suite touches no TRAMO provenance field);
`verify-lifecycle` exit 0 BOTH eras, `LIFECYCLE STEPS=41 GAPS=0` both. The
lifecycle base->final diff is THREE environment lines only: the isolated
library path name (header, callr-child libPaths echo and launcher R_LIBS
echo) and the ephemeral launcher port `8071 -> 33126` — ZERO render
movement this round (no public render surface changed; contrast the m26
entry's intended 157012->157332 dashboard delta). Wired-tree tarball
`out/tree-final.tar.xz` sha256
`ed1da0568e5a65d35c1ea37f15a870bbc2c31da4fe2f0ed416aef4399239185f`
(built from the tracked files of the wired tree BEFORE this ledger entry
and the NEWS entry were written; those two recording files join at the
same commit). Transcripts `out/verify-{nojava,lifecycle}-{base,final}.log`.

Scratch disclosures: (1) the first install-driver run let `R CMD build`
drop the tarball in the invocation cwd instead of the scratch (the m26
script's latent cwd assumption) and stopped at the tarball `ls`; the
resume script moved the tarball in (no overwrite: the sibling m28-rkalos
artifacts carry -cand/-dev suffixes) and re-ran the gate + install — the
transplanted tree and lane are unaffected; (2) the copied lane-probe
form (`R --vanilla -e ... PATH` without `--args`) silently loses the
argument — m26 shipped the same dead probe; replaced by an inline
libPaths call and the lane was probe-verified for real; (3) the
pre-registration arithmetic slip above. None affected any conclusion.

## The recorded points$i consumer gap closes: the native forecast contract carries the published irregular forecast as a pure pass-through (2026-11-29, m26-p3pointsi consumer lane)

Maintainer authorization (quoted, slice brief of 2026-11-29, "continue with
the queued optimal items"): close the CONSUMER gap recorded honestly by the
M15 round — "the core+backend carry the irregular-forecast pair
`irregular_forecast(status, values)` on the envelope, but the WRAPPER's public
result slot `points$i` stays NULL (it was not flipped from its honesty-pin)" —
"so native results mirror the JVM's public surface — converting the recorded
gap into capability, with honesty-pin discipline". Consumer lane
`tmp_opencode/m26-p3pointsi`.

Backend qualification (FRESH GitHub-chain install into an m26-owned lane, per
the brief; the shared m25 libraries were consumed strictly READ-ONLY):
`git ls-remote` witness 2026-11-29 `origin/main =
f12159ebe3c8af81b44b107471cada5bcfcc818c`; `git merge-base --is-ancestor
41e8514 f12159e` TRUE — the DESCRIPTION `Remotes` pin `41e8514` is NOW
REACHABLE on GitHub (the push dependency disclosed by the m25 entry is
DISCHARGED), and the `f12159e` tree equals the pinned tree (`git diff --stat`
between them is empty; the merge commit restored the certified tree). Fresh
clone of `https://github.com/statistikat/rkalos` at the pin -> tarball
sha256 `d7ad43bc7bb6239eb46568ee73ce0239939aed5c72ba5437e53c6b9d44b99cff` ->
TRANSPLANT gate `TRANSPLANT-IDENTICAL fail=0` (paths=14) -> lane install
(nice -n 10, `MAKEFLAGS=-j4`, sibling lanes concurrent, loadavg-bracketed).
Lane probe: rkalos `0.1.0.9039`, core `27db83f5399bad73b2c756ccec7459ed769bae3a`,
`identical(capabilities(), m25-lane capabilities)` TRUE — zero advertise bit.
Binary continuity: the rebuilt `rkalos.so` sha differs from the certified m25
lane's (compiler-embedded build paths — expected); the NUMERICAL continuity
is proven behaviorally by the movers audit below (every non-mover file
byte-identical in counts, zero fails).

HOST DISCLOSURE (2026-11-29): reference R library relocated
`/data/home/R -> /data/home/kowa/R` mid-round (parent notice, live-verified:
the old path no longer exists; the new one carries rjd3*/rJava). All JVM /
oracle-lane seedings use `/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5`.
The only transcript ever pointed at the old path was the FIRST JVM-probe
attempt, which died in `pkgload::load_imports` BEFORE loading any package —
no data was consumed there; every retained probe, parity and trio transcript
uses the relocated library.

Live enumeration (all sites at 72e6e46; full table in
`m26-p3pointsi-ledger-draft.md`): the suppression was ONE wrapper point —
`R/forecasts.R native_automatic_forecasts` (no `i` in `points`; reason string
"The fit supplies no final irregular forecast table."). The JVM route
(`forecasts_from_output`) maps `user_defined$i_f` by component name. The
effects chart (`fitted_plot_series` -> `plotSeasIrrCal`) is the only consumer
whose surface moves (audited: main chart, spectrum, hierarchical, hchart,
summary, QR/dashboard modules key by explicit names or ignore the field; the
TRAMO and restricted routes build their own contracts). Gap pins:
`test-native-x13-iforecast.R:76-79`; consequential chart arms
`test-native-charts.R:63-94`; the `test-parity.R`/`test-native-forecasts.R`
M15 pins were confirmed to pin the ENVELOPE pair (STAY verbatim);
`test-parity.R`'s availability all-available arm had EXCLUDED `i_f`;
`tools/verify-{nojava,lifecycle}.R` carry NO i_f pin (re-verified); the
fixture `requested-outputs.csv` `i_f` row records the USERDEFINED-REQUEST
passthrough (still `not_implemented` — the native route serves the pair
AUTOMATICALLY, never by request; kept verbatim). Docs: roxygen `Forecasts`
section + hand-synced `man/persephone.Rd` (the only Rd with the section),
NEWS; the M15 gap rows carry dated closure POINTERS (not deleted).

Live reads (probes `m26-p3pointsi-probe-{native,after,jvm,parity}.log`;
bridge flags `-XX:+UnlockDiagnosticVMOptions -XX:DisableIntrinsic=_dexp
-XX:DisableIntrinsic=_dlog`, JAVA_HOME 21, space-separated): the reference
public surface is `identical(points$i, user_defined$i_f)` — a dim-less ts on
the D12a tsp `(1961, 1961.9166666666667, 12)`, twelve words
`3ff0000000000000`, SE row `not_provided`, scales `factor`, and the reference
effects chart has always served `s,i,cal,s_f,i_f,cal_f`. Status mapping,
live-probed, never guessed: `available` -> values on the D12a domain;
`no_requested_predictions` (zero horizon) -> the JVM keeps the WHOLE contract
NULL and publishes NO `user_defined$i_f` at all (x11.fcasts = 0 live read) —
native already answered identically, and does unchanged (the early NULL return
means the slot is never reachable at zero horizon); refusal/21-I -> the JVM
has no product-level refusal analog on the qualified routes (the native core
gate returns status `unsupported:... (21-I)` with NO pair and no fit product;
the wrapper spec wall refuses calendar updates with the recorded verbatim
message), so refusal maps to slot-absent — never a fabricated series. The
defensive non-available pair status maps to a reason string.

Wrapper (`R/forecasts.R`): on `status == "available"` the pair's numeric
vector is dated by `attributes(points$i) <- list(tsp = tsp(tables$d12a),
class = "ts")` — the SAME attribute form the rkalos boundary uses for its
dated tables (dim-less ts, which the contract validator requires and which
the jvm slot also carries). PASS-THROUGH WITNESS (bit tier, live): on the
automatic lane `identical(as.numeric(slot), as.numeric(pair$values))` and
`identical(hexof(slot), hexof(pair$values))` TRUE — twelve
`3ff0000000000000` (frozen M15 recording, log fit); the stock estimated
`rsa0` lane carries twelve `0000000000000000` (+0.0 sign witness, same
provenance); the admitted `rsa4` slot travels with the fit; the other five
contract points stay identical to the dated tables; serialize round-trip and
`identical(fc, result$forecasts)` TRUE. Admissibility PARITY VERDICT:
full-object `identical()` of the native slot vs the LIVE jvm slot at BOTH
qualified parity sites (default horizon AND fcasts=6/bcasts=3,
`m26-p3pointsi-probe-parity.log`) — the constant words, tsp and dim-less ts
shape agree bit-for-bit; the guarded parity arm in `test-native-forecasts.R`
runs this identity in the bridge pass. No recomputation, no tolerance moved.

Per-site pin retirement (old -> new; honesty arms retire into positive
assertions, nothing deleted into silence):

| site | old | new |
|---|---|---|
| `test-native-x13-iforecast.R` wrapper block | `expect_null(auto$forecasts$points$i)` + `avail[["i_f"]] == "unavailable"` | 8 positive arms (ts shape + dim-less, D12a tsp, BIT hex of the frozen 1.0 words, pass-through identity to the envelope pair, contract availability row + empty reason, envelope `i_f` row `available`) + the estimated-slot `+0.0` hex sign pin |
| `test-native-x13-iforecast.R` narratives | "stays honestly unprovided" header, "consumer gap recorded honestly" block | closure narratives with probe provenance (retired premise quoted in place) |
| `test-native-forecasts.R` | (M15 envelope-pair pins STAY) | + ts/BIT/D12a-tsp slot arms; the guarded bridge parity block now requests `i_f` and pins `expect_identical(fc$points$i, ref$user_defined$i_f)` (FULL-OBJECT BIT identity — constants) |
| `test-parity.R` | M15 envelope pins STAY; `avail` all-available arm excluded `i_f` | +3 arms: slot present, slot words == pair words bit-for-bit, D12a tsp; `i_f` JOINS the all-available set (dated retirement comment) |
| `test-native-charts.R` effects block | `fc_labels` = 2 series; dygraph extensions `data[[5]]/[[6]]`; `hc_effects[4:5]` lengths `c(12,12)` | 3 extensions `s_f,i_f,cal_f` (the reference lane's long-standing surface, live-read); `data[[5]]..[[7]]` with the i_f readback bit-exactly equal to the contract slot; `hc_effects[4:6]` lengths `rep(12,3)` |
| roxygen + `man/persephone.Rd` | generic contract sentence (untrue for native `i` until now) | dated native `i` documentation (pass-through placeholder, never recomputed) |
| `IMPLEMENTATION_STATUS.md` M15 rows | "the WRAPPER consumption is a separate future landing"; "wrapper product arm's honest state (slot NULL...)" | dated closure POINTERS appended in place (rows kept verbatim) |

Trio (wired tree; fresh GitHub-chain lane; single-thread native;
`nice -n 10`; loadavg START 11.54 -> lane exits 9.81/7.22/7.52; per-file logs
`out/{native,passA,passB}-final.log`; harness = m25 `run-trio.R` copied
verbatim incl. the `startup.timeout` 200 s formals override RECORDED by the
72e6e46-era ledger ("the dashboard files run under a harness-only
startup.timeout formals override (200 s, applied identically to both sides of
the movers audit)" — no product-code edit; the dashboard rows
native-dashboard 19/0 and test-dashboard 43/0 are byte-identical to the
certified rows):

| lane | 72e6e46-era certified | m26 FINAL (wired) |
|---|---|---|
| native | 20 files / 4633 / fail 0 | 20 / 4644 / fail 0 |
| pass A | 42 / 6693 / fail 0 | 42 / 6707 / fail 0 |
| pass B | 6 / 5849 / fail 0 | 6 / 5853 / fail 0 |

Movers audit (`m26-p3pointsi-compare-trio.py` vs the certified
`m25-p3admit/out/*-final.log`): movers = EXACTLY the authorized edit set,
ZERO extras — native {charts 96->97, forecasts 71->74, iforecast 40->47}
(17 identical tuples); pass A {same three + parity 420->423} (38 identical);
pass B {forecasts 87->91: the 3 unconditional slot arms + the 1 guarded
full-object parity arm} (5 identical). SUPERSESSION: this m26 trio is the new
certified baseline; the m25 trio is superseded by
`m26-p3pointsi/out/{native,passA,passB}-final.log`.

Verifies (isolated Java-free union libraries, 471 entries, six forbidden
packages absent, empty-profile isolation as the m25 entry documents; base =
`git archive 72e6e46` -> `base-tree`, final = the wired working tree; base
and final both ran the INSTALLED package): `verify-nojava --native` exit 0
BOTH eras, 3 PASS lines each, transcripts BYTE-IDENTICAL base->final (both
`bb83be6858e2094ab052e26ed76d4a824ef97446555778461c9ce539eb6efa89` — the
verify tools contain no i_f pin, as enumerated);
`verify-lifecycle` exit 0 BOTH eras, `LIFECYCLE STEPS=41 GAPS=0` both. The
lifecycle base->final diff is FOUR lines: the isolated-library path name, the
callr child libPaths echo, the ephemeral launcher port, and the dashboard
single-panel HTML `157012 -> 157332` bytes — the last one an INTENDED render
delta: the native effects-chart panel now carries the `i_f` extension series
(the authorized public-surface change; the reference lane always rendered it).
Transcripts `out/verify-{nojava,lifecycle}-{base,final}.log`. Verify-lane
disclosures: the first driver launch used the `R` launcher, which swallowed
the script path (`ARGUMENT ... __ignored__`) and no-op'd to exit 0 — caught
by transcript inspection, replaced by `Rscript`, superseded; the first real
union seeding missed the base-recommended packages (the tools override
`.Library`), fixed by seeding the R 4.5.1 base library too (471 entries, the
m25-era 470-class topology), superseded. Neither affected any earlier
conclusion; both happened inside this slice's scratch.

Wired tree tarball: `m26-p3pointsi/out/tree-final.tar.xz` (archive of the
tracked files of the wired tree; sha256 recorded in
`out/tree-final-sha256.txt` and quoted in the landing commit message); the
changed files are byte-identical to the workspace.

Residuals (recorded, not swept): the effects-chart series-count evolution is
now certified but NOT separately JVM-pinned in a chart test (the reference
chart surface was live-read this round; the native-vs-jvm BIT claim lives in
the forecast-contract parity arm); the defensive pair-status reason string is
unreachable in 9039 golds (recorded, honest by construction); the dashboard
HTML byte delta is environment-plus-render (no stable-count pin exists —
none added).

## The pinned automatic templates rsa4/rsa5c are admitted to the native automatic backend: the 21-I deferral honesty pins retire as presence pins (2026-11-28, m25-p3admit lane, ruling (c))

Maintainer authorization (admission package
`kalos/docs/item21-stage3-admission-package-2026-11-28.md`, ruling "(c)",
2026-11-28): admit the pinned automatic templates rsa4 and rsa5c to the native
automatic backend at rkalos `0.1.0.9039` (core `27db83f`). Consumer lane
`tmp_opencode/m25-p3admit`.

Backend qualification (fresh clone of the local rkalos tree at
`41e851421b36b7a51d4c1a4e4cdea83ada689418` -> tarball -> TRANSPLANT gate ->
OMP lane): TRANSPLANT-IDENTICAL fail=0; tarball sha256
`0669105caeaf27fafed9d15ef8cd396d89d81f7c2ee2b9aec2eae832b8006d46`; core
`27db83f5399bad73b2c756ccec7459ed769bae3a`. GitHub-chain witness
(`out/ls-remote-witness.txt`): `origin/main = be99468`; the 9035-era pin
`c761f45` IS reachable; the new pin `41e8514` is NOT -- the DESCRIPTION
`Remotes` bump resolves on GitHub only after the rkalos maintainer pushes
(recorded as this lane's single external push-dependency).

Two-stage attribution (backend bump BEFORE any tree edit). The first pristine
trio at 9039 showed native 19/4540/fail 1, passA 41/6540/fail 2, passB
6/5848/fail 0 -- a PROTOCOL STOP. Full attribution: every move was the two
Shiny-dashboard files timing out in `createDashboard`; the root cause was the
lane's stand-in package `shinycssloaders` (the host purged the real one) --
the stub's `withSpinner` lacked the `caption` argument the app uses
(`inst/app/modules/mod_table.R`), so the app process served no page. Fixed
stub, dashboard-only rerun: `test-native-dashboard.R` 19/0,
`test-dashboard.R` 43/0 -- and the normalized c8-base equals the certified i_f
trio (native 19/4559/0, passA 41/6602/0, passB 6/5848/0): the 9035-era ->
9039 backend bump ALONE moved ZERO expectations and ZERO fails.
Contract-drift enumeration (the 9037 easter-passthrough / 9038
td_clustering / 9039 y_ef-attach chain): NO persephone3 site pins the
capabilities prose or a deferred-string snapshot (the only "deferred"
occurrences are the refusal-field name `automatic_fit.deferred` and the
verbatim 21-I core status -- both still true), so the class-(a) catch-up set
is EMPTY and this commit carries only the admission set. Harness note: the
dashboard files run under a harness-only startup.timeout formals override
(200 s, applied identically to both sides of the movers audit) because this
host cannot `R CMD INSTALL` into the suite lanes; the dashboard launches via
`devtools::load_all` in a cold callr child.

Decode evidence (probe out/spec-echo.log, oracle lane): live rjd3 spec walk
for rsa4 AND rsa5c BYTE-IDENTICAL to the pinned fixtures
(`fixtures/native/refusals-m4gap/rspec-rsa4|rsa5c.txt`; the live rsa4-vs-
rsa5c diff is exactly `regarima.regression.td.td = TD2 -> TD7`), and the
field-by-field decode map wrapper-vs-JVM holds on all 18 pinned rows (ub1/ub2
reciprocals, tcrate 0.7, span/maxiter, horizons -1/0, sigma limits, td flag +
ordinal 0/8 mapping to TD2/TD7, easter TRUE = TEST ADD, LeapYear + durations
{1, 8, 15} kept at the core's pinned defaults, calendar/user_variables
FALSE -- never requested).

Wrapper (`R/backend_native.R`): `backend_native_auto_refusals` retired to an
EMPTY list (the lookup is kept as the single re-narrowing seam);
`backend_native_check_template` qualifies rsa4/rsa5c (the generic refusal
names the six qualified routes); `backend_native_default_spec` /
`backend_validate_native_spec` / `normalize_native_automatic_result` generalized
template-wise (`decode_template = tolower(spec$template)`);
`backend_native_auto_decode(template, ...)` appends ONLY for rsa4/rsa5c the
five measured keys `calendar=FALSE, trading_days=TRUE, easter=TRUE,
user_variables=FALSE, td_clustering=0L/8L`; `backend_native_auto_request`
folds those keys into the canonical text and passes `spec$template` to
`native_auto_canonical_text`, so rsa3's canonical text -- and its fingerprint
-- are unchanged bit-for-bit while rsa4/rsa5c are template+clustering-visible.
`R/generate_Qr_List.R`: the calendar panel now also takes automatic fits that
carry `model$calendar` (rkalos delivers NULL there today; rsa4/rsa5c report
NA -- honest silence, never the rsa3 zeros; the landed per-variable ATD/EAS
decisions exist only as chain scalars + replay evidence, recorded as an
envelope gap for a future rkalos slice).

Presence-pin sites (retired honesty pins, old -> new; live values in
out/smoke-native.log + out/smoke-oracle.log -- fingerprints IDENTICAL across
lanes: rsa4 `05251f40-f2856911`, rsa5c `69f958f4-b601b33c`, rsa3
`07f5bd48-b708c6d9`):

| site | old | new |
|---|---|---|
| `inst/tinytest/test-backend.R` (spec block) | `expect_error(backend_default_spec("x13","rsa4",12,"native"), "does not yet implement specification construction")` | rsa4/rsa5c construct as `persephone_native_auto_spec` (template echoed); `rsa5` still refuses naming the qualified routes |
| `inst/tinytest/test-backend.R` (cutover block) | `expect_error(perX13(AirPassengers,"rsa4"), "does not yet implement")` | rsa4 constructs native+auto under the option default; `rsa5` refuses |
| `inst/tinytest/test-backend-reinitialization.R` | `native_error` capture + `grepl("No Java fallback")` | `admitted_ok`/`admitted_template` presence pins (the surrounding lazy-Java witness is untouched) |
| `inst/tinytest/test-parity.R` (refusal block) | 4 `expect_match` on `automatic_fit.deferred`/TD2/TD7 | construct-presence loop over rsa4/rsa5c (spec class, template, forecast -1) |
| `inst/tinytest/test-native-x11-mstats.R` | `expect_error(..."rsa4"...$run(), "21-I")` | rsa4 fits (`success`) and its X-11 battery travels; the `rsa3_direct(calendar=TRUE)` core-status arms stay VERBATIM (still true at 27db83f) |
| `inst/tinytest/test-native-x13-iforecast.R` | `expect_error(..."rsa4"...$run(), "21-I")` | rsa4 fits and the i_f pair travels; the `rsa3_direct(calendar=TRUE)` refusal arms stay VERBATIM |
| `tools/verify-nojava.R` (2 sites) | construction-refusal citations (incl. the verbatim 21-I status) + `automatic_fit.deferred` refusal greps | rsa4 presence on the ORDINARY default + `rsa5` refusal + rsa4/rsa5c FULL product fits without Java (`success`, provenance, finite); the live verbatim 21-I core-gate witness now lives in the two test files named above |

New `inst/tinytest/test-native-auto-admission.R` (72 expectations in the
Java-free lane, 77 in pass A where the oracle arm is live; NOT added to the
bridge-pass roster -- the roster keeps its six files, the iforecast
precedent): capabilities gate; construction + fit of rsa4/rsa5c/rsa3 with
honest provenance (`decode_template`, sigma "legacy (default)", mode
additive->multiplicative, horizons 0/12); fingerprint format + template/td
distinctness + in-process determinism (components bit-identical); the atd0 +
eas0 machine records fire for rsa4/rsa5c and are absent for rsa3; the td2-vs-
td7 clustering FLOWS (regression-test tstats length 5 vs 8); the shared
>= 0.1-margin AO(1951-05) lands for both templates, the disclosed borderline
AO(1954-02) lands for rsa4 only and stays out for rsa5c (= the JVM exact
row); native decision bits 0 1 0 0 1 1 (rsa3 0 1 1 0 1 1 -- a real template
delta, pinned); finiteness/serialize round-trips; the calendar=TRUE direct
request still answers the verbatim 21-I core status; the recorded divergence
constants; and the oracle decision-bit arm -- rsa5c/air exact native-vs-JVM
match under the default-math-domain guard (td-parity convention), rsa4/air
deliberately NOT JVM-pinned (the recorded AO divergence). The oracle arm
first ran in pass A and surfaced one capture-shape bug in MY new file (rjd3
delivers ARIMA slots as value/type matrices -- `length(btheta)` = 2, the
parameter count is `ncol`; named variables carry their coefficients as rows
of `coef`, so the td7 witness is 6 coef ROWS under one "td" variable, plus
"easter" and the single "AO (1951-05-01)"). Fixed pre-commit: the arm now
pairs five JVM decision bits (orders, log, six working-day coef rows, easter
present, the one AO) against the native pins -- out/passA-final.log 77/0.

DESCRIPTION: `Imports: rkalos (>= 0.1.0.9039)`; `Remotes:` pin raised to
`github::statistikat/rkalos@41e8514...` with the push-dependency note.
`NEWS.md` + the `perX13` backend-parameter contract (roxygen + hand-synced
`man/perX13.Rd`) state the admission.

Movers audit (normalized c8-base vs FINAL trio; per-file tables in
out/{native,passA,passB}-{pristine,final}.log, reconciled dashboard rows
19/43/19 from out/dash-reconcile.log). FINAL TRIO: native files=20
expectations=4633 fails=0; passA files=42 expectations=6693 fails=0; passB
files=6 expectations=5849 fails=0. Movers = EXACTLY the authorized set, zero
extras: native {test-native-auto-admission.R 0->72, test-native-x11-mstats.R
46->47, test-native-x13-iforecast.R 39->40}; passA adds {test-backend.R
105->112, test-backend-reinitialization.R 16->17, test-parity.R 416->420} and
runs the oracle arm (test-native-auto-admission.R 0->77); passB is
{test-native-x11-mstats.R 54->55} only (the new file stays out of the roster).
All non-mover files are byte-unchanged in count and fail-free.

VERIFY (isolated Java-free union library, tree sha256
`1dcde95f04f0ee4de19d2d46f5ed8e924aafba65af5e41c8a923886fb7358df1`; base =
`git archive bbdcaaa` into base-tree + verify-lib-base): verify-nojava
--native exit 0 BOTH eras, 3 PASS lines each; base->final diff is the single
intended line `automatic native X-13 fit (rsa3 decode table)` -> `(rsa3/
rsa4/rsa5c decode tables)`. verify-lifecycle exit 0 BOTH eras, `LIFECYCLE
STEPS=41 GAPS=0` both; base->final diff is environment noise only (library-dir
name, random launcher port, dashboard HTML 157013->157018 bytes) -- the same
environment-only-diff class the c6 lane documented. Transcripts
out/verify-{nojava,lifecycle}-{base,final}.log. Host isolation note: this
host's `/etc/R/Rprofile.site` FORCES `.libPaths(c(usr, site, base))`, which is
why `R_LIBS` is ignored; `R_LIBS_USER` (honored by `--vanilla`) plus
`R_PROFILE` pointed at an empty profile (bypassing the site override inside
`R CMD INSTALL`'s subprocesses) install into the isolated union library
`out`-lane `verify-lib`/`verify-lib-base` (470 entries, the six forbidden
packages absent, rkalos 0.1.0.9039 from the lane, stub `shinycssloaders`), so
both verify tools ran on a REAL installed persephone3 without touching any
user library.

Residuals (recorded, not swept): the air/rsa4 borderline AO(1954-02) (scan
t = -3.9014901208830359 vs cv = 3.8898377639404154) as disclosed in the
admission package section 4; the rsa5c/tdeff easter flip margin 0.768981
(replay-pinned, no wrapper bit); the `model$calendar` envelope gap above; the
rkalos push dependency for the Remotes pin; the harness `startup.timeout`
accommodation (no product change).

## The published X-13 irregular forecast lands on the native envelopes: the i_f-unavailable honesty pins retire as presence pins (2026-11-28, M15 consumer lane)

Maintainer authorization (quoted verbatim): "1. authorize" (round 1 of the
honesty-pin retirement, 2026-11-28, parent program) — the retirement of the
i_f-unavailable honesty pins into presence pins, new sites, same category as
the ratified y_ef retirement (M13 entry above). The rkalos re-pin `c761f45`
(version `0.1.0.9035`, core `1e2e3c8`) publishes the X-13 irregular-component
forecast `irregular_forecast` — the core entry's own pair (`status`,
`values`), the constant placeholder the JVM X13Extractor manufactures on the
finals trend-forecast (D12a) domain — on BOTH native X-13 envelopes. The 9035
core ledger settled the consumer premise: "consumers read it by name and
nothing existing changes". This lane retires the honesty pins (fresh GitHub-
chain qualification in `tmp_opencode/m15-p3if`: `git ls-remote` proof
`refs/heads/main = c761f4512b7d05c3854cc5b1a7be75f00833398f`,
`refs/heads/rkalos_backend = 681d7a77b280f0e1aa07d4b8d8733167f93e7a8a`; clean
tarball installs; probes 9035 / core `1e2e3c8` / SLICOT-ON / pinned OpenBLAS
provider / `slicot` TRUE; `identical(capabilities(), cap-9034-era)` TRUE —
zero advertise bit).

Surface mapping (LIVE reads — `m15-p3if-feature-rjd3-ref.log` bridge-domain
JVM, `m15-p3if-feature-native.log` Java-free lane; no invention):

| user-visible surface | reference lane (rjd3, live read) | native lane (this round) | note |
|---|---|---|---|
| i_f series | `user_defined$i_f` — ts over the D12a domain (12 points at 1961-1962 on `rsa3`), every word `3ff0000000000000` = 1.0; `rsa0` answers `0000000000000000` = +0.0 | envelope pair `x$output$irregular_forecast` (`status`, `values`) — the core entry's member names, values bit-identical to the same constant words | envelope fields are never renamed by the wrapper |
| forecast contract slot | served as `forecasts$points$i`; availability rows `i`/points `available`, field `i_f` `available` | `points$i` stays honestly NULL, field `i_f` stays `"unavailable"` — the WRAPPER consumption is a separate future landing (the 9035 ledger: nothing existing changes) | recorded honestly in the new file; retired pins asserted a missing CORE surface — that premise is gone. **CLOSED 2026-11-29 (m26-p3pointsi, top entry): the wrapper slot now carries the pair by pass-through; both columns above are the live native state** |
| status arms | (no separate status node) | `"available"` / `"no_requested_predictions"` (zero horizon, empty vector) verbatim; `"unavailable"` is the entry's defensive arm, never fabricated; refusals carry no pair (21-I verified) | |
| constant semantics | 1.0 under the JVM DecompositionMode predicate (Multiplicative OR LogAdditive), +0.0 otherwise (Additive, PseudoAdditive) | same predicate, live-verified at this boundary (log_additive → 1.0, pseudo_additive → +0.0, level arm → +0.0) | engine-vs-JVM claim is the core's thirteen-case double-JVM replay (144/144 words BIT, 9035 entry) |

Per-site retirement (i_f arms ONLY; live enumeration of every prior
"unavailable" string in `inst/tinytest/` and `tools/` classified the rest as
non-i_F and left them verbatim):

| site | old | new | evidence |
|---|---|---|---|
| `inst/tinytest/test-parity.R:603` | `expect_null(fc_auto$points$i)` | presence pin: pair by member name, values BIT-identical to the live-recorded twelve words `3ff0000000000000`, count = D12a count | `m15-p3if-feature-native.log` (pair hex/count/d12a domain) |
| `inst/tinytest/test-parity.R:621` | `expect_identical(avail[["i_f"]], "unavailable")` | `expect_identical(ifc_auto$status, "available")` — status verbatim | same log (pair status) |
| `inst/tinytest/test-parity.R:593-594` (comment) | "i_f stays honestly unprovided (no core surface yet -- P4 slice brief)" | M15 landing note | 9035 ledger |
| `inst/tinytest/test-native-forecasts.R:26` | `expect_identical(fc$points$i, NULL)` | presence pin: pair by name, status verbatim, six recorded words BIT (1.0 verbatim, log fit), count = D12a count, D12a domain `(1961, 1)` | same log (6-horizon arms) |

STAY VERBATIM (still true — classified non-i_F): `test-parity.R:615-616` and
`test-native-forecasts.R:41-42` (STANDARD-ERRORS catch-alls — the i_f
uncertainty arm publishes nothing anywhere, SE rows stay `"unavailable"`;
reference SE state is `not_provided`), `tools/verify-nojava.R` 135-145 and
`tools/verify-lifecycle.R` (SE/band arms — the verify tools contain NO i_f
pin), `test-native-tramoseats-rsa3.R:70` (TRAMO SE arms),
`test-native-x13-estimated.R:50` (SE arms), all `t/sa/cal/y_ef` availability
strings, dashboard `quality`/`mstats` "unavailable" strings.

New `inst/tinytest/test-native-x13-iforecast.R` (consumer-side fidelity,
39 expectations; NOT added to the bridge-pass roster — no roster edit was in
the authorization, so the pass B roster keeps its six files): result-object
surface by the mapping above (pair members by name, `result$raw` verbatim,
unserialize round-trip), values BIT-tier hex words RECORDED LIVE (12×
`3ff0000000000000` automatic, 12× `0000000000000000` estimated `rsa0` — the
byte pattern pins the +0.0 sign), constant semantics by mode (log_additive
1.0, pseudo_additive +0.0, level arm +0.0), the D12a domain/count arms, the
zero-horizon `"no_requested_predictions"` + empty vector — direct AND through
the wrapper (`forecasts` stays honestly NULL) —, the wrapper product arm's
honest state (slot NULL, `i_f` string `"unavailable"`, narrative corrected to
a CONSUMER gap — **closed 2026-11-29 by the m26-p3pointsi landing: these arms
retired into the presence/shape/bit-tier positive pins, see the top entry**),
refusal absence (21-I core status verbatim, no pair; wrapper
`rsa4` refusal), and the cross-backend note vs the reference constants
(the reference manufactures 1.0/0.0 verbatim — word-exact, no tolerance).

Trio on the 9035 backend (wired tree; fresh GitHub-chain tarball
`m15-p3if-persephone3_0.1.0-681d7a7-wired.tar.gz` sha256
`7ccfe0d65cff82e8e4a1c9919941e48f9dd67ac165a355f5f705074e59226abe`, the four
spliced files byte-identical to the workspace):

| lane | c5- (9034, certified) | c6-base (baseline tree, 9035) | c6 (final, 9035) |
|---|---|---|---|
| native | 18 files / 4516 / fail 0 | 18 / 4516 / fail 0 | 19 / 4559 / fail 0 |
| pass A | 40 / 6557 / fail 0 | 40 / 6557 / fail 0 | 41 / 6602 / fail 0 |
| pass B | 6 / 5844 / fail 0 | 6 / 5844 / fail 0 | 6 / 5848 / fail 0 |

Movers audit (certification): c6-base vs c5- is ZERO movement in all three
lanes (every shared row byte-identical; the six pass B tuples identical) —
the backend bump alone moves nothing, so every c6 mover is by construction an
authorized edit. c6 vs c5- movers, exactly the authorized set: native
`test-native-forecasts.R` 67→71 (+4) plus the NEW file (+39); pass A
additionally `test-parity.R` 414→416 (+2); pass B only
`test-native-forecasts.R` 83→87 (+4 — the new presence pins run in the bridge
pass too; the other five FILE tuples byte-identical). Every other file row is
byte-identical to the c5- logs (`m15-p3if-compare-trio.py`, final-vs-c5 and
final-vs-base agree). SUPERSESSION: this c6 trio (9035 backend) is the new
certified baseline; the c5- trio (9034 backend) is superseded by
`c6-native/passA/passB` here.

Verifies on the wired build (isolated tmp-lib, RKALOS 0.1.0.9035 core
1e2e3c8, forbidden Java absent): `verify-nojava.c6.log` VERIFY-NOJAVA-EXIT=0,
3 PASS lines; `verify-lifecycle.c6.log` LIFECYCLE STEPS=41 GAPS=0 — the
baseline exactly. The verify tools contain NO i_f pin (enumerated above):
verify-nojava is BYTE-IDENTICAL to the certified c5- transcript (both
`beb7f3fab92cd90a…333a`); verify-lifecycle differs only in four environment
lines — the isolated-library path (m14→m15 lane), the `ISOLATED RKALOS`
version/core line (the bump itself), the callr child-isolation libPaths echo,
and the shiny launcher's ephemeral port — every step status PASS, no
semantic delta (`19aae212bae2e982…8f6` vs `8e5a3ebdadc50981…f54`;
`m15-p3if-verify-lifecycle-c5-c6.diff`).

DESCRIPTION: Imports floor `rkalos (>= 0.1.0.9032)` → `(>= 0.1.0.9035)` —
this round CREATES the 9035 dependency (the retargeted pins read
`irregular_forecast` from the fit envelope; anything older than 9035 lacks
the field and the pinned tests must fail LOUDLY, not defer). `Remotes` ref →
`github::statistikat/rkalos@c761f4512b7d05c3854cc5b1a7be75f00833398f` (the
pushed commit carrying the field; proven by `ls-remote` above). No numeric
budget moved anywhere.

## The X-11 diagnostic battery goes live on the native lanes: mirrored under the reference names, measured against the live JVM (2026-11-28, M14 consumer lane)

The rkalos re-pin `cf324c1` (version `0.1.0.9034`, core `c3706ea`) publishes the
X-11 diagnostic battery — `x11_mstats`: `status`, `m1..m11` through the pinned
`getM` clamp, `q`, `qm2`, `q_grade`, `qm2_grade` — on BOTH native X-13 fit
envelopes (automatic rsa3 route and the stock estimated RSA0/RSA1/RSA2c
route). This lane consumes it (fresh-clone qualification in
`tmp_opencode/m14-p3consumer`: tarball installs, `identical(capabilities(),
cap-9033-era)` TRUE — no advertise bit; probes 9034 / core c3706ea /
SLICOT-ON / pinned OpenBLAS provider / `slicot` TRUE). There was no pre-existing
`x11_mstats` consumption; the pre-existing name-based consumption of the
REFERENCE battery (`mstats`/`q`/`qm2`, `m1..m11` — `R/diagnostic_rules.R`,
`R/diagnosticsTable.R`, `R/printDiagnostics.R`) is the mapping target, verified
against a LIVE rjd3 `perX13("rsa3")` run in the bridge domain.

Surface decision (mirror the reference, no invention — live-verified shapes):

| user-visible surface | reference lane (rjd3, live read) | native lane (this change) | note |
|---|---|---|---|
| raw fit block | `obj$output$mstats` — members exactly `m1..m11, q, qm2` | `obj$output$x11_mstats` — same member names, verbatim rkalos field name | envelope fields are never renamed by the wrapper |
| result-envelope mirror | (no canonical component; raw + user-defined nodes only) | `obj$result$mstats` — verbatim echo of the fit battery under the reference's user-visible component name, both lanes | refuse-answers echo verbatim (`"unsupported:pseudo_additive"` + untouched `-1`/`NaN` words, empty grades); ABSENT whenever the fit carries no battery (restricted/TRAMO lanes, non-available statuses, rkalos < 9034) |
| diagnostic columns Q / Q2 | `mstats$q`/`$qm2` via `diagnostic_metrics` | native-first paths `x11_mstats/q`, `x11_mstats/qm2` | refused battery answers keep `q`/`qm2` at NaN — the shared finite-value guard leaves those arms honestly missing, never an interpreted refusal |
| `nMstatOutside` (m-words > 1) | `output$mstats` member grep | same formula over `x11_mstats` (members identically named) | shared formula; the `-1` defaults of a refused answer never count, as on the Java lane |
| dashboard cards / QR `Q-Stat` | from `diagnostic_metrics` | filled from the battery | previously honest NA |
| summary Quality section | user-defined `m-statistics.q`/`m-statistics.q-m2` | unchanged: the native summary keeps its compact honest form | the `m-statistics.*` canonical nodes stay reference-lane artifacts (they come from the JVM user-defined output; the core publishes no counterpart) — honest gap |
| grade words / `quality.summary` | only the aggregate `quality.summary` ("Good") | core's extra `q_grade`/`qm2_grade` publication; `TotalQ` stays honest NA natively | honest gap both ways: no per-grade words on the reference, no aggregate on the native lane |

Wiring sites: `R/backend_native.R` (`normalize_native_automatic_result` —
serves automatic AND estimated-template lanes), `R/diagnostic_rules.R`
(native-first `q`/`q2` paths), `R/diagnosticsTable.R` (native battery feeds the
m-count). New `inst/tinytest/test-native-x11-mstats.R` (sixth bridge-parity file,
added to the `tools/run-oracle-bridge-pass.R` roster — a roster line for the new
file, no existing pin touched): live-recorded hex words on both lanes
(bit-identical to the rkalos 9034 gold recordings — no hand-set numerics),
mirror + column + card consumption, restricted/21-I absence arms, the PADD
refuse-answer verbatim (`-1`/`NaN`/empty grades, wrapper arms stay missing),
and the cross-backend parity against the LIVE JVM battery on the same call.

Cross-backend parity (bridge domain, same `rsa3` call, live on both sides —
`tmp_opencode/m14-p3consumer/parity-x11-mstats-table.csv`), at the core's
certified tiers — m4 and the grade words BIT, the twelve rest at the core's
measured-worst tier 3.226e-13 (achieved per member: m1 7.6e-17, m2 6.9e-17,
m3 0 (bit), m5 3.9e-16, m6 3.4e-15, m7 2.8e-16, m8 1.6e-15, m9 3.1e-15,
m10 5.2e-15, m11 5.2e-15, q 7.8e-16, qm2 8.9e-16; worst 5.163e-15, 63x inside
the pinned tier, nothing pinned looser than the certified value):

| member | JVM hex | native hex | abs diff |
|---|---|---|---|
| m3 | 0000000000000000 | 0000000000000000 | 0 (bit) |
| m4 | 3febfdc8d332eebf | 3febfdc8d332eebf | 0 (bit) |
| worst rest (m10/m11) | …fe9b3 / …cd4e | …fe956 / …ccf1 | 5.163e-15 |

Q/Q2 land as the JVM's own table values (0.26 / 0.29). Non-regression trio on
the 9034 backend with the wired build (c5-, vs the e71bdc7-era c4- baseline
4470/6511/5790 fails 0): native `TOTAL files=18 results=4516 fail=0`, Pass A
`TOTAL files=40 results=6557 fail=0`, Pass B `BRIDGE-PASS TOTAL files=6
expectations=5844 fails=0` — the movement is EXACTLY the new file's isolated
rows (native/passA 46 each — its bridge block defers in pass A per the capture-
domain guard; passB 54); every shared per-file row byte-identical, the five
baseline pass-B tuples byte-identical, zero movers elsewhere. Verifies on the
isolated Java-free tmp-lib (rkalos 9034/core c3706ea, forbidden stack absent):
`verify-nojava.R --native` PASS (its automatic block now shows Q 0.26 Q2 0.29;
the restricted row stays NA/NA honestly) and `verify-lifecycle.R`
`LIFECYCLE STEPS=41 GAPS=0` — the baseline unchanged. `capabilities()` is
byte-identical to the 9033-era recording (the advertise-bit precedent stands).
Remotes stay untouched: `cf324c1`/`9034` (and core `c3706ea`) are UNPUSHED in
the rkalos repository, so the `Remotes:` pin and the DESCRIPTION floor (0.1.0.9032,
which stays honest: an older rkalos simply carries no battery and the absence
arms serve) move only after the maintainer pushes.

## The automatic-lane forecast standard errors go live: the no-SE pins retire as presence pins (2026-11-28, M13 consumer lane)

The rkalos re-pin `0cbcb2e` (version `0.1.0.9033`, core `69f83bed`) publishes
`series_forecast_stdev` + `series_forecast_stdev_status` on the automatic
X-13 route, and this package's consumer path (`R/forecasts.R`,
`native_automatic_forecasts()`, unchanged by design) delivers them
end to end: the default `perX13(AirPassengers, "rsa3")` native fit carries
`standard_errors$y` — 12 points on 1961-01..1961-12, `identical()` to the
envelope pair by name, status `"available"` verbatim. Consumer-side parity
against a LIVE bridge-domain JVM reference run: worst 3.13e-13 abs /
7.90e-15 rel over the 12 horizons (inside the core's own replay tier of
1e-12, worst 1.86e-14; per-horizon table
`tmp_opencode/m13-p3consumer/parity-yef-table.csv`). The `capabilities()`
vector is byte-identical to the 9032-era one — no advertise bit — so the
pre-P5 honest-absence pins could not gate old-vs-new and the first
qualification pass (c3-) measured exactly the movement the P5 slice brief
had foreseen: three test files and both verify harnesses pinned the
automatic lane's "standard errors honestly unavailable" shape. STOP-AND-
REPORT; the maintainer ruling of 2026-11-28 is quoted verbatim in full:
**"authorize"** — approving option 1 of that report: "retire the four test
pin sites + two tools/verify pins you classified, as presence-pins with new
positive assertions; no tolerance moves". Executed under exactly that
scope; the t/sa/cal/i unavailable arms and every numeric budget are
untouched.

Per-site change (site | old assertion | new assertion | evidence):

| site | old | new | evidence |
|---|---|---|---|
| `inst/tinytest/test-native-charts.R` | hchart series names exclude `"confidence interval"`; dy columns read back with `as.numeric()` | automatic lane pins `forecast` + `confidence interval` and the band `identical()` to points ± 1.96 SE (the certified `x13-rsa0` arm); a `dy_center()` reader takes the middle of the range-series `(low, value, high)` triple — the layout the SE-carrying dygraph has always used (estimated route, 9032 witness) | 96/0 native, 102/0 pass A |
| `inst/tinytest/test-native-forecasts.R` | `all(fc$availability$standard_errors == "unavailable")`; `expect_false` band in hchart; plain `as.numeric` dy/hierarchy read-backs | envelope status `"available"` verbatim, `standard_errors$y` `identical()` to the envelope pair, length + dates pinned; y-availability `"available"`, non-y components keep the verbatim unavailable arm; band exists and equals points ± 1.96 SE; triple-centre read-backs (main chart and hierarchy). The aggregated `forecastsIndirect$standard_errors$y` stays `NULL` (aggregation does not fabricate SEs) — pin unchanged | 67/0 native, 83/0 pass B |
| `inst/tinytest/test-parity.R` (lines 603/607) | `all(fc_auto$availability$standard_errors == "unavailable")`; `avail[c("i_f","y_ef")] == "unavailable"` | y SE available + non-NULL + 12 points + 1961-01 start; non-y arms unchanged; `y_ef -> "available"`, `i_f -> "unavailable"` (P4 stays honest). No SE numerics hand-pinned; the comment cites the core replay (144 predictions, <= 1e-12 rel, worst 1.86e-14) and the parity table (worst 3.13e-13 abs) | 414/0 pass A |
| `tools/verify-nojava.R` | `all(...standard_errors == "unavailable")` in the default-rsa3 block | pair consumed by name: status verbatim, `identical()` envelope identity, 12 points on 1961-01, non-y unavailable arms kept | PASS (`--native`, Java-free `tmp-lib`) |
| `tools/verify-lifecycle.R` | x13-rsa3 lane `se = "unavailable"` | `se = "available"` — the harness then runs the certified band arm: `confidence band identical to points -/+ 1.96*SE (n SE = 6)`; plot-fit step re-certifies the `(lowerci, y_f, upperci)` triple | `LIFECYCLE STEPS=41 GAPS=0` |

New certified trio baselines on the `0cbcb2e`-era backend (documented
supersession of the tramo-era `4458/0 | 6494/0 | 5781/0` totals; every
expectation change is additive — zero failures everywhere, zero numeric
expectation moved): native `TOTAL files=17 results=4470 pass=4470 fail=0`
(charts 93->96, forecasts 58->67); Pass A `TOTAL files=39 results=6511
pass=6511 fail=0` (charts 99->102, forecasts 58->67, parity 409->414);
Pass B `BRIDGE-PASS TOTAL files=5 expectations=5790 fails=0` (forecasts
74->83; the other four files' tuples byte-identical to the tramo-era log).
Movers audit: native {charts, forecasts}; pass A {charts, forecasts,
parity}; pass B {forecasts} — exactly the authorized sites; all other rows
byte-identical to the tramo-era per-file tables. Pre-fix (c3-) and
re-recorded (c4-) verify transcripts archived side by side in
`tmp_opencode/m13-p3consumer/` — sha256: `verify-nojava` pre-fix
`4554f6b1…ac302` (fails at the old :137 pin) vs re-recorded `52587f5f…a36b4`
(PASS); `verify-lifecycle` pre-fix `31e4a312…f2b413` (HARD LIFECYCLE
FAILURE at x13-rsa3/forecast: "available expected: unavailable") vs
re-recorded `5103cb32…8cf020` (STEPS=41 GAPS=0). Backend for all of it:
fresh git-archive installs into the lane libraries — rkalos `0cbcb2e`
(`0.1.0.9033`, core `69f83bed…`, SLICOT-ON, OpenBLAS provider) and this
package at `50c5eca`; the JVM reference ran the bridge capture profile
(in-process `_dexp`/`_dlog` disabled), OpenJDK 21.0.11.

Standing pending step (NOT part of this commit): the `DESCRIPTION`
`Remotes:` pin bump to the `0cbcb2e`-era ref — and the dependency floor —
can only follow the maintainer's push of rkalos (`0cbcb2e`) and the kalos
core (`69f83bed`); both are unpushed and nothing in this lane touched or
used the GitHub chain.

## TRAMO template horizons re-measured: the zero-forecast finding is withdrawn (2026-11-27, M12 tramo follow-up)

Maintainer ruling: apply the rsa3 horizon-alignment outcome family-wide and
align the native TRAMO defaults to the measured JVM behavior ("native -2L
versus measured 0"), measure first. The measurement contradicts the premise,
so per the ruling's own stop rule NOTHING was flipped: this is a
STOP-AND-REPORT. No horizon default, test expectation or budget moved; the
only source-tree change is a comment recording the withdrawal (see below).
The TRAMO half of the earlier
survey was a probe artifact — it grepped a non-existent `tramo.nfcasts` field,
printed the empty value, and aborted on a `match.arg` template-name error
before any live count could contradict it; the real field is `seats.nfcasts`.
Re-measured live on this host (rjd3 3.9.0 spec, OpenJDK 21.0.11): all four
native-qualified TRAMO templates (`RSA0 RSA1 RSA3 RSAfull`) carry
`seats.nfcasts = -2` / `seats.nbcasts = 0`, and default
`perTramo(backend = "rjd3")` fits emit 24-point forecast series
(`y_f/t_f/sa_f/s_f/i_f`), a 12-point `cal_f`, and zero backcast points on
every template — exactly what the native lane already sends
(`forecast = -2L` / `backcast = 0L` -> 24 points, zero backcasts). The native
TRAMO defaults already match the JVM template defaults; the proposed flip to
zero would have moved the native lane AWAY from the reference and violated
the parity budgets' direction rule. Spot acceptance at the default call on
both backends, qualified bridge math domain, all four templates: every
component and forecast-point field bit-exact (max abs 0), forecast standard
errors <= 9.95e-13. Measured fact (no pin exists or moves): in the plain-JVM
default math domain the JVM's own `y_ef(24)` field crosses domains by more
than the 2e-8*(1+|ref|) convention (rsa3: 2.05e-06 abs, band ratio 1.14,
versus 8.24e-13 in the bridge domain) — the same JVM-domain-sensitivity class
as the rsa3 TD F-test tuple in the entry below; the qualified live-JVM tramo
blocks are bridge-gated for exactly this reason. The `perTramo` roxygen/Rd
sentence "The defaults are two years of forecasts and zero backcasts" is
correct as measured and stays. X-13 re-confirmed needing nothing further: all
six templates at `nfcasts = -1` / `nbcasts = 0`. The 2026-11-27 rsa3 NEWS
bullet's withdrawn sentence was corrected in place (release-facing text must
not ship the artifact); the ledger entry below stays as recorded, superseded
by this entry. The only source-tree edit of this follow-up is the matching
rationale clause in the `effective_horizon()` comment (behavior-neutral).
Suite state is unchanged: native 4458/0, Pass A 6494/0, Pass B 5781/0
re-certified at HEAD `1d67700` with zero changed files; `verify-nojava` PASS;
lifecycle `STEPS=41 GAPS=0`.

## Template-horizon alignment of the native rsa3 route and the residual divergence classes (2026-11-27, M12 lane)

`perX13(AirPassengers, "rsa3"); $run()` diverged across backends by up to
6.52 (1.34 %) in the final tables — entirely one SPEC/DEFAULTS item: the
decode table sent `forecast = 0` while the pinned JDemetra+ rsa3 template
measures `x11.nfcasts = -1` / `x11.nbcasts = 0` (live survey of all six X-13
templates at the 3.9.0 spec; every one carries nfcasts = -1, nbcasts = 0).
Commit `e53758a` aligns the request (`forecast = -1L` in
`backend_native_auto_decode()` and the rsa3 default spec). During the
assessment the matching incantation was `speclist = list(forecast = -1)`;
that lever remains and is now what the default sends. Post-alignment, at the
user's exact call: final X-11 tables max abs <= 5.12e-12 (<= 9.8e-15 rel),
preadjustment a1/a6-a9, model residuals and calendar D18 bit-exact, split
forecast tables (A1a, D11a/D12a/D16a/D18a) published and matching
(<= 5.34e-12); request fingerprint moves 2ec60fe6-f295b328 -> 07f5bd48-b708c6d9.
Qualification: native suite 4451/0 -> 4458/0, Pass A 6473/0 -> 6488/0, Pass B
5781/0 unchanged; parity-m4 captures untouched (the JVM-free matrix and the
TD bit-exact layers keep requesting their capture horizons explicitly);
lifecycle `STEPS=41 GAPS=0`; `verify-nojava` PASS.

Template-family survey (inspect-only, for the maintainer's family-wide
policy): the native stock estimated lane (`rsa0/rsa1/rsa2c`) already sent
`forecast = -1L`, matching those templates; `rsa4/rsa5c` stay refused (21-I);
the native TRAMO lane sends `forecast = -2L` (documented 24 months) while the
JVM TRAMO templates carry no `nfcasts` and produce **zero** forecasts by
engine default — the divergence runs the other way there and was left
untouched by this slice. [Superseded same day by the re-measurement above:
the templates carry `seats.nfcasts = -2` (24 months, zero backcasts) and the
native TRAMO defaults already match.] The reference-backend envelope now mirrors the
native `effective_backcast`/`effective_forecast` echo pair (x13: positive
counts are months, negative counts years x frequency; TRAMO-SEATS echoes
nothing), so both backends' result objects state what ran. [Closure
pointer (m28-p3echo, 2026-11-29): "TRAMO-SEATS echoes nothing" RETIRED for
the native lane — rkalos >= 0.1.0.9040 carries the kernel echo pair on every
TRAMO-path fit and `normalize_native_tramo_result()` passes it through
verbatim; the JVM TRAMO lane was re-verified to publish no effective-horizon
echo (live probe), so the rjd3 envelope keeps the pair honestly absent. See
the m28 entry above.]

Residual accepted divergence classes after alignment (all class-(3) numerics;
recorded so future fieldmax runs do not re-litigate; no budget was or may be
relaxed):

* Final-table ulp residue <= 5.12e-12 abs (<= 1e-14 rel), AICc 5.7e-13 —
  landing-order arithmetic; log-likelihood, coefficients, preadjustment and
  residuals bit-exact.
* TD F-test (post-hoc diagnostic, `TradingDaysTest.maTest`) at the aligned
  horizons: td-sa default-vs-default margin 2.65e-08 in the bridge math
  domain (inside the 2e-8*(1+|ref|) band 7.7e-08) but 1.06e-07 in the
  default domain — because the rjd3 tables are themselves domain-sensitive
  at fc12 (same fit across math domains: d11final 2.22e-07 max abs; the JVM
  cross-domain td-sa gap 1.33e-07 exceeds the native-vs-rjd3 gap), and
  maTest amplifies table ulps ~10^4. The td-i-all p definitional bridge
  measures 1.39e-12 at fc12 against its 1e-12 pin (F rel 2.61e-13 through
  the F CDF). Both pins stay where they were qualified (fc0: bit-exact to
  8.9e-16); the td-parity file documents these tuples in its default-class
  block and asserts only budget-free statements there.
* JVM-side-only coverage gaps (M-stats, y_ef, i_f) are not divergences but
  absent surfaces; slice briefs P4 (X-11 monitoring statistics) and P5
  (automatic-lane forecast standard errors, wrapper consumer-ready at
  `R/forecasts.R`) were filed to the roadmap.
* (2026-11-29, re-measurement: origin/master `6a8cd78` bridge-math domain
  vs `rkalos_backend` `2df4319` + rkalos 0.1.0.9040, core `3d49bcd`) the
  preceding bullet's three surfaces have since been published natively and
  the gap closed at their measured parity classes: `i_f` bit-identical
  (`3ff0…`/`+0.0` words), `y_ef` worst 3.13e-13 (within its ratified
  1e-12 tier), and the M-stat battery worst abs 5.16e-15 with worst rel
  1.27e-14 at m10/m11 — a NEW comparison surface recorded here as its own
  ulp-absolute class (m3/m4 bit-exact, grades equal); the class-1
  '<= 1e-14 rel' wording above predates the battery's publication and
  neither covers nor governs it, and no recorded budget is relaxed or
  extended. Re-measurement found no movement in any previously recorded
  field; full table at `tmp_opencode/m29-rsa3check/m29-rsa3check-REPORT.md`.

## Scratch evidence disposition (2026-11-25)

The maintainer's post-milestone cleanup (workspace commit `d0173f5`) removed
the `tmp_opencode/` scratch that earlier entries cite by path (farm
libraries, oracle run logs, the re-baseline ledger, M4-era lanes). Entries
stand as written history; their figures are restated in the entry bodies, and
the harnesses that produced them are committed (`tools/verify-lifecycle.R`,
`tools/verify-nojava.R`, `tools/run-oracle-bridge-pass.R`) and re-run against
fresh clones for the item-15 pass. No entry is amended in place.

## Oracle lane partitioned by JVM math-flag capture domain (2026-11-24)

The M6 re-baseline investigation root-caused the x86_64 oracle-lane reds
(118 of 8,444: test-native-forecasts 3, test-native-tramoseats-rsa1 42,
rsa3 42, rsafull 11, test-native-x13-estimated 20 -- every one an
in-session native vs live-JVM parity comparison with no stored reference
behind it). The five bridge-parity files' live-JVM comparisons are only
qualified on a JVM whose HotSpot `_dexp`/`_dlog` intrinsics are disabled
(the tramo-seats-bridge capture profile: macOS ARM64, Temurin 21.0.11+10,
`-XX:+UnlockDiagnosticVMOptions -XX:DisableIntrinsic=_dexp,_dlog`), while
test-parity.R's demand-profile fixtures pin the opposite,
x86_64-default (intrinsics enabled) JVM bytes on this architecture.
Measured on this host: default JVM -> exactly those 118 failures and
test-parity 403/403; capture-flag JVM -> all 118 green and 16
`demand run ... x86_64-default` failures in test-parity (16 of the 18
demand-run expectations; one pair is byte-identical under both codegen
domains). No single JVM configuration greens the suite on x86-64, and
the native products bit-reproduce their frozen captures in both
domains. The M5b record of 8,244/8,244 came from the capture host,
where the two configurations coincide because aarch64 HotSpot has no
such intrinsics (default == portable). Nothing in the expectations,
tolerances, fixtures or native code moved; this is a lane partition,
not a re-baseline.

The oracle lane now runs as two JVM math-flag passes on x86-64. The
capture-domain guard (`oracle_domain_allows()` in R/helpers.R) inspects
the running JVM's runtime input arguments via rJava's ManagementFactory
RuntimeMXBean plus the JVM `os.arch`. Pass A
(`PERSEPHONE_ORACLE_PASS=default`, default JVM -- the R CMD check
tinytest phase) runs every file; the five bridge-parity files print one
documented `SKIP (documented deferral)` message each and defer their
live-JVM parity blocks. Pass B (`tools/run-oracle-bridge-pass.R`, a
required CI step on x86-64 under
`JAVA_TOOL_OPTIONS="-XX:+UnlockDiagnosticVMOptions -XX:DisableIntrinsic=_dexp,_dlog"`)
runs exactly those five files; the x86_64-default demand dispatch of
test-parity.R carries the symmetric guard and defers itself out of
pass B. With `PERSEPHONE_ORACLE_PASS` unset and a live JVM domain
different from a file's capture domain the guard STOPS the file, so a
naive single-pass run cannot become a silent false green; a pass
environment variable that contradicts the live JVM declares the pass
misconfigured and stops. On aarch64 the guards are inert and the lane
stays single-pass. Final counts on this host: pass A ran **6,312/6,312**
expectations (test-parity.R 403/403; the five bridge-parity files ran
their 3,649 non-parity expectations), pass B ran **5,781/5,781**;
together the two passes cover all **8,444** expectations with zero
failures and no skips beyond the documented deferrals; the Java-free
contract lane stayed 563/563. Full transcripts:
`tmp_opencode/m6-c-verify/rebaseline-ledger-2026-11-24.md` plus
`passA-split.log`/`passB-bridge.log` -- scratch evidence of the
qualification farm, not vendored (this repository keeps no evidence
tree).

## nojava probe tracks the stock RSA0 native construction (2026-11-24)

`tools/verify-nojava.R --native` demanded the pre-775ce9d refusal of a
stock `rsa0` native construction and therefore contradicted the
repository's own green `test-backend.R` (which constructs the rsa0
native spec and refuses only rsa4/rsa5c). The probe now follows that
contract: the rsa0 native spec must construct through the internal spec
builder and through the product path as a
`persephone_native_estimated_spec`; the rsa4 refusal must cite both
qualified envelopes, the `automatic_fit.deferred` scope field, "No Java
fallback" and the pinned core status verbatim; the restricted-route
fixed-seasonal core status is asserted directly against the installed
core, unchanged. It passes without Java on rkalos 0.1.0.9026 (`eb64ba3`)
and on the CI-pinned 0.1.0.9025 (`0aaa37b`).

## Family M5b full source verification (2026-11-24)

The stock X-13 item 28 checkpoint in rkalos `f53ee8f` passed all 66
files with **309,527/309,527** serial and **309,531/309,531** OpenMP
assertions. Its OpenMP source check passed the examples and retained the
two documented compiler warnings. Persephone `975c771` passed
**8,244/8,244** assertions and its full source check with `Status: OK`,
including examples, rebuilt vignettes and the PDF manual.

## M6 stock X-13 forecast intervals and residual tests (2026-11-24)

With rkalos `0.1.0.9025` at `0aaa37b`, the native stock X-13 templates
return original-series standard errors for their twelve point forecasts.
The residual standard error and the fitted independence and normality
tests populate the diagnostic table, dashboard and quality report.

Across nine fits the stock suite passed **441/441** Java-free and
**720/720** against live JDemetra+. It covers the frozen diagnostic
statistics, original-scale uncertainty, calendars and both public
report p-values. Forecast, residual normality and residual independence
regressions also passed (58/18/20 Java-free and 74/22/24 live).

## M6 automatic and stock X-13 dashboard seasonality (2026-11-24)

Persephone uses the published rkalos `0.1.0.9024` at `71c882b` to display
the fitted combined SI verdict for decoded RSA3 and stock RSA0, RSA1 and
RSA2c in the diagnostic table, quality report and dashboard. All nine
stock fits and six public RSA3 model/horizon combinations reproduce the
live JDemetra+ verdict.

The installed stock suite passed **351/351** Java-free and **594/594**
with the reference engine. The combined diagnostic suite, including
both zero and twelve forecasts for three decoded RSA3 inputs, passed
**195/195** Java-free and **241/241** with the reference engine.

## Stock X-13 backend contract checks (2026-11-24)

The method-filtered capability now lists stock estimated templates for X-13
and omits that field for TRAMO-SEATS. The complete source check exposed two
older tests that expected RSA0 construction to fail. They now verify native
RSA0 construction, RSA4 refusal and Java's lazy initialization. The installed
backend and reinitialization tests passed **97/97** and **16/16**.

## M5b stock estimated X-13 in Persephone (2026-11-24)

`perX13(series, template, backend = "native")` supports the original monthly
RSA0, RSA1 and RSA2c templates with rkalos `0.1.0.9023` at `f53ee8f`.
The fitted object exposes the estimated model, likelihood, dated residuals,
observed components and twelve point forecasts. RSA2c exposes its fitted
calendar regressors and their coefficients in the quality report and
regressor table. The stock model retains the fixed airline orders.

Across nine published fits, the isolated Java-free suite passed **315/315**
and the live JDemetra+ suite passed **549/549**. The live checks include
all six observed components, five available forecast series and selected
calendar and outlier report fields. The general parity suite passed
206 Java-free and 403 live checks, reporting passed 46 and 58 respectively,
and all 19 dashboard checks passed.

## Full source verification for the family M5 checkpoint (2026-11-24)

With the published rkalos `0.1.0.9021` dependency at `45cf058`,
Persephone `21f09f3cf41a32d10aab0dbfda251736d49f7d60` passed
**7,488/7,488** tinytest results in its full source check. Examples,
rebuilt vignettes and the PDF manual passed; `R CMD check` reported
`Status: OK`. The pinned rkalos source passed **308,774/308,774**
serial and **308,778/308,778** OpenMP checks. The family M5 report is
committed in the development repository at `77f6b98`.

## Repository ownership

| Repository | Responsibility and implementation information |
| --- | --- |
| [kalos](https://github.com/statistikat/kalos/blob/main/IMPLEMENTATION_STATUS.md) | Independent C++17 engine, OpenBLAS provider, numerical roadmap/contracts, canonical fixtures and JDemetra comparisons |
| [rkalos](https://github.com/statistikat/rkalos/blob/main/IMPLEMENTATION_STATUS.md) | Lean R/Rcpp API, R-configured BLAS/LAPACK provider, pinned core snapshot and native R tests |
| [pykalos](https://github.com/statistikat/pykalos/blob/main/IMPLEMENTATION_STATUS.md) | Python model and inference workflows using a pinned Kalos snapshot |
| Persephone (this repository) | R6 objects, hierarchy, calendars, plots, dashboards, backend envelopes and product integration |

Dependency graph: `persephone3 → rkalos → kalos`, with `pykalos → kalos`.
The four sibling checkouts live under `~/git/seasonaladjustment`.
Each contains its own implementation status.

## M6 native combined SI in tables, dashboards and quality reports (2026-11-24)

Persephone pins rkalos `0.1.0.9022` at
`c52aba9846f84275df9ac2d72f30dafc39a4ff05`. The normalized results for
TRAMO-SEATS and fixed X-13 carry the combined SI diagnostic, and the table,
dashboard and quality report show its public categorical result. A short
series reports missing. The two RSA3 fits with a missing stochastic seasonal
component correctly report `None` from their irregular series.

The 24-product fixture panel passed **171/171** Java-free and **211/211**
with live JDemetra. A separate live regression checked the public combined
SI category on all 29 calendar-adjusted RSAfull products (**1,872/1,872**
assertions across that file). Existing diagnostic and reporting checks passed
in both installations. The automatic X-13 decoder has its own qualification.

## M5 RSAfull backend capability inventory (2026-11-24)

The public backend inventory test now checks all four monthly stock TRAMO
templates, including RSAfull. This resolves the sole failed assertion
in the initial 7,488-result source check at `65ed210`. The corrected
backend file passed **94/94** live and **41/41** Java-free assertions.
The full rkalos `0.1.0.9021` package suites passed **308,774/308,774**
serial and **308,778/308,778** OpenMP.

## M5 ordinary native RSAfull with calendar-adjusted products (2026-11-24)

`perTramo(series, "rsafull", backend = "native")` uses published rkalos
`0.1.0.9021` at `45cf058c46f225005ce73ebe04e1b96b6587d907`. All 29
public stock fits select calendar regressors, orders, transformations and
outliers from the original monthly observations. Working-day and individual
weekday contrasts, leap year and Easter appear in the regression table;
the quality report records the selected count and effects. Observed and
forecast calendars are dated and use the original series scale. Custom
fixed-order and manual-outlier changes retain the ordinary stock restrictions.

The panel matched all 26,160 merged component values and 5,232 calendar
effects bit-for-bit against the frozen public reference. The live reference
additionally checked report labels, coefficients, point forecasts and
original-series forecast uncertainty. RSAfull passed **1,029/1,029**
Java-free and **1,843/1,843** live checks. Including the other three TRAMO
templates and reporting gives **3,383/3,383** Java-free and **5,238/5,238**
live results. The earlier `67db3fa` full source check passed **5,645/5,645**
with examples and rebuilt vignettes; the separate PDF manual has 58 pages.

## Twenty monthly native RSA3 products and missing seasonal uncertainty (2026-11-24)

Persephone pins rkalos `0.1.0.9020` at `c3170b14bc9d2e8570389556f9d4cbf6e176435d`.
Twenty stock RSA3 inputs cover reference retries in addition to seasonal
restarts and fast-mean refits. The native result has 13,980 exact merged
component and forecast observations, 2,105 dated innovations and the
original-series forecast errors from all twenty fitted models.

Two models have a neutral final seasonal factor and no stochastic seasonal
component. Their conditional seasonal forecast uncertainty carries an
explicit unavailable reason. The remaining point and error series retain
their domains, and the SI plot explains the missing seasonal component on
both backends. The installed application passed **1,311/1,311** Java-free
and **1,933/1,933** live-reference checks. A separate full source check of
`e356743` passed **4,823/4,823** tests, examples, rebuilt vignettes and the
PDF manual with `Status: OK`.

## Completed integration changes

- Declared required rkalos Imports and pinned its development source in Remotes.
- Delegated native capability reporting to rkalos and removed the embedded C++,
  Rcpp registration/build files and native numerical wrappers/tests.
- Moved numerical contracts, reference tools and native fixtures to Kalos;
  native R tests and generated fixture snapshots now belong to rkalos.
- Retained the unchanged historical workflow fixtures needed by Persephone.
- Preserved public R6/specification/result/forecast behavior and persisted backend
  selection. `rjd3` remains the default; native seasonal-adjustment fitting still
  raises an explicit unsupported error without a Java fallback.
- Preserved original branch/history and the full pre-split implementation record
  in Kalos's historical documentation. No registry release or default-branch merge.

## Split validation

Kalos passed 37 test programs in each of the serial, OpenMP and sanitizer builds
and passed an installed CMake consumer test. The installed Python wheel passed
three smoke tests. The rkalos archive passed 266,549 OpenMP assertions and
266,545 serial assertions. Persephone passed 35 backend assertions in a library
without Java-related packages.

The Persephone source archive passed all **1,330 application assertions**,
including the reference backend and dashboard tests. The two R CMD check
warnings concern missing generated vignettes in the no-vignettes build.

The preserved pre-split X-11 initial-table timing report records 0.00568 seconds
for native versus 0.02913 for JDemetra+ across 24 short calls, and 0.12625 versus
0.08464 seconds across eight calls with 100,003 rows. See the [Kalos reference
report](https://github.com/statistikat/kalos/tree/main/validation/reference/information/2026-11-14-x11-initial/)
for the workloads and measurement protocol.

## Linux (x86_64) baseline qualification — 2026-11-15 (M0)

First qualification run of this branch on a new Linux machine. Everything below
was executed on this machine on 2026-11-15; nothing is carried over from the
macOS record above.

**Machine and toolchain.** Ubuntu 24.04.4 LTS, x86_64. R 4.5.3 (2026-03-11) at
`/opt/R/4.5.3/bin/R`. g++ 13.3.0. OpenJDK 21.0.11 and OpenJDK 17 are installed.

**Java and rjd3.** `rjd3x13`/`rjd3tramoseats` 3.9.0, `rjd3toolkit` 3.9.1,
`rjd3jars` 0.0.6, `rJava` 1.0-18 and `RProtoBuf` 0.4.28 were already present in
the shared user library. The rjd3 3.9.0 jars are class-file version 65 (Java
21), but this machine's R site profile (`/opt/R/4.5.3/lib/R/etc/ldpaths`) pins
`JAVA_HOME` to Java 17, so rJava starts JVM 17.0.19 and every jar-backed call
fails with `UnsupportedClassVersionError`. Exporting
`JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64` (with its `lib/server` prepended
to `LD_LIBRARY_PATH`) selects JVM 21.0.11, after which spec construction and
fitting work. A supported-Java decision is still open (item 14 / F10).

**Install notes.** The site `Rprofile.site` hard-codes `.libPaths()` and
overrides `R_LIBS_USER`; a user profile (`R_PROFILE_USER=/tmp/opencode/rprofile-d.R`)
that prepends the private library was used instead. `rkalos` 0.1.0 was installed
read-only from a `git archive` snapshot of `rkalos@18630ee` (a sibling agent was
editing the live checkout); it compiled without warnings against R's
`-llapack -lblas` and loads `capabilities()` without attaching rjd3 or rJava.
`persephone3` 0.1.0 (branch `rkalos_backend`, `06a9a31`) was built with
`R CMD build --no-build-vignettes` and `R CMD INSTALL`ed with no warnings or
notes. One hard Import was missing machine-wide: `shinycssloaders` 1.1.0 was
installed from CRAN into the private library. The same build skipped rendered
vignettes, consistent with the two pre-existing R CMD check vignette warnings.

**Runtime verification (installed package, JVM 21.0.11).**
`backend_capabilities("rjd3")` reports status `reference` with all three rjd3
packages available. `perX13(AirPassengers)$run()` completed in 2.24 s (final
`d11final` last six: 483.5, 480.1, 483.3, 496.8, 487.6, 488.9);
`perTramo(AirPassengers)$run()` completed in 0.50 s (final `sa` last six:
484.1, 476.7, 481.5, 495.4, 487.8, 490.6). Library attachment keeps rjd3/rJava
lazy. `backend_capabilities("native")` delegates to rkalos (status
`unimplemented`, `fit = FALSE`); constructing `perX13`/`perTramo` with
`backend = "native"`, calling the internal `backend_fit`/`backend_default_spec`
with `backend = "native"`, and selecting `options(persephone.backend = "native")`
each raise "The native backend does not yet implement … No Java fallback was
used." After all native attempts, zero rjd3 or rJava namespaces were loaded.

**Application test suite.** `tinytest::test_package("persephone3")` under JVM
21: 20 test files, **1,329 assertions, 0 failures, 0 errors, 0 skips**.
No suggested dependency was absent, so nothing was skipped; the
guarded rjd3 reference sections in `test-backend.R`,
`test-backend-integration.R` (32), `test-backend-reinitialization.R` (14) and
the fitted-value fixtures in `test-extraction.R`, `test-fix-outliers.R`,
`test-forecasts.R`, `test-diagnostic-values.R` and `test-hierarchy-values.R`
all ran against real Java fits. Dashboard tests started and stopped local
httpuv servers successfully. This run reports one assertion fewer than the
1,330 recorded in the split-validation macOS run; no skip was recorded and the
difference is unexplained — all executed assertions passed.

**Still macOS-qualified only.** The 1,330-assertion split-validation run and
the R CMD check results above it, the X-11 initial-table timing report, and all
Kalos/rkalos numerical fixture evidence predate this machine and were not
re-run here. M1 on Linux must additionally re-run the numerical comparison
evidence, pin the Java policy into CI, and resolve the 1-assertion discrepancy.

## Linux application groundwork — 2026-11-15 (M1)

Application-track groundwork on this machine (item 14 plus interim-release
preparation). Engine-side M1 work is tracked separately.

**Dependency declaration.** The M0 note about a missing `shinycssloaders`
import referred to the machine-wide installation; the declaration itself was
already correct since `f9cb071`: `Imports:` lists `shinycssloaders`,
`R/imports.R` carries `@importFrom shinycssloaders withSpinner`, NAMESPACE
contains the matching `importFrom`, and the only usage is
`inst/app/modules/mod_table.R`. A full `pkg::` usage scan of `R/` and
`inst/` found no other undeclared dependency (`grid` is base-priority).
`R CMD check --no-manual --no-vignettes --no-build-vignettes` on the
unmodified branch head (`d966039`) gave 2 WARNINGs, both the pre-existing
missing-vignettes pair, and no dependency NOTE. After the M1 edits below the
same check still shows no dependency NOTE/WARNING; the only new finding is
one deliberate NOTE, "File LICENSE is not mentioned in the DESCRIPTION file",
caused by the license change below while `LICENSE`/`LICENSE.md` intentionally
keep the old MIT notice.

**Supported Java policy.** rjd3 3.9.0 jars are class-file version 65, so
reference-backend fits require a JVM 21 or newer. The codebase has no Java
runtime capability probe (`backend_capabilities()` deliberately reports
`runtime_checked = FALSE`, asserted by `test-backend.R`), so no probe
machinery was added; the version check would require initializing Java.
The policy is instead documented (README install section, NEWS) and stated in
the existing rjd3 first-use error raised by `backend_rjd3_function()`, which
still names the missing optional package first.

**CI (configured, not executed).** All Java-using workflows already set up
Temurin Java 21 (check-full, test-coverage since `ba049c3`, pkgdown);
native-foundations remains intentionally Java-free. The check and coverage
workflows fetched rjd3 through the floating `@*release` ref selector; those
six lines now pin the qualified tags (`rjdverse/rjd3toolkit@v3.9.1`,
`rjdverse/rjd3x13@v3.9.0`, `rjdverse/rjd3tramoseats@v3.9.0`, verified to
exist upstream and matching the locally qualified versions). No separate
pinned-deps job was added because that would restructure CI. These are
declared-configuration changes: **no workflow was run from this branch as
part of M1.** Open F10 remnants: minimum-R (4.1) lane, an upstream-drift
lane beside the pinned lane, measured coverage, silent-skip guard.

**1-assertion discrepancy — localized and fixed.** The per-file Linux
distribution (installed package, JVM 21.0.11, locale `en_US.UTF-8`) is the
new local baseline; the pre-fix total was 1,329 with zero failures, errors
or skips:

| Test file | Assertions | Test file | Assertions |
| --- | --- | --- | --- |
| test_fix.R | 4 | test-extraction.R | 177 → **178** |
| test-backend-integration.R | 32 | test-fix-outliers.R | 188 |
| test-backend-reinitialization.R | 14 | test-forecasts.R | 180 |
| test-backend.R | 88 | test-genTd.R | 90 |
| test-batch.R | 10 | test-hierarchical-plot.R | 36 |
| test-dashboard-identities.R | 101 | test-hierarchical.R | 10 |
| test-dashboard-probe.R | 12 | test-hierarchy-values.R | 79 |
| test-dashboard.R | 43 | test-misc.R | 12 |
| test-diagnostic-values.R | 180 | test-plot.R | 11 |
| | | test-single.R | 10 |
| | | test-specification-updates.R | 52 |

The difference localized to `test-extraction.R`, whose
`if (nrow(out) > 3L) expect_true(all(out$autoout[-seq_len(3)]))` gate runs
once per (method × frequency) fit. Measured here, the quarterly TramoSeats
`rsa3` fixture detects only the three manual outliers, so the gate fired 3/4
times on Linux versus apparently 4/4 on the macOS split-validation machine
(the backend's automatic outlier detection decides the count — not a locale
or option issue). Since `all()` over an empty remainder is `TRUE`, the gate
was replaced by the equivalent unconditional assertion, making the count
deterministic: **1,330 assertions, 0 failures, 0 errors, 0 skips** on Linux,
matching the macOS split-validation total.

**License metadata.** Per the user's relicensing decision, `DESCRIPTION` now
reads `License: GPL (>= 3)`; `LICENSE`, `LICENSE.md` and NEWS are
intentionally untouched, which produces the single documented top-level-file
NOTE above.

**Interim release checklist.** First pass of item 15 recorded in
`RELEASE_CHECKLIST.md` with per-gate green/amber/red states.

## Linux M1 regression matrix and release verification — 2026-11-16 (Agent D)

Item 14 groundwork executed as actual runs: the tinytest suite under a documented
Java-policy regression matrix, re-check of the 1,329-vs-1,330 baseline claim, and
the item-15 first-pass verification including a full `R CMD check --as-cran`.
Scripts, logs and the check tree live in `/tmp/opencode/m1d2/`.

**What was tested.** Fresh `R CMD build` + `R CMD INSTALL` of branch head
`ae37687` into a clean scratch library `/tmp/opencode/rlib-d1`; nothing in the
user or site libraries was modified. `rkalos` was built from the read-only
sibling checkout at its then-HEAD `a36a925` (core pin `cd004b08…` confirmed via
`rkalos::core_version()`; Agent B's later `5342b89` postdates this matrix).
Versions: R 4.5.3, rJava 1.0-18, rjd3toolkit 3.9.1, rjd3x13 3.9.0,
rjd3tramoseats 3.9.0, rjd3jars 0.0.6, tinytest 1.4.3, shinycssloaders 1.1.0
(machine-local, see below), JVM 21.0.11.

**Java-policy regression matrix** (installed-package tinytest suite, 20 files;
driver `run_matrix.R` in the scratch directory):

| Config | Driver | Files | Assertions | Pass | Fail | Error | Skip |
| --- | --- | --- | --- | --- | --- | --- | --- |
| A — JVM 21 (`JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64`, rJava + rjd3 on path) | one `test_package()` | 20 | 1,330 | 1,330 | 0 | 0 | 0 |
| B — Java disabled (`JAVA_HOME` unset; rJava/rjd3*/RProtoBuf absent from every search path) | per-file runs | 20 (11 complete, 9 file-abort) | 594 | 594 | 0 | 0 | 0 |
| C — site-pinned JVM 17 probe | single fit | — | — | — | — | — | — |

Config A was run twice; the per-file distribution matches the `ae37687`
baseline exactly (test_fix 4, backend-integration 32, backend-reinitialization
14, backend 88, batch 10, dashboard-identities 101, dashboard-probe 12,
dashboard 43, diagnostic-values 180, **extraction 178**, fix-outliers 188,
forecasts 180, genTd 90, hierarchical-plot 36, hierarchical 10,
hierarchy-values 79, misc 12, plot 11, single 10, specification-updates 52).
The 1,329-vs-1,330 discrepancy was re-checked and is **fully explained**: the
M0 run recorded test-extraction.R = 177, both runs here give 178 — exactly the
single backend-count-gated assertion that `ae37687` localized and made
unconditional. No test was relaxed.

Config B ran all 20 files individually (per-file `run_test_dir` + tryCatch,
because one `test_package()` run stops at the first file-level error). The 11
files whose Java-free sections exist passed every collected assertion
(backend-reinitialization 0, backend 35, dashboard-identities 101,
dashboard-probe 12, diagnostic-values 163, extraction 0, fix-outliers 0,
forecasts 100, genTd 90, hierarchical-plot 36, hierarchy-values 57 — the
`requireNamespace` gates print a message and contribute no assertions, hence
0 skips). The 9 files with an unguarded top-level `$run()`
(`test_fix.R`, `test-backend-integration.R`, `test-batch.R`,
`test-dashboard.R`, `test-hierarchical.R`, `test-misc.R`, `test-plot.R`,
`test-single.R`, `test-specification-updates.R`) abort at the first fit with
the package's explicit error: "The rjd3 backend requires the optional package
'rjd3toolkit' and its compatible Java runtime; the rjd3 3.9.0 jars require a
JVM 21 or newer. Install them before using backend = \"rjd3\"." No silent
fallback anywhere; no namespace matching `^rJava$|^rjd3` was ever loaded
before or after. **Item-14 finding:** the rjd3-absent lane does not degrade
gracefully suite-wide — gating today is per-section, not per-file — so a
future Java-free CI lane needs file-level gates or a documented
expected-abort list. Nothing was changed to make the matrix look better.

Config C (policy evidence): with `JAVA_HOME=/usr/lib/jvm/java-17-openjdk-amd64`
(the value `ldpaths` pins), `requireNamespace("rjd3x13")` and the pure-R spec
builders still succeed, and the first jar-class call then fails with
`java.lang.UnsupportedClassVersionError: jdplus/x13/base/api/x13/X13Spec has
been compiled by a more recent version of the Java Runtime (class file version
65.0), this version of the Java Runtime only recognizes class file versions up
to 61.0`. JVM ≥ 21 is a hard requirement and the failure is first-fit-deferred
— exactly the misleading behavior the documented policy warns about.

**Native-unsupported honesty paths.** `tools/verify-nojava.R --native` was run
against a fully isolated library (475-package symlink farm without rJava,
rjd3toolkit/x13/tramoseats/jars, RProtoBuf and other rJava importers; no
`JAVA_HOME`) → PASS. The M0 script `verify_native_unsupported.R` passes under
both A and B: `backend_capabilities("native")` reports
`status="unimplemented"`, `fit=FALSE`; all four native routes plus the
option route raise the explicit "No Java fallback was used" error; afterwards
the count of loaded rJava/rjd3 namespaces is 0.

**Java environment findings.** Host `java -version` reports 21.0.11, but the
R-HOME `etc/ldpaths` pins `JAVA_HOME=/usr/lib/jvm/java-17-openjdk-amd64`, and
`R CMD javareconf -e` without `JAVA_HOME` resolves to Java 17.0.19 (JNI probe
links with either JDK); with `JAVA_HOME=…java-21…` it resolves to 21.0.11.
Inside config A, `rJava` reports `java.version 21.0.11`. Reference fits
reproduce the M0 values: X-13 `d11final` last 6 = 483.5, 480.1, 483.3, 496.8,
487.6, 488.9; TRAMO/SEATS `sa` last 6 = 484.1, 476.7, 481.5, 495.4, 487.8,
490.6. M0 host notes verified with one correction: R is at
`/opt/R/4.5.3/bin/R` (`/usr/local/bin/R` is a symlink via `/opt/R/R-default`),
and the site `Rprofile.site` `.libPaths()` override **drops** `R_LIBS`
entries in non-`--vanilla` R, so scratch-library builds need `R_LIBS=` (for
`--vanilla` subprocesses such as vignette rendering) **and**
`R_PROFILE_USER=` (for non-vanilla subprocesses) together.

**shinycssloaders declaration re-check.** Confirmed already declared; no
DESCRIPTION/NAMESPACE change made (none needed). `git log -S shinycssloaders
-- DESCRIPTION` shows it entered `Imports:` in `7fda51c` (2026-07-15) — an
ancestor of `f9cb071` cited last week — with the redundant `Suggests` entry
removed in `0992a4b`; `R/imports.R` has `@importFrom shinycssloaders
withSpinner` and NAMESPACE carries the matching import. The M0 note referred
to the machine installation: 1.1.0 exists only in scratch libraries here; it
was copied into `/tmp/opencode/rlib-d1` for these runs, nothing new was
installed on the machine.

**R CMD build + R CMD check --as-cran (JVM 21, suggests all present,
`_R_CHECK_FORCE_SUGGESTS_` left enabled).** `R CMD build` with vignettes:
**OK — all five vignettes render** (the earlier 2-WARNING missing-vignette
state was an artifact of `--no-build-vignettes` builds).
`R CMD check --as-cran --output=check-as_cran persephone3_0.1.0.tar.gz`:
**Status: 1 WARNING, 3 NOTEs** (exit 0; run completed 2026-11-16):

- WARNING, CRAN incoming feasibility: "New submission" + unknown DESCRIPTION
  field 'Remotes' — inherent to this internal package using GitHub Remotes;
  not applicable off-CRAN.
- NOTE, top-level files: `LICENSE` not mentioned in DESCRIPTION (the
  documented GPL-relicensing artifact: DESCRIPTION says GPL (>= 3) while
  `LICENSE`/`LICENSE.md` still carry the MIT notice pending the license
  decision) + non-standard `RELEASE_CHECKLIST.md`.
- NOTE, examples: `createDashboard` CPU time 4.86 s > 5 s (user+system).
- NOTE, HTML manual validation skipped: `tidy` not installed.

Tests, vignettes (build + rebuild), PDF manual, Rd documentation and the
dependency check are all OK; "checking package dependencies ... INFO" only
flags the 23-package Imports breadth; **no missing-dependency finding**, so
the shinycssloaders declaration is confirmed by the check itself.

**Interim release checklist verification (item 15, first pass).** Updated
`RELEASE_CHECKLIST.md` in place. Met now: source build + install; application
suite under JVM 21 (1,330/0/0/0, twice); Java-free loading + native honesty
(repo gate + isolated farm + config B); full `R CMD check --as-cran` with
vignettes and PDF manual locally (1 not-applicable WARNING, 3 documented
NOTEs); Java policy documented with local A/B/C evidence; workflows pinned
(check-full/test-coverage/pkgdown set up Temurin 21; pinned rjd3 tags; still
configured-only, never run from this branch). Unmet (unchanged): open P1
findings F1–F8 and F9; macOS/Windows lanes; CI executions; browser checks;
domain review; version bump decision; LICENSE-file text vs GPL decision.

**Not run.** Any GitHub workflow; minimum-R(4.1) and upstream-drift lanes;
coverage measurement; macOS/Windows; interactive browser checks; numerical
fixture/timing re-runs (M1 numerical track); HTML-manual validation (no
`tidy`); PDF manual was built but not spell-checked.

**Reproduction (all from `/tmp/opencode/m1d2`).**

```sh
mkdir -p /tmp/opencode/rlib-d1 /tmp/opencode/rlib-empty /tmp/opencode/m1d2
printf '.libPaths(c("/tmp/opencode/rlib-d1", .libPaths()))\n' > rprofile-d1.R
cp -r /tmp/opencode/rlib-d/shinycssloaders /tmp/opencode/rlib-d1/   # 1.1.0, machine gap
env -u LD_LIBRARY_PATH R CMD build --no-build-vignettes /data/home/kowa/seasonaladjustment/rkalos
env -u LD_LIBRARY_PATH R CMD INSTALL --library=/tmp/opencode/rlib-d1 rkalos_0.1.0.tar.gz
env -u LD_LIBRARY_PATH R CMD build --no-build-vignettes /data/home/kowa/seasonaladjustment/persephone3
env -u LD_LIBRARY_PATH R_PROFILE_USER=$PWD/rprofile-d1.R R CMD INSTALL \
  --library=/tmp/opencode/rlib-d1 persephone3_0.1.0.tar.gz

# Config A — JVM 21 (full suite as in M0)
env -u LD_LIBRARY_PATH JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 \
  R_LIBS=/tmp/opencode/rlib-d1:/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5:/opt/R/site-library/4.5 \
  R_LIBS_USER=/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5 R_LIBS_SITE=$PWD/../rlib-empty \
  Rscript --vanilla run_matrix.R "A-jvm21" full

# Config B — Java disabled (rlib-nojava-d: symlink farm of user+site libraries
# minus rJava and everything importing it, incl. rjd3* and RProtoBuf)
env -u LD_LIBRARY_PATH -u JAVA_HOME \
  R_LIBS=/tmp/opencode/rlib-d1:/tmp/opencode/rlib-nojava-d \
  R_LIBS_USER=$PWD/../rlib-empty R_LIBS_SITE=$PWD/../rlib-empty \
  Rscript --vanilla run_matrix.R "B-java-disabled" per-file

# Honesty gates (B-style isolation; also ran under A)
env -u LD_LIBRARY_PATH -u JAVA_HOME Rscript --vanilla verify_native_unsupported.R
env -u LD_LIBRARY_PATH -u JAVA_HOME Rscript --vanilla \
  /data/home/kowa/seasonaladjustment/persephone3/tools/verify-nojava.R \
  --library=/tmp/opencode/rlib-iso-d --native
# Config C — JAVA_HOME=/usr/lib/jvm/java-17-openjdk-amd64, probe_c_jvm17.R

# Full build + as-cran check (needs R_LIBS for --vanilla vignette renderers and
# R_PROFILE_USER for non-vanilla subprocesses because of the site .libPaths())
env -u LD_LIBRARY_PATH JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 \
  R_LIBS=/tmp/opencode/rlib-d1:/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5:/opt/R/site-library/4.5 \
  R_LIBS_SITE=/tmp/opencode/rlib-empty R_PROFILE_USER=$PWD/rprofile-d1.R \
  R CMD build /data/home/kowa/seasonaladjustment/persephone3
mkdir -p check-as_cran
env -u LD_LIBRARY_PATH JAVA_HOME=/usr/lib/jvm/java-21-openjdk-amd64 \
  R_LIBS=/tmp/opencode/rlib-d1:/data/home/kowa/R/x86_64-pc-linux-gnu-library/4.5:/opt/R/site-library/4.5 \
  R_LIBS_SITE=/tmp/opencode/rlib-empty R_PROFILE_USER=$PWD/rprofile-d1.R \
  R CMD check --as-cran --output=check-as_cran persephone3_0.1.0.tar.gz
```

## Linux P1 re-verification F1–F9 — 2026-11-16 (M2)

All original minimal reproductions from the reassessment baseline (`dd38e10`)
were executed against the installed package at HEAD `1ceb6f0` on this Linux
host (R 4.5.3, JVM 21.0.11, rjd3 stack as in the M1 matrix, locale
`en_US.UTF-8`). Reproduction scripts and outputs: `/tmp/opencode/m2d/`
(`repro.R`, `repro2.R`, `repro3.R`, `repro4.R`). The interim-release
ambiguity ("findings table red but items 6–13 delivered") is resolved: the
table records the historical baseline; empirically every finding now behaves
per its delivered contract.

| Finding | Verdict on Linux at `1ceb6f0` | Evidence |
| --- | --- | --- |
| F1 fixOutlier after fit | **fixed** | `perX13(AirPassengers)` run → `$fixOutlier()` → rerun, and TRAMO/SEATS likewise, complete without the `argument is of length zero` error; repeated fixing adds no duplicate specifications. |
| F2 public forecast API | **fixed** | `$forecasts` returns a `persephone_forecasts` contract for both methods; hierarchy `$forecastsDirect`/`$forecastsIndirect` evaluate without the array error. |
| F3 outlier classification/counts | **fixed** | Manual AO at 1953-07-01 reports `autoout = FALSE`, correct type/date, no coercion warnings; zero-outlier diagnostics counts are `0/0/0`, not `NA`. |
| F4 hierarchy decisions | **fixed** | With `root$run()` then flags (`inner$indirect <- FALSE`, ancestors indirect): `root$adjusted` equals the selected-child sum exactly (maxdiff 0) while the selected-vs-fully-indirect gap on the AirPassengers-based fixture is **36.8904** — the same magnitude as the recorded 36.89045 defect — so the child decision is genuinely honored. Flipping the inner choice switches `adjusted` accordingly; `adjustedIndirect` equals the fully-indirect leaf sum. |
| F5 short weight alignment | **fixed** | Original fixture: first weighted aggregate is 51 (defect value 8.692308); a late-start weight series now fails with "Weights for 'a' are missing the beginning of the component history." |
| F6 calendar regressors | **fixed** | `genTd(2020, 2021, hd = list("easter+1"), weight = 0)` gives zero effect (maxdiff 0 vs the old 1.593642); `freq = 1` now fails with "freq must be 4 or 12."; output shape 7/6/7 matches the rewritten documentation. |
| F7 diagnostics/dashboard agreement | **fixed** | With controlled `p = 0.01`: table and single dashboard both show TD-regression **Good** and residual-TD **Bad** (reversed rule gone); categorical seasonality **Present** survives in the table. The suite additionally walks real dashboard cards for both engines and both boundary sets. |
| F8 template replacement | **fixed** | `updateParams(template = "rsa0")` on an `rsa3` object changes the spec and matches a fresh `rsa0`; hierarchy `updateParams(template = )` no longer throws `'what' must be a function or character string`. |
| F9 dashboard identities | **fixed** | `dashboard_registry` on a tree with a child literally named `Aggregate`, duplicate labels, and a hostile label (quotes, markup, `&`, `/`) assigns unique `node_*` ids, routes `node_1` to the child (not the root), and is deterministic. 101 assertions in `test-dashboard-identities.R` cover escaping and selection. |
| F10 CI matrix | **configured only** | Java 21 + pinned rjd3 tags are declared; still no workflow execution from this branch (push is not authorized). |

Method notes: the F4 probe must use the supported sequence — run the root
first, then set `indirect` flags; constructing with flags pre-set and never
running the child hierarchy separately leaves the child's aggregate outputs
NULL (expected, reconstruction is the supported mutation contract). One new
observation, **outside this package**: a deliberately degenerate 48-month
synthetic series (linear trend plus a strict 3-period pattern) makes
`rjd3toolkit`'s protobuf-to-R conversion fail with
`missing value where TRUE/FALSE needed` at `if (pval < 0)` inside
`.jd2r_test -> statisticaltest` (NA test statistic), surfacing during
`perX13()$run()`. This is a backend-side robustness gap for difficult models
(item 14 "difficult-model compatibility" lane), not a regression of F1–F8;
reproducer: `/tmp/opencode/m2d/f4debug2.R`.

**Suite state unchanged:** 20 files, **1,330 assertions, 0 failures/errors/
skips** at `1ceb6f0` (same per-file distribution as the M1 baseline). No
package code was changed by this re-verification; no new tests were needed
because every existing and probe check already passes.

## Linux item-14 parity harness — 2026-11-16 (M3)

Backend-parity test harness delivered as `inst/tinytest/test-parity.R`
(97 assertions, 3.6 s). No native fits exist, and the harness says so
explicitly instead of faking a comparison.

**Harness structure.** File-level capability gate (skips whole file without
the rjd3 stack, unlike the nine legacy files that abort). One cached rjd3
reference fit per specification, reused by every check. `parity_summary()`
reduces a fit to metric-level canonical data (component names, time domain,
lengths, NA masks, forecast count, last-6/mean/sd/sum of `y`/`t`/`sa`) —
deliberately no whole-object snapshots. `parity_compare(reference, candidate)`
encodes the parity contract (exact structural fields, absolute tolerances on
numeric metrics, violations returned as a character vector). `parity_native_fit()`
is the single documented TODO hook: it must return `NULL` while
`rkalos::capabilities()$fit` is `FALSE` (verified against the installed
rkalos 0.1.0, which exports primitives but no fitting entry point), and the
harness asserts that `NULL` plus the honest native error path on every spec
instead of silently skipping the lane.

**Spec matrix.** {x13, tramoseats} × {rsa0, rsa3} × {monthly AirPassengers,
quarterly aggregate} = 8 fits, plus one hierarchical case (two components,
`adjustedDirect` vs `adjustedIndirect` distinctness re-asserted as a routing
guard). Per spec: five structural invariants, one self-parity check (summary
extraction determinism), two native-capability assertions (fit FALSE, status
`unimplemented`), the explicit no-Java-fallback construction error, and the
NULL native hook.

**Tolerance evidence (cross-session stability study).** Driver
`/tmp/opencode/m3d/stability.R`: all nine reference fits summarized in two
separate R sessions (same qualified stack: rjd3 3.9.0/3.9.1, jars 0.0.6,
JVM 21.0.11, R 4.5.3). **98 of 98 numeric metrics bit-identical** (max
absolute and relative difference 0; `identical()` true for every vector).
Consequently the pinned tolerances are pure safety margins for JVM
minor-version/platform drift, ~1e7× below the 0.1 reporting precision:
1e-8 absolute for all numeric metrics; names/lengths/counts/NA masks exact;
the time domain is compared as exact integers (year, period, frequency,
length) because the backend-stored decimal `tsp` end is not canonical in
floating point (this exact float representation issue surfaced while
authoring the harness). Any stack upgrade that moves a digit inside 1e-8
requires a recorded re-baseline; widening tolerances silently is prohibited
by the file header.

**Known-issue encoding (difficult-model lane).** The M2 finding — rjd3toolkit
`if (pval < 0)` crashing on an NA test statistic for the degenerate 48-month
series — is regression-protected in the same file with a three-way contract
(justified in the header): success ⇒ assert a sane fit and the pin retires
itself; pinned message ⇒ green (documented current state); a *different*
error on an English/C `LC_MESSAGES` ⇒ red on purpose because the failure
contract changed. A non-English message locale skips, since the pinned
signature is an R interpreter string and would otherwise false-fail.

**Suite state:** 21 files, **1,427 assertions (1,330 baseline + 97 new),
0 failures/errors/skips**.

## Linux M3 finale — restricted native X-13 fit in `run()` — 2026-11-16 (Agent D)

The restricted fixed-coefficient X-13 fit (rkalos 10afd3e, core 2b93ab0,
schema_version 2) is wired into the Persephone product path:
`perX13(ts, template = "restricted", speclist = ..., backend = "native")$run()`
performs a real Java-free seasonal adjustment. The headline measurement —
the first native-vs-rjd3 numeric agreement in the family — is **bit-exact:
all final-series max diffs 0.000e+00** against the pinned rjd3 reference,
inside the pinned 1e-8 policy by construction.

**Gating contract (verbatim).** Gate on
`identical(rkalos::capabilities()$native_x13_fit_restricted, TRUE)` plus the
`capabilities()$restricted_fit` scope block. `capabilities()$fit` (unrestricted
fitting) is *never* consulted and stays FALSE. The refusal text and the honest
capability reporting of earlier milestones are preserved verbatim for all
out-of-domain requests, so `tools/verify-nojava.R` and the pinned wording in
`test-backend.R` keep matching.

**Scope mapping (Persephone specification → `native_x13_fit()` request).**

- Template: the native backend constructs exactly one specification, sentinel
  `template = "restricted"` (class `persephone_native_spec`, deliberately not
  a JD3 spec and not classed `persephone_spec`). All automatic templates
  (rsa0–rsa5c) are refused naming `fixed_coefficients_only`; `perTramo` with
  native additionally names the entry points, since the qualified fit is
  x13-only.
- Seasonal filter: `seasonal` must state one pinned fixed filter per calendar
  period (stable/s3x1/s3x3/s3x5/s3x9/s3x15); `x11default`/`msr` and missing
  requests are refused naming `fixed_seasonal_requests_only`.
- Trend: `trend_length` must be a stated odd integer ≥ 5; the automatic 0 is
  refused naming `fixed_trend_length_only`.
- Sigma policy: `sigma_policy = "legacy" | "accurate"` is a REQUIRED new spec
  field with no default (mirrors the core contract; NULL refused naming
  `sigma_policy_required`). `lower_sigma`/`upper_sigma` default 1.5/2.5.
- Regression variables: fixed coefficients only — every variable must carry
  `class`/`effect` from the pinned vocabulary plus one finite coefficient per
  numeric column of series length; anything estimated is refused naming
  `fixed_coefficients_only`.
- Horizons: none exist in the native specification (zero_horizon_only);
  requests carrying forecast fields are refused as not part of the restricted
  specification. `forecasts`/`forecastsDirect` return NULL and the
  availability table marks all forecast fields `not_provided`.
- Frequency: monthly only (`monthly_only`, frequency 12); other frequencies
  are refused at construction. Mode: additive (default), multiplicative,
  log_additive, pseudo_additive, per `restricted_fit$modes`; log flag must be
  TRUE/FALSE. Contexts and rjd3 user-defined output descriptors are rjd3-only
  and refused naming the field.
- Refusal wording (example, verbatim shape): `The native backend does not yet
  implement seasonal-adjustment fitting for 'x13': <core detail>. Violated
  scope field(s): sigma_policy_required. No Java fallback was used. Select
  backend = "rjd3" to use the reference implementation.` Multiple violated
  fields are named together; the rjd3 path and objects are unchanged.
- Access seam: `native_x13_fit` exists in the rkalos namespace but is not
  yet exported; the backend reaches it with an explicit
  `get0(..., asNamespace("rkalos"))` (documented in the code).

**Native result envelope (`persephone_native_restricted_fit`).** Honest class
in the versioned `$result` — NOT an rjd3-shaped `$output` and not classed
`persephone_result`: versioned fields (schema_version, method, backend,
specification, status, domain, components, availability, provenance) plus
`components$t/sa/i` as ts objects (D12final/D11final/D13final), the raw
rkalos result (`$raw`, `$results`, `$preadjustment`, `$selection`), and
provenance echoes of the fit (mode_requested/mode_effective, sigma policy,
trend length, mode forcing, scope string, core commit) plus a deterministic
request fingerprint (two rolling prime-modulus hashes, `xxxxxxxx-xxxxxxxx`,
attached as `persephone_request_fingerprint`). `$is_stale` follows the
existing signature machinery (spec updates flip it; reverting unflips).
`$adjusted`/`adjustedDirect` expose the final SA ts on the native path.
A print method summarizes status/mode/policy/fingerprint/last-3-SA.

**Parity harness flipped (headline).** `test-parity.R` was restructured so
the native lane (gate contract, refusal matrix, product-path restricted fit
with pinned session-stability metrics, fingerprint determinism) runs
**without Java or rjd3** — only the rjd3 reference sections are gated.
`parity_native_fit()` returned to its intended role: it returns the native
candidate summary for the pinned fixed specification (s3x15 everywhere,
Henderson 13, additive, legacy sigma, 1.5/2.5, zero horizons, no variables)
and NULL for everything outside the restricted domain (asserted for all
eight automatic-template matrix specs). The dual-lane case builds the rjd3
reference from raw `x13_fast` (rsa0 + transform none + tradingdays None +
`set_x11(S3X15, henderson = 13, Additive, fcasts = 0, bcasts = 0)` —
the product-level rjd3 lane itself cannot carry zero-horizon outputs because
the pre-existing forecast contract rejects rjd3's residual `cal_f`/`y_ef`
series against zero point forecasts; untouched here, pre-existing limitation)
and compares via `parity_compare` at the pinned 1e-8: **violations: none;
full-series max diffs for sa, t and i all exactly 0.000e+00**; lengths, NA
masks and the integer time domain exact. A violation prints per-component
max diffs before failing (STOP-with-diagnostics; widening is prohibited).

**Java-free proof.** `test-parity.R` runs green in a JVM-free Rscript against
a symlink-farm library without rJava/rjd3*/RProtoBuf and JAVA_HOME unset:
53/53 native-lane assertions pass and the file asserts that no Java namespace
was loaded. `tools/verify-nojava.R` now additionally runs the restricted fit
through the product path and asserts the out-of-domain refusal (both PASS).

**Suite state:** 21 files, **1,459 assertions (1,330 baseline + 129 in the
flipped parity harness), 0 failures/errors/skips** on the qualified JVM 21
stack; parity file 97 → 129 assertions (net +32).

**Follow-ups recorded (not defects):** (1) the rjd3 lane cannot `$run()`
zero-horizon outputs (forecast-contract rejection of `cal_f`/`y_ef`) —
asymmetric with the native lane where zero horizons are the domain;
(2) `native_x13_fit()` is not exported from rkalos (namespace seam in use);
(3) a user-facing `speclist` validation for `seasonal` lengths could move
some refusals from fit time to construction time.

## Maintainer sigma-rule default cascaded into the native spec — 2026-11-17 (Agent D)

Kalos maintainer decision (2026-11-17), cascaded from rkalos 20af662
(restricted_fit block schema_version 2): the X-11 sigma-rule product
default is **legacy** — bit-exact against the pinned
`DefaultExtremeValuesCorrector` / JDemetra behavior — and **"accurate"**
stays selectable. The layering follows the agreed split: the core keeps
the policy explicit (raw `.native_*` entries unchanged, still refusing a
missing policy), rkalos applies the default at its interface, and Persephone
mirrors the split at its spec layer.

**Field migration.** `restricted_fit$sigma_policy_required = TRUE` no longer
exists; the gate and scope checks read `restricted_fit$sigma_policy_default`,
verified in `identical(., "legacy")` form by `backend_native_gate()` (a build
stating a different default is refused naming `sigma_policy_default` — the
Persephone native spec never guesses a sigma default). `sigma_policy = NULL`
on `persephone_native_spec` now means NOT STATED and receives the qualified
default when the request is built; an explicitly stated `"legacy"`/`"accurate"`
always wins; any other stated value is refused naming `sigma_policy_default`
(the former `sigma_policy_required` violation path is gone; the preserved
"does not yet implement … No Java fallback" framing is unchanged for all
remaining violations).

**Provenance design.** The envelope keeps the core echoes verbatim
(`sigma`, `sigma_set`) and adds one compound string,
`provenance$sigma_policy`: `"legacy (default)"` when the policy was omitted,
`"legacy (explicit)"` / `"accurate (explicit)"` when stated. The
default/explicit distinction is Persephone-side knowledge (the interface has
already applied the default before the core sees it), so the compound string —
not the core echo — is the honest record; the print method shows it.

**Request fingerprint.** The fingerprint hashes the EFFECTIVE policy, so an
omitted and an explicit-"legacy" request produce bit-identical results and
identical fingerprints (asserted), while `"accurate"` changes the fingerprint
(scope-visible change).

**Parity (default path end-to-end).** The dual-lane fixed specification now
OMITS the sigma policy. Measured 2026-11-17 on rkalos 20af662 (core pin
unchanged, 2b93ab0): rjd3-vs-native final SA/trend/irregular max diffs all
exactly **0.000e+00** — the default maps to the same pinned rule, so the
M3-finale bit-exactness persisted through the migration; the pinned native
session-stability baseline metrics (last-6/mean/sd/sum) are unchanged.
An explicit `"accurate"` smoke check was added: it runs through the product
path, the policy is echoed (`sigma = "accurate"`, sigma-stage records carry
`policy = "accurate"`, honestly distinct from the legacy run's echoes), the
provenance records `"accurate (explicit)"`, and the finals coincide with
legacy on this series (no pinned values; the rkalos fixtures' documented
legacy/accurate divergence is at the sigma-stage weight/state level, and
none of the pinned fit fixtures diverges in the finals). The former M3
missing-sigma refusal test became this default-applied proof;
`tools/verify-nojava.R` now runs the restricted fit with an omitted policy
(asserting `"legacy (default)"`) and refuses a stated-invalid policy.

**Suite state:** 21 files, **1,476 assertions (1,330 baseline + 146 in the
parity harness), 0 failures/errors/skips** on the qualified JVM 21 stack
(parity file 129 → 146, net +17). JVM-free lane: parity file 70/70 with no
Java namespace loaded; `tools/verify-nojava.R` PASS without Java.

## Linux M4 — automatic native X-13 fit (rsa3 decode table) — 2026-11-21

**Pins.** rkalos Remotes moved `83016bd` → `00c3a88` (bundled Kalos core
`f500162`); the scratch lane `tmp_opencode/rlib-m4` built rkalos from a
`git archive` snapshot with `KALOS_OPENBLAS_ROOT` (static `libopenblas.a`,
`.so` self-bound: zero dynamic BLAS/LAPACK references). Capabilities at the
new pin: schema 2, `native_x13_fit_automatic = TRUE`, automatic sigma default
`"legacy"`. BEFORE any product change the existing suites were reconciled at
the new pin: JVM lane 1,476 assertions / 0 failures; JVM-free parity 70/70 —
exact baseline reproduction, no pin drift.

**Product path.** `perX13(ts, "rsa3", backend = "native")$run()` is the
automatic lane: the specification is the PINNED JDemetra+ rsa3 decode table
(measured from the pinned rjd3 3.9.0 template-spec dump, captured 2026-11-20;
transform AUTO aiccDiff -2; automodel grid with ub1/ub2 as reciprocals of the
JVM values 1.0309278350515465/1.1363636363636365; outliers AO/LS/TC full span
maxiter 30 tcrate 0.7; AMI 1e-7/1e-5/defva 0/predcv 0.14286/ljbox 0.95; mean
tests 1.96/1.0, tsig 1; X-11 msr-pinned, automatic Henderson, zero horizons,
msr_policy "jdplus", neutral mode request). The ONLY adjustable field is the
sigma policy (NULL = default `"legacy"`; `"accurate"` selectable; invalid
values refused at run() naming `sigma_policy_default`); every other
`speclist` field — horizons, transform, arima, x11, sigmas, mode — is refused
at construction naming `automatic_spec_pinned`, because the module state is
decode data, not user data. Result envelope `persephone_native_automatic_fit`
(honest sibling of the restricted one: t/sa/i available, everything else
`not_provided`, forecasts NULL, `sigma_provenance` echo, decision chain
carried verbatim). The request fingerprint hashes the full decode state plus
the effective sigma policy; omitted and explicit-`"legacy"` requests are
fingerprint-identical (restricted-lane precedent), `"accurate"` differs.
Mode semantics: the request value `"additive"` is the neutral JVM-UNKNOWN
request; `mode_effective` (`"multiplicative"` on log=TRUE series) is
`X13Kernel.forceMode`'s log-driven derivation, mirrored verbatim by the core
(`x13_automatic.cpp` forceMode copy).

**Template envelope (measured, contract surprise).** Of the six rsa
templates, exactly ONE fits the qualified automatic envelope: rsa3. rsa0
(transform Level + automodel disabled), rsa1 (automodel disabled) and rsa2c
(automodel disabled + TD2/leap-year REMOVE + Easter ADD) plus rsa4/rsa5c
(TD2/TD7 + Easter ADD — the jar dump shows Easter is ADD on BOTH, not only
TD) refuse at specification construction, naming the measured template facts;
the 21-I deferrals quote the pinned core status
`unsupported:x13 automatic fit defers calendar/easter/TD/user detection (21-I)`
verbatim. This is narrower than the aspirational plan row "rsa0–rsa3 fully
supported": the automatic pipeline IS the automatic-modeling route
(`isAutoModelling()==false` is a dead branch in the contract), so the
automodel-disabled templates were never inside the envelope.

**Fail-closed matrix (asserted, verbatim).** Construction: rsa0/rsa1/rsa2c/
rsa4/rsa5c named refusals; perTramo names `native_x13_fit_automatic`;
rsa3@freq-4 names `monthly_only`; speclist mutations name
`automatic_spec_pinned`. Run: invalid sigma names `sigma_policy_default`;
NA series echoes `unsupported:x13 automatic fit requires a complete finite
series` with fingerprint and no-Java-fallback framing; contexts and
user-defined outputs refuse as rjd3 features.

**Parity evidence (pinned, byte-stable).** Fixtures
`inst/tinytest/fixtures/native/parity-m4/`: `jvm-rsa3-{air,ao,seas}.txt` —
raw `x13_fast(rsa3 + x11.fcasts=0/bcasts=0, userdefined=c("sa","t","i"))` on
AirPassengers and the rkalos oracle 'ao'/'seas' inputs, EACH captured in two
independent JVM processes with byte-identical results (`cmp` clean, series
counted as estimation-touching: double-captured per doctrine), plus the two
fixture input series. The native lane (JVM-free) reproduces all 13 decision
lines BIT-identically on all three series (log, d/bd, p/q/bp/bq, mean,
variable set, neffective, nparams, final Henderson 9/13/13, final seasonal
s3x3/s3x15/s3x9-broadcast). Tier families at the contract bands with the
measured worsts (pinned in test output, never widened): landing coefficients
4.1e-4 vs 1e-2; loglik 2.0e-9 / AICC 2.0e-8 vs 2e-3; sa (d11final) 1.7e-7 vs
1e-6; t (d12final) 8.2e-8 vs 1e-5; irregular (d13 class) 1.97e-4 vs the
contract's own measured d13 class ~2e-4 (G2 landing-basin drift, documented
in the contract's horizon envelope; deterministic across processes — the
seas worst sits inside the contract class without any band adjustment).
AirPassengers is bit-exact (0.0) on every family including d13. The JVM-lane
section re-verifies the LIVE stack against the pinned captures (decisions
byte-identical) before comparing tiers.

**CI (pinned provider).** `native-foundations.yaml` and `check-full.yaml`
build the OpenBLAS provider from the kalos lockfile pin (0.3.34) via
`tools/build-openblas.py` fetched from `statistikat/kalos@f500162a…` (the
bundled core commit) and export `KALOS_OPENBLAS_ROOT` before the rkalos
source build; Windows keeps the Rtools-supplied OpenBLAS that rkalos'
configure detects. `checkout@v5` bumps preserved.

**Suite state.** JVM lane: 21 files, **1,685 assertions, 0 failures**
(parity 146 → 354, backend 88 → 89, all other files byte-equal to the 21H
baseline rows). JVM-free lane: parity file **197/197** with no Java namespace
loaded; `tools/verify-nojava.R --native` PASS including the automatic lane
(final SA pinned bit-exact). NOTE (host, not package): two long whole-suite
JVM sessions were SIGKILLed mid-run by the shared host; the suite was
re-run per-file (own Rscript per file) and completed green — recorded for
honesty, not a Persephone defect. The suite runner's tally now uses the CI
`all(as.logical(res))` semantics after an earlier broken aggregation silently
reported zeros (caught by the parity file's own violation report, fixed,
both lanes re-run clean).

## Linux M4-gap — automodel-OFF templates vs the restricted route (rsa0/rsa1/rsa2c) — 2026-11-21

**Pin advance (honest order).** rkalos moved `00c3a88` → `b90d367` (the
qualified restricted route is at `10afd3e` and untouched since; the b90d367
delta is the automatic_fit horizon qualification). rlib-m4 rebuilt from a
`git archive` snapshot (core.lock.json unchanged: core `f500162a…`),
`KALOS_OPENBLAS_ROOT` provider, `.so` with zero dynamic BLAS/LAPACK
references. BEFORE fixtures/product work the first no-Java parity run at the
new pin exposed exactly ONE pre-existing assertion block pinned to the old
automatic_fit schema (schema 2L / `x11$zero_horizon_only`): re-baselined to
schema 3L / `horizon_envelope` with a recorded reason (the rkalos b90d367
surface change itself); the restricted `zero_horizon_only = TRUE` assertion
was KEPT. No other pre-existing assertion moved.

**Decode (LIVE, double-JVM byte-identical, doctrine-grade).** The six
templates were re-captured from the pinned jars through
`X13Spec.fromString -> X13.toBuffer -> Spec.parseFrom().toString()` (proto
TextFormat — `toProtoString` does not exist on X13Spec) plus the fully
expanded rjd3 `x13_spec` walk (probe sha256 `d3525549f06d…`), and the
PRODUCT-lane demand runs `x13_fast(series, x13_spec(template))` with template
defaults intact on the three parity series (probe sha256 `77ea273a6a32…`).
Two independent JVM processes per capture; 12/12 decode files and 9/9 demand
files byte-identical (`cmp` clean); fixtures
`inst/tinytest/fixtures/native/refusals-m4gap/` (21 files). rsa3 continuity
anchor: this session's proto dump matches the pinned M4 rsa3 decode table.
Measured facts: rsa0 transform LEVEL (the rsa1-vs-rsa0 proto contrast is the
proof: `transformation: FN_AUTO` vs silent default), automodel FALSE, outlier
types EMPTY (rsa0 detects nothing — measured even on the planted-AO series);
rsa1/rsa2c FN_AUTO + AO/LS/TC detection; rsa2c TD2/TEST_REMOVE + Easter
STANDARD/TEST_ADD; all three: theta/btheta PARAMETER_UNDEFINED (ESTIMATED —
landing bits measured), SEASONAL_FILTER_MSR, automatic Henderson 0, nfcasts
-1 = 12 forecast months (measured `nforecast=12` in all nine demand runs).
Surprise recorded: TEST_REMOVE drops the TD2 columns but the LEAP-YEAR
variable stays and is ESTIMATED (with ESTIMATED easter).

**Verdict: 0 of 3 native-qualified — evidence-backed refusals on BOTH routes.**
The restricted fixed-coefficient envelope refuses each template's own request
verbatim: seasonal msr → `unsupported:x13 fit fixed seasonal requests only`;
Henderson 0 → `unsupported:x13 fit fixed Henderson trend length`; forecast
12 (or -1) → `unsupported:x13 fit requires zero horizons`; estimated
coefficients have NO carrier (non-finite carrier throws `x13 preadjust
coefficients are finite`) — all four measured against the live installed core
(f500162), asserted in the JVM-free lane, quoted verbatim in the refusals.
The rsa3 horizon-forcing precedent does NOT rescue them: their decisions
(log, outlier picks, filters — measured flipping across the three series)
depend on estimation the restricted route never performs. No fixed-spec
mapping is pinnable without overfitting series-dependent run outputs
(final Henderson 9 vs 13, S3X3/S3X5/S3X9) — pinning those would be mapping
fudge, so none was attempted; no silent adaptation, no new rkalos call sites.
The "rsa0–rsa3 fully supported" clause is now CLOSED by evidence: rsa3 native
(M4); rsa0/rsa1/rsa2c natively impossible on both qualified routes, refused
by name with the measured facts; rsa4/rsa5c refusals untouched (21-I verbatim).

**Product change.** `backend_native.R`: the three refusals now frame BOTH
envelopes ("outside the qualified native envelopes (automatic and
restricted)"), name the restricted scope fields
(`fixed_coefficients_only`, `fixed_seasonal_requests_only`,
`fixed_trend_length_only`, `zero_horizon_only`) and quote the pinned core
statuses; header carries the probe hashes. `tools/verify-nojava.R` gained the
rsa0 restricted-fact assertions plus one LIVE-core msr-status check. No
export surface change (NAMESPACE/man untouched).

**Parity.** No native lane exists for the refused names, so there is nothing
to compare against rjd3 finals; the JVM lane carries the substitute contract:
the live stack must reproduce the pinned decode captures (proto + spec walk,
all six templates) and the pinned demand captures (three refused templates ×
three series) BYTE-IDENTICALLY — 21 stack-pin assertions; the JVM-free lane
asserts the refusal texts and the live-core aspect matrix (45 assertions).

**Suite state.** JVM lane (per-file, own Rscript each): 21 files, **1,753
assertions, 0 failures** = the M4 baseline 1,685 with the parity file 354 →
422 (+68: 45 M4-gap matrix + 2 schema-3 re-baseline + 21 stack-pins) and every
other file's source unchanged in git; backend.R 89 as recorded at M4, totals
reconcile exactly. JVM-free lane: parity file **244/244** (was 197; +45 +2);
`tools/verify-nojava.R --native` PASS including the new restricted-fact and
LIVE-core msr-status checks. CI untouched (M4's pinned-provider wiring already
covers rkalos). Friction: the user library shadows rlib-m4 unless `R_LIBS`
(first priority) is set — `R_LIBS_SITE` sorts AFTER `R_LIBS_USER`;
README.Rmd lacks the M4-era native paragraph that README.md carries
(pre-existing drift, left untouched).

## Linux M5 — core-pin advance f500162 -> 0e064dd, CI-leg forensics, requalification — 2026-11-23

**Pin advance (mirrors here; rkalos advance owned by the parallel batch).**
rkalos main moves locally `b90d367` -> `49e2b117033d522f9c3ac38e9d7109279ac3fc97`
("Advance core pin to 0e064dd; CI-FDLIBM/CI-FIX-2 pinned transcendental surface
vendored"): core `f500162a3be15…` -> `0e064dd18eb45568fc35e1bed337161598ace36f`
(67 kalos commits: CI-FDLIBM transcendental routing with the
PinnedLevenbergMarquardt landing machine, CI-FIX-2 vendored glibc-hostlineage
kernels, items 23-A..F TRAMO machines including the new `kalos::tramo_fit`,
21-I.1 calendar generation, 24-C WK extraction). **NOT YET PUSHED:** `49e2b11`
is a LOCAL commit on rkalos main; every CI leg that installs rkalos via
DESCRIPTION `Remotes:` (native-foundations `local::.` AND check-full
`install_deps`) stays RED until the user pushes rkalos main, and this branch
must be pushed for native-foundations to run at all. Remotes mirrors the SHA
with a matching in-file warning; the provider checkouts in
`native-foundations.yaml`/`check-full.yaml` bump `ref:` to the bundled core
(`build-openblas.py` + `dependencies/openblas.lock.json` are byte-identical
between `f500162` and `0e064dd`, OpenBLAS stays 0.3.34 -- doctrine sync, zero
functional drift). Historical provenance comments naming f500162
(`R/backend_native.R` header, `test-parity.R`) stay: they record WHERE the
measured facts came from, and the JVM-free lane re-reproduces them at the new
core (below).

**tramo_fit surface exists, unconsumed.** The vendored core now carries
`kalos::tramo_fit` (`src/tramo_fit.cpp`, `include/kalos/tramo_fit.hpp` plus 43
TRAMO/SEATS/calendar units), all OUTSIDE the R package's compiled closure --
uncompiled, unbound, no R entry point, no `backend_native.R` routing. Consumer
routing is a later slice (24-D per the kalos roadmap).

**Snapshot-identity cross-check (why this requalification transfers).** The
qualified build was produced INDEPENDENTLY in SCRATCH (git-archive of
rkalos@b90d367 + rkalos' own `tools/sync-core.py --revision 0e064dd`, Makevars
OBJECTS += `hostlineage.o`, `hostlineage_tables.o`) and diffs byte-identical
against the committed `49e2b11` tree in EVERY file except the two Makevars
templates, where only the placement of the same two OBJECTS lines differs
(OBJECTS has no link-order semantics; the sets are equal). Lock self-verified:
186 core / 112 fixtures / 331 evidence entries.

**Ubuntu-leg root cause (CI forensics; supersedes the stale-pin hypothesis).**
The failing step in native-foundations runs #9 (d8b335c) and #10 (bf996ff) is
`Rscript tools/verify-nojava.R --native` via the GitHub check annotation
`identical(as.numeric(obj$adjusted)[142:144], c(499.376731443704, …) is not
TRUE` -- the bit-exact final-SA triple of the automatic rsa3 fit (lines 91-92
of the script), NOT a status/string assertion. The pinned core f500162 already
answers every status the script quotes verbatim (`git grep` at the pinned
refs: the restricted `unsupported:x13 fit …` strings live in `src/x13_fit.cpp`
at f500162 and 0e064dd), rkalos@00c3a88 carries the same core, the script does
not branch on `automatic_fit$schema_version` (00c3a88's schema-2L surface
passes its reads), and the LOCAL reproduction at rkalos b90d367 (zero-horizon
bits byte-identical to 00c3a88 per the b90d367 message) PASSES
`--native` -- so this is a pre-CI-FIX-2 MACHINE-DEPENDENT Bfgs landing
(the core records exactly this "CI run-#17 signature, machine-independent"
basin flip), and the LM landing + vendored transcendental kernels delivered by
`0e064dd` are the fix. Ubuntu is expected to go GREEN once rkalos 49e2b11 is
pushed AND this branch is pushed; measured here, the bit-exact triple is
reproduced by the advanced core on the qualification host (verify-nojava PASS
below).

**Requalification -- JVM-free lane (exact replay of the recorded counts).**
Before (rkalos b90d367, core f500162, merged tree bf996ff) / after
(49e2b11-equivalent snapshot, core 0e064dd): parity file **244/244 ->
244/244** (0 failures, no Java namespace loaded); `tools/verify-nojava.R
--native` **PASS -> PASS** including the bit-exact automatic final triple
499.37673144370382/484.86271289531953/485.24840286656132 and the LIVE-core
restricted-status checks, provider-bound `rkalos.so` both lanes. Pinned tier
bands UNTOUCHED (no widening anywhere); measured worst rel-diffs before ->
after: air theta 2.42e-05 -> 1.9e-08, btheta 1.12e-04 -> 4.02e-08, ll/aicc
~1e-9 -> ~1e-12, finals stay 0.0; ao theta 4.11e-04 -> 6.84e-04 (band 1e-2),
btheta 3.77e-05 -> 6.58e-05, ud_sa 2.87e-08 -> 4.85e-08 (band 1e-6), ud_t
5.08e-08 -> 8.59e-08 (band 1e-5), ud_i 7.53e-08 -> 1.27e-07 (band 2e-4);
seas lands BIT-EXACT on every family (theta/btheta/phi/ll/aicc/finals 0.0,
ud_i 1.97e-04 -> 1.62e-15). All 13 decision lines stay BIT-identical on all
three series. No band widened; counts identical; the only movements are
inside-pinned-band re-measurements (the M4-recorded determinism note on the
seas d13-class worst is superseded by this: the LM machine reaches it).

**Requalification -- JVM lane (host-qualified: Temurin 21 + CRAN rjd3
3.9.1/3.9.0/3.9.0 + pinned jars, per-file own Rscript).** Before (bf996ff at
core f500162): **22 files, 1,766 assertions, 0 failures** -- the recorded
M4-gap 1,753 EXACTLY reproduced file-by-file (backend.R 89, parity 422, …)
plus the merge's upstream `test-outlier-cv.R` (13, first local run, green).
After (core 0e064dd): **22 files, 1,766 assertions, 0 failures** -- the
per-file tallies are IDENTICAL before/after (clean diff across all 22 files;
parity 422 including its live-JVM stack-pin sections). No host kills this
batch; both lanes sequential per isolation doctrine.

**Merged upstream surface (bf996ff port) -- offline smoke, both cores.**
An offline path EXISTS: the cached rjd3 result fixtures
`inst/tinytest/fixtures/backend/` drive 18 combinations (x13/tramoseats x
monthly/quarterly x automatic/fixed/manual) through `getOutliers()` (incl. the
ported `crit.value` rule: explicit spec value wins, else `calcOutlierCrit`
from the estimation domain), `getRegressors()` (incl. the `ftests` attribute
channel -- none of the 18 fixtures carries joint-F TD data, so the attribute
is absent, matching the merge's `attr <- NULL` semantics), the diagnostics
row (`nSigRecentout`/`nMstatOutside` columns present; the public
`diagnosticsTable()` wrapper needs the R6 `$iterate` and is JVM-lane-covered),
and `summary.persephone` rendering -- **PASS without Java and without rjd3 on
the library path, at both cores**; the jdplus threshold anchors of
`calcOutlierCrit` re-verified. The live-TD `ftests` probe (rsa2c on
AirPassengers, rjd3 lane, Temurin 21): **PASS on the advanced lane** --
`getRegressors()` carries a 1-row `ftests` attribute
(group/value/df1/df2/pvalue), `getOutliers()` reports `crit.value`
3.88983776394041 (the computed n=144 threshold, equal to the
`calcOutlierCrit` anchor), the public `diagnosticsTable()` R6 wrapper renders
both new columns and `summary()` prints its full 35-line report.

**macOS/Windows native-foundations legs -- dated verdict: platform-evidence
work, owned by M6 (posture: informational-until-M6, mirroring the kalos macOS
decision).** Both legs fail INSIDE `setup-r-dependencies` installing
`local::.` -- the rkalos SOURCE BUILD fails (macOS: brew toolchain + provider
build present and succeeds, pak build fails; Windows: no provider step runs at
all, `KALOS_OPENBLAS_ROOT` absent). Identical failures pre- and post-merge
(runs #9/#10), NOT merge-induced and outside this batch's cross-platform scope.
Per PACKAGE_FAMILY_AND_AGENT_PLAN the M6 row owns "Linux/macOS/Windows (incl.
standalone Windows) qualification" / "Windows/Linux CI green". Proposed
NON-GATING change (deliberately NOT committed, maintainer call): add
`continue-on-error: true` to the `integration` job of native-foundations.yaml
with a dated comment pointing at this section until M6 delivers.

**Friction (host, not product).** The site Rprofile hard-sets `.libPaths()` at
startup, so scratch libraries only enter NON-vanilla sessions via profiles;
`R CMD INSTALL`'s lazy-load child needs the scratch dep dir in `R_LIBS_SITE`
(`R_LIBS`/`R_LIBS_USER` are overridden); the shinycssloaders machine gap
persists and was carried into `rlib-m5-base`/`rlib-m5-adv` byte-identically
(cp of the rlib-m4 copy, 1.1.0). Build lanes:
`tmp_opencode/rlib-m5-base` (b90d367 + bf996ff) and `tmp_opencode/rlib-m5-adv`
(49e2b11-tree snapshot + bf996ff), logs `m5-*.log`.

## M5 application work on the published rkalos interface

The application now pins rkalos `e15af7f` (0.1.0.9002). Both restricted and automatic native X-13 fits are available. Native TRAMO-SEATS is waiting for the core assembly, its oracle and an exported R fit. Item 28 governs the fixed-structure templates. The product default remains rjd3.

### Single-series fitted charts (application items 14 and 26)

Implemented and checked on macOS ARM64 on 2026-11-23. The dygraph and Highchart use the observed input and the fitted native trend and seasonally adjusted components. Previously the dygraph showed an original-only preview after a native fit and the Highchart failed. A restricted fit and an automatic fit with a detected outlier passed **26/26** Java-free assertions on serialized values, calendar dates, markers, and the before-fit preview. The rjd3 plot suites passed **11/11** single-series and **36/36** hierarchy assertions on Temurin 21.0.11. The native-foundations workflow runs the new chart checks. [Chart regressions](inst/tinytest/test-native-charts.R)

### Seasonal, irregular and calendar effects charts (application items 14 and 26)

Implemented and checked on macOS ARM64 on 2026-11-23. Both chart engines display the effects and forecasts supplied by the fit. Both native routes expose irregular effects on the observed calendar. The Java-free chart suite passed **36/36**, including exact widget values for both fits. The reference plot suite passed **16/16**, including the case where only the seasonal effect has a forecast. [Effects chart](R/plotSeasIrrCal.R) · [Reference plot tests](inst/tinytest/test-plot.R)

### Single-series dashboard and spectra (application items 14 and 26)

Implemented and checked on macOS ARM64 on 2026-11-23. The single-series dashboard shows the native decomposition effects, adjusted spectrum and original spectrum. The residual panel identifies unavailable diagnostics. Previously the dashboard embedded plot errors for those panels. The interactive and static spectrum functions share the same component selection. The Java-free chart suite passed **68/68**, including both rendered dashboards and exact comparisons with independently computed periodograms for observed, adjusted and irregular series. The reference plot and diagnostic suites passed **16/16** and **180/180**. [Single-series dashboard](R/dashboard_single.R) · [Java-free chart tests](inst/tinytest/test-native-charts.R)

### Reference-backend reinitialization (application item 14)

The package check exposed an outdated expectation that constructing the default native X-13 model fails. The isolated process now checks the successful `rsa3` default and the refusal for `rsa0`, then exercises both rjd3 methods through descriptor-pool detach and recovery. With rjd3toolkit 3.9.1 and Temurin 21.0.11, **15/15** assertions passed. [Reinitialization test](inst/tinytest/test-backend-reinitialization.R)

### Summary method compatibility (application item 14)

The package check flagged the summary method's argument name. The method and its documentation now use the S3 generic's `object` argument. On installed native and rjd3 fits, `summary(object = fit)` printed the report and returned the original fit invisibly. [Summary method](R/summary.R)

### Package verification for this M5 application checkpoint

On macOS ARM64, R 4.5.2 built the source archive and five vignettes. The full `R CMD check` used the published rkalos pin, rjd3toolkit 3.9.1 and Temurin 21.0.11. It passed the examples, S3 methods, vignette rebuild and PDF manual checks. **1,867/1,875** tinytest assertions passed. The sole check error comprises eight previously recorded byte comparisons between direct `rjd3x13::x13_fast()` output and the frozen `rsa0`, `rsa1` and `rsa2c` demand files on this architecture. All eight failures are in `test-parity.R`. Platform parity remains open. The localhost Shiny suite passed **43/43**. The Java-free chart suite passed **68/68** on the isolated package library. [Parity harness](inst/tinytest/test-parity.R) · [Earlier reproduction](adaption_in_the_implemetation_needed.md)

### X-13 reference replay on ARM64 and x86_64

The eight failing demand-file comparisons above came from HotSpot math intrinsics in the pinned Temurin 21.0.11 JVM. On the same Mac with the same 13 jars, the x86_64 JVM reproduced all nine historical captures. The ARM64 JVM and a second x86_64 run with the six intrinsics disabled agreed byte-for-byte on all nine full records. Only the estimated MA coefficients and, in three cases, regression coefficients varied between the profiles. The parity suite chooses the reference from the JVM architecture, checks the complete record and its SHA-256, and retains all twelve byte comparisons for the decoded specifications. The installed ARM64 replay passed **30/30** assertions. [Kalos reference and replay tools](https://github.com/statistikat/kalos/tree/1df61bffd7462f746895aa767465d17fc25c3316/validation/evidence/native/x13-refusal-jvm-profiles) · [Parity suite](inst/tinytest/test-parity.R)

### Platform qualification for the Windows provider

In published native-foundations run 45261254113, Ubuntu and macOS passed. Windows failed during the rkalos source install because the compiler could not find the OpenBLAS C API. Both application workflows now invoke the same provider setup. It builds the checksum-locked LP64 library with UCRT64 on Windows, verifies the static archive and LAPACKE header, and sets the provider root before installing rkalos. GitHub Actions execution on the updated workflow remains a platform gate. [Windows failure](https://github.com/statistikat/persephone3/actions/runs/45261254113/job/137996279512) · [Provider setup](.github/actions/setup-kalos-provider/action.yml)

### Automatic X-13 forecast delivery (application items 10 and 26)

The rsa3 route accepts forecast and backcast months or negative whole years, with zero extensions by default for existing requests. Fit provenance records the requested fingerprint and effective horizons. Public point forecasts use the dated A1a and D11a/D12a/D16a/D18a tables. The irregular forecast and standard errors carry explicit unavailability. The calendar-effect series covers the native forecast window. The rjd3 `cal_f` series has its own domain.

The installed application passed **48/48** assertions without Java and **58/58** with the live rjd3 reference on macOS ARM64. The five AirPassengers point series matched their corresponding reference periods within the existing application tolerance of 1e-8, with a maximum absolute difference of 4.21e-12. All **180/180** existing forecast assertions passed. The local rkalos dependency commit must be published before this revision can install from GitHub. [Forecast tests](inst/tinytest/test-native-forecasts.R) · [R dependency](DESCRIPTION)

The installed-package CI smoke test now fits the default zero-horizon request, updates the same object to six forecast months, and verifies the dated A1a values in the public result. It passed with the Java-related R packages absent and the JVM disabled on macOS ARM64. [Java-free smoke test](tools/verify-nojava.R)

### Native forecast presentation for single series and hierarchies

Both single-series widgets and the aggregate dygraph plot the dated native forecast points. Confidence intervals use the periods for which the backend supplies standard errors. The indirect hierarchy returns level forecasts from its fitted children and records that their cross-covariance is unavailable. The Java-free forecast suite passed **56/56**, including point values read back from the widgets and a two-child aggregate. With rjd3 present the same file passed **66/66**. All **36/36** reference-backed hierarchy chart assertions also passed. [Single-series chart](R/plot_single.R) · [Hierarchy chart](R/plot_hierarchical.R) · [Forecast regressions](inst/tinytest/test-native-forecasts.R)

### Native batch and hierarchy dashboards (items 14 and 26)

The batch constructor and raw-series coercion now accept the restricted native X-13 template. Previously both checked it against the rjd3 template list before it reached the native constructor. On macOS ARM64 the installed package passed **19/19** Java-free assertions covering an existing object beside a raw series, cloned child state, refusal of unsupported templates, aggregate rendering, and the HTTP startup and shutdown of both Shiny dashboards. The reference batch and hierarchy-value suites passed **10/10** and **79/79**. [Dashboard regression](inst/tinytest/test-native-dashboard.R)

### Zero and short X-13 forecast horizons in the reference backend

The reference X-13 product route now handles explicit zero and short forecast horizons. At zero months, `perX13(..., backend = "rjd3")$run()` succeeds and returns `NULL` forecasts. At three months it retains the three matching original-series standard errors for plotting. The twelve-month preprocessing series remains accessible through `$output`. The fixed M3 reference fit now runs through both public backends. Its trend, adjusted and irregular series matched direct `x13_fast` exactly. The installed package passed **195/195** forecast, **16/16** chart and **93/93** backend assertions and all four fixed-fit product comparisons. [Forecast contract](R/forecasts.R) · [Live regression tests](inst/tinytest/test-forecasts.R)

### Native TRAMO-SEATS RSA0 product fit

`perTramo(series, "rsa0", backend = "native")$run()` now estimates and decomposes complete monthly series through rkalos 0.1.0.9004. The product returns dated observed, trend, seasonally adjusted, seasonal and irregular series, with 24 forecast months by default. Both direct and indirect hierarchy results are available. The summary and diagnostics table report the fitted airline model, and the regressors table carries the estimated mean.

Across six frozen public JVM cases, all **3,960** fitted and forecast point values matched bit-for-bit through the R6 product path. It passed **160/160** Java-free assertions and **190/190** with the live reference. All five AirPassengers conditional SEATS forecast standard errors matched the JVM stochastic decomposition at every month. Its conditional series uncertainty differs from the preprocessing model's `y_ef` (maximum absolute difference 1.994175). The dedicated SEATS field exposes the conditional values. The public original-series model uncertainty remains unavailable at this checkpoint. RSA3, full automatic TRAMO and models requiring SEATS approximation remain open. [Product regression](inst/tinytest/test-native-tramoseats.R) · [Pinned binding](https://github.com/statistikat/rkalos/commit/e1f99993d91646be69a58f5bc0cfa7a9093a1bd5)

The preceding JVM-profile application source archive passed a full macOS ARM64 `R CMD check` with status **OK**, including **1,948/1,948** assertions, five vignettes and the PDF manual. This completed the earlier eight-failure reference replay. A separate package check covers the RSA0 changes. [Cross-architecture parity regression](inst/tinytest/test-parity.R)

### Original-series RSA0 forecast uncertainty

With rkalos 0.1.0.9005 the public RSA0 forecast and its chart confidence interval use the TRAMO preprocessing model's standard errors. The conditional SEATS errors remain available for all five decomposition series. The installed package passed **175/175** assertions without Java and **207/207** with rjd3. All six corpus fits exposed the dated original-series uncertainty. The 24-month AirPassengers model errors matched the JVM's explicit `y_ef(24)` reference within the core tolerance, and both chart bounds matched the public model errors exactly. [Forecast qualification](inst/tinytest/test-native-tramoseats.R) · [Pinned binding](https://github.com/statistikat/rkalos/commit/e92f07604d2e95a678e479c784f28a50cc6c8d7a)

### Native EUROSTAT quality reports (item 26)

Native X-13 reports now show the final Henderson length and seasonal filters selected by the D pass, including mixed per-month filters. The qualified RSA3 and TRAMO RSA0 reports show zero trading-day regressors and identify the absent leap-year and moving-holiday terms. Fixed X-13 designs preserve unknown calendar subtypes. Maximum relative adjustment now accepts matching monthly or quarterly calendars when R stores their endpoints one floating-point unit apart.

The reporting suite passed **46/46** assertions without Java and **58/58** with rjd3. For AirPassengers, all six compared quality-report columns agreed between backends for both RSA3 and RSA0. The reference diagnostics suite passed **180/180**. [Report implementation](R/generate_Qr_List.R) · [Product checks](inst/tinytest/test-native-reporting.R)

### Observed X-13 components in the public result

Both native X-13 routes now return the observed A1 series and the seasonal D16 series, including restored deterministic seasonal effects. Calendar-free designs also expose the neutral calendar effect. The restricted route leaves the public calendar field unavailable for manually classified calendar regressors because their allocation in D18 can differ from the reference preprocessing calendar effect. The raw D18 table remains accessible.

The installed package passed **83/83** chart checks with and without Java, including a seasonal regressor and a user-assigned calendar effect. The forecast suite passed **56/56** without Java and **72/72** with the JVM. All three observed fields matched the reference on the nonzero-horizon RSA3 fit within 1e-8 and exactly on the fixed additive fit. [Component normalization](R/backend_native.R) · [Chart regressions](inst/tinytest/test-native-charts.R) · [Fixed-model reference](inst/tinytest/test-parity.R)

### Native seasonal–irregular plots (item 26)

The public SI-ratio plot and single-series dashboard now show the fitted X-13 D8, D9 and D10 tables on their full calendar. The log-additive path restores D8 and D9 to ratio scale and uses the fitted, bias-corrected D10. RSA0 uses the final SEATS seasonal and irregular components on the observed calendar. Both plotting engines share these series and phase means.

The installed package passed **89/89** Java-free SI-ratio assertions and **135/135** with the live JVM, including the D9 missing positions, four fixed decomposition modes, RSA3 with three backcasts and six forecasts, and RSA0. The maximum absolute X-13 difference across the compared X-13 chart series was 2.56e-15 or less. RSA0 matched exactly. The Java-free dashboard and chart suite passed **83/83** and the existing reference plotting suite passed **16/16**. [Plot inputs](R/plotSiRatios.R) · [Chart and reference checks](inst/tinytest/test-native-si-ratios.R)

The earlier RSA0 application archive at rkalos 0.1.0.9004 completed its full macOS ARM64 package check with **Status OK** and **2,177/2,177** assertions, including vignette rebuilds and the PDF manual.

### Preprocessing calendar effects on both native routes

Fixed X-13 now combines the A6 trading-day and A7 moving-holiday effects on the fitted scale. This keeps user regressors assigned to the calendar component in D18 and out of the public preprocessing calendar effect. The six fixed weekday coefficients and an Easter effect matched the live reference to 1e-12 on both additive and multiplicative scales. The additive RSA0 calendar effect is zero on every observed and requested forecast month, including the explicit 24-month reference horizon.

Chart and RSA0 regressions passed **84/84** and **187/187** without Java and **90/90** and **222/222** with the pinned JVM. The preceding observed-components change also passed the full **439/439** parity suite. [X-13 chart regressions](inst/tinytest/test-native-charts.R) · [SEATS calendar regressions](inst/tinytest/test-native-tramoseats.R)

### Native RSA0 preprocessing residuals in the dashboard

The product exposes the TRAMO residual time series and its residual standard error through `$result$diagnostics$residuals`. All six residual plots, the residual spectrum and the single-series dashboard use the same fields. The AirPassengers residuals cover February 1950 through December 1960. All 131 values, the scalar standard error and the five static plot data sets matched the live JVM reference exactly.

The installed application passed **20/20** residual assertions without Java and **28/28** with rjd3. Adjacent RSA0 tests passed **187/187** and **222/222** respectively. The existing reference plot suite passed **16/16**. The pinned R binding separately qualified all 570 dated residuals and six standard errors across the public corpus. [Product regression](inst/tinytest/test-native-residuals.R) · [Pinned residual binding](https://github.com/statistikat/rkalos/commit/9e87b84f737b14cb4830e971098cc17a8350ed04)

### Native RSA0 residual independence in dashboards and reports

The application now requires rkalos `0.1.0.9007` at `472258e`.
Native RSA0 diagnostics read the public Ljung–Box statistic and
upper-tail probability from `$output$residuals$lb`. The dashboard and
diagnostics table apply the existing independence classification. The
Eurostat quality table includes the unrounded `Ljung.Box.p.value`.
For AirPassengers the statistic is 40.99196917295244, the p-value is
0.0082592271291273, and the Independence card displays **0.0083 / Bad**.
A 37-observation fit yields an undefined test and a missing report value.

The new product tests passed **20/20** in the isolated Java-free library
and **24/24** with live JDemetra+ 3.9.0, including a bit-for-bit
statistic and probability comparison. Adjacent residual and diagnostics
tests passed **20/20** and **164/164** without Java, and **28/28** and
**181/181** with Java. At the preceding application checkpoint
`29fb9d3`, source-package checking finished **OK**, including all
**2,452** test results, examples, rebuilt vignettes and the PDF manual.
[Product regression](inst/tinytest/test-native-residual-independence.R) ·
[Pinned R diagnostic](https://github.com/statistikat/rkalos/commit/472258e792e083af0b81b55939ad066ebb1af55b)

## M5 monthly RSA1 with additive AO and LS effects (2026-11-24)

The application now pins rkalos `0.1.0.9012` at `468c3e8`. Two
additional public series select level adjustment and contain one AO and
an LS/AO pair. The native application restored all 1,200 observed and
forecast component values exactly and exposed the detected locations
and coefficients in its diagnostics. The eight-case product suite passed
**375/375** without Java and **575/575** with live JDemetra. Adjacent
RSA0 and SI suites passed **276/276** and **357/357** respectively.

The preceding `104f952` RSA1 application archive completed its full
source check with **Status OK**, **2,959/2,959** assertions, rebuilt
vignettes and PDF manual.
[Product qualification](inst/tinytest/test-native-tramoseats-rsa1.R)

## M5 monthly RSA1 application fits (2026-11-24)

The application pins rkalos `0.1.0.9011` at `7026c3b`. A complete monthly
series can now run through `perTramo(series, "rsa1", backend = "native")`.
TR1 selects the transformation and estimates the airline model, mean and
automatic outliers. The result exposes residuals and merged product
components on their calendars. The fitted mode determines the calendar
effect (zero or one) and forecast scales. Reports retain estimated AO/LS
coefficients and positions. SI plots use the WK components before
restoring outlier effects. The original-series RSA1 forecast standard
error is marked unavailable.

The six public inputs matched **60 component rows and 3,960 values
bit-for-bit**. The product tests passed **280/280** with Java excluded
and **430/430** with the live JDemetra reference. A three-backcast,
six-forecast mixed-outlier rerun preserved calendar alignment. The
adjacent RSA0, SI, fix-model, reporting and backend suites passed
**379/379** and **525/525** respectively.

The `bc0f285` independence and `e18231a` normality archives both
completed source checks with **Status OK**, rebuilt vignettes and PDF
manuals. Their full test suite counts were **2,477/2,477** and
**2,529/2,529**.
[Product reference replay](inst/tinytest/test-native-tramoseats-rsa1.R) ·
[Pinned R dependency](https://github.com/statistikat/rkalos/commit/7026c3b6fa70ea08a5b877933f58f2e6df8784c5)

## M5 — monthly RSA0 fits that need SEATS approximation

The application now pins rkalos 0.1.0.9008 at `b6fb5f9`. A 156-month
airline series that raised an approximation error with 0.1.0.9007 now
runs through `perTramo(..., "rsa0", backend = "native")`. For the observed
series and 24-month forecast, all six component grids and their 1,080 values
match JDemetra exactly. The calendar forecast comparison requests the same
24-month horizon from JDemetra. Automatic RSA3 and Full remain open.

On macOS the new regression passed 5/5 checks in a Java-free installation
and 29/29 with JDemetra. The adjacent RSA0 and independence tests passed
207/207 Java-free and 246/246 with JDemetra.
[Pinned R implementation](https://github.com/statistikat/rkalos/commit/b6fb5f9efd10aa48825988c984503744bb73661e)


### Native RSA0 residual normality in dashboards and reports

The product pins rkalos `0.1.0.9009` at `c8265a1`. For native RSA0
fits the diagnostics table and dashboard use the public Doornik–Hansen
statistic and upper-tail probability. The Eurostat report exposes the
unrounded value in `Doornik.Hansen.p.value`. AirPassengers matched the
live JVM statistic (7.770552141622452) and probability
(0.020542156888630703) exactly. The dashboard displayed **0.0205 /
Uncertain**. A 37-observation fit produced a defined normality test
alongside an undefined Ljung–Box test.

Product normality checks passed **18/18** without Java and **22/22**
with JDemetra. Adjacent diagnostic, independence and reporting checks
passed **231/231** without Java and **264/264** with JDemetra.
[Product regression](inst/tinytest/test-native-residual-normality.R) ·
[Pinned R binding](https://github.com/statistikat/rkalos/commit/c8265a17a35ae77907904844497017c6f51fc350)

### RSA3 observed calendar with nonzero horizons

The fixed X-13 calendar allocation also matched RSA3 specifications through their common R class. On an extended fit that selected A6 and A7 from the extended calendar. The product now applies the fixed allocation only to the restricted template and uses the observed D18 table for RSA3. With three backcasts and six forecasts, all 144 observed calendar effects align with the original series and the six forecast effects keep their future dates. The forecast suite passed **58/58** assertions without Java and **74/74** with the reference. [Forecast domains](inst/tinytest/test-native-forecasts.R)

### Fixing model orders and outliers on native fits

Calling `fixModel()` on native RSA0 now returns the existing airline specification, whose orders are already fixed. Requesting fixed orders on automatic RSA3 identifies the automatic-selection constraint. The restricted X-13 fit reports that it has no estimated ARIMA orders. Previously `fixOutlier()` silently ignored attempts to freeze RSA3 outliers. It now reports the unsupported change before mutating any selected model. Fixed native specifications and requests protecting the entire series keep their existing fit state.

The installed package passed **16/16** Java-free assertions, including a fitted series with a detected outlier, and **192/192** existing reference checks for both methods, hierarchies and batches. [Native model-update checks](inst/tinytest/test-native-fix-model.R) · [Reference outlier regressions](inst/tinytest/test-fix-outliers.R)

## Next application work

Continue item 14 for difficult models, selection boundaries and supported platforms. Item 26 also covers dashboards, quality reports and forecasts. Qualify further TRAMO templates as their core routes become available. Item 27 requires the product-parity evidence and a separate default-backend review.

## Application correctness record

The following application findings and items 6–15 are retained from the original
reassessment. Historical test totals refer to their recorded pre-split baseline;
current numerical qualification belongs to Kalos/rkalos.

## Findings at the reassessment baseline

Priority **P1** means a correctness issue to resolve before release sign-off.
**P2** means compatibility, input handling, or delivery hardening. Source
locations refer to `dd38e10` and may move as fixes are implemented.
On 2026-11-16 every finding below was re-executed on Linux at HEAD `1ceb6f0`:
all P1 reproductions (F1–F8) and F9 no longer reproduce — see "Linux P1
re-verification F1–F9 — 2026-11-16 (M2)"; the rows retain the historical
baseline state.

| ID | Priority | Finding and evidence | Relevant source |
| --- | --- | --- | --- |
| F1 | P1 | After fitting `AirPassengers`, both `perX13(...)$fixOutlier()` and `perTramo(...)$fixOutlier()` fail with `argument is of length zero`. The implementation reads the old `output$regarima` structure. Its hierarchy path also refers to `private` outside an R6 method. | `R/fixOutlier.R:26`, `:78`, `:96` |
| F2 | P1 | Fitted X-13 `$forecasts` and hierarchy `$forecastsDirect` return `NULL` although `output$user_defined$y_f` contains 12 values. `$forecastsIndirect` then fails with `'x' must be an array of at least two dimensions`. | `R/persephone.R:235`, `:239`; `R/perHts.R:461` |
| F3 | P1 | A manually specified `AO` at `1953-07-01` is reported as `autoout = TRUE`; coercing its character specification date to numeric emits an NA warning. Aggregate extraction additionally reads the nested `$params` list rather than `$paramsDirect`. A fitted no-outlier model reports `NA` counts despite backend `regression.nout = 0`. | `R/get_functions.R:143`, `:152`, `:192`; `R/diagnosticsTable.R:223` |
| F4 | P1 | A parent using indirect adjustment ignores a nested child's `indirect = FALSE` choice. It always recurses to the leaves. A non-identical-series fixture differs from the sum of the chosen child results by **36.89045**, while matching fully indirect leaf aggregation exactly. | `R/perHts.R:489`, `:552`, `:558` |
| F5 | P1 | Short time-varying weights are accepted, but their last values replace the entire observation span. With 24 monthly observations, first component values 1 and 101, and 12 months of weights `1:12` and `rep(1,12)`, the first aggregate is **8.692308**, not **51** using the first observed weights. The implementation should preserve aligned history or reject incomplete input. | `R/perHts.R:590`, `:602` |
| F6 | P1 | `genTd(firstYear=2020, lastYear=2021, hd=list("easter+1"), weight=0)` still changes centered weekday regressors by up to **1.593642**. Easter centering does not apply the holiday weight. Additional contract mismatches: documented `NewYearsDay` input errors; `freq=1` silently returns monthly data; returned column counts are 7/6/7 rather than the documented working-day layout. | `R/genTd.R:9`, `:18`, `:237`, `:244`, `:299`, `:305` |
| F7 | P1 | With a controlled regression TD p-value of 0.01, `diagnosticsTable()` returns **Good**, while the single dashboard returns **Bad**. Both dashboard implementations reverse the API rule. The backend categorical seasonality result **Present** is coerced to numeric and displayed as **Undefined**. | `R/diagnosticsTable.R:175`; `R/dashboard_single.R:157`, `:403`; `R/dashboard_compare.R:147`, `:282` |
| F8 | P1 | For both single-series methods, `updateParams(template="rsa0")` leaves an existing `rsa3` specification identical, unlike a fresh `rsa0` object. A hierarchy call with that argument errors with `'what' must be a function or character string`. Template replacement/update semantics are not consistent across classes. | `R/persephone.R:67`; `R/perX13.R:28`; `R/perTramo.R:28`; `R/perHts.R:363` |
| F9 | P2 | A hierarchy component named `Aggregate` yields duplicate UI paths and resolves to the root instead of the child. **Source inspection:** names also enter checkbox HTML with `escape=FALSE`, CSS selectors, and inline JavaScript without context-appropriate escaping. Quotes, markup, and `/` require safe identities independent of display labels. | `inst/app/helpers.R:6`, `:18`; `inst/app/modules/mod_table.R:54`, `:98`; `inst/app/server.R:51` |
| F10 | P2 | **Source inspection:** current CI tests release/devel R, not declared minimum R 4.1; check and coverage jobs use Java 21 and 17 respectively, while pkgdown does not explicitly set up Java. Dependencies resolve moving GitHub refs. The check workflow searches for `testthat` logs although this package uses tinytest. | `DESCRIPTION`; `.github/workflows/check-full.yaml:27`, `:53`, `:136`; `test-coverage.yaml`; `pkgdown.yaml` |

### Minimal reproduction examples

These reproduce failures at the `dd38e10` assessment baseline. Consult the
delivery log for fixes implemented since then; resolved examples no longer
produce the annotated failure. They are not proposed usage patterns.

```r
library(persephone3)

x <- perX13(AirPassengers)
x$run()
x$fixOutlier()                         # currently errors
is.null(x$forecasts)                   # TRUE
length(x$output$user_defined$y_f)      # 12
x$diagnosticsTable()[, c("nOutliers", "nAutoout", "nRecentout")]
# Currently NA rather than zero for this fitted model.

x <- perX13(AirPassengers, template = "rsa3")
before <- x$params
x$updateParams(template = "rsa0")
identical(before, x$params)            # TRUE: requested template was not applied

x <- perX13(AirPassengers, addout.type = "AO", addout.date = "1953-07-01")
x$run()
x$getOutliers()                       # manual AO currently marked automatic

g <- genTd(firstYear = 2020, lastYear = 2021,
           hd = list("easter+1"), weight = 0)
max(abs(g[[3]][, 1:6] - g[[2]]))       # approximately 1.593642, should be 0
```

### Why the baseline tests missed these cases

- `test_fix.R` checks `fixOutlier()` only **before** fitting, then checks that
  the fitted output exists without calling the fixer again.
- Calendar tests assert only that the returned list has three elements.
- Hierarchy tests predominantly assert classes/non-NULL results and time
  spans; they do not assert nested decision semantics or weighted values.
- Forecast plot fixtures use `user_defined$y_f`; they never exercise the public
  forecast bindings that read a different output path.
- Dashboard tests inspect HTML, titles, rendering, and lifecycle behavior, but
  not agreement of displayed numbers/statuses with the diagnostic API.
- The hierarchy test labelled as a known quality-table issue only asserts the
  hierarchy object is non-NULL. It is not evidence of quality-report accuracy.

## Correctness plan and delivery status

The original acceptance criteria are retained below. Items 6–13 have now been
implemented and tested; their delivery details and explicit limitations are in
the log above. Items 14–15 remain broader compatibility/release work. Numerical
backend items 16–27 follow later in this document.

### 6. Normalize outlier extraction and empty-result semantics — delivered

**Addresses:** F3. **Dependencies:** none. **Scope:** `R/get_functions.R`,
`R/diagnosticsTable.R`, their consumers, and new extraction tests.

- Read the direct specification appropriate to the object: single `$params`,
  hierarchical `$paramsDirect`. Normalize supported date representations using
  explicit type handling, without coercing ISO strings to numbers.
- Give no-outlier results a stable typed representation, preferably a zero-row
  table. Reserve missing/unknown values for genuinely unavailable information.
  Update existing plot/report consumers together to avoid breaking their
  `all(is.na(...))` and `$date` assumptions.
- Recheck fixed/estimated regression coefficient mapping, standard errors, and
  recent-outlier boundaries against the installed backend structures.

**Acceptance:** manual AO/LS/TC entries are not labelled automatic for either
method, monthly/quarterly data, or aggregate objects; zero-outlier counts are
zero; no coercion warnings; fixed coefficients have documented uncertainty
fields; legacy/current supported date representations have explicit fixtures.

### 7. Migrate `fixOutlier()` to the current backend — delivered

**Addresses:** F1. **Depends on:** 6. **Scope:** `R/fixOutlier.R`, method wrappers,
manual, and `test_fix.R`.

- Replace legacy result paths and `usrdef.*` updates with the supported rjd3
  extraction/setter path behind the adapter in item 17. Express the operation
  through the common specification contract so it also works with the native
  engine. Remove free-function references to R6 `private`.
- Define whether the protected tail is measured in months or observations;
  the current documentation says months while indexing uses observations.
  Convert quarterly windows explicitly and validate zero/negative/oversized
  spans.
- Preserve existing manual outliers, add eligible detected entries once, and
  limit re-detection to the intended tail. Define aggregate-only versus
  recursive behavior rather than relying on incidental default propagation.

**Acceptance:** run → fix → rerun succeeds for X-13 and TRAMO/SEATS; eligible
outliers remain specified, recent ones remain eligible for detection, repeated
fixing is idempotent, and no-outlier/disabled-detection cases work. Include
monthly and quarterly, single and hierarchical cases with actual fitted data.

### 8. Make specification updates explicit and consistent — delivered

**Addresses:** F8; model-maintenance semantics. **Dependencies:** none for the
basic update fix; reuse item 6 fixtures where relevant.

- Specify and implement the difference between replacing a template, replacing
  a complete specification, and applying incremental parameter changes.
  Validate supported templates/blocks before mutating any object. Define these
  rules once in the versioned specification contract from item 17.
- Apply consistent behavior to single, batch, aggregate-only, recursive, and
  selected-component updates. Do not silently ignore `template` or forward it
  to a nonexistent setter.
- Decide and document how changed specifications mark existing results stale.
  Today outputs remain available unchanged until rerun; distinguish this state
  from a fit for the current settings without silently changing the public API.
- Clarify whether `fixModel()` freezes ARIMA orders or coefficients. Its code
  sets orders and disables automatic selection; the manual currently promises
  that parameters will not be re-estimated. Test the chosen contract.

**Acceptance:** `rsa3` → `rsa0` matches a fresh `rsa0` baseline when replacing a
specification; unrelated settings survive incremental updates; invalid updates
leave the prior state intact; recursive/selective updates touch only intended
nodes; rerun/state behavior and model-fixing behavior are tested and documented.

### 9. Correct hierarchy decisions and weight alignment — delivered

**Addresses:** F4/F5. **Dependencies:** none; specification tests from 8 help
construct differentiated model fixtures. **Scope:** aggregation in `R/perHts.R`.

- Separate fully indirect leaf aggregation from aggregation of each child's
  selected direct/indirect result. Honor a nested child's decision for the
  latter; keep both operations explicit.
- Align weights by actual time index. Preserve supplied historical values and
  either reject incomplete histories or implement a documented extension rule.
  Carrying the last value forward must not overwrite earlier weights.
- Resolve the documentation's weighted-sum language versus the implementation's
  `weighted.mean`. Choose a stable contract for index aggregation and explain
  nesting and normalization; do not silently switch arithmetic.
- Validate dimensions, frequency, named-column alignment, missing/nonfinite
  weights, and zero total weight. Define whether public weight/component
  mutation is supported; if it is, recompute aggregate state consistently.

**Acceptance:** hand-computable weighted/unweighted fixtures agree numerically;
three-level mixed decisions produce the expected selected-child aggregate;
fully indirect results remain distinct where appropriate; the short-weight
reproduction either gives 51 initially or fails clearly before calculation;
monthly/quarterly and mismatched-span cases are covered.

### 10. Restore the public forecast API — delivered

**Addresses:** F2. **Depends on:** 9 for indirect aggregation.

- Define/document what each public forecast field returns: original, adjusted,
  and/or trend forecasts, with stable names, class, frequency, and time span.
  Use supported current backend fields instead of `output$final$forecasts`.
- Make single, batch, direct hierarchy, and indirect hierarchy accessors agree
  on that contract. Handle an unavailable/zero horizon explicitly.
- Align future weights under the policy from 9. Keep forecast points separate
  from uncertainty: do not sum standard errors/intervals without a justified
  covariance assumption.

**Acceptance:** actual X-13/TRAMO-SEATS monthly/quarterly fits expose forecasts
matching requested backend series; indirect points equal independently
aggregated component points; forecast dates/horizons are correct; pre-run,
missing-output, mixed-horizon, and weighted cases have defined behavior.

### 11. Validate and correct calendar regressors — delivered

**Addresses:** F6. **Dependencies:** none; can proceed independently of 6–10.

- Apply holiday weights consistently to observed counts and Easter centering.
  Verify exact/approximate distributions with small, independently calculated
  calendars, including duplicate dates and fixed/Easter holiday collisions.
- Replace `eval(parse(...))` with a strict Easter-offset parser and date
  arithmetic. Validate year order, supported frequency, holiday syntax, and
  weight length/values.
- Either implement named holidays or remove that unsupported promise through
  an explicit compatibility decision. Reconcile output documentation with the
  actual raw counts, six contrasts, and leap-year column; do not imply a working
  day regressor that is absent.

**Acceptance:** zero weight has zero calendar effect; fractional weights scale
corrections appropriately; leap-year and quarterly sums are correct; duplicate
holiday handling is deterministic; invalid inputs fail clearly; output shape,
column meaning, and results are tested under more than one locale.

### 12. Unify numerical diagnostics and reporting — delivered

**Addresses:** F7 and downstream F3 effects. **Depends on:** 6.

- Extract shared metric values and classification rules used by tables,
  single dashboards, comparison dashboards, and quality reports.
- Distinguish regression-effect significance from residual diagnostics: the
  direction of a good p-value is not the same. Preserve categorical seasonality
  separately from residual-seasonality p-values.
- Audit quality-report field paths, filter labels, top-three outliers, missing
  values, and zero-valued series. Treat overall backend quality as its own
  result; do not infer it solely from Q/Q2.

**Acceptance:** all surfaces display the same value/status for a shared metric;
boundary cases at 0.001/0.01/0.05/0.1 are explicit; categorical `Present` is not
silently lost; zero and unavailable are distinct; representative X-13 and
TRAMO/SEATS reports match backend values or independently calculated references.

### 13. Decouple dashboard identities from labels — delivered

**Addresses:** F9. **Dependencies:** none; coordinate data display with 12.

- Use opaque stable identifiers for nodes and a lookup map to actual component
  paths. Keep `Aggregate` as a display label, not a reserved routing token.
- Escape label text and HTML attributes and serialize JavaScript data correctly.
  Avoid concatenating labels into selectors or inline event handlers.
- Test repeated select/close/reopen cycles, nested nodes, table sorting/paging,
  and cleanup of observers/outputs. Remove unconditional debug printing of
  entire series tables from normal app startup.
- Investigate startup deadline enforcement: the loop checks elapsed time, but
  a blocking URL probe has no per-probe timeout. Add a bounded probe and a
  stalled-server test if it can exceed `startup.timeout`.

**Acceptance:** `Aggregate`, duplicate leaf labels in different branches,
spaces, quotes, markup, Unicode, and path separators are either supported
unambiguously or rejected early by a documented rule; no label executes as
markup/script; reopened panels show current data and do not accumulate work;
startup failure/interruption leaves no child process or open port.

### 14. Numerical and compatibility regression matrix

The [package check](.github/workflows/check-full.yaml) checks the pinned
rkalos revision, records session information, runs the reference tests
with Java 21 and uploads the check logs. Linux with release R builds the
manual. The [native workflow](.github/workflows/native-foundations.yaml)
exercises the Java-free path on Linux, macOS and Windows. The remaining
coverage gaps include minimum supported dependencies, a separate upstream
drift comparison, and coverage and pkgdown checks on `rkalos_backend`.
See the [checklist](RELEASE_CHECKLIST.md) for evidence and pending work.

#### Original acceptance plan

**Addresses:** F10 and the testing gaps above. **Depends on:** correctness fixes
for a green final matrix; the test infrastructure can be prepared earlier.

- Add direct-backend parity tests using the exact same data/specification for
  both methods. Use explicit numeric tolerances and structural invariants,
  avoiding brittle whole-object snapshots tied to a Java version.
- Cover templates, monthly/quarterly inputs, mixed/nested hierarchies, calendars,
  manual/automatic/fixed regressors, missing values, and reruns. Replace the
  existing known-issue placeholder assertions with substantive checks.
- Test declared minimum R/rjd3/Shiny versions where supported, or raise minimums
  with evidence. Make the supported Java policy explicit and align/check all
  workflows, including pkgdown.
- Run a pinned dependency lane for reproducibility and a current-upstream lane
  for drift detection. Capture session/package/Java versions with artifacts.
- Print/upload tinytest logs, ensure CI cannot silently skip tests when a
  suggested dependency is absent, measure coverage by critical function, and
  retain a full documentation/manual build lane. Add a non-deploying pkgdown
  build on pull requests; deployment remains a separate authorized action.

**Acceptance:** supported macOS/Windows/Linux jobs pass, compatibility claims
have actual results, failures expose useful test logs, and versioned artifacts
allow the numerical baseline to be reproduced. Do not claim a coverage
percentage until it is measured.

### 15. Release review and handoff — repeated at each release

**Depends on:** all P1 items, identity hardening, and the compatibility evidence
required for the release's supported environments.

The native engine became the default on `rkalos_backend` in item 27.
The reference engine remains available through `backend = "rjd3"`.
Release decisions and distribution are separate from that cutover.

- Rebuild the source package, run full checks/tests/vignettes/PDF manual, and
  repeat browser checks against the resulting installed package.
- Review representative outputs with a seasonal-adjustment domain reviewer,
  especially weighting, calendars, uncertainty, and quality classifications.
- Update NEWS, examples, support requirements, and this status file; document
  any intentionally unsupported behavior or migration in API/schema.
- Push/open a review and merge/publish only within the user's authorization.
  A local green check alone is not release approval.

**Acceptance:** no open reproduced P1 finding, no unexplained numerical
regression, clean package checks, successful supported CI matrix and browser
flows, and an explicit release decision with documented scope.

## Monthly transitory changes in native RSA1 (2026-11-24)

Persephone now requires rkalos `0.1.0.9013` at `3ea923a`. The
automatic RSA1 route restores TC effects with the stock monthly decay
of 0.7 on the level and log scales. The twelve-case product test
checks all 120 JVM component rows and 7,560 values bit-for-bit,
including four transitory-change fits and their estimated outlier
names, dates and coefficients. It passed **598/598** checks in an
isolated Java-free library and **898/898** with the live rjd3 backend,
including the calendar series, forecast domains and SI chart data.
[RSA1 product replay](inst/tinytest/test-native-tramoseats-rsa1.R)

## Monthly RSA1 residual tests in reports (2026-11-24)

The rkalos `0.1.0.9014` dependency at `03d6cbd` brings the public
TR1 residual standard error, Ljung–Box independence and Doornik–Hansen
normality tests to native RSA1 output. The dashboard, diagnostics table
and quality report use their independently calculated native statistics
and probabilities. A series with 24 residuals reports undefined
independence and a finite normality probability.

All twelve JVM reference fits passed **734/734** RSA1 assertions in
the Java-free library and **1,082/1,082** with live rjd3, covering
the 60 diagnostic scalars, report classifications and downstream
component and forecast series. The existing RSA0 independence and
normality suites also passed in both environments.
[RSA1 product and reporting tests](inst/tinytest/test-native-tramoseats-rsa1.R)

## First accepted monthly TR3 identification in native RSA3 (2026-11-24)

Persephone now pins rkalos `0.1.0.9015` at `29abd91`. Native
`perTramo(series, "rsa3")` estimates the orders, transformation, mean
and automatic outliers from the observations. Six public monthly fitted
models matched all **573 dated residuals and 3,960 component and
forecast values bit-for-bit**. The product displays the estimated AR
and seasonal AR coefficients, and exposes the core refusal when the
first identification comparison requires another round. Fixing automatic
orders or detected outliers also raises the corresponding typed refusal.

The RSA3 product replay passed **295/295** assertions in isolation
without Java and **445/445** with the live monthly JDemetra pipeline.
Both earlier templates and the capability suite also passed. The Java-free
parity suite checked the actual method/template rows and passed **243/243**. The
preceding diagnostics commit `350c249` completed the full source
package check with **3,611/3,611** tests, rebuilt vignettes, PDF manual
and **Status OK**. The earlier `61e9840` passed **3,427/3,427** and
also completed the source check with **Status OK**.
[RSA3 product replay](inst/tinytest/test-native-tramoseats-rsa3.R)

## Original-series forecast intervals for native RSA1 (2026-11-24)

The rkalos `0.1.0.9016` pin at `61a6733` supplies dated original-series
forecast standard errors for raw monthly RSA1. The product normalizer
selects these errors for the original-series forecast and chart. The
conditional SEATS errors remain available under
`result$seats_forecast_standard_errors`. The twelve public fits
matched all **288 preprocessing forecast errors** within the registered
tolerance and all **288 conditional forecast errors** exactly. Both
chart bounds matched the public series uncertainty at all horizons.
Tests exercised 24 forecast months, custom 3/6 backcasts and forecasts,
and a zero horizon.

The updated RSA1 product suite passed **810/810** in a Java-free
library and **1,182/1,182** against live JDemetra. The existing RSA0
and RSA3 suites also passed in both environments.
[RSA1 uncertainty and chart checks](inst/tinytest/test-native-tramoseats-rsa1.R)

## Expanded monthly RSA3 model identification (2026-11-24)

Persephone now pins rkalos `0.1.0.9017` at `e8724b4`. The stock monthly
RSA3 route includes the observed seasonal-model restart, multiple-outlier
fits and a fourth estimation pass after the fast regression test removes
the mean. The 13-model product test checks **1,196 dated residuals and
8,340 component and forecast values** against the frozen public JVM
results bit-for-bit. It passed **639/639** assertions without Java and
**964/964** with live JDemetra. All three raw monthly routes passed in
both environments. The previous six-model RSA3 release `eff545e`
completed the full source check with **4,057/4,057** tests, rebuilt
vignettes, the PDF manual and **Status OK**.
[Expanded RSA3 qualification](inst/tinytest/test-native-tramoseats-rsa3.R)

## Selected-model residual tests in native RSA3 reports (2026-11-24)

With rkalos `0.1.0.9018` at `6676740`, the normalized native RSA3 result
includes the public residual standard error, Ljung–Box independence and
Doornik–Hansen normality tests. The independence degrees of freedom follow
the fitted AR and MA orders. The dashboard, diagnostic table and quality
report were checked against all 13 selected models and **65 public JVM
scalars**. A series with 24 residuals reports undefined independence and
a finite normality probability.

The RSA3 product test passed **734/734** assertions with Java hidden and
**1,111/1,111** with the live rjd3 pipeline. The RSA1 and existing RSA0
diagnostic tests also passed in both environments. The preceding RSA1
forecast release `2ad393e` completed its full source check with
**4,157/4,157** tests, rebuilt vignettes, PDF manual and **Status OK**.
[Selected-model reporting tests](inst/tinytest/test-native-tramoseats-rsa3.R)

## Original-series forecast intervals for native RSA3 (2026-11-24)

The rkalos `0.1.0.9019` dependency at `c471ab2` supplies dated
original-series forecast standard errors from the selected TR3 model.
Persephone uses them in the forecast contract and chart confidence band.
For all 13 raw RSA3 fits, the **312 model forecast errors** matched the
public JVM within `2e-8 * (1 + abs(reference))`. All **312 conditional
SEATS series errors** remained separately available and matched exactly.
Tests also checked both chart bounds and a custom six-month forecast.

The RSA3 suite passed **816/816** assertions without Java and
**1,219/1,219** with live JDemetra. RSA0 and RSA1 product suites also
passed in both environments. [RSA3 forecasts and intervals](inst/tinytest/test-native-tramoseats-rsa3.R)

### Windows package checks and localized R errors

The degenerate X-13 regression now compares its error with the message
produced by the running R interpreter for a missing condition. This removed
an undefined test helper reached by the hosted Windows check and keeps the
assertion active in translated R sessions. All 440 live-reference parity
checks passed with English messages and all 440 passed with German messages.
The hosted Windows rerun remains part of platform qualification.

## M7 — Java-free product lifecycle (item 27) (2026-11-24)

`tools/verify-lifecycle.R` runs the verbatim item 27 acceptance chain —
install → load → construct → fit → forecast → diagnose → plot → dashboard →
serialize/reload/rerun — for both methods without Java or rjd3 on the
deliberate `persephone.backend = "native"` option. The install gate ran
`R CMD INSTALL` of the source tree at `d5ee808` into a fresh isolated library
(a farm view minus the six Java-related packages `rJava`, `rjd3toolkit`,
`rjd3x13`, `rjd3tramoseats`, `rjd3jars` and `RProtoBuf`, plus base and
recommended symlinks, with rkalos `0.1.0.9026` core `a7d4b12` from the OMP
lane). Install byte-compiled and loaded with **zero Java packages findable**;
the six stay absent from the 469-entry library (`system.file`) and unloaded
(`loadedNamespaces`) at every stage of the run, which the tool re-checks
after every lane. `R_LIBS_USER`/`R_LIBS_SITE` point to an empty directory and
`JAVA_HOME` points nowhere, so callr children inherit the same guarantee.

**Lanes and results (33 steps, all pass, one recorded gap).** On
`AirPassengers`: `perX13` `rsa0` (constructed through the option alone) and
`rsa3` (`backcast = 0`, `forecast = 6`), `perTramo` `rsa0` and `rsa1`. Each
lane fits with `status = success` and `backend = native`; forecast points
match the qualified domains (12/6/24/24 from 1961-1); where the fit claims
standard errors the chart interval is asserted `identical()` to
`points ± 1.96 * SE` in both engines (dygraph `(lowerci, y_f, upperci)`
triple and highcharter band), and `rsa3` is checked to honestly report
`standard_errors = unavailable` and draw no band. Diagnostics assert
`obj$diagnosticsTable()` identical to the exported `diagnosticsTable(obj)`
(27 columns) plus dated residuals (`n = 131`) and a residual acf chart where
the backend supplies them. Plots: `plot()` dygraph carries the Forecasts
series (tail identical to the forecast points; dropped by
`forecasts = FALSE`), `autoplot()` returns a ggplot and `hchart()` a
highchart for every lane. **The single cutover gap:** the automatic X-13
`rsa3` fit supplies no dated preprocessing residuals — residual plots refuse
with "The fit does not supply dated preprocessing residuals." and the
dashboard shows its honest unavailable note; the diagnostics table itself
works (`normality`/`independence` = `Undefined`).

**Serialize → reload → rerun identity.** Per lane, `saveRDS(obj)`/`readRDS`
of the full R6 object must give `identical()` `adjusted`, `forecasts`,
`result` and `output`, the reloaded object's `diagnosticsTable()` must be
`identical()` to the original, and `$run()` after reload must reproduce
`identical()` `adjusted` and `forecasts` (bit-identical rerun). All four
lanes pass all three.

**Dashboard in a Java-free child process.** A `callr` child re-isolates to
the same library, builds the single-series dashboard through
`createDashboard()` (≈157 KB HTML with rendered charts, diagnostics table and
no plot-error markers), then serves the batch dashboard through the package's
own launcher `createDashboard()` → `callr::r_bg(shiny::runApp(...))` on an
httpuv random port. The fetched root HTML contains the title and the series
registry, the grandchild's `/proc` environ shows `R_LIBS` at the isolated
library and clean user/site directories, and the server is dead after
`$kill()`. Cutover note for the default-backend review: `resolve_backend()`
still defaults to `"rjd3"` when the option is unset, so the harness sets the
option deliberately; the option-free default path still refuses construction
naming the optional rjd3 packages. Harness, isolated-library build and
transcripts: `tmp_opencode/m7-c-verify/`.

### Automatic residuals and residual trading-day F-tests (2026-11-24)

Closes the one recorded gap above and wires up the two rkalos surfaces that
core `20e6063` (rkalos `0.1.0.9028`) added: the dated preprocessing residual
bundle on the automatic fit (`capabilities()$automatic_fit$residuals`) and the
residual trading-day F-test pair `td.ftest.sa`/`td.ftest.i` on all four routes
(`capabilities()$td_tests`).

**The ungate.** `normalize_native_automatic_result()` had served the residual
bundle only on the stock/estimated branch. One `else if
(!is.null(fit$residuals))` arm now copies `fit$residuals` to the same envelope
field, `result$diagnostics$residuals`, for the automatic route — so
`plotResiduals()`, the residual spectrum, the diagnostics table and the
dashboard panels consume it with no other change (`fitted_residuals()` reads
that one field). The estimated branch is untouched and no value is ever
synthesized: a fit whose automatic route lacks residuals keeps the previous
refusal, "The fit does not supply dated preprocessing residuals.", which the
new test pins on a restricted native fit. With the ungate, `rsa3` serves
`res` (dygraph over the dated `tsres`, `n = 131`, 1950-2 … 1960-12), `acf`,
`acf2`, `pacf`, `sreshist` and `nqq`, and its `normality`/`independence` cells
carry the bundle's own Doornik-Hansen and Ljung-Box instead of `Undefined`.

**Envelope flow, per route (no whitelist anywhere).** The `x13` builders pass
`diagnostics = fit$diagnostics %||% list()` and the `tramo_seats` builder passes
`c(list(residuals = fit$residuals), fit$diagnostics)`, so `td.ftest.sa`/
`td.ftest.i` arrive in `result$diagnostics` verbatim on
`x13-rsa0`/`x13-rsa3`/`tramo-rsa0`/`tramo-rsa1` and resolve through
`diagnostic_rules.R` as `source = "diagnostics/td.ftest.sa"`.
`diagnosticsTable()` classifies `fTestSA_td`, `combSA_all`, `combI_all`;
`generateQrTable()` fills `Residual.TD.Effect`; the dashboard card reports the
same p-value object (`diagnostic_dashboard_values()$p_residual_td`). The
`-last` variants stay honestly `Undefined`: the primitive publishes its one
shared value under the `-all` keys (rjd3 publishes `-all` and `-last`
separately and they coincide for these specifications).

**Fail-soft edge.** The primitive is documented to leave the `td` fields absent
for a degenerate zero composition (the quick/noout `pseudo_additive` D8
request). A `perX13(..., "restricted", speclist = list(mode = "pseudo_additive",
...))` fit reproduces it: the fields are absent from raw fit and envelope,
the metric reports `availability = "missing"`/`status = "Undefined"`, the
`fTestSA_td` column stays `Undefined` while the quality-report cell and the
dashboard card stay `NA`, and nothing crashes or is invented.
`tools/verify-lifecycle.R` pins this as a `fail-soft|td-absent` step.

**New test.** `inst/tinytest/test-native-td-parity.R` asserts the envelope
flow, the metric sources, the table/QR/dashboard consumption, the residual
serve path (including the chart data rebuilt from `stats::acf`/`pacf`/`qqnorm`
of the bundle) and the fail-soft/refusal edges, plus the attach's own
definition bit-for-bit against `native_residual_trading_days_tests()` on each
route's delivered components: **101 expectations** with Java absent. Its live
block (guarded by `requireNamespace("rjd3x13")` and
`oracle_domain_allows("default", ...)`, capture domain `default`, so it is
deferred — with the documented `SKIP` message — from the bridge pass) compares
in-session native fits with in-session `backend = "rjd3"` fits at the scaled
`2e-8 * (1 + |ref|)` tolerance and pins the definitional bridges at rel 1e-12 /
1e-10: **146 expectations** in the default pass.
`test-native-charts.R` previously pinned the gap itself (`plotSpectrum(
tsType = "residuals")` must error, the dashboard must say "Residual
diagnostics are unavailable"); those two expectations now branch on whether the
fit supplies residuals, so the restricted route keeps the refusal pins and the
automatic route pins the residual periodogram against
`stats::spec.pgram(tsres)` (`identical()` `spec` and `freq`) and a populated
panel — 84 → 86 expectations.

**Live parity on the default JVM (`AirPassengers`, `tmp_opencode/m7-c-persephone/
probe-parity-m7c.log`).** X-13 `rsa0`: `td_sa_all` 4.344562 (Δ 1.69e-08),
p 0.0004813458 (Δ 1.76e-11), `td_i_all` 3.50908 (Δ 3.55e-15), residual `ser`
11.72705, `lb` 40.62718/0.009124236 and `doornikhansen` 7.850661/0.01973561 all
Δ = 0, `tsres` maxabs 0, `acf`/`acf2`/`pacf` chart data `identical()`. X-13
`rsa3` (JVM asked for `x11.fcasts = 0`, where the components are bit-identical):
`ser` Δ 6.24e-11, `lb` Δ 8.46e-09/4.48e-10, `doornikhansen` Δ 2.23e-08/1.89e-09,
`tsres` maxabs 3.02e-09, `acf` maxabs 1.95e-08, and both classifications plus
`Residual.TD.Effect = Yes` agree. TRAMO-SEATS `rsa0` (`probe-tramo0.R`, the
additive case where the two TD definitions below provably share their input):
`td_sa_all` 2.46174217905 and p 0.027215848471 identical to the live field (rel
0.0e+00), `td_i_all` 3.67652125203 (rel 1.3e-13), with the delivered SA
bit-identical to the live one.

**Definition of the TD scalars (root-caused 2026-11-24; dossier
`tmp_opencode/m7-c-persephone/td-ftest-classification-2026-11-24.md`).** The
earlier "not asserted numerically" note for the automatic route is resolved: the
gap is a *definitional* difference in the input representation, not a numerical
disagreement. Both sides run the same machine — `TradingDaysTest.maTest(data,
false)`: the six `GenericTradingDays` TD7 contrast columns without a mean column
over ARIMA(0,1,1)[12], the pinned `JointTest F(6, n-7)`, capture option
`flast = 0` — and that machine replays its 24-case/192-double dashboard oracle
with every word bit-identical (re-verified independently here). What differs is
the series handed to it. rjd3's `diagnostics.td-*` come through
`GenericSaTestsExtractor` → `GenericSaTests.residualTradingDaysTests()`, whose
`.sa()/.irr()` are the `lsa`/`lirr` fields: `X13Diagnostics.of()` wires
`TsData.fitToDomain(X11Results.getD11()/getD13(), x11.getActualDomain())` and
`TramoSeatsDiagnostics.of()` wires `SeatsResults.getInitialComponents()
.getSeries(SeasonallyAdjusted|Irregular, Value)` — both on the model's **working
(estimation) scale**, never back-transformed (verified against the pinned
jdplus 3.9.0 bytecode). The rkalos attach by design uses the fit's decorated
`finalSA`/`finalIrregular` on the **reported** scale. `maTest` estimates a
RegSarima model internally, so its F is invariant to a linear rescaling but not
to a log transform: with no transform in force the two definitions coincide (x13
`rsa0` Δ 3.9e-09; tramo `rsa0` rel 0.0e+00 / 1.3e-13 with bit-identical
components) and with `log` in force they do not (`rsa3` 21.9%, tramo `rsafull`
57.5%). The bridge is now asserted rather than documented: the live
`diagnostics.td-sa-all`/`td-i-all` equal `native_residual_trading_days_tests()`
applied to the live fit's own components on the working scale — `log()` of the
components for X-11 (rel 0.0e+00, p ≤ 8.9e-16) and
`output$decomposition$stochastics` for SEATS (≤ 2.8e-14) — while the shipped
attach equals the same primitive on the levels components bit-for-bit, and the
divergence itself is pinned so neither convention can drift silently. The frozen
oracle panel was captured on the working-scale convention (its
`x13_rsa3_air`/`tramo_rsafull_air` cases sit 4.7e-08 and 3.1e-08 from the live
field, 23% and 136% from the attach), so it pins the primitive, not the attach's
input choice. Follow-up, rkalos-side rather than product-layer:
`diagnostic_rules.R` maps `diagnostics.td-sa-all` and `diagnostics/td.ftest.sa`
onto one metric, so for log-transformed templates that metric is
backend-dependent by definition; reference parity is reachable from the
delivered envelope alone (`output$preadjustment$log`, and the working-scale
`output$initial` block at rel 3.05e-08), which makes it a change to
`.attach_td_tests()` plus a pin bump.

**Lifecycle.** `tools/verify-lifecycle.R` grows `x13-rsa3` to `residuals =
TRUE` (the residual PASS path: dated series identical to the raw bundle, `res`
dygraph + `acf`, dashboard panel populated, residual tests classified), adds a
per-lane `diagnose-td` step (finite p-value, `fTestSA_td` equal to the metric
status, `combSA_all`/`combI_all` classified, `Residual.TD.Effect` Yes/No,
identical dashboard card) and the `fail-soft` step above:
**`LIFECYCLE STEPS=41 GAPS=0`** — the cutover gap in item 27 is gone.

**Verification (R 4.5.1, rkalos 0.1.0.9028 / core `20e6063dea6f97d2957a7a3057313812c6f5d2f0`).**
Fresh Java-free library and `R CMD INSTALL`: `ISOLATED LIBRARY
tmp_opencode/m7-c-persephone/nojava-iso entries=469`, all six of `rJava`,
`rjd3toolkit`, `rjd3x13`, `rjd3tramoseats`, `rjd3jars`, `RProtoBuf` absent,
`* DONE (persephone3)`. Java-free native lane (17 `test-native-*.R` files,
`JAVA_HOME` nowhere, rjd3 not findable): **4451 expectations, 0 failing**.
`tools/verify-nojava.R --native`: exit 0. Oracle pass A
(`PERSEPHONE_ORACLE_PASS=default`, live JVM): **39 files, 6460 expectations,
6460 passes, 0 fails**, exactly the five documented bridge deferrals. Oracle
pass B (`tools/run-oracle-bridge-pass.R` under
`-XX:+UnlockDiagnosticVMOptions -XX:DisableIntrinsic=_dexp,_dlog`): **5 files,
5781 expectations, 0 fails** — unchanged, and unaffected by the TD test rewrite
because its five bridge files do not include `test-native-td-parity.R`.
`R CMD build` (vignettes rebuilt) + `R CMD check --no-manual` on the source
archive with the oracle lane, i.e. no `--ignore-vignettes`: **Status: OK**, exit
0, `* checking re-building of vignette outputs ... OK`, tests lane 373 s with
the same five deferrals and no NOTE or WARNING. Transcripts:
`tmp_opencode/m7-c-persephone/`.

**Pins.** `DESCRIPTION` requires `rkalos (>= 0.1.0.9028)` and pins
`Remotes: github::statistikat/rkalos@5e1ddca1e601217f5461d5e69a219312362cc995`
("Re-pin the core to `20e6063` and surface residual trading-day F-tests in R").
That commit is **not yet pushed** upstream: the pin resolves only once the
rkalos maintainer pushes it, and `rJava` was added to `Suggests` because the
M6-c capture-domain guard in `R/helpers.R` calls `requireNamespace("rJava")`
(it was the one remaining `'::' import not declared` check WARNING).

## TD attach convention switch consumed; TD parity turned numeric (2026-11-25)

rkalos `0.1.0.9029` at `a0c17fb` (core `20e6063` unchanged) switches the
`diagnostics[["td.ftest.sa"]]`/`[["td.ftest.i"]]` attach to the JVM
`GenericSaTests` input convention, closing the reference-parity follow-up the
preceding entry recorded: the X-13 routes pass the fit's `preadjustment$log`
flag, so the attach tests `log(finalSA/finalIrregular)` on a log-estimated fit
(a no-op for additive fits), and the SEATS route tests the working-scale
initial decomposition rows the envelope publishes as `output$initial`
(`SeasonallyAdjusted`/`Irregular`, `Value`), the counterpart of `lsa`/`lirr`.
This is exactly the rkalos-side change the root-cause entry predicted as
reachable from the delivered envelope alone. `DESCRIPTION` now requires rkalos
`>= 0.1.0.9029` and pins
`Remotes: github::statistikat/rkalos@a0c17fb42fd64ace230f9be8c119f9be0bbeda91`
("Switch the residual trading-day attach to the reference input scale in R");
like its predecessor the pinned commit resolves once the maintainer pushes it.

`inst/tinytest/test-native-td-parity.R` consumes the switch. The ungated
attach-definition block no longer pins the delivered LEVELS components: it
re-derives the working-scale inputs from the same delivered envelope
(`log()`-when-flagged for X-13, the `output$initial` Value rows for SEATS)
and pins `td.ftest.sa`/`td.ftest.i` bit-for-bit against the primitive — the
identity holds on all four fits, additive and log alike. The rsa3 and rsafull
assertions, previously divergence-only, become genuine cross-backend numeric
parity at the existing `2e-8 * (1 + |ref|)` convention: rsa3
(`x11.fcasts = 0` on the JVM side) delivers
`td_sa_all 2.91929946792`/`p 0.0103902093362`/`td_i_all 2.61868801941`, the
live field matching at rel 0.0e+00 to 8.9e-16, and rsafull reaches the live
`1.57867658409`/`1.93578513503` at |dF| 4.8e-08 (band 5.2e-08) and 1.3e-09
(|dp| 1.4e-08 and 2.0e-10) — the SEATS residual is the documented ~1000x
amplification of the tolerance-banded initial components and stays a
tolerance claim, deliberately not tightened into a bit claim. Classification
parity (diagnostics table, QR `Residual.TD.Effect`, the additive tramo-rsa0
control) is unchanged; the former divergence pin becomes a convention guard:
the primitive on the live fit's own LEVELS components sits 6.4e-01 away from
the shipped value, so a silent revert of either convention fails the file.
The definitional bridges (log components at rel 1e-12, stochastics at rel
1e-10) are untouched — the JVM side did not move. The file is **101
expectations** with Java absent (unchanged) and **146 → 157** in the oracle
default pass. No other test file pins a td scalar: `test-diagnostic-values.R`
cross-checks stored rjd3 fixtures against their own fields and synthetic
values, and the chart/QR/dashboard tests derive from the live fit.

**Verification (R 4.5.1, rkalos 0.1.0.9029 / core `20e6063dea6f97d2957a7a3057313812c6f5d2f0`).**
Both verification lanes restaged onto the new rkalos slot: `ISOLATED RKALOS
version=0.1.0.9029 core=20e6063dea6f97d2957a7a3057313812c6f5d2f0` in the
Java-free lane (`ISOLATED LIBRARY tmp_opencode/m7-c-persephone/nojava-iso
entries=470`, all six Java-related packages absent — they are the only farm/
base entries the library lacks) and the same build in the oracle overlay.
Java-free native lane: **17 files, 4451 expectations, 0 failing**, per-file
counts unchanged. Oracle pass A (`PERSEPHONE_ORACLE_PASS=default`, live JVM):
**39 files, 6471 expectations (+11, all inside `test-native-td-parity.R`),
0 fails**, exactly the five documented bridge deferrals. Oracle pass B
(`tools/run-oracle-bridge-pass.R` under the capture flags): **5 files, 5781
expectations, 0 fails** — its five bridge files were not touched.
`tools/verify-nojava.R --native`: exit 0. `tools/verify-lifecycle.R`:
**`LIFECYCLE STEPS=41 GAPS=0`**, exit 0; the printed p-values of the two log
lanes shift with the convention (x13-rsa3 `fTestSA_td` 0.001999 → 0.01173,
tramo-rsa1 0.0003103 → 0.004324), every assert holding. Final artifact
re-certification: `R CMD build` (vignettes rebuilt) + `R CMD check
--no-manual` on the source archive with the oracle lane and
`PERSEPHONE_ORACLE_PASS=default`: **Status: OK**, exit 0, tests lane 379 s
with the same five deferrals. Transcripts: `tmp_opencode/m7-c-persephone/`
(`*-m7e.log`).
## M7 — default-backend cutover executed (item 27) (2026-11-25)

Maintainer authorization of the decision package (`M7_CUTOVER_DECISION.md` §8,
root commit `397cfe8`, 2026-11-25) is executed here: `resolve_backend()` now
resolves the unset default to **"native"** (`getOption("persephone.backend",
"native")`). The rjd3 reference backend is retained unchanged — explicit
`backend = "rjd3"` (or the option) behaves exactly as before, never removed,
and every constructor still records the engine per fit. The `%||% "rjd3"`
fallback in the `persephone$backend` active binding deliberately did NOT flip:
it is reachable only by objects serialized before any engine was recorded,
which were built in the rjd3-only era and honestly keep rjd3 (migration note
recorded in the field documentation and in `NEWS.md`).

**Engine-explicitness audit (rule: a backend change invalidates, never
relabels).** Every consumer of the former implicit default was enumerated
with a paren-balanced source scan of `inst/tinytest/`, `R/`, `tools/` and
`vignettes/`; each file was then re-audited to zero implicit constructions or
classified as deliberately option-driven. Classification (Java-free lane runs
ONLY the 17 `test-native-*` files, so no legacy file is newly skipped — the
five documented deferrals are unchanged old→new in every lane):

| class | files | disposition |
|---|---|---|
| live-rjd3 reference, implicit default → pinned | test-batch, test-dashboard, test-hierarchical, test-misc, test-outlier-cv, test-plot, test-single, test-specification-updates, test_fix (9 files, 176 expectations) | every construction (`perX13`/`perTramo`/`perBatch`/`perHts`) pinned `backend = "rjd3"` with the decision cited in the file header; all nine fit live or inspect rjd3 spec objects, so none is structure-only and none may run Java-free — unchanged oracle-lane counts |
| already explicit (no change) | test-backend-integration, test-backend-reinitialization, test-diagnostic-values, test-extraction, test-fix-outliers, test-forecasts, test-hierarchy-values, test-parity | constructions and gates already explicit |
| default-resolution expectations (legitimately change) | test-backend.R | `resolve()` unset now asserted `"native"` with the decision citation; explicit `"rjd3"`/`"native"` resolution and the invalid-value refusal kept and extended (+2 expectations, 97 → 99) |
| option-mechanism constructions (kept, commented) | test-backend-integration.R L24, test-backend.R L130/L134 | driven by an explicitly set option in scope, never by the unset default |
| backend-free structure/unit (kept running) | test-dashboard-identities, test-dashboard-probe, test-genTd, test-hierarchical-plot + the non-rjd3 blocks of the value-contract files | no constructor at all or synthetic inputs; untouched |
| native product tests | all 17 `test-native-*` | already explicit; untouched |

**Roxygen/examples/docs.** `R/backend.R`, `R/perSingle.R`, `R/perTramo.R`,
`R/perX13.R` default-statements now read "defaulting to native when unset"
with Java-optional wording; roxygen 8.1.1 on this host crashes in its
validate step (`pkg_is_installed` gets a NULL package), so the seven affected
Rd files (`backend_capabilities`, `perTramo`, `perX13`, `persephone`, `plot`,
`plotSiRatiosGgplot`, `plotSpectrumGgplot`) were synced by hand to the
roxygen sources. `@examples` stay on the new default wherever the native
backend qualifies the route and are pinned `backend = "rjd3"` exactly where
the demonstrated feature is reference-only (spec-block updates, `rsa5c`,
quarterly fits) — `plot.Rd` carries both classes. A Java-free run of every
extractable example (31 examples, `tmp_opencode/m7-cutover/run-examples.R`):
26 pass on native defaults; the 5 "failures" are precisely the rjd3-pinned
examples refusing without Java ("Install them before using backend =
\"rjd3\""), and all 31 pass in the oracle-lane check. DESCRIPTION title/
description no longer call the package an rjd3 wrapper (native engine
primary, rjd3 reference backend); `NEWS.md` carries the dated cutover entry
with the per-fit engine-recording migration note; README (both files, kept
in sync manually — the rendered artifact is committed) and the vignettes were
rewritten honestly: the intro vignette now defaults to native and pins
backend = "rjd3" only for the spec-block/`user_defined` demonstrations;
`persephone-diagnostics.Rmd` documents the reference pass-through and pins
its example; `persephone-hierarchical.Rmd` pins only the `automdl` demo; the
EU construction/weights vignette runs its aggregate on native defaults. The
roadmap item-19 transitional-default wording (§8.1) lives in
`kalos/docs/NUMERICAL_ROADMAP.md`, outside the persephone3 slice scope — left
for the maintainer with the other §9 pushes.

**Tools run ORDINARY DEFAULTS (the item-27 contract "final item 15 tests
ordinary defaults after 27").** `tools/verify-lifecycle.R` deleted its
deliberate `options(persephone.backend = \"native\")` (harness and dashboard
child): the x13-rsa0 lane's option-free construction now passes "via the
default backend, option unset", and a final assertion block (hard gates,
step count untouched) pins unset → native, explicit rjd3/native resolution
and the invalid refusal. `tools/verify-nojava.R` likewise no longer sets the
option — its rsa0/rsa4/restricted probes now exercise the default path —
with the same three-way resolution `stopifnot` added and every rjd3-refusal
("optional package") and `capabilities()` assertion unchanged.

**Verification (R 4.5.1, rkalos 0.1.0.9029 / core `20e6063dea6f97d2957a7a3057313812c6f5d2f0`,
all on the final tree; transcripts `tmp_opencode/m7-cutover/*-m7cut.log`).**
Java-free lane, fresh restaged `nojava-iso` (entries=470, all six Java
packages absent) + fresh `R CMD INSTALL`: `* DONE (persephone3)`, default
`perX13()` constructs native with the option unset; native suite **17 files,
4451 expectations, 0 failing** (per-file identical to the m7e baseline; zero
new skips); `tools/verify-nojava.R --native`: exit 0;
`tools/verify-lifecycle.R` with ordinary defaults:
**`LIFECYCLE STEPS=41 GAPS=0`**, exit 0 — the default path IS native end to
end without Java. Oracle lane: pass A **39 files, 6473 expectations (+2,
exclusively the cited default-resolution assertions in `test-backend.R`),
0 fails**, exactly the five documented deferrals; pass B **5 files, 5781
expectations, 0 fails** — bridge touch-list empty. Java remains optional but
fully working: the explicit rjd3 path re-ran live through pass A (all
pinned legacy files) and the oracle-lane check examples. Artifact
certification: `R CMD build` (vignettes rebuilt OK on native defaults) +
`R CMD check --no-manual` with vignettes in the oracle lane:
**Status: OK**, exit 0, examples OK, tests lane with the same five
deferrals — this artifact now defaults to native. Item 15 re-run pointer:
§9.3's full pass on the pushed artifact (with the hosted platform matrix)
remains maintainer-side; the local ordinary-defaults chain above is the
stand-in certified here.

## DESCRIPTION Remotes comment defect — CI-caught, fixed (2026-11-29)

The hosted R-CMD-check workflow failed on all four arms at 2df4319/0ab2b37
with the annotation "Missing commas separating Remotes: '# TRAMO
effective-horizon mirror (m28-p3echo, 2026-11-29) ...'". Root cause: the
m25-p3admit/m28-p3echo rounds wrote their push-dependency disclosures as
'#' comment lines inside the DESCRIPTION Remotes field. The DCF metadata
format has NO comment syntax: pak reads each continuation line as a remote
spec and dies. The pin itself was never wrong and local installs never
caught it because R CMD INSTALL ignores Remotes; only pak/remotes paths
(the fresh-clone CI lanes) parse it. The defect lived in-tree since
72e6e46 and is honestly classified as OURS (introduced, shipped,
CI-caught).

Fix (this commit): the comment block is removed; the field carries the
single entry github::statistikat/rkalos@5487ca1fe717a5f2ced954e8c2dc98a8f6
0683a9 — byte-for-byte the same shape as the c761f45 pin that installed
GREEN in the same workflow at bbdcaaa (2026-11-28). Verified locally:
read.dcf() parses exactly one Remotes entry; Imports floor 0.1.0.9040
untouched. No content was lost: every fact in the removed comment (lane
provenance, TRANSPLANT-IDENTICAL fail=0, ls-remote witnesses) is already
recorded in this ledger's dated entries, and the push dependency the
comment described is DISCHARGED — the maintainer pushed rkalos 5487ca1
(origin/main = 5487ca1, verified by fetch 2026-11-29), so the pin is
GitHub-resolvable as-is. Standing rule adopted: DESCRIPTION disclosures
live in this ledger, never in the metadata fields.

## rsa1 / rsa2 master-vs-branch re-measurement (2026-11-29, m30 slice)

Measured origin/master 6a8cd78 (bridge + default domains) vs
rkalos_backend 0ab2b37 + rkalos 0.1.0.9040 core 3d49bcd; full tables at
tmp_opencode/m30-rsa12check/m30-rsa12check-REPORT.md. No repo state was
changed by the slice; nothing below relaxes or extends a budget.

* rsa1: every paired field lands inside the classes above, digit-for-digit
  as the rsa3 re-measurement (the master rsa1 fit is BYTE-IDENTICAL to
  m29's master rsa3 fit — same engine state, same numbers). Two ulp rows
  extend the 2026-11-29 new-surface bullet's wording with measured values:
  dh value/p at 1.243e-14/1.221e-15 abs (route ulp — the branch's own
  stock-estimated-vs-automatic route delta carries the same amount), and
  on RSA2c m7 rel 1.507e-14 (the recorded 1.27e-14 worst rel was measured
  on the rsa3 fit; ulp-absolute character unchanged, m7 abs 3.05e-15).

* "rsa2" is not a fit but an alias: master answers the name at THREE
  layers by partial matching (wrapper match.arg, rjd3x13's own gate, and
  the JVM's X13Spec.fromString("rsa2"), reflection-proven identical() to
  fromString("rsa2c")). The native lane refuses the raw name verbatim at
  construction (qualified-routes ladder; no Java fallback used) and runs
  rsa2c natively. rsa2 never sat on a deferral queue — sa_templates()$x13
  never contained it on either side. Classification: coverage gap of the
  maintainer-decision class (rsa4/rsa5c precedent), with the admission
  target profile now measured end-to-end against RSA2c.

* RSA2c profile: at-or-better-than every recorded class — ll, AICc, a1,
  a6-a9, residuals, theta/beta-theta, AO coefficient, D18/D18a, i_f, cal
  BIT-EXACT; tables <= 3.638e-12 abs; finals <= 6.82e-13; y_ef 1.030e-13.
  Master keeps td/easter REGRESSION columns in its table (X 144x3) where
  the branch publishes bit-exact calendar fields — same effective design
  (ll/AICc bit-exact), surface placement differs.

* OPEN FINDING (NOT a classified acceptance): td.ftest.sa value/p differ
  by 1.0391/0.6854 and td.ftest.i by 0.4939/0.3778 — order-one gaps on
  all 12 published td rows, stable across BOTH JVM math domains
  (master-internal cross-domain movement 8.6e-10), while every input
  series feeding the test is bit/ulp-equal. Same inputs, different
  numbers => definitional divergence on a calendar-in-regression fit;
  class-2 covers only ulp amplification on the calendar-free fit
  (re-verified unchanged). Recorded with measured values; no tolerance is
  proposed or implied; attribution ordered (reference-definition probe).
  An rsa2/rsa2c admission decision should not precede its closure.
  [CLOSED 2026-11-29 by the m31-p3tdfix consumer round, on the sentence
  above ordering the attribution: tmp_opencode/m31-tdftest/m31-tdftest-
  REPORT.md localized the divergence to the attach's INPUT SELECTION,
  not the machines -- both test machines are bit-identical, but the
  pre-9041 native route tested the DELIVERED finals, whose fitted-
  outlier fold-back (the RSA2c automatic AO(1951-05-01), log
  +0.10015618899535607 at observation 29) IS exactly the
  1.0391/0.6854/0.4939/0.3778 gap, while the reference tests X-11's RAW
  d11/d13 fitted to the actual domain (TsData.fitToDomain bytecode-
  pinned). Fixed upstream in rkalos 0.1.0.9041 (eb19829) and consumed in
  the dated entry at the head of this file: post-fix capture tables,
  live-recorded class-2 tuple pins (measured native-vs-live-JVM margins
  sa F 3.65e-08 / sa p 1.45e-08 / i F 3.78e-09 / i p 2.68e-09, inside
  the 2e-8*(1+|ref|) convention), calendar-free pins carried over
  verbatim by structural proof, and the new certified trio. The gate
  stated in the last sentence above is discharged: an rsa2/rsa2c
  admission decision may now proceed on its own merits.]
