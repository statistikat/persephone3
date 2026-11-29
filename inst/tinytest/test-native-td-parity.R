# Product consumption of the rkalos residual + residual trading-day F-test
# surfaces (M7 cutover gates, item 27). rkalos >= 0.1.0.9029 attaches a dated
# preprocessing residual bundle to the automatic fit
# (capabilities()$automatic_fit$residuals) and a td.ftest.sa / td.ftest.i pair
# to all four product fit routes via native_residual_trading_days_tests
# (capabilities()$td_tests), FAIL-SOFT: a degenerate zero-composition fit
# (the quick/noout pseudo_additive D8 requests documented in the rkalos
# ledger) leaves the td fields absent [2026-11-29 RETIRED for that request by
# rkalos 0.1.0.9041 (eb19829): the reference input is X-11's RAW final tables,
# a real decomposition even where the DELIVERED composition collapses, so the
# fields now COMPUTE there; the attach's decline path for genuinely untestable
# inputs is unchanged. The honest-edges block below carries the positive
# assertion with the live-recorded words]. This file asserts what the product
# does with both surfaces: the envelope carries them, the accessors, quality
# report, diagnostics table and dashboard serve them, absent means Undefined
# and nothing is fabricated, and where the native fit lacks residuals the
# honest plotResiduals() refusal stays.
#
# Capture domain: default. The live-JVM block below compares in-session
# native fits against in-session backend = "rjd3" fits on THIS host's
# default-intrinsics JVM. The inputs are tolerance-qualified product
# components (the component-level claims are pinned elsewhere), so every
# CROSS-BACKEND scalar check below is TOLERANCE parity at the scaled
# 2e-8 * (1 + |ref|) convention -- deliberately NOT a bit claim, unlike the
# bridge-domain fixture comparisons (test-native-x13-estimated.R et al.). The
# definitional bridge checks are a different layer: they compare a live field
# with the pinned machine applied to that SAME live fit's own published
# series, so no cross-implementation composition is involved and they are
# pinned at rel 1e-12 (X-11) / 1e-10 (TRAMO-SEATS). No stored JVM reference is
# consumed here, so the file is not bridge-guarded; the helpers.R
# oracle_domain_allows("default", ...) guard defers the block out of the
# bridge pass and fails a mismatched single pass, matching the test-parity.R
# demand-dispatch convention. On aarch64 the domains coincide and the guard is
# inert.
#
# Definition note (input convention switched to the JVM reference on
# 2026-11-25; root cause and history: dossier
# tmp_opencode/m7-c-persephone/td-ftest-classification-2026-11-24.md). Both
# sides run the SAME machine -- TradingDaysTest.maTest(data, false): the six
# GenericTradingDays TD7 contrast columns without a mean column over an
# ARIMA(0,1,1)[12], the pinned JointTest F(6, n-7), capture option flast = 0
# (so -all and -last share one fit). That machine is bit-exact against its
# 24-case/192-double dashboard oracle (rkalos
# fixtures/native/residual-trading-days/public-x86_64.txt; replayed
# bit-identical in the rkalos suite, whose four SEATS cases the shipped
# attach now reproduces exactly). What used to differ -- and no longer does
# from rkalos 0.1.0.9029 (a0c17fb) on -- is the INPUT SERIES the machine is
# handed:
#   * rjd3 diagnostics.td-sa-all/-last and td-i-all/-last are extracted by
#     GenericSaTestsExtractor from GenericSaTests.residualTradingDaysTests(),
#     which reads the lsa/lirr fields -- the SA and irregularity ON THE
#     MODEL'S WORKING (ESTIMATION) SCALE: X13Diagnostics.of() wires
#     TsData.fitToDomain(X11Results.getD11()/getD13(), x11.getActualDomain())
#     and TramoSeatsDiagnostics.of() wires SeatsResults.getInitialComponents()
#     .getSeries(SeasonallyAdjusted|Irregular, Value), neither of them
#     back-transformed (verified against the pinned jdplus 3.9.0 bytecode);
#   * the attach (.attach_td_tests) now feeds that SAME working-scale
#     representation [2026-11-29 SUPERSEDED for the X-13 half by rkalos
#     0.1.0.9041 (eb19829, m31 dossier
#     tmp_opencode/m31-tdftest/m31-tdftest-REPORT.md): the pre-9041 attach
#     "tests log(finalSA/finalIrregular) when [the log flag is] set -- a
#     no-op for additive fits, whose delivered components are already on
#     the working scale" got the log FLAG right but the series SELECTION
#     wrong -- the reference does NOT test the delivered finals, whose
#     fitted-outlier fold-back it explicitly excludes]: the X-13 routes
#     pass the fit's preadjustment log flag (the delivered envelope's
#     output$preadjustment$log) AND the observation-span slice of the RAW
#     X-11 results$d11 / results$d13 tables (calendar-anchored via the
#     effective_backcast echo, never head(n)), and the attach tests that
#     input under the same log() rule -- a no-op for additive fits; the
#     SEATS route keeps testing the working-scale initial decomposition
#     the envelope publishes as output$initial (SeasonallyAdjusted /
#     Irregular, information = "Value"), the counterpart of lsa/lirr.
#     On outlier-free fits the slice IS the delivered finals bit for bit
#     (the swap is a zero-delta by construction there -- witnessed
#     structurally in the definition block below); RSA2c's automatic
#     AO(1951-05-01), folded as log +0.10015618899535607 into observation
#     29 of both delivered finals and nowhere else, is the discriminating
#     template -- the rsa2c sections below close the m30 OPEN finding
#     'rsa1 / rsa2 master-vs-branch re-measurement (2026-11-29, m30
#     slice)' at measured class-2 margins against the live JVM.]
# Because maTest estimates a RegSarima model internally, its F statistic is
# invariant to a linear rescaling but NOT to a nonlinear change of scale, so
# the switch IS the reference-parity statement, measured live in this file:
# the additive x13 rsa0 fit stays at rel 3.9e-09, the log rsa3 template
# (x11.fcasts = 0 on the JVM side, the zero-horizon-qualified layer) reaches
# the live triple 2.91929946792 / p 0.0103902093362 / i 2.61868801941 at
# rel 0.0e+00 to 8.9e-16, and tramo
# rsafull reaches 1.57867658409 / 1.93578513503 at |dF| 4.8e-08 / 1.3e-09 --
# the SEATS residual is by construction: the TD machine amplifies the
# tolerance-banded initial SEATS components (~1e-11 in the series) ~1000x to
# ~3e-08 relative in F, inside the 2e-8 * (1 + |ref|) convention but not
# bit-exact. This file pins all three layers: the attach's own definition
# bit-for-bit against the primitive on the working-scale components derived
# from the same delivered envelope (ungated), the reference field's input
# convention through an exact bridge on the live fit's own published series
# (rel 1e-12 X-11 / 1e-10 SEATS), and genuine cross-backend numeric parity at
# 2e-8 * (1 + |ref|) on rsa0, rsa3 and rsafull, with the additive tramo rsa0
# control and the levels-divergence guard keeping both claims non-vacuous.
# R/diagnostic_rules.R maps "diagnostics.td-sa-all" and
# "diagnostics/td.ftest.sa" onto one metric; the convention switch makes that
# metric backend-consistent on every route.
rel <- function(actual, reference) abs(actual / reference - 1)
near <- function(actual, reference) {
  ok <- is.finite(actual) && is.finite(reference) &&
    abs(actual - reference) <= 2e-8 * (1 + abs(reference))
  isTRUE(ok)
}

# --- envelope flow: every route's diagnostics block carries td.ftest.sa/i ---
auto <- perX13(AirPassengers, "rsa3", backend = "native")
auto$run()
expect_identical(auto$result$diagnostics[c("td.ftest.sa", "td.ftest.i")],
                 auto$output$diagnostics[c("td.ftest.sa", "td.ftest.i")])
stock <- perX13(AirPassengers, "rsa0", backend = "native")
stock$run()
expect_identical(stock$result$diagnostics[c("td.ftest.sa", "td.ftest.i")],
                 stock$output$diagnostics[c("td.ftest.sa", "td.ftest.i")])
# rsa2c, the outlier-fold discriminating template (defined once, used by the
# rsa2c sections below and by the guarded live-JVM arms).
fit2c <- perX13(AirPassengers, "rsa2c", backend = "native")
fit2c$run()
expect_identical(fit2c$result$diagnostics[c("td.ftest.sa", "td.ftest.i")],
                 fit2c$output$diagnostics[c("td.ftest.sa", "td.ftest.i")])
tramo <- perTramo(AirPassengers, "rsafull", backend = "native")
tramo$run()
expect_identical(tramo$result$diagnostics[c("td.ftest.sa", "td.ftest.i")],
                 tramo$output$diagnostics[c("td.ftest.sa", "td.ftest.i")])
# the tramo envelope builder is a pass-through, not a field whitelist: the
# raw diagnostics arrive untouched and the residual bundle keeps its slot.
expect_identical(tramo$result$diagnostics$residuals, tramo$output$residuals)

# --- the attach's own definition, pinned bit-for-bit on the native side ------
# The product's td scalars are exactly the primitive applied to the fit's own
# components ON THE MODEL'S WORKING (ESTIMATION) SCALE, derived from the SAME
# delivered envelope the attach reads (the rkalos GenericSaTests input
# convention, quoted in the header): log() of the decorated components when
# the envelope's preadjustment$log is set (X-13), the output$initial
# working-scale SA/irregularity Value rows (SEATS). No JVM, no tolerance, no
# restatement -- the working-scale inputs are themselves derived bit-exactly,
# so the bit-for-bit identity survives the scale change. [2026-11-29, rkalos
# 0.1.0.9041: the X-13 attach reads the RAW D11/D13 observation slice, not
# the delivered components; the two X-13 identities below stay EXACTLY as
# written because auto (rsa3) and stock (rsa0) are outlier-free fits where
# the slice IS the delivered component, bit for bit -- the structural
# zero-delta is pinned right after the loop, and the rsa2c block after it
# proves the attach no longer reads the delivered finals where they differ.]
x13_working_tests <- function(obj) {
  sa <- obj$result$components$sa
  ir <- obj$result$components$i
  log_fit <- isTRUE(obj$output$preadjustment$log)
  rkalos::native_residual_trading_days_tests(
    if (log_fit) log(as.numeric(sa)) else as.numeric(sa),
    if (log_fit) log(as.numeric(ir)) else as.numeric(ir),
    as.integer(stats::start(sa)[1L]), as.integer(stats::start(sa)[2L]))
}
# The 0.1.0.9041 reference-convention input, read straight off the DELIVERED
# envelope (the m31 dossier's selection, the rkalos .x13_td_components rule
# transcribed independently here): the observation-span slice of the RAW
# results$d11 / results$d13 tables, calendar-anchored via the stamped tsp and
# the effective_backcast echo -- never head(n) -- as un-logged doubles, plus
# the fit's own working-scale witness.
x13_raw_td_input <- function(obj) {
  tab <- obj$output$results
  obs <- obj$output$finalSA
  stopifnot(!is.null(tab$d11), !is.null(tab$d13), !is.null(obs))
  n <- length(obs)
  f <- stats::frequency(obs)
  back <- obj$output$effective_backcast
  if (is.null(back)) back <- 0L # the restricted route: zero horizons by contract
  off11 <- round((stats::tsp(obs)[1] - stats::tsp(tab$d11)[1]) * f)
  off13 <- round((stats::tsp(obs)[1] - stats::tsp(tab$d13)[1]) * f)
  stopifnot(off11 == back, off13 == back, back + n <= length(tab$d11),
            back + n <= length(tab$d13))
  list(sa = as.numeric(tab$d11)[seq.int(back + 1L, back + n)],
       irregular = as.numeric(tab$d13)[seq.int(back + 1L, back + n)],
       log = isTRUE(obj$output$preadjustment$log))
}
seats_initial_tests <- function(obj) {
  row <- function(cmp) obj$output$initial[obj$output$initial$information == "Value" &
                                            obj$output$initial$component == cmp, , drop = FALSE]
  sa <- row("SeasonallyAdjusted")
  ir <- row("Irregular")
  rkalos::native_residual_trading_days_tests(sa$values[[1L]], ir$values[[1L]],
    as.integer(sa$start_year[1L]), as.integer(sa$start_month[1L]))
}
for (obj in list(auto, stock)) {
  ref <- x13_working_tests(obj)
  expect_identical(obj$output$diagnostics$td.ftest.sa, ref[["td-sa-all"]])
  expect_identical(obj$output$diagnostics$td.ftest.i, ref[["td-i-all"]])
}
ref_t <- seats_initial_tests(tramo)
expect_identical(tramo$output$diagnostics$td.ftest.sa, ref_t[["td-sa-all"]])
expect_identical(tramo$output$diagnostics$td.ftest.i, ref_t[["td-i-all"]])
# Structural zero-delta witnesses (2026-11-29, rkalos 9041): on BOTH
# outlier-free fits above the reference-convention slice IS the delivered
# component, bit for bit (nothing folds back), so the 9040-era identities
# above carry over with every word unchanged -- the calendar-free td pins
# stay verbatim BY PROOF, not by silence.
for (obj in list(auto, stock)) {
  rd0 <- x13_raw_td_input(obj)
  expect_identical(rd0$sa, as.numeric(obj$output$finalSA))
  expect_identical(rd0$irregular, as.numeric(obj$output$finalIrregular))
}

# --- rsa2c: the outlier-fold discriminating template (m30 OPEN finding) -----
# CLOSED (2026-11-29). The m30 OPEN finding (rsa2c td.ftest sa value/p apart
# by 1.0391/0.6854, i by 0.4939/0.3778; IMPLEMENTATION_STATUS.md entry
# 'rsa1 / rsa2 master-vs-branch re-measurement (2026-11-29, m30 slice)',
# commit bc257da) is attributed by the m31 dossier to the INPUT SERIES the
# pre-9041 attach handed the shared machine -- the delivered finals with the
# fitted-outlier fold-back -- instead of the reference's own input, X-11's
# RAW final tables over the observed domain. rkalos 0.1.0.9041 (eb19829)
# selects the RAW slice; the DEFECT words the superseded convention produced
# here retire below as POSITIVE assertions (the fold stays live and still
# moves the machine exactly that far, which is what keeps every word here
# non-vacuous). The live-JVM arms ride in the guarded block further down;
# the words below are live-recorded (probe-capture log, m31-p3tdfix).
rd2c <- x13_raw_td_input(fit2c)
td2c <- fit2c$output$diagnostics
expect_true(rd2c$log, info = "rsa2c is estimated on the log scale")
# Structural witness of the fold: one point per component, observation 29,
# by exactly the AO(1951-05-01) log contribution (m31 dossier section 4).
expect_identical(which(rd2c$sa != as.numeric(fit2c$output$finalSA)), 29L,
                 info = "the AO(1951-05-01) folds at observation 29 of the delivered sa")
expect_identical(which(rd2c$irregular != as.numeric(fit2c$output$finalIrregular)), 29L,
                 info = "the AO(1951-05-01) folds at observation 29 of the delivered irregular")
expect_true(abs(log(rd2c$sa[29]) - log(as.numeric(fit2c$output$finalSA)[29]) +
                0.10015618899535607) < 1e-12,
            info = "the fold at observation 29 is the measured AO log contribution")
# Wiring: the attach equals the primitive on the RAW slice, bit for bit.
ref2c <- rkalos::native_residual_trading_days_tests(log(rd2c$sa),
          log(rd2c$irregular), 1949L, 1L)
expect_identical(td2c$td.ftest.sa[c("value", "pvalue")], ref2c[["td-sa-all"]],
                 info = "rsa2c td.ftest.sa wiring identical to the primitive on the RAW slice")
expect_identical(td2c$td.ftest.i[c("value", "pvalue")], ref2c[["td-i-all"]],
                 info = "rsa2c td.ftest.i wiring identical to the primitive on the RAW slice")
# CLASS-2 TUPLE pins (live-recorded words, budget = headroom over the
# measured cross-lane zero -- serial == OMP on this lane, cf. the rkalos
# 9041 suite certifying the same input bit-identical across lanes):
expect_true(abs(td2c$td.ftest.sa$value - 1.3898107886997033) <=
              1e-12 * (1 + 1.3898107886997033), info = "rsa2c td-sa F tuple")
expect_true(abs(td2c$td.ftest.sa$pvalue - 0.22304479360698168) <=
              1e-12 * (1 + 0.22304479360698168), info = "rsa2c td-sa p tuple")
expect_true(abs(td2c$td.ftest.i$value - 0.91624132500260125) <=
              1e-12 * (1 + 0.91624132500260125), info = "rsa2c td-i F tuple")
expect_true(abs(td2c$td.ftest.i$pvalue - 0.48535056939981425) <=
              1e-12 * (1 + 0.48535056939981425), info = "rsa2c td-i p tuple")
# Retired defect words as POSITIVE assertions (fix citation: rkalos eb19829,
# m31 dossier; never deleted into silence): replaying the SUPERSEDED
# delivered-finals input still reproduces the defect bit for bit on this
# machine, and the published attach words sit the whole order-one gap away
# from them (the m30 gaps 1.0391 / 0.4939 were exactly this distance).
old2c <- rkalos::native_residual_trading_days_tests(
  log(as.numeric(fit2c$output$finalSA)), log(as.numeric(fit2c$output$finalIrregular)),
  1949L, 1L)
expect_identical(old2c[["td-sa-all"]]$value, 0.35075430246518402,
                 info = "the superseded delivered-finals input still lands the defect sa word")
expect_identical(old2c[["td-i-all"]]$value, 0.42233068738463631,
                 info = "the superseded delivered-finals input still lands the defect i word")
expect_true(abs(td2c$td.ftest.sa$value - 0.35075430246518402) > 0.1,
            info = "the fixed attach is not the defect-class sa word")
expect_true(abs(td2c$td.ftest.i$value - 0.42233068738463631) > 0.1,
            info = "the fixed attach is not the defect-class i word")

# --- metric resolution and presentation for the published td fields -------
for (obj in list(auto, stock, tramo)) {
  m <- persephone3:::diagnostic_metrics(obj)
  expect_identical(m$td_sa_f$source, "diagnostics/td.ftest.sa")
  expect_identical(m$td_sa_all$source, "diagnostics/td.ftest.sa")
  expect_identical(m$td_i_all$source, "diagnostics/td.ftest.i")
  expect_identical(m$td_sa_f$availability, "available")
  for (key in c("td_sa_all", "td_sa_f", "td_i_all")) {
    expect_true(is.finite(m[[key]]$statistic) && is.finite(m[[key]]$pvalue))
    expect_true(m[[key]]$status %in% c("Severe", "Bad", "Uncertain", "Good"))
  }
  # the -last variants stay honestly missing (the primitive publishes the
  # shared -all/-last value under the -all keys only).
  expect_identical(m$td_sa_last$availability, "missing")
  expect_identical(m$td_i_last$availability, "missing")
  tbl <- obj$diagnosticsTable()
  expect_true(all(tbl[c("fTestSA_td", "combSA_all", "combI_all")] %in%
                    c("Severe", "Bad", "Uncertain", "Good")))
  expect_identical(tbl$combSA_last, "Undefined")
  expect_identical(tbl$combI_last, "Undefined")
  expect_identical(tbl$fTestSA_td, m$td_sa_f$status)
  qr <- obj$generateQrTable()
  expect_true(qr[["Residual.TD.Effect"]] %in% c("Yes", "No"))
  expect_identical(qr[["Residual.TD.Effect"]], if (m$td_sa_f$pvalue < 0.05) "Yes" else "No")
  vals <- persephone3:::diagnostic_dashboard_values(obj)
  expect_identical(vals$p_residual_td, m$td_sa_f$pvalue)
  expect_identical(vals$st_residual_td, m$td_sa_f$status)
}

# --- residual ungate: the automatic envelope carries the bundle ------------
r <- auto$result$diagnostics$residuals
expect_identical(r, auto$output$residuals) # same field as the estimated route
expect_true(stats::is.ts(r$tsres))
expect_identical(as.integer(c(stats::start(r$tsres), stats::end(r$tsres),
                              stats::frequency(r$tsres))),
                 c(1950L, 2L, 1960L, 12L, 12L))
expect_identical(length(r$tsres), 131L)
expect_true(is.finite(r$ser) && r$ser > 0)
expect_identical(persephone3:::fitted_residuals(auto), r)
dy <- auto$plotResiduals(which = "res")
expect_true(inherits(dy, "dygraphs"))
expect_identical(as.numeric(dy$x$data[[2L]]), as.numeric(r$tsres))
for (key in c("acf", "acf2", "pacf")) {
  chart <- auto$plotResiduals(which = key, interactive = FALSE)$data
  corr <- switch(key, acf = stats::acf(r$tsres, plot = FALSE),
                 acf2 = stats::acf(r$tsres^2, plot = FALSE),
                 pacf = stats::pacf(r$tsres, plot = FALSE))
  index <- if (key == "pacf") seq_along(corr$lag) else seq_along(corr$lag)[-1]
  expect_identical(as.numeric(chart$acf), as.numeric(corr$acf)[index])
}
expect_identical(auto$plotResiduals(which = "sreshist", interactive = FALSE)$data$x,
                 as.numeric(r$tsres) / r$ser)
qq <- stats::qqnorm(as.numeric(r$tsres) / r$ser, plot.it = FALSE)
plot_qq <- auto$plotResiduals(which = "nqq", interactive = FALSE)$data
expect_identical(plot_qq$x, qq$x)
expect_identical(plot_qq$y, qq$y)
html <- as.character(persephone3:::dashboard_single(auto))
expect_true(grepl("Residual diagnostics", html, fixed = TRUE))
expect_false(grepl("Residual diagnostics are unavailable", html, fixed = TRUE))
expect_false(grepl("Plot error:", html, fixed = TRUE))
# the table normality/independence cells carry the bundle's own tests
m_auto <- persephone3:::diagnostic_metrics(auto)
expect_identical(m_auto$normality$source, "residuals/doornikhansen")
expect_identical(m_auto$independence$source, "residuals/lb")
expect_true(m_auto$normality$status %in% c("Severe", "Bad", "Uncertain", "Good"))
expect_true(m_auto$independence$status %in% c("Severe", "Bad", "Uncertain", "Good"))

# --- honest edges ----------------------------------------------------------
# [2026-11-29: the eight absence arms this block carried under rkalos 9040
# (td fields absent, availability "missing", status/column "Undefined", QR and
# dashboard NA) were the fail-soft witness of the SUPERSEDED delivered-finals
# input: the 'quick' pseudo_additive request publishes an identically-zero
# DELIVERED composition, the pre-9041 attach read exactly that, and the
# machine declined. rkalos 0.1.0.9041 (commit eb19829, per the m31 dossier)
# reads the reference's RAW D11/D13 tables, a real decomposition
# even where the delivered composition collapsed, so the fields now COMPUTE
# and every retired arm is replaced by its positive counterpart below, with
# the words live-recorded on the 9041 lane (probe-capture log). The
# plotResiduals() refusal edge (no residual bundle) is a different surface
# and stays unchanged.]
deg <- perX13(AirPassengers, "restricted", backend = "native",
              speclist = list(mode = "pseudo_additive", log = FALSE,
                              seasonal = rep("s3x3", 12L), trend_length = 13L))
deg$run()
expect_true("td.ftest.sa" %in% names(deg$output$diagnostics),
            info = "the RAW-table input is testable even where the delivered composition collapsed")
expect_true("td.ftest.sa" %in% names(deg$result$diagnostics))
expect_true("td.ftest.i" %in% names(deg$output$diagnostics))
expect_true(all(as.numeric(deg$output$finalSA) == 0) &&
              all(as.numeric(deg$output$finalIrregular) == 0),
            info = "the route still publishes the collapsed additive composition")
# Wiring: still exactly the primitive on the reference-convention input
# (levels here -- the fit's preadjustment log flag is FALSE).
rd_deg <- x13_raw_td_input(deg)
ref_deg <- rkalos::native_residual_trading_days_tests(rd_deg$sa, rd_deg$irregular,
            as.integer(stats::start(deg$output$finalSA)[1L]),
            as.integer(stats::start(deg$output$finalSA)[2L]))
expect_identical(deg$output$diagnostics$td.ftest.sa[c("value", "pvalue")],
                 ref_deg[["td-sa-all"]],
                 info = "zero-composition td.ftest.sa wiring identical to the primitive on the RAW slice")
expect_identical(deg$output$diagnostics$td.ftest.i[c("value", "pvalue")],
                 ref_deg[["td-i-all"]],
                 info = "zero-composition td.ftest.i wiring identical to the primitive on the RAW slice")
# Captured words of this corner (live-recorded on the 9041 lane):
expect_true(abs(deg$output$diagnostics$td.ftest.sa$value - 3.7271401952117116) <=
              1e-12 * (1 + 3.7271401952117116), info = "zero-composition td-sa F tuple")
expect_true(abs(deg$output$diagnostics$td.ftest.sa$pvalue - 0.0018323733135097459) <=
              1e-12 * (1 + 0.0018323733135097459), info = "zero-composition td-sa p tuple")
expect_true(abs(deg$output$diagnostics$td.ftest.i$value - 2.445666006229994) <=
              1e-12 * (1 + 2.445666006229994), info = "zero-composition td-i F tuple")
expect_true(abs(deg$output$diagnostics$td.ftest.i$pvalue - 0.028140083719929682) <=
              1e-12 * (1 + 0.028140083719929682), info = "zero-composition td-i p tuple")
m_deg <- persephone3:::diagnostic_metrics(deg)
expect_identical(m_deg$td_sa_f$availability, "available")
expect_true(is.finite(m_deg$td_sa_f$pvalue) && is.finite(m_deg$td_sa_f$statistic))
expect_true(m_deg$td_sa_f$status %in% c("Severe", "Bad", "Uncertain", "Good"))
expect_identical(deg$diagnosticsTable()$fTestSA_td, m_deg$td_sa_f$status)
expect_identical(deg$generateQrTable()[["Residual.TD.Effect"]],
                 if (m_deg$td_sa_f$pvalue < 0.05) "Yes" else "No")
expect_identical(deg$generateQrTable()[["Residual.TD.Effect"]], "Yes")
expect_identical(persephone3:::diagnostic_dashboard_values(deg)$p_residual_td,
                 m_deg$td_sa_f$pvalue)
# the -last variants stay honestly missing (the primitive publishes the
# shared -all/-last value under the -all keys only).
expect_identical(m_deg$td_sa_last$availability, "missing")
expect_identical(m_deg$td_i_last$availability, "missing")
# refusal semantics: a native fit that lacks residuals still refuses.
fixed <- perX13(AirPassengers, "restricted", backend = "native",
                speclist = list(seasonal = rep("s3x3", 12L), trend_length = 13L))
fixed$run()
expect_error(fixed$plotResiduals(), "The fit does not supply dated preprocessing residuals")
expect_null(fixed$result$diagnostics$residuals)

# --- live-JVM tolerance parity (default capture domain) --------------------
if (requireNamespace("rjd3x13", quietly = TRUE) &&
    persephone3:::oracle_domain_allows("default", "test-native-td-parity.R")) {
  # rsa0: the estimated-route TD tests and the dated residual scalars match the
  # live JVM within the scaled tolerance. This is the non-transformed case: the
  # attach's working-scale input is a no-op log here, so the parity is
  # numerical, not just classificatory (measured rel 3.9e-09 on the F values).
  jd <- perX13(AirPassengers, "rsa0", backend = "rjd3")
  jd$run()
  mj <- persephone3:::diagnostic_metrics(jd)
  mn <- persephone3:::diagnostic_metrics(stock)
  for (key in c("td_sa_all", "td_sa_f", "td_i_all")) {
    expect_true(near(mn[[key]]$statistic, mj[[key]]$statistic),
                info = paste0("rsa0 ", key, " statistic"))
    expect_true(near(mn[[key]]$pvalue, mj[[key]]$pvalue),
                info = paste0("rsa0 ", key, " pvalue"))
  }
  expect_identical(stock$diagnosticsTable()$fTestSA_td, jd$diagnosticsTable()$fTestSA_td)
  expect_identical(stock$diagnosticsTable()$combSA_all, jd$diagnosticsTable()$combSA_all)
  expect_identical(stock$diagnosticsTable()$combI_all, jd$diagnosticsTable()$combI_all)
  expect_identical(stock$generateQrTable()[["Residual.TD.Effect"]],
                   jd$generateQrTable()[["Residual.TD.Effect"]])
  # rsa0 residual bundle vs the live preprocessing diagnostics
  ud <- jd$output$user_defined
  expect_identical(c(stats::start(stock$result$diagnostics$residuals$tsres),
                     stats::frequency(stock$result$diagnostics$residuals$tsres)),
                   c(stats::start(ud$residuals.tsres), stats::frequency(ud$residuals.tsres)))
  expect_true(near(stock$result$diagnostics$residuals$ser, ud$residuals.ser))
  for (pair in list(c("lb", "residuals.lb"), c("doornikhansen", "residuals.doornikhansen"))) {
    expect_true(near(stock$result$diagnostics$residuals[[pair[1]]]$value,
                     ud[[pair[2]]]$value), info = pair[2])
    expect_true(near(stock$result$diagnostics$residuals[[pair[1]]]$pvalue,
                     ud[[pair[2]]]$pvalue), info = pair[2])
  }
  # rsa3: the residual diagnostics scalars the ungate now serves are
  # tolerance parity against the live preprocessing diagnostics. The layered
  # claims below (bit-exact bridge, 1e-12 bridge pins, the 2e-8*(1+|ref|)
  # cross-backend convention) are the ZERO-HORIZON-QUALIFIED layer and stay
  # measured at x11.fcasts = 0 -- their qualified capture condition (M6-c/M7).
  # The M12 alignment (2026-11-27) moved the native DEFAULT to the template
  # horizon (forecast = -1); the default-vs-default TD margins are reported in
  # the default-class block at the end of this section as MEASURED FACTS, not
  # asserted at these budgets: at forecast = 12 the rjd3 tables are themselves
  # JVM-domain-sensitive -- the same fit captured with and without the
  # _dexp/_dlog capture flags differs by 2.22e-07 (d11final) / 7.52e-10
  # (d13final) max abs, and its own two-domain td-sa F gap (1.33e-07) EXCEEDS
  # the rjd3-vs-native gap (1.06e-07) -- so maTest's F machine, which
  # amplifies table ulps by ~10^4, cannot meet the 2e-8 convention at the
  # template horizon in the default math domain for ANY implementation.
  # Recorded with tuples in the M12 lane report and the dated
  # IMPLEMENTATION_STATUS.md note; no budget here was relaxed or tightened.
  jd3 <- perX13(AirPassengers, "rsa3", backend = "rjd3", speclist = list(x11.fcasts = 0L))
  auto0 <- perX13(AirPassengers, "rsa3", backend = "native",
                  speclist = list(backcast = 0L, forecast = 0L))
  auto0$run()
  jd3$run()
  ud3 <- jd3$output$user_defined
  expect_true(near(r$ser, ud3$residuals.ser), info = "rsa3 residuals.ser")
  expect_true(near(r$lb$value, ud3$residuals.lb$value), info = "rsa3 lb value")
  expect_true(near(r$lb$pvalue, ud3$residuals.lb$pvalue), info = "rsa3 lb pvalue")
  expect_true(near(r$doornikhansen$value, ud3$residuals.doornikhansen$value),
              info = "rsa3 doornikhansen value")
  expect_true(near(r$doornikhansen$pvalue, ud3$residuals.doornikhansen$pvalue),
              info = "rsa3 doornikhansen pvalue")
  expect_true(all(abs(as.numeric(r$tsres) - as.numeric(ud3$residuals.tsres)) <=
                    2e-8 * (1 + abs(as.numeric(ud3$residuals.tsres)))))
  expect_identical(auto$diagnosticsTable()$normality, jd3$diagnosticsTable()$normality)
  expect_identical(auto$diagnosticsTable()$independence, jd3$diagnosticsTable()$independence)
  # --- the reference field's input convention, asserted (definitional bridge) --
  # X-11, log-transformed template: the live diagnostics.td-* field equals the
  # same primitive applied to the live fit's OWN published components on the
  # model's working scale. Pinned at rel 1e-12 (measured 0.0e+00 for both F
  # values and for the td-sa-all p-value, 8.9e-16 for the td-i-all p-value). The
  # transform is the one the product itself reports: the native rsa3 envelope
  # carries preadjustment$log = TRUE, the native rsa0 envelope FALSE.
  expect_true(isTRUE(auto$output$preadjustment$log),
              info = "rsa3 is estimated on the log scale")
  expect_false(isTRUE(stock$output$preadjustment$log),
              info = "rsa0 is estimated on the reported scale")
  # Use the reference's TsData.log() before replaying its diagnostic. A
  # one-ulp difference from R's log can move the re-estimated F by 1.10e-7.
  java_log <- function(x) {
    series <- rjd3toolkit:::.r2jd_tsdata(x)
    transformed <- rJava::.jcall(series, "Ljdplus/toolkit/base/api/timeseries/TsData;", "log")
    as.numeric(rjd3toolkit:::.jd2r_tsdata(transformed))
  }
  sa3 <- jd3$result$components$sa
  i3 <- jd3$result$components$i
  bridge <- rkalos::native_residual_trading_days_tests(java_log(sa3), java_log(i3),
            as.integer(stats::start(sa3)[1L]), as.integer(stats::start(sa3)[2L]))
  for (nm in c("td-sa-all", "td-i-all")) {
    live <- ud3[[paste0("diagnostics.", nm)]]
    expect_true(rel(live$value, bridge[[nm]]$value) < 1e-12, info = paste(nm, "F bridge"))
    expect_true(rel(live$pvalue, bridge[[nm]]$pvalue) < 1e-12, info = paste(nm, "p bridge"))
  }
  # Apply the native attach's transform to the reference components to
  # measure cross-backend agreement at the same log implementation.
  native_log_bridge <- rkalos::native_residual_trading_days_tests(
    log(as.numeric(sa3)), log(as.numeric(i3)),
    as.integer(stats::start(sa3)[1L]), as.integer(stats::start(sa3)[2L]))
  mn3 <- persephone3:::diagnostic_metrics(auto0)
  for (key in c("td_sa_all", "td_sa_f", "td_i_all")) {
    reference <- native_log_bridge[[if (key == "td_i_all") "td-i-all" else "td-sa-all"]]
    expect_true(near(mn3[[key]]$statistic, reference$value),
                info = paste0("rsa3 ", key, " statistic"))
    expect_true(near(mn3[[key]]$pvalue, reference$pvalue),
                info = paste0("rsa3 ", key, " pvalue"))
  }
  # Convention guard (keeps the parity above from being a coincidence of
  # scale): the OLD attach read the DELIVERED LEVELS components, and the
  # primitive on the live fit's own levels components sits 6.4e-01 away from
  # the shipped value (measured; 3.55903611041 vs 2.91929946792). A silent
  # revert of either convention fails this pin.
  lev3 <- rkalos::native_residual_trading_days_tests(as.numeric(sa3), as.numeric(i3),
            as.integer(stats::start(sa3)[1L]), as.integer(stats::start(sa3)[2L]))
  expect_true(abs(auto0$output$diagnostics$td.ftest.sa$value -
                    lev3[["td-sa-all"]]$value) > 0.05,
              info = "the attach feeds working-scale components, not the levels ones")
  # Both fits classify the TD effect the same way at 0.05, the level the quality
  # report column and the dashboard actually serve.
  expect_identical(auto$generateQrTable()[["Residual.TD.Effect"]],
                   jd3$generateQrTable()[["Residual.TD.Effect"]])
  expect_identical(auto$generateQrTable()[["Residual.TD.Effect"]], "Yes")

  # --- M12 default-class parity at the aligned template horizons ------------
  # Budget-free statements only (classification equality + the
  # horizon-invariant residual bundle). The F VALUES at the default horizons
  # are measured, recorded and reported -- deliberately NOT asserted at the
  # 2e-8*(1+|ref|) convention, which the zero-horizon-qualified layer above
  # keeps at full strength: at forecast = 12 the rjd3 tables move by
  # 2.22e-07 (d11final max abs) between the JVM's own two math domains, so
  # maTest's amplified F cannot satisfy the convention in the default domain
  # against ANY reference (rjd3's own cross-domain td-sa gap 1.33e-07 exceeds
  # the native-vs-rjd3 gap 1.06e-07 by 25%). Stop-and-report tuples:
  #   td-sa F: native 2.8406525858195382 | rjd3 default-domain 2.8406524797952204
  #            | rjd3 bridge-domain 2.8406526123323372
  #   |d| default 1.06e-07 (band 7.68e-08) | bridge 2.65e-08 (inside)
  #   td-sa p: native 0.012278267499684494, rjd3 default 0.012278270259159674
  #            (|d| 2.76e-09, inside band)
  #   td-i  F: |d| 4.03e-09 (band 7.11e-08, inside)
  # The td-i-all p DEFINITIONAL bridge pin (rel 1e-12) measures 1.39e-12 at
  # the default horizons (F rel 2.61e-13 amplified through the F CDF) for the
  # same reason; the pin stays where it was qualified (fc0, measured
  # <= 8.9e-16). Both lanes keep classifying the effect at 0.05 below. The
  # residual bundle (preprocessing stage, horizon-invariant by construction)
  # matches within the file's own scaled convention: measured max abs
  # 3.02e-09 against a band of >= 2e-8 (bit-exact only in the bridge math
  # domain, where the qualified captures were taken).
  jd3d <- perX13(AirPassengers, "rsa3", backend = "rjd3")
  jd3d$run()
  ud3d <- jd3d$output$user_defined
  expect_true(all(abs(as.numeric(r$tsres) - as.numeric(ud3d$residuals.tsres)) <=
                    2e-8 * (1 + abs(as.numeric(ud3d$residuals.tsres)))),
              info = "residuals are horizon-invariant within the file convention")
  expect_identical(auto$generateQrTable()[["Residual.TD.Effect"]],
                   jd3d$generateQrTable()[["Residual.TD.Effect"]])
  message(sprintf(paste0("rsa3 default-vs-default (both lanes at template default ",
      "fc=-1): td-sa F native %.11f jvm %.11f |d| %.3g (2e-8 band %.3g, NOT asserted, ",
      "see block comment); td-i F |d| %.3g"),
      auto$output$diagnostics$td.ftest.sa$value, ud3d[["diagnostics.td-sa-all"]]$value,
      abs(auto$output$diagnostics$td.ftest.sa$value - ud3d[["diagnostics.td-sa-all"]]$value),
      2e-8 * (1 + ud3d[["diagnostics.td-sa-all"]]$value),
      abs(auto$output$diagnostics$td.ftest.i$value - ud3d[["diagnostics.td-i-all"]]$value)))

  # --- rsa2c: the outlier-fold template vs the live JVM (m30 OPEN closure) ---
  # CLOSED (2026-11-29, rkalos 9041/eb19829; native-side wiring, fold witness
  # and tuple pins live unguarded above). The rsa2c X-11 spec runs WITHOUT a
  # forecast extension, so -- unlike the rsa3 default-class block above -- the
  # JVM's own td words move only 8.6e-10 (sa F) / 3.78e-09 (i F) between the
  # two math domains (measured probe pair: bridge 1.3898108243501468 /
  # 0.2230447794069747 and 0.9162413250026421 / 0.48535056939978694,
  # bit-for-bit the published reference and the m31/m32 capture domain;
  # default 1.3898108252125576 / 0.22304477906346459 and 0.91624132122533242 /
  # 0.48535057208251409). The margins below are therefore the m31-class
  # BRIDGE-domain input-conditioning margins (sa F 3.57e-08 / sa p 1.42e-08
  # at the published words -- the rkalos 9041 suite pins those against its
  # stored capture at 4e-08 / 1.5e-08) plus this block's live DEFAULT-domain
  # JVM movement, MEASURED here at 3.65e-08 / 1.45e-08 / 3.78e-09 / 2.68e-09
  # -- class-2 tuples with ~10% headroom, NOT the 2e-8 convention floor.
  jd2c <- perX13(AirPassengers, "rsa2c", backend = "rjd3")
  jd2c$run()
  ud2c <- jd2c$output$user_defined
  mn2c <- persephone3:::diagnostic_metrics(fit2c)
  mj2c <- persephone3:::diagnostic_metrics(jd2c)
  for (key in c("td_sa_all", "td_sa_f", "td_i_all")) {
    expect_true(near(mn2c[[key]]$statistic, mj2c[[key]]$statistic),
                info = paste0("rsa2c ", key, " statistic"))
    expect_true(near(mn2c[[key]]$pvalue, mj2c[[key]]$pvalue),
                info = paste0("rsa2c ", key, " pvalue"))
  }
  expect_true(abs(td2c$td.ftest.sa$value - ud2c[["diagnostics.td-sa-all"]]$value) <= 4e-8,
              info = "rsa2c td-sa F within the measured JVM class margin")
  expect_true(abs(td2c$td.ftest.sa$pvalue - ud2c[["diagnostics.td-sa-all"]]$pvalue) <= 1.6e-8,
              info = "rsa2c td-sa p within the measured JVM class margin")
  expect_true(abs(td2c$td.ftest.i$value - ud2c[["diagnostics.td-i-all"]]$value) <= 4.2e-9,
              info = "rsa2c td-i F within the measured JVM class margin")
  expect_true(abs(td2c$td.ftest.i$pvalue - ud2c[["diagnostics.td-i-all"]]$pvalue) <= 3.1e-9,
              info = "rsa2c td-i p within the measured JVM class margin")
  # Both lanes classify the TD effect the same way at 0.05 -- and the fix
  # moves the native p from 0.908 (defect input) to 0.223 without crossing
  # the gate, the display-semantics statement of the m31 dossier.
  expect_identical(fit2c$generateQrTable()[["Residual.TD.Effect"]],
                   jd2c$generateQrTable()[["Residual.TD.Effect"]])
  expect_identical(jd2c$generateQrTable()[["Residual.TD.Effect"]], "No")
  message(sprintf(paste0("rsa2c td.ftest JVM parity (live default domain): ",
      "native sa %.16f / %.17g | jvm sa %.16f / %.17g |d| %.3g / %.3g; ",
      "native i %.17g / %.17g | jvm i %.17g / %.17g |d| %.3g / %.3g"),
      td2c$td.ftest.sa$value, td2c$td.ftest.sa$pvalue,
      ud2c[["diagnostics.td-sa-all"]]$value, ud2c[["diagnostics.td-sa-all"]]$pvalue,
      abs(td2c$td.ftest.sa$value - ud2c[["diagnostics.td-sa-all"]]$value),
      abs(td2c$td.ftest.sa$pvalue - ud2c[["diagnostics.td-sa-all"]]$pvalue),
      td2c$td.ftest.i$value, td2c$td.ftest.i$pvalue,
      ud2c[["diagnostics.td-i-all"]]$value, ud2c[["diagnostics.td-i-all"]]$pvalue,
      abs(td2c$td.ftest.i$value - ud2c[["diagnostics.td-i-all"]]$value),
      abs(td2c$td.ftest.i$pvalue - ud2c[["diagnostics.td-i-all"]]$pvalue)))

  # TRAMO-SEATS: the reference field reads
  # SeatsResults.getInitialComponents() (SA and Irregular, Value), which rjd3
  # publishes on the working scale as output$decomposition$stochastics. Bridge
  # pinned at rel 1e-10 (measured <= 2.8e-14).
  jt <- perTramo(AirPassengers, "rsafull", backend = "rjd3")
  jt$run()
  udj <- jt$output$user_defined
  st <- jt$output$decomposition$stochastics
  bridge_t <- rkalos::native_residual_trading_days_tests(st$sa$data, st$i$data,
               as.integer(stats::start(st$sa$data)[1L]),
               as.integer(stats::start(st$sa$data)[2L]))
  for (nm in c("td-sa-all", "td-i-all")) {
    live <- udj[[paste0("diagnostics.", nm)]]
    expect_true(rel(live$value, bridge_t[[nm]]$value) < 1e-10, info = paste("tramo", nm, "F bridge"))
    expect_true(rel(live$pvalue, bridge_t[[nm]]$pvalue) < 1e-10, info = paste("tramo", nm, "p bridge"))
  }
  # Reference parity, numeric and live, on the SEATS route at the existing
  # 2e-8 * (1 + |ref|) convention: the attach pair 1.57867653594 /
  # 1.93578513630 against the live 1.57867658409 / 1.93578513503, measured
  # |dF| 4.8e-08 (band 5.2e-08) and 1.3e-09 (band 5.9e-08), |dp| 1.4e-08 and
  # 2.0e-10. The sa residual is the documented amplification (~1000x) of the
  # tolerance-banded initial SEATS components -- inside the band by
  # construction, deliberately not tightened into a bit claim.
  mt3 <- persephone3:::diagnostic_metrics(tramo)
  mj3t <- persephone3:::diagnostic_metrics(jt)
  for (key in c("td_sa_all", "td_i_all")) {
    expect_true(near(mt3[[key]]$statistic, mj3t[[key]]$statistic),
                info = paste0("tramo rsafull ", key, " statistic"))
    expect_true(near(mt3[[key]]$pvalue, mj3t[[key]]$pvalue),
                info = paste0("tramo rsafull ", key, " pvalue"))
  }
  expect_identical(tramo$generateQrTable()[["Residual.TD.Effect"]],
                   jt$generateQrTable()[["Residual.TD.Effect"]])
  # The additive control that keeps the parity claim above non-vacuous: with no
  # transform in force (tramo rsa0) the initial and final published blocks
  # coincide and the native attach reaches tolerance parity with the live field
  # on the same route -- measured rel 0.0e+00 / 1.3e-13 for the F values,
  # 0.0e+00 / 1.1e-12 for the p-values, well inside the 2e-8 * (1 + |ref|) band.
  tv <- perTramo(AirPassengers, "rsa0", backend = "native")
  tv$run()
  tj <- perTramo(AirPassengers, "rsa0", backend = "rjd3")
  tj$run()
  expect_identical(as.character(tv$output$mode), "additive")
  st0 <- tj$output$decomposition$stochastics
  fin0 <- tj$output$final
  expect_identical(max(abs(as.numeric(st0$sa$data) - as.numeric(fin0$sa$data))), 0)
  expect_true(max(abs(as.numeric(st0$i$data) - as.numeric(fin0$i$data))) < 1e-9)
  mt <- persephone3:::diagnostic_metrics(tv)
  mj0 <- persephone3:::diagnostic_metrics(tj)
  for (key in c("td_sa_all", "td_i_all")) {
    expect_true(near(mt[[key]]$statistic, mj0[[key]]$statistic),
                info = paste0("tramo rsa0 ", key, " statistic"))
    expect_true(near(mt[[key]]$pvalue, mj0[[key]]$pvalue),
                info = paste0("tramo rsa0 ", key, " pvalue"))
  }
  expect_identical(tv$generateQrTable()[["Residual.TD.Effect"]],
                   tj$generateQrTable()[["Residual.TD.Effect"]])
}
