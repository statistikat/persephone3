# 21-I stage-3 admission (maintainer ruling (c), 2026-11-28): the pinned
# automatic templates rsa4 and rsa5c are admitted to the native automatic
# backend (rkalos 0.1.0.9039, core 27db83f). This file is the CONSUMER
# admission contract: wiring, honest provenance, in-process determinism,
# presence pins and the shape witness that the trading-day clustering actually
# flows. Landing-bit qualification lives in the frozen kalos calendar-detection
# evidence (kalos/validation/evidence/native/calendar-detection/easter/) and in
# the exact-match-only oracle decision-bit arm at the bottom. The wrapper never
# ships a stripped-calendar rsa4/rsa5c: admission means the FULL template
# semantics run (the CEDM ATD trading-day machine + the EasterDetectionModule
# battery), asserted here by the atd0/eas0 chain records firing.
#
# The narrowed core gate (vendored x13_automatic.cpp): trading_days drives the
# ATD machine (td_clustering 0 = td2 for rsa4, 8 = td7 for rsa5c; leap-year,
# auto-adjust, aicc-diff 0 and the estimation eps at the core's pinned
# defaults, NOT promoted to request data) and easter runs the pinned battery
# (Gregorian, TEST_ADD, candidate durations {1, 8, 15}). The calendar and
# user-variable detectors STAY 21-I deferred (refused verbatim at the core
# gate; the wrapper never sets them) -- the still-refused arm below pins that
# this admission opened ONLY the trading-day + Easter surface.
#
# Decode-table source of truth: the pinned JDemetra+ module state in
# fixtures/native/refusals-m4gap/rspec-rsa4.txt and rspec-rsa5c.txt (the live
# diff rsa4 -> rsa5c is EXACTLY regarima.regression.td.td TD2 -> TD7). Full
# flag-closure audit, divergence bounds and residuals: the admission package
# kalos/docs/item21-stage3-admission-package-2026-11-28.md sections 2-4.
#
# Recorded KNOWN DIVERGENCES (disclosed, pinned as records, never swept):
#   * air/rsa4 borderline AO -- the native replay fires AO(1954-02) on the scan
#     t = -3.9014901208830359 against cv = 3.8898377639404154 (margin 0.0117,
#     0.3 % of cv) and lands AO(1951-05) + AO(1954-02); the live JVM lands
#     AO(1951-05) only. All ATD/EAS bits and paired likelihoods agree within
#     the pinned ulp floors; this is the outlier-side face of dossier risk R1,
#     not a wiring defect (decision-bits.csv rsa4/air row: divergent;
#     rsa5c/air row: exact).
#   * Easter round-flip margin: the rsa5c/tdeff best-sequence -1 -> 0 -> -1
#     keeps raw-AICC margins 2.0876 / 21.0521 / 0.768981; the 0.768981 shape is
#     pinned by exact event-stream replay, NOT by corpus agreement, and no
#     wrapper bit is asserted on it here.
local({
  cap <- persephone3:::backend_capabilities("native")
  expect_identical(cap$native_x13_fit_automatic, TRUE)
})

# --- construction: rsa4/rsa5c now CONSTRUCT (retired honesty pin) -----------
rsa4 <- local({ o <- perX13(AirPassengers, "rsa4", backend = "native"); o$run(); o })
rsa5c <- local({ o <- perX13(AirPassengers, "rsa5c", backend = "native"); o$run(); o })
rsa3 <- local({ o <- perX13(AirPassengers, "rsa3", backend = "native"); o$run(); o })

local({
  for (nm in c("rsa4", "rsa5c")) {
    spec <- get(nm)$specification$parameters
    expect_true(inherits(spec, "persephone_native_auto_spec"),
                info = paste(nm, "constructs as an automatic native spec"))
    expect_identical(spec$template, nm)
    expect_identical(spec$forecast, -1L)
    expect_identical(spec$backcast, 0L)
  }
  # A template outside the admission still refuses, naming the qualified routes.
  msg <- tryCatch({perX13(AirPassengers, "rsa5b", backend = "native"); "no error"},
                  error = conditionMessage)
  expect_match(msg, "outside the qualified X-13 routes", fixed = TRUE)
  expect_match(msg, "No Java fallback", fixed = TRUE)
})

# --- fit: available, honest provenance, the template horizons ---------------
local({
  for (nm in c("rsa4", "rsa5c")) {
    res <- get(nm)$result
    expect_identical(res$status$code, "success", info = paste(nm, "fits"))
    expect_identical(res$backend, "native")
    expect_true(inherits(res, "persephone_native_automatic_fit"))
    expect_identical(res$provenance$decode_template, nm)
    expect_true(isTRUE(res$provenance$automatic))
    expect_identical(res$provenance$sigma_provenance, "legacy (default)")
    expect_identical(res$provenance$mode_requested, "additive")
    expect_identical(res$provenance$mode_effective, "multiplicative")
    expect_identical(res$provenance$effective_backcast, 0L)
    expect_identical(res$provenance$effective_forecast, 12L)
  }
})

# --- fingerprint: template-visible extended canonical, determinism ----------
local({
  fp <- function(o) o$result$provenance$request_fingerprint
  expect_match(fp(rsa4), "^[0-9a-f]{8}-[0-9a-f]{8}$")
  expect_match(fp(rsa5c), "^[0-9a-f]{8}-[0-9a-f]{8}$")
  # rsa3 carries no detector keys and keeps its pre-admission canonical text;
  # the three automatic templates are mutually distinct, and td2 (0) vs td7
  # (8) are visible through the extended rsa4/rsa5c canonical text.
  expect_false(identical(fp(rsa4), fp(rsa3)), info = "rsa4 fingerprint is template+td2 visible")
  expect_false(identical(fp(rsa5c), fp(rsa3)), info = "rsa5c fingerprint is template+td7 visible")
  expect_false(identical(fp(rsa4), fp(rsa5c)), info = "td2 and td7 clusterings are distinct")
  again <- perX13(AirPassengers, "rsa4", backend = "native"); again$run()
  expect_identical(again$result$provenance$request_fingerprint, fp(rsa4))
  expect_identical(again$result$components, rsa4$result$components)
})

# --- ATD + EAS machine records fire (never a stripped-calendar fit) ---------
local({
  chain_stages <- function(o) vapply(o$result$chain, function(s) s$stage, character(1))
  regtest_tstats <- function(o) {
    for (s in o$result$chain) if (!is.null(s$regtest)) return(length(s$regtest$tstats))
    NA_integer_
  }
  outlier_positions <- function(o) {
    pos <- integer(0)
    for (s in o$result$chain) if (!is.null(s$outliers))
      pos <- c(pos, as.integer(s$outliers$decisions$position))
    pos
  }
  for (nm in c("rsa4", "rsa5c")) {
    st <- chain_stages(get(nm))
    expect_true("atd0" %in% st, info = paste(nm, "ATD trading-day machine record is delivered"))
    expect_true("eas0" %in% st, info = paste(nm, "Easter battery record is delivered"))
  }
  # rsa3 (no detectors) carries neither machine record.
  st3 <- chain_stages(rsa3)
  expect_false("atd0" %in% st3); expect_false("eas0" %in% st3)
  # clustering flows: the td2 (rsa4) and td7 (rsa5c) requests leave DIFFERENT
  # regression-test shapes on the same series (the rkalos slice-2 witness at
  # the raw layer; inert clustering would make them identical).
  expect_identical(regtest_tstats(rsa4), 5L)
  expect_identical(regtest_tstats(rsa5c), 8L)
  # Outlier decisions on AirPassengers (position 29 = 1951-05, 62 = 1954-02):
  # AO(1951-05) is the shared >= 0.1-margin decision both templates and the
  # live JVM land. AO(1954-02) lands for rsa4 only (the disclosed borderline,
  # t = -3.90149 vs cv = 3.88984); its ABSENCE for rsa5c matches the JVM
  # (decision-bits rsa5c/air is the exact row, native_n_outliers = 1).
  p4 <- outlier_positions(rsa4); p5 <- outlier_positions(rsa5c)
  expect_true(29L %in% p4, info = "AO(1951-05) present (rsa4, shared with the JVM)")
  expect_true(29L %in% p5, info = "AO(1951-05) present (rsa5c, shared with the JVM)")
  expect_true(62L %in% p4, info = "the recorded borderline AO(1954-02) lands (rsa4)")
  expect_false(62L %in% p5, info = "AO(1954-02) stays out under td7 (rsa5c, = JVM)")
})

# --- decision bits (native) on the AirPassengers shape ----------------------
# Frozen reference: decision-bits.csv rsa4/rsa5c air rows -- native orders
# 0 1 0 0 1 1, log TRUE. (rsa3 selects 0 1 1 0 1 1: the detectors change the
# regression and the model order follows -- a real template delta, pinned.)
local({
  ord <- function(res) { m <- res$provenance$model
    expect_true(m$log, info = "log selected on air")
    c(m$p, m$d, m$q, m$bp, m$bd, m$bq) }
  expect_identical(ord(rsa4$result), c(0L, 1L, 0L, 0L, 1L, 1L))
  expect_identical(ord(rsa5c$result), c(0L, 1L, 0L, 0L, 1L, 1L))
  expect_identical(ord(rsa3$result), c(0L, 1L, 1L, 0L, 1L, 1L))
})

# --- finiteness / consistency of the admitted envelopes ---------------------
local({
  for (nm in c("rsa4", "rsa5c")) {
    o <- get(nm); comp <- o$result$components
    expect_identical(length(as.numeric(o$adjusted)), length(as.numeric(AirPassengers)))
    expect_true(all(is.finite(as.numeric(o$adjusted))))
    for (f in c("t", "s", "i")) expect_true(all(is.finite(as.numeric(comp[[f]]))),
                                            info = paste(nm, f, "finite"))
    expect_identical(as.integer(stats::frequency(o$adjusted)), 12L)
    expect_identical(unserialize(serialize(o$result, NULL)), o$result)
  }
})

# --- the calendar / user-variable detectors stay 21-I deferred --------------
# The admission opened ONLY trading_days + easter. A direct request that sets a
# still-deferred detector answers the verbatim core status, so the wrapper can
# never smuggle a calendar-detector fit past the core gate.
local({
  refused <- rkalos::native_x13_fit_automatic(
    series = stats::ts(as.numeric(AirPassengers), start = c(1949, 1), frequency = 12),
    transform = list(aicc = -2),
    automodel = list(max_d = 2L, max_bd = 1L, ub1 = 1 / 1.0309278350515465,
                     ub2 = 1 / 1.1363636363636365, cancel = 0.1, precision = 1e-7,
                     models_count = 5L, max_p = 2L, max_q = 2L, max_bp = 1L, max_bq = 1L,
                     balanced = FALSE, mixed = TRUE, accept_white_noise = FALSE, eps = 1e-7),
    outliers = list(used = TRUE, types = c("AO", "LS", "TC"), span = NULL,
                    max_round = 30L, max_outliers = 30L, tcrate = 0.7),
    ami = list(precision = 1e-7, mean_precision = 1e-5, va = 0, reduce_va = 0.14286,
               ljung_box_limit = 0.95, check_mu = TRUE, accept_airline = FALSE, ur_limit = 0.95),
    regression = list(mean_test_initial = 1.96, mean_test_final = 1, tsig = 1),
    sigma = "legacy", lower_sigma = 1.5, upper_sigma = 2.5, msr_policy = "jdplus",
    mode = "additive", backcast = 0L, forecast = -1L,
    calendar = TRUE, trading_days = TRUE, easter = TRUE, td_clustering = 0L)
  expect_identical(refused$status,
    "unsupported:x13 automatic fit defers calendar/easter/TD/user detection (21-I)")
})

# --- recorded known-divergence constants (documentation, never swept) -------
local({
  expect_equal(3.9014901208830359 - 3.8898377639404154, 0.01165235694262048,
               tolerance = 1e-12, info = "air/rsa4 borderline AO margin (0.3 % of cv) recorded")
})

# --- oracle decision-bit arm vs the live JVM (exact-match row only) ---------
# rsa5c/air is an EXACT native-vs-JVM decision-bit match (every ATD/EAS margin
# above the 0.1 floor; decision-bits.csv row exact). rsa4/air is the disclosed
# borderline-AO divergence and is NOT pinned against the JVM here. Live-JVM
# decision-bit comparisons follow the default-math-domain convention
# (test-native-td-parity.R); the skipped native lane has no rjd3x13.
if (requireNamespace("rjd3x13", quietly = TRUE) &&
    persephone3:::oracle_domain_allows("default", "test-native-auto-admission.R")) {
  local({
    jvm <- rjd3x13::x13_fast(AirPassengers, spec = rjd3x13::x13_spec("rsa5c"))
    d <- jvm$preprocessing$description
    # rjd3 delivers each ARIMA slot as NULL or a value/type matrix (one
    # parameter per column); the parameter count is the column count.
    n_coef <- function(x) if (is.null(x)) 0L else
      if (!is.null(dim(x))) as.integer(ncol(x)) else length(x)
    jvm_orders <- c(n_coef(d$arima$phi), as.integer(d$arima$d), n_coef(d$arima$theta),
                    n_coef(d$arima$bphi), as.integer(d$arima$bd), n_coef(d$arima$btheta))
    m <- rsa5c$result$provenance$model
    expect_identical(c(m$p, m$d, m$q, m$bp, m$bd, m$bq), jvm_orders,
                     info = "rsa5c/air decision bits agree with the live JVM (exact row)")
    expect_identical(m$log, isTRUE(d$log), info = "log decision agrees")
    # Live-JVM witness for the admitted detectors landing on air (recorded
    # here; the native side exposes the same facts only as the atd0/eas0
    # machine records + chain scalars): the JVM regression carries six
    # working-day coefficients (the td7 clustering), easter, and exactly the
    # one outlier the native rsa5c lands (AO(1951-05); the decision-bits
    # exact row, native_n_outliers = 1). rjd3 delivers each named variable
    # once, its coefficients as rows of `coef`.
    vnames <- vapply(d$variables, function(v) v$name, character(1))
    vtypes <- vapply(d$variables, function(v) v$type, character(1))
    td_rows <- sum(vapply(d$variables[vtypes == "TD"], function(v) nrow(v$coef), integer(1)))
    expect_identical(td_rows, 6L, info = "td7 lands six working-day coefficients on the JVM")
    expect_identical(sum(vtypes == "EASTER"), 1L, info = "easter lands on the JVM")
    expect_identical(vnames[vtypes == "AO"], "AO (1951-05-01)",
                     info = "the JVM outlier decision pairs with the native rsa5c position-29 pin")
  })
}
