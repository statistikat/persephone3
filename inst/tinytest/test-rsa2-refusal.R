# m33 admission ruling (maintainer, 2026-11-30): rsa2c stands admitted and
# 'rsa2' is DECLINED for the X-13 menu -- it stays a refusal, now a refusal
# WITH a hint. X-13 has no RSA2 preset: the reference (rjd3x13 on the JVM)
# answers the name only through three layers of partial matching
# (match.arg wrapper, rjd3x13's own gate, the JVM's X13Spec.fromString,
# reflection-proven identical() to fromString("rsa2c") -- m30 slice), and the
# TRAMO/SEATS menu legitimately carries its own 'rsa2'. The menus of both
# engines never contained an X-13 'rsa2', so parity means refusing it, not
# aliasing it. The reference backend keeps the reference's match.arg
# semantics (disclosed by fold pin below); the native and exact-match gates
# refuse verbatim and name the true target.
#
# Discriminating pins (verified both ways): on the baseline tree (HEAD) the
# run fails exactly at expectations 5, 6 and 10 — the hint sentences did not
# exist (a first draft matching bare "rsa2c" was caught NON-discriminating,
# because both refusal messages already list the menu containing rsa2c; the
# pins now match the hint's own wording). Nothing here asserts a fit; no
# tolerance or fixture is touched.

chk <- persephone3:::check_template
stl <- persephone3:::sa_templates

# the single-source menus stay exact on both sides (m33 adds nothing)
expect_identical(stl("x13"), c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c"))
expect_false("rsa2" %in% stl("x13"))
expect_true("rsa2" %in% stl("tramoseats"))

# exact gate: the raw name is refused for X-13, never folded, and the refusal
# names the true X-13 target and the TRAMO route
msg <- tryCatch({chk("rsa2", "x13"); "no error"}, error = conditionMessage)
expect_match(msg, "Invalid template 'rsa2'", fixed = TRUE)
expect_match(msg, "is not an X-13 preset", fixed = TRUE)
expect_match(msg, "perTramo", fixed = TRUE)

# unchanged return contract for the exact names on both menus
expect_identical(chk("rsa2c", "x13"), "rsa2c")
expect_identical(chk("rsa2", "tramoseats"), "rsa2")

# native ladder: the qualified-routes refusal carries the same hint; the
# substrings pinned verbatim by test-backend.R and
# test-native-auto-admission.R stay in place ahead of the appended hint
msgn <- tryCatch({persephone3:::backend_default_spec("x13", "rsa2", 12, "native");
                  "no error"}, error = conditionMessage)
expect_match(msgn, "outside the qualified X-13 routes", fixed = TRUE)
expect_match(msgn, "is not an X-13 preset", fixed = TRUE)

# disclosure of the reference-backend fold (NOT an adoption): perX13's rjd3
# path applies match.arg exactly like rjd3x13 does, so on that backend the
# reference's own aliasing behavior is reproduced unchanged
expect_identical(match.arg("rsa2", stl("x13")), "rsa2c")
