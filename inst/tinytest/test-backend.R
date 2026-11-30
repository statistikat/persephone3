# The native capability and value contracts must work without rjd3 or Java.
message("Test backend selection and serializable contracts")

local({
  old <- options(persephone.backend = NULL)
  on.exit(options(old))
  resolve <- persephone3:::resolve_backend
  # M7 default-backend cutover (item 27, decision 397cfe8, 2026-11-25): the
  # unset default is "native"; both engines still resolve explicitly.
  expect_identical(resolve(), "native")
  expect_identical(resolve("rjd3"), "rjd3")
  expect_identical(resolve("native"), "native")
  options(persephone.backend = "native")
  expect_identical(resolve(), "native")
  options(persephone.backend = "rjd3")
  expect_identical(resolve(), "rjd3")
  expect_error(resolve("r"), "exactly")
  expect_error(resolve(c("rjd3", "native")), "exactly")
  expect_error(resolve(NA_character_), "exactly")

  java_packages <- c("rJava", "rjd3jars", "rjd3toolkit", "rjd3x13",
                     "rjd3tramoseats", "RProtoBuf")
  before <- sort(intersect(loadedNamespaces(), java_packages))
  capability <- backend_capabilities("native", "x13")
  expect_identical(capability$methods, "x13")
  expect_true(capability$native_x13_fit_automatic)
  tramo <- backend_capabilities("native", "tramoseats")
  expect_identical(tramo$methods, "tramoseats")
  expect_identical(tramo$tramo_seats_fit$templates, c("RSA0", "RSA1", "RSA2", "RSA3", "RSA4", "RSA5", "RSAfull"))
  expect_false(tramo$native_x13_fit_restricted)
  expect_false(tramo$native_x13_fit_automatic)
  expect_identical(capability$fit, FALSE)
  expect_identical(capability$status, "unimplemented")
  expect_identical(capability$runtime_checked, FALSE)
  expect_identical(sort(intersect(loadedNamespaces(), java_packages)), before)
  expect_error(backend_capabilities("native", "x1"), "exactly")
  expect_identical(capability$estimated_x13_fit$templates, c("RSA0", "RSA1", "RSA2c"))
  expect_null(tramo$estimated_x13_fit)
  stock <- persephone3:::backend_default_spec("x13", "rsa0", 12, "native")
  expect_true(inherits(stock, "persephone_native_estimated_spec"))
  # 21-I stage-3 admission (ruling (c), 2026-11-28): rsa4/rsa5c are admitted
  # automatic templates. Presence pins replace the retired honesty pin here
  # (previously expect_error(..., "does not yet implement specification
  # construction") via the automatic_fit.deferred refusal).
  rsa4_auto_spec <- persephone3:::backend_default_spec("x13", "rsa4", 12, "native")
  expect_true(inherits(rsa4_auto_spec, "persephone_native_auto_spec"))
  expect_identical(rsa4_auto_spec$template, "rsa4")
  rsa5c_auto_spec <- persephone3:::backend_default_spec("x13", "rsa5c", 12, "native")
  expect_true(inherits(rsa5c_auto_spec, "persephone_native_auto_spec"))
  expect_identical(rsa5c_auto_spec$template, "rsa5c")
  # The qualified automatic templates (rsa3, rsa4, rsa5c) share the pinned
  # automatic constructor (capabilities()$native_x13_fit_automatic gate);
  # templates outside the admission still refuse naming the qualified routes.
  native_auto_spec <- persephone3:::backend_default_spec("x13", "rsa3", 12, "native")
  expect_true(inherits(native_auto_spec, "persephone_native_auto_spec"))
  expect_error(persephone3:::backend_default_spec("x13", "rsa5", 12, "native"),
               "outside the qualified X-13 routes")
  expect_error(persephone3:::backend_fit(AirPassengers, list(), method = "x13", backend = "native"),
               "No Java fallback")
  expect_error(persephone3:::backend_update_spec(list(), "x13", 12, list(), "native"),
               "specification updates")

  spec <- persephone3:::new_backend_spec("x13", template = NULL,
                                        frequency = 12, parameters = list(), backend = "native")
  expect_inherits(spec, "persephone_spec")
  expect_identical(spec$schema_version, 1L)
  expect_identical(spec$template, NULL)
  expect_identical(unserialize(serialize(spec, NULL)), spec)
  expect_error(persephone3:::backend_spec_parameters(spec, "tramoseats", "native"), "method")
  expect_error(persephone3:::backend_spec_parameters(spec, "x13", "rjd3"), "backend")
  expect_error(persephone3:::new_backend_spec("x13", frequency = 0, parameters = list()), "frequency")
  expect_error(persephone3:::backend_spec_setter("ar", "x13", "native"), "Unknown specification block")
  expect_error(persephone3:::backend_spec_setter("x11", "tramoseats", "native"), "only")

  # A missing backend result must remain failed, not become a successful fit
  # because a requested specification is available.
  failed <- persephone3:::normalize_backend_result(NULL, "x13", "native", spec, AirPassengers)
  expect_identical(failed$status$code, "failed")
  expect_true(all(failed$availability$state == "not_provided"))
  expect_identical(failed$domain$frequency, 12)
  expect_identical(unserialize(serialize(failed, NULL)), failed)

  # Normalization preserves typed diagnostics without interpreting a category
  # as a numeric p-value; zero is distinct from missing.
  record <- list(user_defined = list(sa = AirPassengers,
                                     "diagnostics.seas-si-combined" = "Present",
                                     "m-statistics.q" = 0,
                                     "residuals.lb" = list(value = 1.2, pvalue = .3)))
  normalized <- persephone3:::normalize_backend_result(record, "x13", "native", spec, AirPassengers)
  expect_identical(normalized$diagnostics[["diagnostics.seas-si-combined"]],
                   list(kind = "category", value = "Present"))
  expect_identical(normalized$diagnostics[["m-statistics.q"]],
                   list(kind = "statistic", value = 0))
  expect_identical(normalized$diagnostics[["residuals.lb"]]$pvalue, .3)
  expect_identical(normalized$raw, record)
  expect_identical(normalized$components$sa, AirPassengers)
  expect_false(inherits(normalized, "JD3_X13_RSLTS"))
})

local({
  short <- stats::window(AirPassengers, end = c(1950, 6))
  for (template in c("rsa0", "rsa1", "rsa2c", "rsa3", "rsa4", "rsa5c")) {
    fit <- perX13(short, template, backend = "native")
    expect_error(fit$run(), "at least 36 observations for three seasonal cycles", info = template)
  }
  fit <- perTramo(short, "rsa0", backend = "native")
  fit$run()
  expect_identical(stats::tsp(fit$adjusted), stats::tsp(short))
  expect_error(perTramo(short, "rsa1", backend = "native")$run(),
               "at least 24 complete finite monthly observations")
})

# The optional adapter is checked against direct calls rather than mock fits.
# Native-only CI runs the contracts above and skips only this reference section.
if (all(vapply(c("rjd3toolkit", "rjd3x13", "rjd3tramoseats"),
               requireNamespace, logical(1), quietly = TRUE))) {
  message("Test rjd3 adapter parity for monthly and quarterly fits")
  short <- stats::window(AirPassengers, end = c(1950, 6))
  for (factory in list(perX13, perTramo)) {
    fit <- factory(short, "rsa0", backend = "rjd3")
    expect_error(fit$run(), "preliminary check requires at least 36 observations")
  }
  for (method in c("x13", "tramoseats")) {
    for (freq in c(12, 4)) {
      series <- if (freq == 12) AirPassengers else stats::aggregate(AirPassengers, nfrequency = 4)
      spec <- persephone3:::backend_default_spec(method, "rsa0", freq, "rjd3")
      requests <- c("y", "sa", "y_f", "y_ef", "residuals.lb", "diagnostics.seas-si-combined")
      adapter <- persephone3:::backend_fit(series, spec, userdefined = requests,
                                           method = method, backend = "rjd3")
      direct_fun <- getExportedValue(paste0("rjd3", method), paste0(method, "_fast"))
      reference <- direct_fun(series, spec = spec, userdefined = requests)
      expect_equal(adapter, reference)
      canonical <- persephone3:::normalize_backend_result(adapter, method, "rjd3", spec, series)
      expect_identical(canonical$components$sa, reference$user_defined$sa)
      expect_identical(canonical$forecasts$points$y, reference$user_defined$y_f)
      expect_identical(canonical$forecasts$standard_errors$y, reference$user_defined$y_ef)
      expect_identical(canonical$backend, "rjd3")
      expect_identical(canonical$specification$parameters, spec)
      expect_identical(unserialize(serialize(canonical, NULL)), canonical)
      expect_identical(canonical$status$code, "success")
      # Effective-horizon echo (M12/P3, 2026-11-27; TRAMO arm re-grounded
      # 2026-11-29, m28-p3echo): the reference-backend envelope exposes the
      # same effective_backcast/effective_forecast pair the native automatic
      # envelope publishes. The rsa0 template measures x11.nfcasts = -1 /
      # x11.nbcasts = 0 (this lane's live survey): one year of forecasts at
      # the series frequency for x13. The former sentence "TRAMO-SEATS
      # horizons are engine-automatic and echo nothing" retired with rkalos
      # 0.1.0.9040 FOR THE NATIVE LANE -- the kernel echo pair now travels
      # through normalize_native_tramo_result verbatim (positive presence and
      # value pins in test-native-tramoseats*.R). For THIS JVM lane the
      # absence remains the honest, re-verified state: the live probe (scratch
      # m28-p3echo-probe-jvm) walks the whole rjd3 tramoseats result tree and
      # finds no effective-horizon node -- only the seats.nfcasts/nbcasts
      # REQUEST on the caller's spec -- so both names must stay NULL here.
      if (method == "x13") {
        expect_identical(canonical$provenance$effective_backcast, 0L)
        expect_identical(canonical$provenance$effective_forecast, as.integer(freq))
      } else {
        expect_null(canonical$provenance$effective_backcast)
        expect_null(canonical$provenance$effective_forecast)
      }
    }
    updated <- persephone3:::backend_update_spec(spec, method, 4,
                                                list(transform.fun = "None"), "rjd3")
    expect_equal(updated, rjd3toolkit::set_transform(spec, fun = "None"))
  }
  xspec <- persephone3:::backend_default_spec("x13", "rsa3", 12, "rjd3")
  expect_error(persephone3:::backend_fit(AirPassengers, xspec,
                                        method = "tramoseats", backend = "rjd3"), "method")
  expect_error(persephone3:::backend_update_spec(xspec, "x13", 12,
                                                list(unknown.parameter = 1), "rjd3"), "Unknown specification block")

  message("Test R6 backend provenance, stale state and hierarchy dispatch")
  local({
    # Option-mechanism probe (M7 cutover decision 397cfe8): construction below
    # is driven by the explicitly set option in this scope, never by the unset
    # default, so the cutover does not change this block.
    old <- options(persephone.backend = "rjd3")
    on.exit(options(old))
    object <- perX13(AirPassengers, "rsa0")
    expect_identical(object$backend, "rjd3")
    expect_inherits(object$specification, "persephone_spec")
    options(persephone.backend = "native")
    # Stage-3 admission presence pin (ruling (c)): rsa4 now CONSTRUCTS through
    # the native automatic route (the retired pin expected the deferral
    # refusal); rsa5 remains outside the qualified X-13 routes.
    admitted <- perX13(AirPassengers, "rsa4")
    expect_identical(admitted$backend, "native")
    expect_true(inherits(admitted$specification$parameters, "persephone_native_auto_spec"))
    expect_identical(admitted$specification$parameters$template, "rsa4")
    expect_error(perX13(AirPassengers, "rsa5"), "outside the qualified X-13 routes")
    object$run()
    expect_identical(object$backend, "rjd3")
    expect_identical(object$result$backend, "rjd3")
    expect_false(object$is_stale)
    fitted_spec <- object$result$specification$parameters
    object$updateParams(transform.fun = "Log")
    expect_true(object$is_stale)
    expect_identical(object$result$specification$parameters, fitted_spec)
    object$run()
    expect_false(object$is_stale)
    restored <- unserialize(serialize(object, NULL))
    expect_identical(restored$backend, "rjd3")
    expect_equal(restored$result, object$result)
    restored$run()
    expect_equal(restored$output, object$output)

    hierarchy <- perHts(a = object, b = AirPassengers / 2,
                        method = "x13", template = "rsa0", backend = "rjd3")
    hierarchy$run()
    expect_identical(hierarchy$backend, "rjd3")
    expect_true(all(vapply(hierarchy$components, function(x) x$backend == "rjd3", logical(1))))
    expect_identical(hierarchy$result$backend, "rjd3")
    expect_identical(hierarchy$result$components$sa, hierarchy$adjustedDirect)
    expect_identical(hierarchy$specification$parameters, hierarchy$paramsDirect)
  })
} else {
  message("Skipping only optional rjd3 reference-adapter tests: dependencies unavailable")
}

# Normalization must not label monthly data with a quarterly specification.
local({
  spec <- persephone3:::new_backend_spec("x13", frequency = 4,
                                        parameters = list(), backend = "native")
  expect_error(persephone3:::normalize_backend_result(
    list(user_defined = list(sa = AirPassengers)), "x13", "native", spec, AirPassengers),
    "Specification frequency")
})
