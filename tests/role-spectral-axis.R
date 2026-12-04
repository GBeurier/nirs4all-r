# Spectral axes of generic n4m role recipes. The resampler, the axis unit
# conversion and splice correction take the `axis` fit input and publish the
# coordinates they keep and produce (Methods n4m/estimator.h,
# n4m_estimator_fit_result). The SDK declares the input axis and its unit,
# checks them against those owner entries and against the calibration unit
# the pipeline records (owner state, typed fit, typed feature names), on the
# fitted and on the imported pipeline, and refuses a mismatch or a unit it
# cannot verify. Every expected coordinate comes from the same n4m method
# fitted alone.
library(nirs4all)

refused <- function(expr, pattern, label) {
  error <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  if (!inherits(error, "error") || !grepl(pattern, conditionMessage(error), fixed = TRUE))
    stop(sprintf("%s: expected an error matching '%s', got: %s", label, pattern,
                 if (inherits(error, "error")) conditionMessage(error) else "no error"),
         call. = FALSE)
}
step <- function(id, params) list(class = paste0("n4m:", id), params = params)
ridge <- step("models.regularized.ridge", list(alpha = 0.125))
replayed <- function(fitted)
  nirs4all_import_trained_pipeline(nirs4all_export_trained_pipeline(fitted))

nm <- c(975, 1200, 1640, 2115, 2450)
cm <- c(4000, 4400, 5450, 6200, 6600)
X <- outer(seq_len(12L), seq_len(5L), function(i, j) sin(i * j / 5) + i / (j + 3))
y <- X[, 2L] - 0.3 * X[, 5L]
X_new <- X[c(3L, 1L, 7L), , drop = FALSE] + 0.25
conversion <- list(pipeline = list(
  step("preprocessing.resampling.axis_unit_conversion",
       list(source_unit = "nm", target_unit = "cm-1", spectral_density = FALSE)), ridge))
resampler <- list(pipeline = list(
  step("preprocessing.resampling.resampler",
       list(target_wavelengths = c(4050, 5000, 5900), method = "linear", bounds_error = TRUE)),
  ridge))

# Declarations are checked before any fit.
refused(nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = nm)),
        "needs its declared axis_unit", "axis without unit")
refused(nirs4all_fit_role_recipe(conversion, X, y, axis_unit = "nm"),
        "axis fit input, which is missing", "unit without axis")
refused(nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = nm[-1L]),
                                 axis_unit = "nm"),
        "vector of 5 finite numeric coordinates", "short axis")
refused(nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = c(nm[-5L], NaN)),
                                 axis_unit = "nm"),
        "finite numeric coordinates", "non-finite axis")

# An n4m without per-step fit results or without fitted spectral coordinates
# cannot verify an axis: the typed fit is refused, untyped use is unchanged.
reader <- "n4m_role_pipeline_fit_result" %in% getNamespaceExports("n4m")
probe <- n4m::n4m_fit_result(n4m::n4m_estimator_fit(
  n4m::n4m_axis_unit_conversion("nm", "cm-1"), X, axis = nm))
if (!reader || is.null(probe$fit_axis)) {
  refused(nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = nm),
                                   axis_unit = "nm"),
          if (reader) "cannot be verified" else "n4m_role_pipeline_fit_result",
          "n4m without typed spectral axes")
  untyped <- nirs4all_fit_role_recipe(list(pipeline = list(ridge)), X, y)
  stopifnot(identical(nirs4all_predict(replayed(untyped), X_new),
                      nirs4all_predict(untyped, X_new)))
  message("n4m ", n4m::n4m_version(), if (reader) " publishes no fitted spectral coordinates" else
          " has no n4m_role_pipeline_fit_result()", "; the typed-axis checks are skipped")
  quit(save = "no", status = 0L)
}

# Unit conversion: coordinates and unit from the owner; its state records the
# calibration unit, so the imported pipeline verifies it too.
fitted <- nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = nm),
                                   axis_unit = "nm")
owner <- n4m::n4m_fit_result(n4m::n4m_estimator_fit(
  n4m::n4m_axis_unit_conversion("nm", "cm-1", FALSE), X, axis = nm))
cold <- replayed(fitted)
for (coordinates in list(fitted$spectral_axis, nirs4all_spectral_axis(fitted, nm, "nm"),
                         nirs4all_spectral_axis(cold, nm, "nm"))) {
  stopifnot(inherits(coordinates, "nirs4all_spectral_axis"),
            identical(coordinates$output$values, as.double(owner$axis)),
            identical(coordinates$output$unit, "cm-1"), identical(owner$axis_unit, "cm-1"),
            identical(coordinates$input, list(values = nm, unit = "nm")),
            identical(coordinates$width, 5L), identical(coordinates$defined_by, 1L),
            identical(coordinates$steps$basis, "owner_axis"),
            identical(coordinates$steps$fit_axis_unit, "nm"),
            isTRUE(coordinates$steps$fit_axis_verified))
}
stopifnot(identical(fitted$spectral_axis$unit_basis, c("owner", "fit_declaration")),
          identical(nirs4all_spectral_axis(cold, nm, "nm")$unit_basis, "owner"))
# Independent witness: 1e7 / wavelength (nm) is the wavenumber (cm-1).
stopifnot(isTRUE(all.equal(sort(fitted$spectral_axis$output$values), sort(1e7 / nm),
                           tolerance = 1e-12)))
stopifnot(identical(nirs4all_preprocess(cold, X_new), nirs4all_preprocess(fitted, X_new)),
          identical(nirs4all_predict(cold, X_new), nirs4all_predict(fitted, X_new)))
refused(nirs4all_spectral_axis(cold, nm, "cm-1"),
        "declared axis unit 'cm-1' differs from the unit 'nm' required by step 1",
        "conversion unit mismatch after import")
refused(nirs4all_fit_role_recipe(conversion, X, y, fit_inputs = list(axis = nm),
                                 axis_unit = "cm-1"),
        "declared axis unit 'cm-1' differs", "unit mismatch at fit")
shifted <- nm
shifted[3L] <- nm[3L] + 2^-40 * nm[3L]
refused(nirs4all_spectral_axis(cold, shifted, "nm"),
        "declared axis differs from the fit axis kept by step 1", "axis mismatch")
refused(nirs4all_spectral_axis(cold, nm[-1L], "nm"), "vector of 5", "held-out width")
# A retrain keeps the unit its owner state records.
retrained <- nirs4all_retrain(cold, X, y, fit_inputs = list(axis = nm))
stopifnot(identical(retrained$spectral_axis$output, fitted$spectral_axis$output),
          identical(retrained$spectral_axis$input$unit, "nm"))
refused(nirs4all_retrain(cold, X, y, fit_inputs = list(axis = nm), axis_unit = "cm-1"),
        "axis_unit 'cm-1' differs from the calibration unit 'nm'", "retrain unit change")

# Resampler: the output width is the owner's target grid. Its state records
# no unit: the typed fit records it, an import from unnamed columns does not.
fitted <- nirs4all_fit_role_recipe(resampler, X, y, fit_inputs = list(axis = cm),
                                   axis_unit = "cm-1")
owner <- n4m::n4m_fit_result(n4m::n4m_estimator_fit(
  n4m::n4m_resampler(target_wavelengths = c(4050, 5000, 5900), method = "linear",
                     bounds_error = TRUE), X, axis = cm))
stopifnot(is.null(owner$fit_axis_unit),
          identical(fitted$spectral_axis$output, list(values = as.double(owner$axis), unit = "cm-1")),
          identical(fitted$spectral_axis$unit_basis, "fit_declaration"),
          identical(fitted$spectral_axis$width, 3L),
          identical(nirs4all_spectral_axis(fitted, cm, "cm-1")$output, fitted$spectral_axis$output))
refused(nirs4all_spectral_axis(fitted, cm, "nm"),
        "differs from the calibration unit 'cm-1' (fit_declaration)", "resampler unit, fitted")
refused(nirs4all_retrain(fitted, X, y, fit_inputs = list(axis = cm), axis_unit = "nm"),
        "axis_unit 'nm' differs from the calibration unit 'cm-1'", "resampler retrain unit change")
stopifnot(identical(nirs4all_retrain(fitted, X, y, fit_inputs = list(axis = cm))$spectral_axis$output,
                    fitted$spectral_axis$output))
cold <- replayed(fitted)
for (unit in c("cm-1", "nm"))
  refused(nirs4all_spectral_axis(cold, cm, unit), "not recoverable", "resampler unit after import")
refused(nirs4all_retrain(cold, X, y, fit_inputs = list(axis = cm), axis_unit = "nm"),
        "not recoverable", "resampler retrain after import")
# Untyped use of the imported pipeline is unchanged.
stopifnot(identical(dim(nirs4all_preprocess(cold, X_new)), c(3L, 3L)),
          identical(nirs4all_preprocess(cold, X_new), nirs4all_preprocess(fitted, X_new)),
          identical(nirs4all_predict(cold, X_new), nirs4all_predict(fitted, X_new)))

# Typed feature names (the nirs4all_from_formats() convention, kept by the v8
# envelope) carry the calibration axis and unit through an import.
typed <- function(M, axis, unit) {
  colnames(M) <- paste0("axis:reflectance:wavenumber:", unit, ":",
                        sprintf("%08d", seq_along(axis)), ":", sprintf("%.17g", axis))
  M
}
fitted <- nirs4all_fit_role_recipe(resampler, typed(X, cm, "cm-1"), y,
                                   fit_inputs = list(axis = cm), axis_unit = "cm-1")
cold <- replayed(fitted)
coordinates <- nirs4all_spectral_axis(cold, cm, "cm-1")
stopifnot(identical(coordinates$unit_basis, "feature_names"),
          identical(coordinates$output, list(values = as.double(owner$axis), unit = "cm-1")),
          identical(nirs4all_predict(cold, typed(X_new, cm, "cm-1")),
                    nirs4all_predict(fitted, typed(X_new, cm, "cm-1"))))
refused(nirs4all_spectral_axis(cold, cm, "nm"),
        "differs from the calibration unit 'cm-1' (feature_names)", "typed names unit")
refused(nirs4all_fit_role_recipe(resampler, typed(X, cm, "nm"), y, fit_inputs = list(axis = cm),
                                 axis_unit = "cm-1"),
        "differs from the calibration unit 'nm' (feature_names)", "typed names disagree at fit")
refused(nirs4all_fit_role_recipe(resampler, typed(X, cm + c(0, 0, 0, 0, 1), "cm-1"), y,
                                 fit_inputs = list(axis = cm), axis_unit = "cm-1"),
        "differs from the typed feature names", "typed names axis mismatch")
stopifnot(identical(nirs4all_retrain(cold, typed(X, cm, "cm-1"), y,
                                     fit_inputs = list(axis = cm))$spectral_axis$input$unit, "cm-1"))

# Only the preprocessing states are read: a terminal kernel PLS keeps
# training rows and is neither exported nor imported for the typed view.
kernel <- list(pipeline = list(resampler$pipeline[[1L]],
                               step("models.pls.kernel", list(n_components = 2L))))
exports <- 0L
invisible(suppressMessages(trace("n4m_role_pipeline_export", where = asNamespace("n4m"), print = FALSE,
                       tracer = quote(exports <<- exports + 1L))))
fitted <- nirs4all_fit_role_recipe(kernel, X, y, fit_inputs = list(axis = cm),
                                   axis_unit = "cm-1")
coordinates <- nirs4all_spectral_axis(fitted, cm, "cm-1")
read <- exports
invisible(n4m::n4m_role_pipeline_export(fitted$role_pipeline, allow_training_rows = TRUE))
invisible(suppressMessages(untrace("n4m_role_pipeline_export", where = asNamespace("n4m"))))
stopifnot(identical(read, 0L), identical(exports, 1L),  # the trace counts a real export
          isTRUE(n4m::n4m_role_pipeline_steps(fitted$role_pipeline)$contains_training_rows[2L]),
          identical(coordinates$output$values, as.double(owner$axis)))

# A column-aligned step keeps the coordinates; a projection leaves them undefined.
aligned <- list(pipeline = list(resampler$pipeline[[1L]],
                                step("preprocessing.scatter.snv", list()), ridge))
fitted <- nirs4all_fit_role_recipe(aligned, X, y, fit_inputs = list(axis = cm),
                                   axis_unit = "cm-1")
stopifnot(identical(fitted$spectral_axis$steps$basis, c("owner_axis", "column_aligned")),
          identical(fitted$spectral_axis$output$values, as.double(owner$axis)))
projected <- list(pipeline = list(resampler$pipeline[[1L]],
                                  step("models.pls.pls_regression", list(n_components = 2L)),
                                  ridge))
fitted <- nirs4all_fit_role_recipe(projected, X, y, fit_inputs = list(axis = cm),
                                   axis_unit = "cm-1")
stopifnot(is.null(fitted$spectral_axis$output), is.na(fitted$spectral_axis$defined_by),
          identical(fitted$spectral_axis$steps$basis, c("owner_axis", "undefined")))

# Splice correction keeps its input coordinates (n4m declares it
# column-aligned). Explicit local parameters; not an archived splice run.
splice <- list(pipeline = list(
  step("preprocessing.signal_conversion.splice_correction",
       list(splices = c(1500, 2200), reference_segment = 1L, method = "additive",
            window = 0, taper = FALSE)), ridge))
fitted <- nirs4all_fit_role_recipe(splice, X, y, fit_inputs = list(axis = nm),
                                   axis_unit = "nm")
stopifnot(identical(fitted$spectral_axis$output, list(values = nm, unit = "nm")),
          identical(fitted$spectral_axis$steps$basis, "column_aligned"))
cold <- replayed(fitted)
refused(nirs4all_spectral_axis(cold, nm, "nm"), "not recoverable", "splice unit after import")
refused(nirs4all_spectral_axis(fitted, nm + c(0, 0, 1, 0, 0), "nm"),
        "differs from the fit axis", "splice axis mismatch")

# Pipelines without spectral steps carry no unverified axis.
plain <- list(pipeline = list(step("preprocessing.scatter.snv", list()), ridge))
refused(nirs4all_fit_role_recipe(plain, X, y, fit_inputs = list(axis = nm), axis_unit = "nm"),
        "not used by any step", "unused axis")
refused(nirs4all_spectral_axis(nirs4all_fit_role_recipe(plain, X, y), nm, "nm"),
        "no fitted step publishes the fit axis", "pipeline without axis step")
refused(nirs4all_spectral_axis(nirs4all_fit(nirs4all_pipeline(), X, y), nm, "nm"),
        "fitted n4m role pipeline", "legacy pipeline")
