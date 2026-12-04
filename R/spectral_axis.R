# Spectral coordinates of a fitted n4m role pipeline. Every coordinate comes
# from n4m: the fit results that the resampler, the axis unit conversion and
# splice correction publish from their fitted state ("fit_axis",
# "fit_axis_columns", "fit_axis_unit", "axis", "axis_unit"; Methods
# n4m/estimator.h, n4m_estimator_fit_result), read one preprocessing step at a
# time with n4m_role_pipeline_fit_result(), and the native column_aligned step
# trait. This file checks a declared input axis against those entries and
# reports them. It computes no coordinate, infers no width and normalizes no
# unit label.

# A declared input axis: one finite binary64 coordinate per input column and
# one unit label.
nirs4all_axis_declaration <- function(axis, axis_unit, n_features) {
  if (!is.numeric(axis) || !is.null(dim(axis)) || length(axis) != n_features ||
      any(!is.finite(axis)))
    stop(sprintf("axis must be a vector of %d finite numeric coordinates, one per column of X",
                 n_features), call. = FALSE)
  if (!is.character(axis_unit) || length(axis_unit) != 1L || is.na(axis_unit) ||
      !nzchar(axis_unit))
    stop("axis_unit must be one non-empty unit label", call. = FALSE)
  list(values = as.double(unname(axis)), unit = axis_unit)
}

# The fit results of the preprocessing steps, each read by n4m from that
# step's state alone. The terminal learner is never read; a sample filter
# (no state) and a step whose state embeds training rows give NULL.
nirs4all_role_step_results <- function(object, steps) {
  reader <- tryCatch(getExportedValue("n4m", "n4m_role_pipeline_fit_result"),
                     error = function(error) NULL)
  if (is.null(reader))
    stop(paste("typed spectral axes need an n4m binding with",
               "n4m_role_pipeline_fit_result()"), call. = FALSE)
  lapply(seq_len(nrow(steps) - 1L), function(k) {
    if (steps$state_index[k] < 0L || isTRUE(steps$contains_training_rows[k])) return(NULL)
    reader(object$role_pipeline, k)
  })
}

nirs4all_axis_unit_entry <- function(result, name, label) {
  unit <- result[[name]]
  if (is.null(unit)) return(NULL)
  if (!is.character(unit) || length(unit) != 1L || is.na(unit) || !nzchar(unit))
    stop(sprintf("%s publishes an invalid %s", label, name), call. = FALSE)
  unit
}

# The axis recorded in typed feature names, as nirs4all_from_formats() writes
# them ("axis:<signal>:<kind>:<unit>:<8-digit index>:<%.17g coordinate>") and
# the v8 envelope keeps them; NULL for any other naming.
nirs4all_typed_feature_axis <- function(names) {
  if (!is.character(names) || !length(names)) return(NULL)
  parts <- regmatches(names, regexec(
    "^axis:([^:]+):([^:]+):([^:]+):([0-9]{8}):([^:]+)$", names))
  if (any(lengths(parts) != 6L)) return(NULL)
  fields <- do.call(rbind, parts)
  values <- suppressWarnings(as.double(fields[, 6L]))
  if (!identical(fields[, 5L], sprintf("%08d", seq_along(names))) ||
      any(!is.finite(values)) || !identical(sprintf("%.17g", values), fields[, 6L]) ||
      length(unique(fields[, 4L])) != 1L)
    return(NULL)
  list(values = values, unit = fields[1L, 4L])
}

# The unit labels of the calibration axis that this pipeline records, by
# source: "owner" (a fit_axis_unit of the step that took the axis),
# "fit_declaration" (the typed fit that produced this object) and
# "feature_names" (typed feature names stored with the fitted pipeline).
nirs4all_calibration_units <- function(object, results, fit_unit) {
  owner <- unlist(lapply(seq_along(results), function(k) if (!is.null(results[[k]]$fit_axis))
    nirs4all_axis_unit_entry(results[[k]], "fit_axis_unit", sprintf("step %d", k))))
  typed <- nirs4all_typed_feature_axis(object$feature_names)
  c(if (length(owner)) c(owner = owner[[1L]]),
    if (!is.null(fit_unit)) c(fit_declaration = fit_unit),
    if (!is.null(typed)) c(feature_names = typed$unit))
}

nirs4all_unrecoverable_unit <- function()
  stop(paste("the calibration axis unit of this pipeline is not recoverable from its n4m",
             "states, its typed fit or typed feature names, so no axis unit can be",
             "verified for it"), call. = FALSE)

# The one calibration unit a role pipeline records, for a retrain.
nirs4all_calibration_unit <- function(object) {
  steps <- n4m::n4m_role_pipeline_steps(object$role_pipeline)
  units <- nirs4all_calibration_units(object, nirs4all_role_step_results(object, steps),
                                      object$spectral_axis$input$unit)
  if (!length(units)) nirs4all_unrecoverable_unit()
  if (length(unique(units)) != 1L)
    stop(sprintf("the calibration axis units recorded by this pipeline disagree (%s)",
                 paste(sprintf("%s: '%s'", names(units), units), collapse = ", ")),
         call. = FALSE)
  units[[1L]]
}

#' Spectral coordinates of a fitted n4m role pipeline
#'
#' Checks a declared input axis against the fitted state of an n4m role
#' pipeline and returns the coordinates of the columns that
#' [nirs4all_preprocess()] returns for samples on that axis. Every coordinate
#' comes from n4m: a step that took the `axis` fit input (resampler, axis unit
#' conversion, splice correction) publishes the axis values it kept
#' (`fit_axis`, at input columns `fit_axis_columns`) and, when it requires one,
#' their unit (`fit_axis_unit`). A step that gives its output columns new
#' coordinates publishes them (`axis`, in `axis_unit` when it converts
#' units). A step that n4m declares `column_aligned` keeps the coordinates of
#' its input. Any other step (a projection, a selector without published
#' coordinates) leaves the output coordinates undefined. Only the
#' preprocessing steps are read, each from its own state; the terminal learner
#' and states that embed training rows are not serialized.
#'
#' The declared axis must equal, bit for bit, every `fit_axis` value at its
#' input column. A pipeline in which no step publishes the fit axis it took
#' (for example a Methods build before the fitted spectral coordinates) is
#' refused. The declared unit must equal every unit the pipeline records for
#' its calibration axis: the `fit_axis_unit` of the step that took it, the
#' unit of the typed fit that produced the object, and the unit of typed
#' feature names written by [nirs4all_from_formats()], which the v8 envelope
#' keeps as `feature_names` (their coordinates must also equal the declared
#' axis). A pipeline that records none of these, for example an imported
#' resampler fitted on unnamed columns, is refused: a unit claimed for it
#' could not be verified. Unit labels are compared as written; no alias is
#' resolved here. The trained envelope gains no field.
#' @param object A fitted n4m role pipeline ([nirs4all_fit_role_recipe()] or an
#'   imported version 8 envelope).
#' @param axis Finite numeric coordinates, one per input column (stored as
#'   binary64).
#' @param axis_unit The unit label of `axis`, for example `"nm"` or `"cm-1"`.
#' @return A `nirs4all_spectral_axis` list: `input` (`values`, `unit`),
#'   `output` (`values` and `unit` of the preprocessing output columns, or
#'   `NULL` when n4m does not define them), `width` (the preprocessing output
#'   width), `unit_basis` (the sources that confirmed the unit: `"owner"`,
#'   `"fit_declaration"`, `"feature_names"`), `defined_by` (the step that set
#'   the output coordinates, `0` for the input axis) and `steps`, a data frame
#'   with one row per preprocessing step: `method_id`, `basis`
#'   (`"owner_axis"`, `"column_aligned"` or `"undefined"`), `fit_axis_verified`
#'   and `fit_axis_unit` (the unit the step requires, or `NA`).
#' @export
nirs4all_spectral_axis <- function(object, axis, axis_unit) {
  if (!inherits(object, "nirs4all_fitted") ||
      !identical(object$preprocessing_owner, "n4m_roles"))
    stop("object must be a fitted n4m role pipeline", call. = FALSE)
  declared <- nirs4all_axis_declaration(axis, axis_unit, object$n_features)
  # A pipeline from nirs4all_fit_role_recipe() keeps the unit declared at fit;
  # an imported envelope does not record it.
  nirs4all_spectral_axis_of(object, declared, object$spectral_axis$input$unit)
}

nirs4all_spectral_axis_of <- function(object, declared, fit_unit) {
  steps <- n4m::n4m_role_pipeline_steps(object$role_pipeline)
  aligned <- if (is.null(steps$column_aligned)) logical(nrow(steps)) else
    steps$column_aligned
  results <- nirs4all_role_step_results(object, steps)
  preprocessing <- seq_along(results)
  current <- declared
  defined_by <- 0L
  original <- TRUE
  basis <- character(length(preprocessing))
  verified <- logical(length(preprocessing))
  required <- rep(NA_character_, length(preprocessing))
  for (k in preprocessing) {
    label <- sprintf("step %d (%s)", k, steps$method_id[k])
    result <- results[[k]]
    if (!is.null(result$fit_axis)) {
      if (!original)
        stop(sprintf("%s keeps a fit axis but an earlier step changed the input columns",
                     label), call. = FALSE)
      fit_axis <- result$fit_axis
      columns <- result$fit_axis_columns
      if (!is.numeric(fit_axis) || !is.numeric(columns) ||
          length(columns) != length(fit_axis) || any(columns != floor(columns)) ||
          any(columns < 0) || any(columns >= length(declared$values)) || anyDuplicated(columns))
        stop(sprintf("%s publishes an inconsistent fit_axis", label), call. = FALSE)
      if (!identical(as.double(fit_axis), declared$values[columns + 1],
                     num.eq = FALSE))
        stop(sprintf("the declared axis differs from the fit axis kept by %s", label),
             call. = FALSE)
      unit <- nirs4all_axis_unit_entry(result, "fit_axis_unit", label)
      if (!is.null(unit) && !identical(unit, declared$unit))
        stop(sprintf("the declared axis unit '%s' differs from the unit '%s' required by %s",
                     declared$unit, unit, label), call. = FALSE)
      if (!is.null(unit)) required[k] <- unit
      verified[k] <- TRUE
    }
    if (steps$role[k] %in% c("transformer", "selector")) original <- FALSE
    if (!is.null(result$axis)) {
      values <- as.double(result$axis)
      if (length(values) != steps$n_features_out[k] || any(!is.finite(values)))
        stop(sprintf("%s publishes %d output coordinates for %d output columns", label,
                     length(values), as.integer(steps$n_features_out[k])), call. = FALSE)
      unit <- nirs4all_axis_unit_entry(result, "axis_unit", label)
      if (is.null(unit) && is.null(current)) {
        # Coordinates in the unit of an input whose coordinates are undefined.
        basis[k] <- "undefined"
      } else {
        current <- list(values = values, unit = if (is.null(unit)) current$unit else unit)
        defined_by <- k
        basis[k] <- "owner_axis"
      }
    } else if (isTRUE(aligned[k])) {
      basis[k] <- "column_aligned"
    } else {
      current <- NULL
      basis[k] <- "undefined"
    }
  }
  if (!any(verified))
    stop(paste("no fitted step publishes the fit axis it took, so the declared axis",
               "cannot be verified"), call. = FALSE)
  typed <- nirs4all_typed_feature_axis(object$feature_names)
  if (!is.null(typed) && !identical(typed$values, declared$values, num.eq = FALSE))
    stop("the declared axis differs from the typed feature names of the fitted pipeline",
         call. = FALSE)
  units <- nirs4all_calibration_units(object, results, fit_unit)
  if (!length(units)) nirs4all_unrecoverable_unit()
  differing <- units[units != declared$unit]
  if (length(differing))
    stop(sprintf("the declared axis unit '%s' differs from the calibration unit '%s' (%s)",
                 declared$unit, differing[[1L]], names(differing)[1L]), call. = FALSE)
  width <- if (length(preprocessing)) steps$n_features_out[length(preprocessing)] else
    object$n_features
  if (!is.null(current) && length(current$values) != width)
    stop(sprintf("n4m defines %d coordinates for %d preprocessing output columns",
                 length(current$values), as.integer(width)), call. = FALSE)
  structure(list(
    input = declared, output = current, width = as.integer(width),
    unit_basis = names(units),
    defined_by = if (is.null(current)) NA_integer_ else defined_by,
    steps = data.frame(method_id = steps$method_id[preprocessing], basis = basis,
                       fit_axis_verified = verified, fit_axis_unit = required,
                       stringsAsFactors = FALSE)),
    class = "nirs4all_spectral_axis")
}
