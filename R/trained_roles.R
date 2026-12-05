# Generic n4m role recipes (steps "n4m:<catalog method id>") and their trained
# envelope, version 8. The pipeline is n4m's native role pipeline (ABI 2.14):
# recipe validation, fit-input routing, feature-name checks, the per-step N4ME
# states, their consistency with the recipe and the training-row export policy
# are owned by n4m, identically in Python, R, JS/WASM and Rust. This file only
# writes and reads the envelope JSON: schema, recipe tokens, base64 states and
# their SHA-256, class names, and the additive feature names and training-row
# flags.

.nirs4all_role_prefix <- "n4m:"
.nirs4all_role_schema <- "nirs4all.n4m.trained_pipeline.v8"

# The recipe of a fitted role pipeline, as n4m role-pipeline steps. Only
# "n4m:<method id>" tokens are portable envelope steps.
nirs4all_role_steps <- function(pipeline) {
  lapply(pipeline, function(step) {
    token <- if (is.list(step)) step$class else step
    if (!is.character(token) || length(token) != 1L ||
        !startsWith(token, .nirs4all_role_prefix))
      stop("portable n4m role recipes contain n4m:<method id> steps only", call. = FALSE)
    list(method_id = substring(token, nchar(.nirs4all_role_prefix) + 1L),
         params = if (is.list(step) && !is.null(step$params)) step$params else list())
  })
}

#' Fit a recipe of generic n4m role steps
#'
#' Steps are `"n4m:<catalog method id>"` tokens (or `list(class = token,
#' params = list(...))`): sample filters (they drop training rows), then
#' transformers and selectors, then one regressor or classifier. The recipe is
#' an n4m native role pipeline: n4m validates it, fits every step, routes every
#' response column to the supervised steps, and stores the column names of `X`
#' (a matrix without column names is positional). The result predicts with
#' [nirs4all_predict()] and exports with [nirs4all_export_trained_pipeline()]
#' as a version 8 envelope.
#' @param recipe A recipe list, or JSON/YAML text or file (see
#'   [nirs4all_load_pipeline()]).
#' @param X Numeric samples-by-features matrix. Missing values are passed to
#'   n4m, whose role steps determine whether they are supported.
#' @param y Responses (a numeric vector, or a matrix with one row per sample)
#'   for a final regressor, or class labels for a final classifier. Their
#'   length must equal `nrow(X)`: nothing is recycled.
#' @param fit_inputs Named list of additional fit inputs accepted by the n4m
#'   role binding, such as `blocks`, `feature_groups`, `axis` or `X_target`.
#'   Supply these values for each fit. The fitted envelope contains the model
#'   state.
#' @param axis_unit The unit label of `fit_inputs$axis` (for example `"nm"` or
#'   `"cm-1"`), required with that input and refused without it. The fitted
#'   pipeline is then checked with [nirs4all_spectral_axis()]: a step that took
#'   the axis must publish the values it kept, equal to the declared axis, and
#'   any unit it requires, and the unit of typed feature names, must equal
#'   `axis_unit`. The result is stored as `spectral_axis` in the fitted
#'   pipeline.
#' @param sample_ids Optional unique, non-empty sample IDs of the rows of `X`,
#'   in row order; defaults to the row names of `X` when it has them. They
#'   label the calibration keep mask of the fit (see
#'   [nirs4all_calibration_retention()]).
#' @param row_inputs Named per-sample inputs keyed by sample ID, routed by n4m
#'   to the steps that declare them: `external_parameter = list(sample_ids,
#'   values)`, the measured value of each row (n4m ABI 2.28, the external d of
#'   EPO). Its `sample_ids` must be `sample_ids` in the same order: a
#'   misaligned input is refused, never reordered.
#' @return A fitted pipeline. A recipe of sample filters only (a retention
#'   recipe) fits with no model: its result is
#'   [nirs4all_calibration_retention()], and it neither predicts nor exports.
#' @export
nirs4all_fit_role_recipe <- function(recipe, X, y, fit_inputs = list(), axis_unit = NULL,
                                     sample_ids = NULL, row_inputs = list()) {
  definition <- nirs4all_load_pipeline(recipe)
  pipeline <- n4m::n4m_role_pipeline(nirs4all_role_steps(definition$pipeline))
  if (!is.list(fit_inputs)) stop("fit_inputs must be a named list", call. = FALSE)
  if (is.null(sample_ids) && !is.null(rownames(X))) sample_ids <- rownames(X)
  X <- nirs4all_matrix(X, allow_missing = TRUE)
  if (!is.null(sample_ids)) {
    if (!is.character(sample_ids) || length(sample_ids) != nrow(X) || anyNA(sample_ids) ||
        any(!nzchar(sample_ids)) || anyDuplicated(sample_ids))
      stop("sample_ids must be one unique, non-empty string per row of X", call. = FALSE)
    sample_ids <- unname(sample_ids)
  }
  aligned <- nirs4all_role_row_inputs(row_inputs, sample_ids)
  if (length(aligned)) {
    if (!is.null(fit_inputs$external_parameter))
      stop("give the external parameter once, by sample ID in row_inputs", call. = FALSE)
    fit_inputs <- c(fit_inputs, aligned)
  }
  declared <- NULL
  if (!is.null(fit_inputs$axis)) {
    if (is.null(axis_unit))
      stop("an axis fit input needs its declared axis_unit", call. = FALSE)
    declared <- nirs4all_axis_declaration(fit_inputs$axis, axis_unit, ncol(X))
    fit_inputs$axis <- declared$values
  } else if (!is.null(axis_unit)) {
    stop("axis_unit declares the unit of an axis fit input, which is missing", call. = FALSE)
  }
  if (length(fit_inputs)) {
    keys <- names(fit_inputs)
    if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys))
      stop("fit_inputs must have distinct, non-empty names", call. = FALSE)
    method <- utils::getS3method("n4m_estimator_fit", "n4m_role_pipeline",
                                envir = asNamespace("n4m"))
    allowed <- setdiff(names(formals(method)), c("object", "X", "y", "..."))
    unknown <- setdiff(keys, allowed)
    if (length(unknown))
      stop("Unsupported role fit input: ", paste(unknown, collapse = ", "), call. = FALSE)
  }
  fitted <- do.call(n4m::n4m_estimator_fit,
                    c(list(object = pipeline, X = X, y = y), fit_inputs))
  fitted <- nirs4all_role_fitted(definition, fitted)
  fitted$fit_sample_ids <- sample_ids
  if (!is.null(declared))
    fitted$spectral_axis <- nirs4all_spectral_axis_of(fitted, declared, declared$unit)
  fitted
}

# Named row inputs aligned to `sample_ids` (the IDs of the rows, in order), as
# n4m fit inputs. Only external_parameter is a row input; n4m validates the
# values and refuses an input that no step of the recipe declares.
nirs4all_role_row_inputs <- function(row_inputs, sample_ids) {
  if (!is.list(row_inputs)) stop("row_inputs must be a named list", call. = FALSE)
  if (!length(row_inputs)) return(list())
  keys <- names(row_inputs)
  if (is.null(keys) || !all(keys %in% "external_parameter") || anyDuplicated(keys))
    stop("row_inputs takes external_parameter only", call. = FALSE)
  input <- row_inputs$external_parameter
  if (is.null(sample_ids))
    stop("row_inputs are keyed by sample ID: give the sample_ids of the rows", call. = FALSE)
  ids <- input$sample_ids
  if (!is.list(input) || !is.character(ids) || length(ids) != length(sample_ids) ||
      anyNA(ids) || any(unname(ids) != sample_ids))
    stop(paste0("external_parameter is not aligned to the rows: its sample_ids must be the ",
                "sample IDs of the rows, in the same order"), call. = FALSE)
  values <- input$values
  if (!is.numeric(values) || !is.null(dim(values)) || length(values) != length(sample_ids))
    stop("external_parameter needs one number per sample ID", call. = FALSE)
  list(external_parameter = as.double(values))
}

# Unique, non-empty sample IDs, one per row of X.
nirs4all_role_sample_ids <- function(sample_ids, X) {
  if (is.null(sample_ids) && !is.null(rownames(X))) sample_ids <- rownames(X)
  if (is.null(sample_ids)) return(NULL)
  if (!is.character(sample_ids) || length(sample_ids) != nrow(X) || anyNA(sample_ids) ||
      any(!nzchar(sample_ids)) || anyDuplicated(sample_ids))
    stop("sample_ids must be one unique, non-empty string per row of X", call. = FALSE)
  unname(sample_ids)
}

#' Component scores of a role recipe
#'
#' The typed `component_scores` result of new rows when the last transformer
#' of a recipe fitted by [nirs4all_fit_role_recipe()] projects them onto
#' components (n4m does not report it column-aligned, as the LVSE / GCU
#' spectral encoding role): one row per sample ID, in order, and one column
#' per component in the n4m output order, numbered from 1. That number is the
#' output order, not a spectral coordinate.
#' @param object A pipeline fitted by [nirs4all_fit_role_recipe()].
#' @param X Numeric samples-by-features matrix of new rows.
#' @param sample_ids Unique sample IDs of the rows of `X`; defaults to its row
#'   names.
#' @param row_inputs Named per-sample inputs of the new rows, as in
#'   [nirs4all_fit_role_recipe()].
#' @return A list with `name` (`"component_scores"`), `sample_ids`, `values`
#'   (a rows-by-components matrix), `axis` (1 to the number of components),
#'   `axis_unit` (`"component index"`) and `axis_provenance`.
#' @export
nirs4all_component_scores <- function(object, X, sample_ids = NULL, row_inputs = list()) {
  if (!inherits(object, "nirs4all_fitted") || !identical(object$preprocessing_owner, "n4m_roles"))
    stop("component scores read an n4m role recipe fit", call. = FALSE)
  ids <- nirs4all_role_sample_ids(sample_ids, X)
  if (is.null(ids)) stop("component scores need the sample_ids of the rows", call. = FALSE)
  steps <- n4m::n4m_role_pipeline_steps(object$role_pipeline)
  inner <- utils::head(steps, -1L)
  inner <- inner[inner$role != "sample_filter", , drop = FALSE]
  if (!nrow(inner)) stop("the recipe has no transformer: it produces no component scores", call. = FALSE)
  last <- inner[nrow(inner), ]
  if (isTRUE(last$column_aligned))
    stop(sprintf(paste0("%s is column-aligned: its output is spectra on the input axis, not ",
                        "component scores; use nirs4all_preprocess()"), last$method_id), call. = FALSE)
  values <- nirs4all_preprocess(object, X, sample_ids = ids, row_inputs = row_inputs)
  dimnames(values) <- NULL
  list(name = "component_scores", sample_ids = ids, values = values,
       axis = seq_len(ncol(values)), axis_unit = "component index",
       axis_provenance = "One-based output order")
}

nirs4all_role_fitted <- function(definition, pipeline) {
  steps <- n4m::n4m_role_pipeline_steps(pipeline)
  classification <- identical(steps$role[nrow(steps)], "classifier")
  retention <- all(steps$role == "sample_filter")
  info <- n4m::n4m_role_pipeline_info(pipeline)
  classes <- if (classification) as.character(info$classes)
  structure(list(
    recipe = list(pipeline = definition$pipeline), role_pipeline = pipeline,
    learner = NULL, state = NULL, steps = list(), step_states = list(),
    preprocessing_owner = "n4m_roles",
    task = if (retention) "retention" else if (classification) "classification" else "regression",
    classes = classes, n_features = as.integer(info$n_features),
    feature_names = info$feature_names),
    class = "nirs4all_fitted")
}

.nirs4all_retention_only <- paste0(
  "the recipe holds sample filters only (a retention recipe): it keeps no fitted state, ",
  "has no v8 envelope and no prediction; its result is nirs4all_calibration_retention()")

#' Calibration keep mask of a role recipe fit
#'
#' The typed `calibration-keep-mask` result of [nirs4all_fit_role_recipe()],
#' input partition `fit`: which sample filters of the recipe kept each
#' calibration row. The flags are the n4m role-pipeline fit keep mask (n4m
#' ABI 2.27) of that very fit, labelled with the fit sample IDs by row; they
#' cover the rows given to the fit only, never held-out rows. A recipe of
#' sample filters only has this result and no model.
#' @param object A pipeline fitted by [nirs4all_fit_role_recipe()] with
#'   sample IDs. A pipeline fitted without them, or imported from an envelope
#'   (the mask is a fact of the fit, not of the N4ME states), is refused.
#' @return A list with `name` (`"calibration-keep-mask"`), `input_partition`
#'   (`"fit"`), `sample_ids` (the fit sample IDs in fit order), `values` (one
#'   logical per ID) and `retained_ids` (the kept IDs in fit order).
#' @export
nirs4all_calibration_retention <- function(object) {
  if (!inherits(object, "nirs4all_fitted") || !identical(object$preprocessing_owner, "n4m_roles"))
    stop("calibration retention reads an n4m role recipe fit", call. = FALSE)
  ids <- object$fit_sample_ids
  if (is.null(ids))
    stop(paste0("calibration retention labels the n4m fit keep mask with the fit sample IDs; ",
                "this pipeline was fitted without sample_ids or imported from an envelope"),
         call. = FALSE)
  values <- n4m::n4m_role_pipeline_fit_keep_mask(object$role_pipeline)
  if (!is.logical(values) || length(values) != length(ids) || anyNA(values))
    stop(sprintf("n4m returned %d keep-mask entries for %d fit rows", length(values),
                 length(ids)), call. = FALSE)
  list(name = "calibration-keep-mask", input_partition = "fit", sample_ids = ids,
       values = values, retained_ids = ids[values])
}

# Class labels, a numeric vector (one response) or a matrix (several).
nirs4all_role_predict <- function(object, X) {
  if (identical(object$task, "retention")) stop(.nirs4all_retention_only, call. = FALSE)
  out <- stats::predict(object$role_pipeline, X)
  if (identical(object$task, "classification"))
    return(factor(as.character(out), levels = object$classes))
  out
}

nirs4all_export_trained_roles <- function(object, file, allow_training_rows) {
  if (identical(object$task, "retention")) stop(.nirs4all_retention_only, call. = FALSE)
  steps <- n4m::n4m_role_pipeline_steps(object$role_pipeline)
  retained <- steps$method_id[steps$contains_training_rows]
  if (length(retained) && !isTRUE(allow_training_rows))
    stop(sprintf(paste0("the fitted state of %s keeps training rows; export it with ",
                        "allow_training_rows = TRUE only if those rows may be shared"),
                 paste(retained, collapse = ", ")), call. = FALSE)
  exported <- n4m::n4m_role_pipeline_export(object$role_pipeline, allow_training_rows)
  states <- lapply(exported, function(state) list(
    method_id = state$method_id,
    n4me_base64 = gsub("\n", "", jsonlite::base64_enc(state$n4me), fixed = TRUE),
    sha256 = digest::digest(state$n4me, algo = "sha256", serialize = FALSE),
    contains_training_rows = state$contains_training_rows))
  # Label names travel in the envelope (N4ME holds integer class ids only).
  labels <- n4m::n4m_role_pipeline_info(object$role_pipeline)$label_names
  if (!is.null(labels))
    states[[length(states)]]$class_names <- as.list(nirs4all_role_check_labels(
      as.list(labels), nirs4all_role_class_ids(nirs4all_role_steps(object$recipe$pipeline),
                                               exported)))
  document <- list(schema = .nirs4all_role_schema, recipe = object$recipe,
                   n_features = object$n_features)
  if (!is.null(object$feature_names)) document$feature_names <- as.list(object$feature_names)
  document$states <- states
  # 17 significant digits: every double (numeric labels, recipe parameters)
  # reads back exactly.
  value <- as.character(jsonlite::toJSON(document, auto_unbox = TRUE,
                                         null = "null", digits = I(17L), pretty = TRUE))
  if (!is.null(file)) {
    writeLines(value, file, useBytes = TRUE)
    return(invisible(value))
  }
  value
}

# `exact` is the same envelope parsed with big integers kept as text: jsonlite
# otherwise rounds an integer label beyond 2^53 to a neighbouring double.
nirs4all_import_trained_roles <- function(document, exact) {
  definition <- nirs4all_load_pipeline(document$recipe)
  # A JSON integer (jsonlite reads it as an R integer): never a fraction, a
  # string or a boolean, and compared exactly to the native width.
  n_features <- document$n_features
  if (!is.integer(n_features) || length(n_features) != 1L || is.na(n_features) ||
      n_features < 1L)
    stop("a v8 envelope needs n_features as a positive JSON integer", call. = FALSE)
  states <- document$states
  if (!is.list(states) || !length(states) || !all(vapply(states, is.list, logical(1))))
    stop("a v8 envelope lists one state per stateful recipe step", call. = FALSE)
  payloads <- lapply(states, function(state) {
    bytes <- jsonlite::base64_dec(state$n4me_base64)
    if (!identical(digest::digest(bytes, algo = "sha256", serialize = FALSE), state$sha256))
      stop(sprintf("N4ME state of %s fails its checksum", state$method_id), call. = FALSE)
    bytes
  })
  feature_names <- document$feature_names
  if (!is.null(feature_names)) {
    feature_names <- unlist(feature_names)
    if (!is.character(feature_names) || length(feature_names) != n_features)
      stop("envelope feature_names must name each of the n_features columns", call. = FALSE)
  }
  steps <- nirs4all_role_steps(definition$pipeline)
  class_names <- states[[length(states)]]$class_names
  if (!is.null(class_names)) {
    written <- exact$states[[length(states)]]$class_names
    rounded <- which(vapply(seq_along(class_names), function(k)
      is.numeric(class_names[[k]]) && is.character(written[[k]]), logical(1)))
    if (length(rounded))
      stop(sprintf(paste0("envelope class_names entry %d (%s) is an integer beyond 2^53, ",
                          "not exactly representable as a number"),
                   rounded[1L], written[[rounded[1L]]]), call. = FALSE)
    class_names <- nirs4all_role_check_labels(class_names,
                                              nirs4all_role_class_ids(steps, payloads))
  }
  pipeline <- n4m::n4m_role_pipeline_import(steps, payloads, feature_names, class_names)
  # The native import checks the states against the recipe; the envelope's own
  # fields must describe those states too.
  steps <- n4m::n4m_role_pipeline_steps(pipeline)
  stateful <- steps[steps$state_index >= 0L, , drop = FALSE]
  for (k in seq_along(states)) {
    if (!identical(states[[k]]$method_id, stateful$method_id[k]))
      stop(sprintf("envelope state %d is labelled %s but holds %s", k,
                   states[[k]]$method_id, stateful$method_id[k]), call. = FALSE)
    flag <- states[[k]]$contains_training_rows
    if (!is.null(flag) && !identical(flag, stateful$contains_training_rows[k]))
      stop(sprintf("envelope state %d (%s) misreports its training rows", k,
                   stateful$method_id[k]), call. = FALSE)
  }
  info <- n4m::n4m_role_pipeline_info(pipeline)
  if (!identical(n_features, info$n_features))
    stop("envelope n_features differs from its states", call. = FALSE)
  nirs4all_role_fitted(definition, pipeline)
}

# The native class IDs of a fitted classifier pipeline (NULL for a regressor):
# its states imported without a label table report them unmapped.
nirs4all_role_class_ids <- function(steps, states)
  n4m::n4m_role_pipeline_info(n4m::n4m_role_pipeline_import(steps, states))$classes

# The class label table of a v8 envelope, checked on import and export (shared
# label contract): a non-empty list of unique strings or finite numbers indexed
# by the native class IDs, every one of which names a slot. The table may hold
# more labels than the fitted classes (labels whose rows a filter removed).
# Numbers stay numbers, exactly representable (no integer beyond 2^53), and
# are compared by value, never through a string form. Returns the typed table:
# a character or a double vector.
nirs4all_role_check_labels <- function(labels, ids) {
  if (is.null(ids))
    stop("envelope class_names label a pipeline that does not end with a classifier",
         call. = FALSE)
  if (!is.list(labels) || !length(labels))
    stop("envelope class_names must be a non-empty list of labels", call. = FALSE)
  valid <- vapply(labels, function(label) length(label) == 1L &&
    ((is.character(label) && !is.na(label)) || (is.numeric(label) && is.finite(label))),
    logical(1))
  if (!all(valid))
    stop(sprintf("envelope class_names entry %d is not a string or a finite number",
                 which(!valid)[1L]), call. = FALSE)
  if (length(unique(vapply(labels, is.character, logical(1)))) > 1L)
    stop("envelope class_names mixes strings and numbers", call. = FALSE)
  table <- if (is.character(labels[[1L]])) unlist(labels) else
    vapply(labels, as.double, double(1))
  inexact <- if (is.double(table)) which(abs(table) > 2^53 & table == floor(table))
  if (length(inexact))
    stop(sprintf(paste0("envelope class_names entry %d (%s) is an integer beyond 2^53, ",
                        "not exactly representable as a number"),
                 inexact[1L], format(table[inexact[1L]], digits = 17L)), call. = FALSE)
  if (anyDuplicated(table))
    stop(sprintf("envelope class_names repeat the label '%s'",
                 format(table[anyDuplicated(table)], digits = 17L)), call. = FALSE)
  outside <- ids[ids < 0 | ids >= length(table) | ids != floor(ids)]
  if (length(outside))
    stop(sprintf("the classifier has class id %s but envelope class_names has %d labels",
                 format(outside[1L]), length(table)), call. = FALSE)
  table
}
