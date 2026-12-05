# Training-only sample augmentation with n4m augmenter roles.
# The expected rows are n4m's own n4m_augment() output; R draws nothing.
library(nirs4all)

refused <- function(expr, pattern) {
  message <- tryCatch({ expr; NULL }, error = function(e) conditionMessage(e))
  if (is.null(message) || !grepl(pattern, message, fixed = TRUE))
    stop("expected refusal '", pattern, "', got: ", if (is.null(message)) "success" else message)
}
X <- outer(seq_len(10L), seq_len(6L), function(i, j) 2 + sin(i * j / 5) + (i + j) / 20)
ids <- sprintf("sample:%02d", seq_len(nrow(X)))
dimnames(X) <- list(ids, sprintf("band:%d", seq_len(ncol(X))))
y <- stats::setNames(seq_len(nrow(X)) / 4, ids)
train <- ids[1:8]
heldout <- X[9:10, , drop = FALSE]
axis <- seq(1100, 1150, length.out = ncol(X))

seen <- new.env()
capture <- nirs4all_controller(
  fit = function(X, y) { seen$X <- X; seen$y <- y; list() },
  predict = function(state, X) { seen$predict <- X; numeric(nrow(X)) },
  name = "capture")
augmented <- function(spec, X_train = X[train, , drop = FALSE], y_train = y[train]) {
  fitted <- nirs4all_fit(nirs4all_pipeline(learner = capture, augmentations = list(spec)),
                         X_train, y_train)
  invisible(nirs4all_predict(fitted, heldout))
  stopifnot(identical(seen$predict, heldout))   # prediction rows are never augmented
  fitted
}
base <- unname(X[train, , drop = FALSE])

# Batch scope: one n4m call over the training rows with the explicit seed, rows appended.
spec <- nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.2, seed = 11), variation_scope = "batch")
fitted <- augmented(spec)
generated <- paste0(train, "::augmentation:1")
batch <- n4m::n4m_augment(n4m::n4m_gaussian_noise(sigma = 0.2, seed = 11), base)
stopifnot(identical(rownames(seen$X), c(train, generated)),
          identical(seen$X[train, ], X[train, ]),
          identical(unname(seen$X[generated, ]), batch),
          identical(colnames(seen$X), colnames(X)),
          identical(unname(seen$y), unname(c(y[train], y[train]))))
lineage <- fitted$augmentation_lineage[[1L]]
stopifnot(identical(lineage$sample_ids, generated), identical(lineage$origin_ids, train),
          identical(lineage$origin_rows, 1:8), identical(lineage$seeds, rep(11, 8)),
          identical(lineage$variation_scope, "batch"))

# Sample scope: row i alone with seed + i - 1, a different recipe from the batch draw.
augmented(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.2, seed = 11), variation_scope = "sample"))
per_row <- do.call(rbind, lapply(seq_along(train), function(i)
  n4m::n4m_augment(n4m::n4m_gaussian_noise(sigma = 0.2, seed = 11 + i - 1),
                   base[i, , drop = FALSE])))
stopifnot(identical(unname(seen$X[generated, ]), per_row), !identical(per_row, batch))

# Axis inputs follow the n4m manifest: required, optional or none; nanometres only.
fitted <- augmented(nirs4all_sample_augmentation("augmentation.environmental.temperature",
  list(seed = 3), variation_scope = "batch", axis = axis, axis_unit = "nm"))
stopifnot(identical(unname(seen$X[generated, ]),
  n4m::n4m_augment(n4m::n4m_constructor("augmentation.environmental.temperature")(seed = 3),
                   base, axis = axis)))
for (with_axis in c(FALSE, TRUE)) {
  augmented(nirs4all_sample_augmentation("augmentation.wavelength.wavelength_shift",
    list(seed = 5), variation_scope = "batch", axis = if (with_axis) axis else NULL,
    axis_unit = if (with_axis) "nm" else NULL))
  role <- n4m::n4m_constructor("augmentation.wavelength.wavelength_shift")(seed = 5)
  stopifnot(identical(unname(seen$X[generated, ]),
    n4m::n4m_augment(role, base, axis = if (with_axis) axis else NULL)))
}
refused(nirs4all_sample_augmentation("augmentation.environmental.temperature",
  list(seed = 3), variation_scope = "batch"), "requires a spectral axis")
refused(nirs4all_sample_augmentation("augmentation.environmental.temperature",
  list(seed = 3), variation_scope = "batch", axis = 1e7 / axis, axis_unit = "cm-1"),
  "axis_unit must be \"nm\"")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(seed = 3), variation_scope = "batch", axis = axis, axis_unit = "nm"), "takes no spectral axis")
refused(augmented(nirs4all_sample_augmentation("augmentation.environmental.temperature",
  list(seed = 3), variation_scope = "batch", axis = axis[-1L], axis_unit = "nm")),
  "axis length differs")

# Deterministic augmenter, unnamed rows and class labels.
X_plain <- unname(X[train, , drop = FALSE])
fitted <- augmented(nirs4all_sample_augmentation("augmentation.splines.spline_smoothing",
  list(seed = 1), variation_scope = "batch"), X_plain, unname(y[train]))
stopifnot(is.null(rownames(seen$X)), nrow(seen$X) == 16L, is.null(fitted$augmentation_lineage[[1L]]$sample_ids),
          identical(seen$X[9:16, ], n4m::n4m_augment(
            n4m::n4m_constructor("augmentation.splines.spline_smoothing")(seed = 1), X_plain)))
labels <- factor(rep(c("a", "b"), 4L))
classifier <- nirs4all_controller(fit = function(X, y) { seen$labels <- y; list() },
  predict = function(state, X) factor(rep("a", nrow(X)), levels = c("a", "b")),
  name = "capture_classes", task = "classification")
invisible(nirs4all_fit(nirs4all_pipeline(learner = classifier, augmentations = list(spec)),
                       X[train, , drop = FALSE], labels))
stopifnot(identical(unname(seen$labels), factor(c(as.character(labels), as.character(labels)),
                                                levels = c("a", "b"))))

# Retrain reapplies the augmentation on the new rows; a PLS learner fits the 16 rows.
pls <- nirs4all_fit(nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(spec)),
                    X[train, , drop = FALSE], y[train])
again <- nirs4all_retrain(pls, X[train, , drop = FALSE], y[train])
stopifnot(identical(predict(pls, heldout), predict(again, heldout)),
          length(pls$augmentation_lineage[[1L]]$sample_ids) == 8L)

# Refusals: joint X/y augmenters, implicit seeds or scope, unsupported controls, mixed kinds,
# changed specifications and portable export.
refused(nirs4all_sample_augmentation("augmentation.mixup.mixup", list(seed = 1),
  variation_scope = "batch"), "multi-parent lineage")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise", list(sigma = 0.1),
  variation_scope = "batch"), "explicit seed")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.1, seed = 1.5), variation_scope = "batch"), "exact nonnegative integer")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.1, seed = 1)), "variation_scope must be")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.1, seed = 1, width = 2), variation_scope = "batch"), "unknown")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.1, seed = 1), variation_scope = "batch", count = 2), "count = 1")
refused(nirs4all_sample_augmentation("augmentation.noise.gaussian_noise",
  list(sigma = 0.1, seed = 1), variation_scope = "batch", selection = "random"), "selection")
refused(nirs4all_sample_augmentation("aom_pop.aom_chain_fixed_fit", list(), variation_scope = "batch"),
  "not an n4m augmenter")
refused(nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(spec,
  nirs4all_native_augmentation("gaussian_noise", 0.1, seed = 1))), "of one kind")
changed <- spec
changed$params$seed <- -1
refused(nirs4all_fit(nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(changed)),
                     X[train, , drop = FALSE], y[train]), "exact nonnegative integer")
refused(nirs4all_export_pipeline(nirs4all_pipeline(learner = nirs4all_pls(2L),
  augmentations = list(spec))), "no portable train_augmentation node")

# The DAG node parameters carry the exact specification in the fingerprinted R sidecar.
if (requireNamespace("dagml", quietly = TRUE) &&
    identical(Sys.getenv("NIRS4ALL_REQUIRE_DAG_PARITY"), "1")) {
  cli <- Sys.getenv("NIRS4ALL_DAGML_CLI")
  outcome <- nirs4all_dag_cv_refit_predict(
    nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(spec)),
    X, unname(y), folds = 2L, sample_ids = ids, cli = cli)
  dsl <- jsonlite::read_json(file.path(outcome$workdir, "dsl.json"))
  oof <- outcome$oof_average_results[[1L]]$aggregated_predictions[[1L]]
  oof_values <- stats::setNames(vapply(oof$values, function(v) as.numeric(v[[1L]]), 1),
                                vapply(oof$unit_ids, `[[`, "", "id"))
  for (fold in dsl$split_invocation$fold_set$folds) {
    fold_train <- vapply(fold$train_sample_ids, identity, "")
    fold_test <- vapply(fold$validation_sample_ids, identity, "")
    local <- nirs4all_fit(nirs4all_pipeline(learner = nirs4all_pls(2L),
      augmentations = list(spec)), X[fold_train, , drop = FALSE], y[fold_train])
    stopifnot(identical(unname(oof_values[fold_test]),
                        as.numeric(predict(local, X[fold_test, , drop = FALSE]))))
  }
  message("sample augmentation stays fold-local across DAG OOF")
}
message("sample augmentation appends n4m rows with origin lineage")
