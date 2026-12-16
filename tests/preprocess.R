# nirs4all_preprocess(): the matrix the fitted learner receives, computed by
# the owner of the fitted state, with sample and feature identities; and its
# refusals.
library(nirs4all)
source(if (file.exists("helpers/core_roles.R"))
  "helpers/core_roles.R" else "tests/helpers/core_roles.R", local = TRUE)

refused <- function(expr, pattern) {
  error <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  if (!inherits(error, "error") || !grepl(pattern, conditionMessage(error), fixed = TRUE))
    stop(sprintf("expected an error matching '%s', got: %s", pattern,
                 if (is.null(error)) "no error" else conditionMessage(error)))
}

# n4m role pipelines: n4m's role-pipeline transform. The bundled recipe has a
# sample filter, SNV, a variance selector (top 16) and CPPLS.
fixture <- jsonlite::fromJSON(system.file("extdata", "python_trained_roles_v8.json",
                                          package = "nirs4all", mustWork = TRUE),
                              simplifyVector = TRUE)
x_train <- fixture$x_train
x_test <- fixture$x_test
rownames(x_test) <- sprintf("test-%02d", seq_len(nrow(x_test)))
recipe <- fixture$regression$envelope$recipe
if (core_available) {
  fitted <- nirs4all_fit_role_recipe(recipe, x_train, fixture$regression$y_train)
  before <- nirs4all_predict(fitted, x_test)
  out <- nirs4all_preprocess(fitted, x_test)
  stopifnot(is.matrix(out), is.double(out), identical(dim(out), c(nrow(x_test), 16L)),
            identical(rownames(out), rownames(x_test)), is.null(colnames(out)),
            all(is.finite(out)))
  # Exactly the owner's transform, which is the terminal learner's input.
  native <- n4m::n4m_estimator_transform(fitted$role_pipeline, x_test)
  stopifnot(identical(unname(out), native))
  steps <- n4m::n4m_role_pipeline_steps(fitted$role_pipeline)
  stopifnot(steps$n_features_in[nrow(steps)] == ncol(out))
  # Prediction is unchanged by the call.
  stopifnot(identical(nirs4all_predict(fitted, x_test), before))
  # The trained v8 envelope replays the same output.
  replayed <- nirs4all_import_trained_pipeline(nirs4all_export_trained_pipeline(fitted))
  stopifnot(identical(nirs4all_preprocess(replayed, x_test), out))
}
# A Python-trained classifier envelope also exposes its input (SNV only).
classifier <- nirs4all_import_trained_pipeline(as.character(jsonlite::toJSON(
  fixture$classification$envelope, auto_unbox = TRUE, digits = NA)))
snv <- nirs4all_preprocess(classifier, x_test)
stopifnot(identical(dim(snv), dim(x_test)),
          identical(unname(snv), n4m::n4m_estimator_transform(classifier$role_pipeline,
                                                               x_test)))
if (core_available) {
  # The width is checked by n4m.
  refused(nirs4all_preprocess(fitted, x_test[, -1L, drop = FALSE]), "")
  # Stored column names are checked by n4m: reordered columns are refused.
  named_train <- x_train
  colnames(named_train) <- sprintf("nm%03d", seq_len(ncol(x_train)))
  named <- nirs4all_fit_role_recipe(recipe, named_train, fixture$regression$y_train)
  named_test <- x_test
  colnames(named_test) <- colnames(named_train)
  stopifnot(identical(nirs4all_preprocess(named, named_test),
                      nirs4all_preprocess(fitted, x_test)))
  refused(nirs4all_preprocess(named, named_test[, rev(seq_len(ncol(named_test)))]), "")
}

# Legacy R-owned steps: the fitted step states replayed for prediction.
set.seed(11)
X <- matrix(rnorm(40 * 24, sd = 0.2), 40, 24) +
  matrix(seq(0, 1, length.out = 24), 40, 24, byrow = TRUE)
colnames(X) <- sprintf("wl_%04d", seq(1000, by = 10, length.out = 24))
rownames(X) <- sprintf("s%02d", seq_len(40))
y <- as.numeric(X[, 4] - 2 * X[, 17] + rnorm(40, sd = 0.01))
train <- 1:30
held <- X[31:40, ]
pipeline <- nirs4all_pipeline(list(nirs4all_msc(), nirs4all_savgol(5L, 2L, 1L),
                                   nirs4all_spa(profile = "auswahl_0_9", top_k = 6L, n_components = 3L)),
                              nirs4all_pls(n_components = 2L))
if (core_available) {
  legacy <- nirs4all_fit(pipeline, X[train, ], y[train])
  stopifnot(identical(legacy$preprocessing_owner, "external_r"))
  before <- nirs4all_predict(legacy, held)
  out <- nirs4all_preprocess(legacy, held)
  stopifnot(identical(out, nirs4all:::nirs4all_transform(held, legacy$steps,
                                                         legacy$step_states)),
            identical(dim(out), c(nrow(held), 6L)),
            identical(rownames(out), rownames(held)),
            identical(colnames(out), colnames(X)[sort(legacy$step_states[[3L]])]),
            identical(as.numeric(legacy$learner$predict(legacy$state, out)), before),
            identical(nirs4all_predict(legacy, held), before))
  # The portable trained envelope replays the same output.
  portable <- nirs4all_import_trained_pipeline(nirs4all_export_trained_pipeline(legacy))
  stopifnot(identical(nirs4all_preprocess(portable, held), out))
  # A nirs4all dataset is accepted like nirs4all_predict().
  stopifnot(identical(nirs4all_preprocess(legacy, structure(list(X = held, y = y[31:40]),
                                                            class = "nirs4all_dataset")), out))
  refused(nirs4all_preprocess(legacy, held[, -1L]), "X has 23 features; expected 24")
  refused(nirs4all_preprocess(legacy, held[, rev(seq_len(ncol(held)))]),
          "X feature names or order differ from training")
}
# Concatenated branches prefix the column names with the branch name.
branched <- nirs4all_fit(nirs4all_pipeline(list(nirs4all_concat(list(
  detrend = list(nirs4all_detrend()), snv = list(nirs4all_snv())))), nirs4all_pls(2L)), X[train, ], y[train])
wide <- nirs4all_preprocess(branched, held)
stopifnot(identical(colnames(wide), c(paste0("detrend::", colnames(X)),
                                      paste0("snv::", colnames(X)))),
          identical(rownames(wide), rownames(held)),
          identical(as.numeric(branched$learner$predict(branched$state, wide)),
                    nirs4all_predict(branched, held)))
# Training-only augmentations never reach the output.
augmented <- nirs4all_fit(nirs4all_pipeline(list(nirs4all_snv()), nirs4all_pls(2L),
  augmentations = list(nirs4all_native_augmentation("gaussian_noise", 0.01, seed = 3))),
  X[train, ], y[train])
stopifnot(identical(nirs4all_preprocess(augmented, held),
                    nirs4all:::nirs4all_transform(held, augmented$steps,
                                                  augmented$step_states)))

# Native N4MP chain: the fitted n4m preprocessing state.
n4mp <- nirs4all_fit(nirs4all_pipeline(list(nirs4all_snv(), nirs4all_msc(),
                                            nirs4all_savgol(7L, 2L, 1L)),
                                       nirs4all_pls(2L)),
                     X[train, ], y[train], preprocessing = "native_n4mp")
stopifnot(identical(n4mp$preprocessing_owner, "native_n4mp"))
out <- nirs4all_preprocess(n4mp, held)
stopifnot(identical(out, nirs4all:::nirs4all_n4mp_transform(n4mp$native_preprocessing,
                                                            held)),
          identical(dimnames(out), dimnames(held)),
          identical(as.numeric(n4mp$learner$predict(n4mp$state, out)),
                    nirs4all_predict(n4mp, held)))
n4mp_replayed <- nirs4all_import_trained_pipeline(nirs4all_export_trained_pipeline(n4mp))
stopifnot(identical(nirs4all_preprocess(n4mp_replayed, held), out))

# Embedded SNV -> Savitzky-Golay -> SIMPLS: the preprocessing output stays
# inside the native model and is refused, also after a raw N4MM import.
embedded <- nirs4all_fit(nirs4all_pipeline(list(nirs4all_snv(), nirs4all_savgol(5L)),
                                           nirs4all_pls(2L)), X[train, ], y[train])
stopifnot(identical(embedded$preprocessing_owner, "embedded_methods"))
refused(nirs4all_preprocess(embedded, held), "exposes no preprocessing output")
imported <- nirs4all_import_native_model(nirs4all_export_native_model(embedded),
  nirs4all_pipeline(list(nirs4all_snv(), nirs4all_savgol(5L)), nirs4all_pls(2L)),
  colnames(X))
refused(nirs4all_preprocess(imported, held), "exposes no preprocessing output")
stopifnot(is.numeric(nirs4all_predict(embedded, held)))

# Anything other than a fitted local pipeline is refused.
refused(nirs4all_preprocess(pipeline, held), "object must be a fitted nirs4all pipeline")
if (core_available) {
  refused(nirs4all_preprocess(fitted$role_pipeline, x_test),
          "object must be a fitted nirs4all pipeline")
}
