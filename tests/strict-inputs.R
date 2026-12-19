# Every product entry point that feeds n4m refuses targets, labels and group
# IDs whose length differs from the sample count: R would otherwise recycle
# them and n4m could no longer see the lost sample identity (audit F01).
library(nirs4all)

X <- outer(seq_len(24L), seq_len(10L), function(i, j) sin(i * j / 7) + i / 24 + j / 10)
n <- nrow(X)
y <- 1 + 0.6 * X[, 2L] - 0.3 * X[, 7L]
labels <- factor(rep(c("a", "b"), length.out = n))
groups <- sprintf("g%02d", rep(seq_len(8L), each = 3L))
# A divisor of n, a single value, and one value short.
wrong <- list(divisor = function(v) v[seq_len(n / 2)], scalar = function(v) v[1L],
              short = function(v) v[-1L])
refused <- function(expr, pattern, label) {
  error <- tryCatch({
    force(expr)
    NULL
  }, error = identity)
  if (!inherits(error, "error") || !grepl(pattern, conditionMessage(error), fixed = TRUE))
    stop(sprintf("%s: expected an error matching '%s', got: %s", label, pattern,
                 if (is.null(error)) "no error" else conditionMessage(error)))
}

pls <- nirs4all_pipeline(list(nirs4all_snv()), nirs4all_pls(n_components = 2L))
spa <- nirs4all_pipeline(list(nirs4all_spa(profile = "auswahl_0_9", n_components = 2L, top_k = 4L)),
                         nirs4all_lm())
plsda <- nirs4all_pipeline(list(nirs4all_snv()), nirs4all_sparse_pls_da(n_components = 2L))
fitted <- nirs4all_fit(pls, X, y)
roles <- list(pipeline = list("n4m:preprocessing.scatter.snv",
  list(class = "n4m:models.pls.pls_regression", params = list(n_components = 2L))))
kfold <- nirs4all_native_splitter("spxy_group_fold", n_splits = 3L)
portable <- system.file("extdata", "portable_snv_pls.json", package = "nirs4all",
                        mustWork = TRUE)

for (case in names(wrong)) {
  cut <- wrong[[case]]
  refused(nirs4all_fit(pls, X, cut(y)), "one finite numeric value per row", case)
  refused(nirs4all_fit(spa, X, cut(y)), "one finite numeric value per row", case)
  refused(nirs4all_fit(plsda, X, cut(labels)), "at least two observed classes", case)
  refused(nirs4all_retrain(fitted, X, cut(y)), "one finite numeric value per row", case)
  refused(nirs4all_fit_role_recipe(roles, X, cut(y)), "values; X has 24 rows", case)
  refused(nirs4all_native_split(nirs4all_native_splitter("spxy", test_size = 0.25), X, cut(y)),
          "aligned to sample_ids", case)
  refused(nirs4all_native_split(kfold, X, y, group_ids = cut(groups)),
          "aligned to sample_ids", case)
  refused(nirs4all_run_portable_pipeline(portable, list(X = X, y = cut(y))),
          "row-aligned", case)
  if (requireNamespace("dagml", quietly = TRUE)) {
    refused(nirs4all_dag_cv_refit_predict(pls, X, cut(y), folds = 3L, cli = "unused"),
            "one finite numeric value per row", case)
    refused(nirs4all_dag_cv_refit_predict(pls, X, y, folds = 3L, cli = "unused",
                                          group_ids = cut(groups)),
            "aligned to sample_ids", case)
  }
}
# A target matrix is not a vector of samples.
refused(nirs4all_fit(pls, X, cbind(y, y)), "one finite numeric value per row", "matrix")

# A missing-aware local controller owns the treatment of missing features.
masked <- X
masked[1L, 3L] <- NA_real_
masked[2L, 4L] <- NaN
seen <- new.env()
fit_mask <- function(X, y) {
  seen$fit <- X
  mean(y)
}
predict_mask <- function(state, X) {
  seen$predict <- X
  rep(state, nrow(X))
}
local <- nirs4all_controller(fit_mask, predict_mask, "masked", allow_missing = TRUE)
ordinary <- nirs4all_controller(fit_mask, predict_mask, "finite")
refused(nirs4all_fit(nirs4all_pipeline(learner = ordinary), masked, y),
        "non-empty finite numeric matrix", "ordinary learner")
pipeline <- nirs4all_pipeline(learner = local)
fit <- nirs4all_fit(pipeline, masked, y)
stopifnot(identical(seen$fit, masked), identical(nirs4all_preprocess(fit, masked), masked),
          identical(nirs4all_predict(fit, masked), rep(mean(y), n)), identical(seen$predict, masked))
refused(nirs4all_export_native_model(fit), "only a native n4m pipeline can be exported",
        "custom controller native export")
retrained <- nirs4all_retrain(fit, masked, y + 1)
stopifnot(identical(nirs4all_predict(retrained, masked), rep(mean(y + 1), n)))
refused(nirs4all_fit(nirs4all_pipeline(list(nirs4all_snv()), local), masked, y),
        "non-empty finite numeric matrix", "preprocessing")
refused(nirs4all_fit(pipeline, masked, replace(y, 3L, NA_real_)),
        "one finite numeric value per row", "target")
infinite <- masked
infinite[1L, 3L] <- Inf
refused(nirs4all_predict(fit, infinite), "numeric matrix without infinities", "infinite feature")

# Custom controllers opt in to either kind of non-finite feature independently.
infinite[3L, 5L] <- -Inf
with_infinities <- nirs4all_controller(fit_mask, predict_mask, "infinite",
                                     allow_infinite = TRUE)
with_both <- nirs4all_controller(fit_mask, predict_mask, "opted-in",
                                allow_missing = TRUE, allow_infinite = TRUE)
infinite_pipeline <- nirs4all_pipeline(learner = with_infinities)
opted_pipeline <- nirs4all_pipeline(learner = with_both)
refused(nirs4all_controller(fit_mask, predict_mask, "invalid", allow_infinite = NA),
        "allow_infinite must be TRUE or FALSE", "invalid opt-in")
refused(nirs4all_fit(infinite_pipeline, infinite, y),
        "numeric matrix without missing values", "infinity-only opt-in")
inf_only <- replace(infinite, is.na(infinite), 0)
stopifnot(identical(nirs4all_fit(infinite_pipeline, inf_only, y)$state, mean(y)),
          identical(seen$fit, inf_only))
refused(nirs4all_fit(pipeline, inf_only, y),
        "numeric matrix without infinities", "missing-only opt-in")
ordinary_fit <- nirs4all_fit(nirs4all_pipeline(learner = ordinary), X, y)
refused(nirs4all_predict(ordinary_fit, inf_only),
        "non-empty finite numeric matrix", "default prediction")
opted <- nirs4all_fit(opted_pipeline, infinite, y)
stopifnot(identical(seen$fit, infinite),
          identical(nirs4all_preprocess(opted, infinite), infinite),
          identical(nirs4all_predict(opted, infinite), rep(mean(y), n)),
          identical(seen$predict, infinite))
stopifnot(identical(nirs4all_retrain(opted, infinite, y + 1)$state, mean(y + 1)),
          identical(seen$fit, infinite))
refused(nirs4all_fit(nirs4all_pipeline(list(nirs4all_snv()), with_both), inf_only, y),
        "non-empty finite numeric matrix", "opted-in with preprocessing")
augmentation <- nirs4all_native_augmentation("gaussian_noise", .03, seed = 42)
refused(nirs4all_fit(nirs4all_pipeline(learner = with_both,
                    augmentations = list(augmentation)), inf_only, y),
        "non-empty finite numeric matrix", "opted-in with augmentation")
refused(nirs4all_fit(opted_pipeline, inf_only, y, preprocessing = "native_n4mp"),
        "non-empty finite numeric matrix", "opted-in with native preprocessing")
refused(nirs4all_fit(opted_pipeline, inf_only, replace(y, 3L, Inf)),
        "one finite numeric value per row", "infinite target")
invalid_out <- nirs4all_controller(fit_mask, function(state, X) rep(Inf, nrow(X)),
                                  "invalid-output", allow_infinite = TRUE)
invalid_fit <- nirs4all_fit(nirs4all_pipeline(learner = invalid_out), inf_only, y)
refused(nirs4all_predict(invalid_fit, inf_only),
        "controller returned invalid predictions", "infinite prediction")

classify <- nirs4all_controller(
  function(X, y) levels(y),
  function(state, X) factor(rep(state[1L], nrow(X)), levels = state),
  "opted-in classifier", task = "classification",
  predict_proba = function(state, X) {
    seen$proba <- X
    matrix(0.5, nrow(X), length(state), dimnames = list(NULL, state))
  },
  allow_missing = TRUE, allow_infinite = TRUE
)
classifier <- nirs4all_fit(nirs4all_pipeline(learner = classify), infinite, labels)
stopifnot(identical(nirs4all_predict(classifier, infinite),
                    factor(rep("a", n), levels = levels(labels))),
          all(nirs4all_predict_proba(classifier, infinite) == 0.5),
          identical(seen$proba, infinite))

# Joint regression controllers receive and return ordered response matrices.
joint_y <- cbind(first = y, second = y * 2 + 1)
joint <- nirs4all_controller(
  function(X, y) {
    stopifnot(identical(y, joint_y))
    colMeans(y)
  },
  function(state, X) matrix(rep(state, each = nrow(X)), nrow(X)),
  "joint response", multi_output = TRUE
)
joint_pipeline <- nirs4all_pipeline(learner = joint)
joint_fit <- nirs4all_fit(joint_pipeline, X, joint_y)
joint_out <- nirs4all_predict(joint_fit, X)
# Compare every returned value directly. Averaging the repeated predictions
# again can round differently on platforms with binary64 accumulation.
stopifnot(identical(dim(joint_out), dim(joint_y)),
          identical(colnames(joint_out), colnames(joint_y)),
          identical(as.vector(joint_out), rep(unname(colMeans(joint_y)), each = n)))
refused(nirs4all_fit(joint_pipeline, X, joint_y[-1L, ]),
        "one row per sample", "matrix target rows")
refused(nirs4all_fit(nirs4all_pipeline(learner = ordinary), X, joint_y),
        "one finite numeric value per row", "matrix target opt-in")
joint_fit$learner$predict <- function(state, X) rep(state[1L], nrow(X))
refused(nirs4all_predict(joint_fit, X),
        "invalid response matrix", "matrix prediction dimensions")

# The DAG route refuses the local-only controller options until it carries them.
if (requireNamespace("dagml", quietly = TRUE)) {
  for (learner in list(with_both, joint))
    refused(nirs4all_dag_cv_refit_predict(nirs4all_pipeline(learner = learner), X, y),
            "does not support controllers with allow_missing", "DAG local-only option")
}
