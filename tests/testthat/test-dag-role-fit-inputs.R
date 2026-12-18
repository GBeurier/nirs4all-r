source(test_path("..", "helpers", "core_roles.R"), local = TRUE)

role_fixture <- function() {
  ids <- paste0("sample:", 1:24)
  X <- outer(seq_along(ids), 1:6, function(i, j) sin(i * j / 11) + cos(i / 9 + j / 3))
  colnames(X) <- as.character(seq(1000, 1100, by = 20))
  list(X = X, y = 0.7 * X[, 1L] - 0.2 * X[, 3L] + sin(seq_along(ids)),
    ids = ids, fit = c(17:10, 1:9), valid = 18:24)
}

fit_view <- function(source, ids, partition = "fold_train", columns = NULL) {
  list(source_ids = source, sample_ids = ids, partition = partition, columns = columns,
    include_augmented = FALSE, include_excluded = identical(partition, "fold_validation"))
}

role_cv <- function(fixture, sources, steps, views, fit_inputs = list(), influence = NULL) {
  manifest <- list(controller_id = "controller:methods.r.regression", controller_version = "1.0.0",
    operator_kind = "model", capabilities = list("consumes_oof_predictions"))
  prepared <- nirs4all_dag_role_adapter(sources,
    list(model = list(type = "N4mRolePipeline", steps = steps)), manifest, manifest,
    targets = list(values = fixture$y, sample_ids = fixture$ids), allow_fit = TRUE,
    fit_inputs = fit_inputs)
  on.exit(unlink(prepared$workdir, recursive = TRUE))
  controller <- nirs4all:::.nirs4all_role_controller(readRDS(file.path(prepared$workdir, "config.rds")))
  on.exit(controller$close(), add = TRUE, after = FALSE)
  task <- list(run_id = "run:fit-inputs", fold_id = "fold:outer", phase = "FIT_CV",
    node_plan = list(kind = "model", controller_id = manifest$controller_id,
      controller_version = manifest$controller_version, node_id = "model"),
    data_views = views, prediction_inputs = list(), fit_influence = influence)
  unlist(controller$invoke(task)$predictions[[1L]]$values, use.names = FALSE)
}

test_that("scheduled weights are projected by ID and reach the Methods fit", {
  skip_on_os("windows")
  skip_if_not(core_available, "Core role execution requires nirs4all-core-archive")
  f <- role_fixture()
  order <- rev(seq_along(f$ids))
  source <- list(X = f$X[order, ], sample_ids = f$ids[order])
  views <- list(x = fit_view("nir", f$ids[f$fit]),
    "x:validation" = fit_view("nir", f$ids[f$valid], "fold_validation"))
  steps <- list(list(methodId = "models.regularized.weighted_pls"))
  weights <- seq(0.1, 4, length.out = length(f$ids))
  shuffled_fit <- rev(f$fit)
  influence <- list(mechanism = "sample_weights",
    fit_sample_ids = as.list(f$ids[shuffled_fit]), row_weights = as.list(weights[shuffled_fit]))
  estimate <- role_cv(f, list(nir = source), steps, views, influence = influence)
  direct <- n4m::n4m_estimator_fit(n4m::n4m_role_pipeline("models.regularized.weighted_pls"),
    f$X[f$fit, ], f$y[f$fit], sample_weight = weights[f$fit])
  expect_equal(estimate, as.numeric(predict(direct, f$X[f$valid, ])), tolerance = 1e-12)
  unweighted <- role_cv(f, list(nir = source), steps, views)
  expect_gt(max(abs(estimate - unweighted)), 1e-3)
  from_dataset <- list(sample_weight = list(sample_ids = f$ids[order], values = weights[order]))
  expect_identical(role_cv(f, list(nir = source), steps, views, fit_inputs = from_dataset), estimate)

  original <- influence
  influence$fit_sample_ids[[1L]] <- f$ids[f$valid[1L]]
  expect_error(role_cv(f, list(nir = source), steps, views, influence = influence),
    "cover the fit rows")
  influence <- original
  expect_error(role_cv(f, list(nir = source), list(list(methodId = "models.regularized.ridge")),
    views, influence = influence), "require a declaring Methods step")
})

test_that("spectral coordinates and block widths follow the selected columns", {
  skip_on_os("windows")
  skip_if_not(core_available, "Core role execution requires nirs4all-core-archive")
  f <- role_fixture()
  columns <- c(1L, 3L, 5L, 6L)
  source <- list(X = f$X, sample_ids = f$ids)
  views <- list(x = fit_view("nir", f$ids[f$fit], columns = colnames(f$X)[columns]),
    "x:validation" = fit_view("nir", f$ids[f$valid], "fold_validation", colnames(f$X)[columns]))
  resample <- list(methodId = "preprocessing.resampling.resampler",
    params = list(target_wavelengths = c(1000, 1020, 1050, 1085, 1100)))
  ridge <- list(methodId = "models.regularized.ridge", params = list(alpha = 0.2))
  steps <- list(resample, ridge)
  direct <- n4m::n4m_estimator_fit(n4m::n4m_role_pipeline(list(
    list(method_id = resample$methodId, params = resample$params),
    list(method_id = ridge$methodId, params = ridge$params))),
    f$X[f$fit, columns], f$y[f$fit], axis = as.double(colnames(f$X)[columns]))
  expect_equal(role_cv(f, list(nir = source), steps, views),
    as.numeric(predict(direct, f$X[f$valid, columns])), tolerance = 1e-12)
  source$wavelengths <- as.double(colnames(f$X))
  colnames(source$X) <- paste0("band", seq_len(ncol(source$X)))
  views$x$columns <- views[["x:validation"]]$columns <- colnames(source$X)[columns]
  expect_equal(role_cv(f, list(nir = source), steps, views),
    as.numeric(predict(direct, f$X[f$valid, columns])), tolerance = 1e-12)
  source$wavelengths <- NULL
  expect_error(role_cv(f, list(nir = source), steps, views), "missing required fit input 'axis'")

  mb <- list(list(methodId = "models.multiblock.mb_pls"))
  left <- list(X = f$X[, 1:2], sample_ids = f$ids)
  right <- list(X = f$X[, 3:6], sample_ids = f$ids)
  views <- list(z = fit_view("right", f$ids[f$fit]), a = fit_view("left", f$ids[f$fit]),
    "z:validation" = fit_view("right", f$ids[f$valid], "fold_validation"),
    "a:validation" = fit_view("left", f$ids[f$valid], "fold_validation"))
  from_blocks <- role_cv(f, list(left = left, right = right), mb, views)
  views <- list(x = fit_view("nir", f$ids[f$fit]),
    "x:validation" = fit_view("nir", f$ids[f$valid], "fold_validation"))
  expect_error(role_cv(f, list(nir = source), mb, views), "missing required fit input 'blocks'")
  mb[[1L]]$params <- list(fit_inputs_v1 = list(blocks = list(2L, 4L)))
  expect_equal(role_cv(f, list(nir = source), mb, views), from_blocks, tolerance = 1e-12)
})

test_that("Core resolves shuffled operands only on the scheduled view", {
  skip_on_os("windows")
  skip_if_not(core_available, "Core role execution requires nirs4all-core-archive")
  f <- role_fixture()
  ids <- f$ids
  source <- list(X = f$X, sample_ids = ids)
  views <- list(x = fit_view("nir", ids[f$fit]),
    "x:validation" = fit_view("nir", ids[f$valid], "fold_validation"))
  table <- function(values) list(sample_ids = rev(ids), values = rev(values))
  ridge <- list(methodId = "models.regularized.ridge")
  epo <- list(list(methodId = "preprocessing.orthogonalization.epo"), ridge)
  external <- seq(0.4, 0.8, length.out = length(ids))
  fit <- function(steps, ...) role_cv(f, list(nir = source), steps, views, list(...))
  estimate <- fit(epo, external_parameter = table(external))
  external[f$valid] <- 100
  expect_identical(fit(epo, external_parameter = table(external)), estimate)
  grouped <- epo
  grouped[[1]]$params <- list(differences = "groups")
  groups <- rep(c("one", "two"), length.out = length(ids))
  expect_identical(fit(grouped, groups = table(groups)),
    fit(grouped, groups = table(as.integer(groups == "two"))))
  interval <- list(list(methodId = "selection.interval_select", params = list(
    interval_width = 3L, cv = 4L)), ridge)
  folds <- rep(0:3, length.out = length(ids))
  expect_identical(fit(interval, fold_ids = table(folds)),
    fit(interval, fold_ids = list(sample_ids = ids[f$fit], values = folds[f$fit])))

  sparse <- list(list(methodId = "models.sparse.group_sparse_pls"))
  expect_error(fit(sparse), "missing required fit input 'feature_groups'")
  source$feature_groups <- rep(1:3, each = 2L)
  estimate <- fit(sparse)
  sparse[[1]]$params <- list(fit_inputs_v1 = list(feature_groups = as.list(source$feature_groups)))
  source$feature_groups <- NULL
  expect_identical(fit(sparse), estimate)

  transfer <- list(list(methodId = "models.transfer.di_pls"))
  expect_error(fit(transfer), "missing required fit input 'target_domain'")
  domain <- function(reference, rows = NULL) role_cv(f, list(nir = source, ref = reference),
    transfer, views, list(X_target = list(source = "ref", sample_ids = rows)))
  reference <- list(X = f$X + 0.013, sample_ids = ids)
  estimate <- domain(reference)
  shuffled <- list(X = reference$X[rev(seq_along(ids)), c(4:6, 1:3)], sample_ids = rev(ids))
  expect_identical(domain(shuffled), estimate)
  for (row in c(f$fit[1], f$valid[1]))
    expect_error(domain(reference, ids[row]), "overlaps the fit or evaluation rows")
  # An independent target-domain reference must also exclude test IDs
  # when scoring an external cohort alongside the validation fold.
  views[["x:validation"]] <- fit_view("nir", ids[18:21], "fold_validation")
  views[["x:test"]] <- fit_view("nir", ids[22:24], "predict")
  expect_error(domain(reference, ids[22:24]), "overlaps the fit or evaluation rows")
  reference$sample_ids <- paste0("reference:", seq_along(ids))
  shuffled$sample_ids <- rev(reference$sample_ids)
  rows <- reference$sample_ids[c(7L, 5L, 4L)]
  expect_identical(domain(shuffled, rows), domain(reference, rows))
})
