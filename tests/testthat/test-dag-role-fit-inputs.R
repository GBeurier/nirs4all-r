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

  influence$fit_sample_ids[[1L]] <- f$ids[f$valid[1L]]
  expect_error(role_cv(f, list(nir = source), steps, views, influence = influence),
    "cover the fit rows")
  expect_error(role_cv(f, list(nir = source), list(list(methodId = "models.regularized.ridge")),
    views, influence = influence), "require a declaring Methods step")
})

test_that("spectral coordinates and block widths follow the selected columns", {
  skip_on_os("windows")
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
  expect_error(role_cv(f, list(nir = source), steps, views), "Missing required Methods fit input axis")

  mb <- list(list(methodId = "models.multiblock.mb_pls"))
  left <- list(X = f$X[, 1:2], sample_ids = f$ids)
  right <- list(X = f$X[, 3:6], sample_ids = f$ids)
  views <- list(z = fit_view("right", f$ids[f$fit]), a = fit_view("left", f$ids[f$fit]),
    "z:validation" = fit_view("right", f$ids[f$valid], "fold_validation"),
    "a:validation" = fit_view("left", f$ids[f$valid], "fold_validation"))
  from_blocks <- role_cv(f, list(left = left, right = right), mb, views)
  views <- list(x = fit_view("nir", f$ids[f$fit]),
    "x:validation" = fit_view("nir", f$ids[f$valid], "fold_validation"))
  expect_error(role_cv(f, list(nir = source), mb, views), "Missing required Methods fit input blocks")
  mb[[1L]]$params <- list(fit_inputs_v1 = list(blocks = list(2L, 4L)))
  expect_equal(role_cv(f, list(nir = source), mb, views), from_blocks, tolerance = 1e-12)
})

test_that("the manifest gates remaining row, feature and reference operands", {
  f <- role_fixture()
  ids <- f$ids
  X <- f$X
  columns <- c(4:6, 1:3)
  reference <- (X + 0.013)[rev(seq_along(ids)), columns]
  steps <- lapply(c("preprocessing.orthogonalization.epo", "selection.spa",
    "models.sparse.group_sparse_pls", "models.transfer.di_pls"), function(methodId)
      list(methodId = methodId, params = list()))
  table <- function(values) list(sample_ids = rev(ids), values = rev(values))
  groups <- rep(c("one", "two"), length.out = length(ids))
  folds <- rep(1:4, length.out = length(ids))
  external <- seq(0.4, 0.8, length.out = length(ids))
  config <- list(sources = list(reference = list(X = reference, sample_ids = rev(ids),
    feature_names = colnames(reference))),
    fit_inputs = list(groups = table(groups), fold_ids = table(folds),
      external_parameter = table(external), X_target = list(source = "reference")))
  feature_groups <- rep(1:3, each = 2L)
  fit <- list(X = X[f$fit, ], sample_ids = ids[f$fit],
    blocks = list(list(source_feature_names = colnames(X), feature_groups = feature_groups)))
  collect <- nirs4all:::.nirs4all_role_fit_inputs
  inputs <- collect(steps, fit, ids[f$valid], config, NULL)
  expect_identical(inputs$groups, groups[f$fit])
  expect_identical(inputs$fold_ids, folds[f$fit])
  expect_identical(inputs$external_parameter, external[f$fit])
  expect_identical(inputs$feature_groups, feature_groups)
  expect_identical(inputs$X_target, (X + 0.013)[f$fit, ])
  expect_length(collect(list(list(methodId = "models.regularized.ridge")), fit,
    ids[f$valid], config, NULL), 0L)

  fit$blocks[[1L]]$feature_groups <- NULL
  expect_error(collect(steps, fit, ids[f$valid], config, NULL),
    "Missing required Methods fit input feature_groups")
  steps[[3L]]$params <- list(fit_inputs_v1 = list(feature_groups = as.list(feature_groups)))
  expect_identical(collect(steps, fit, ids[f$valid], config, NULL)$feature_groups, feature_groups)
  config$fit_inputs$X_target$sample_ids <- ids[f$valid[1L]]
  expect_error(collect(steps, fit, ids[f$valid], config, NULL), "overlaps the fit or evaluation rows")
  new_ids <- paste0("reference:", seq_along(ids))
  config$sources$reference$sample_ids <- new_ids
  config$fit_inputs$X_target$sample_ids <- new_ids[c(7L, 5L, 4L)]
  expect_identical(collect(steps, fit, ids[f$valid], config, NULL)$X_target,
    reference[c(7L, 5L, 4L), match(colnames(X), colnames(reference))])
  config$fit_inputs$X_target <- NULL
  expect_error(collect(steps, fit, ids[f$valid], config, NULL),
    "Missing required Methods fit input X_target")
})
