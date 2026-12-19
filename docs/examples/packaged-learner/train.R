# Synthetic absorbances and a noisy laboratory reference. IDs are not row numbers.
library(nirs4all)
X <- cbind(ref = c(1, 2, 1.3, 1.4, 1.6, 1.7, 1.9, 1.1, 1.8, 1.2, 1.5, 2.1),
           sample = c(0.7, 1.1, 1.4, 0.6, 1.5, 1.4, 1.3, 0.9, 0.9, 0.7, 1.1, 1.9))
ids <- paste0("id-", c(71, 3, 5, 6, 9, 36, 55, 24, 2, 20, 1, 4))
rownames(X) <- ids
y <- c(3, 5.3, 1.5, 5.2, 2.6, 3.3, 4.2, 2.8, 5.9, 4.2, 3.6, 2.5)
for (pkg in c("bandcontrast", "mlr3", "R6", "nirs4all", "dagml", "n4m"))
  cat(pkg, as.character(packageVersion(pkg)), find.package(pkg), "\n")

candidate <- function(learner) nirs4all_pipeline(learner = nirs4all_mlr3(learner))
models <- list(baseline = candidate(mlr3::lrn("regr.featureless")),
               bands = candidate(bandcontrast::band_learner()))
outcome <- nirs4all_dag_cv_refit_predict(models, X, y, folds = 3L, workdir = "run")

# Independent closed-form oracle. The installed learner uses a QR fit.
oracle <- function(rows, new_X) {
  d <- X[rows, "ref"] - X[rows, "sample"]
  slope <- cov(d, y[rows]) / var(d)
  mean(y[rows]) + slope * (new_X[, "ref"] - new_X[, "sample"] - mean(d))
}
close_to <- function(actual, expected) {
  stopifnot(length(actual) == length(expected), max(abs(actual - expected)) < 1e-10)
}
check_block <- function(block, keys, expected) {
  stopifnot(!anyDuplicated(keys), setequal(keys, ids), all(lengths(block$values) == 1L))
  close_to(unlist(block$values), expected[match(keys, ids)])
}

catalog <- outcome$bundle$metadata$variant_catalog
variant <- setNames(vapply(catalog, `[[`, "", "variant_id"),
                    vapply(catalog, function(v) v$choices$nirs4all_r_pipeline$label, ""))
stopifnot(length(variant) == 2L, setequal(names(variant), names(models)),
          outcome$fit_cv_result_count == 3L, outcome$refit_result_count == 1L)
oof <- matrix(NA_real_, nrow(X), 2L, dimnames = list(ids, names(models)))
for (fold in 0:2) {
  valid <- (seq_along(ids) - 1L) %% 3L == fold
  oof[valid, "baseline"] <- mean(y[!valid])
  oof[valid, "bands"] <- oracle(!valid, X[valid, ])
  for (label in names(models)) {
    score <- Filter(function(s) identical(s$variant_id, variant[[label]]) &&
      identical(s$partition, "validation") && identical(s$fold_id, paste0("fold:", fold)),
      outcome$bundle$scores$reports)
    stopifnot(length(score) == 1L)
    close_to(score[[1L]]$metrics$rmse, sqrt(mean((oof[valid, label] - y[valid])^2)))
  }
}
rmse <- sqrt(colMeans((oof - y)^2))
stopifnot(rmse["bands"] < rmse["baseline"],
          identical(outcome$bundle$selected_variant_id, variant[["bands"]]),
          length(outcome$oof_average_results) > 0L)
for (average in outcome$oof_average_results) {
  stopifnot(length(average$aggregated_predictions) == 1L)
  block <- average$aggregated_predictions[[1L]]
  stopifnot(identical(block$partition, "validation"))
  keys <- vapply(block$unit_ids, `[[`, "", "id")
  check_block(block, keys, oof[, "bands"])
  check_block(average$regression_targets[[1L]],
              vapply(average$regression_targets[[1L]]$unit_ids, `[[`, "", "id"), y)
}
stopifnot(length(outcome$replay_prediction_blocks) == 1L,
          length(outcome$bundle$refit_artifacts) == 1L,
          identical(outcome$bundle$refit_artifacts[[1L]]$artifact$backend, "rds"))
block <- outcome$replay_prediction_blocks[[1L]]
check_block(block, unlist(block$sample_ids), oracle(seq_along(ids), X))

# The consumer receives only a new matrix, the expected predictions and the approved archive.
fresh <- cbind(ref = c(1.33, 1.28, 1.73, 1.62), sample = c(1.07, 0.5, 1.78, 1.06))
rownames(fresh) <- c("new-12", "new-3", "new-27", "new-5")
saveRDS(list(X = fresh, expected = oracle(seq_along(ids), fresh)), "challenge.rds")
archive <- nirs4all_dag_export(outcome, "winner.n4a")
writeLines(archive$report$archive_sha256, "approved.sha256")
cat("Producer", Sys.getpid(), "validated 3 folds, 12 OOF rows and one refit\n")
print(rmse)
