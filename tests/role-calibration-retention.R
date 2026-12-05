# Calibration retention of generic n4m role recipes (n4m ABI 2.27): the
# calibration keep mask of the very fit, labelled with the fit sample IDs.
library(nirs4all)

make_fit <- function(order = seq_len(30L)) {
  i <- order - 1L
  X <- t(vapply(i, function(r) sin((r * 3 + 0:2) * 0.37) + 0:2, numeric(3)))
  y <- ifelse(i == 4L, 80, ifelse(i == 17L, -90, i / 10))
  rownames(X) <- sprintf("cal-%d", i)
  list(X = X, y = y)
}
filter_only <- list(pipeline = list("n4m:filters.y_outlier"))
with_model <- list(pipeline = list("n4m:filters.y_outlier",
                                   list(class = "n4m:models.regularized.ridge",
                                        params = list(alpha = 0.125))))

fit <- make_fit()
retention <- nirs4all_fit_role_recipe(filter_only, fit$X, fit$y)
result <- nirs4all_calibration_retention(retention)
stopifnot(identical(result$name, "calibration-keep-mask"),
          identical(result$input_partition, "fit"),
          identical(result$sample_ids, rownames(fit$X)),
          identical(result$retained_ids, setdiff(rownames(fit$X), c("cal-4", "cal-17"))))
# The same filter in front of a model keeps the same rows.
model <- nirs4all_fit_role_recipe(with_model, fit$X, fit$y)
stopifnot(identical(nirs4all_calibration_retention(model), result))

# Identity, not position: permuted rows keep the same IDs.
reversed <- make_fit(30:1)
again <- nirs4all_calibration_retention(nirs4all_fit_role_recipe(filter_only, reversed$X, reversed$y))
stopifnot(identical(again$values[order(again$sample_ids)], result$values[order(result$sample_ids)]),
          !identical(again$values, result$values))

# Explicit sample IDs win over row names, and must be one unique ID per row.
named <- nirs4all_fit_role_recipe(filter_only, unname(fit$X), fit$y,
                                  sample_ids = sprintf("id-%02d", 1:30))
stopifnot(identical(nirs4all_calibration_retention(named)$retained_ids,
                    sprintf("id-%02d", setdiff(1:30, c(5L, 18L)))))
bad <- tryCatch(nirs4all_fit_role_recipe(filter_only, unname(fit$X), fit$y,
                                         sample_ids = rep("a", 30)), error = conditionMessage)
stopifnot(grepl("unique", bad))

# A retention recipe neither predicts nor exports.
refused <- function(expr) tryCatch({ force(expr); "" }, error = conditionMessage)
stopifnot(grepl("sample filters only", refused(nirs4all_predict(retention, fit$X))),
          grepl("sample filters only", refused(nirs4all_export_trained_pipeline(retention))))
# No fit sample IDs, no calibration retention: positional data and imports.
positional <- nirs4all_fit_role_recipe(with_model, unname(fit$X), fit$y)
stopifnot(grepl("without sample_ids", refused(nirs4all_calibration_retention(positional))))
envelope <- nirs4all_export_trained_pipeline(model)
imported <- nirs4all_import_trained_pipeline(envelope)
stopifnot(grepl("imported from an envelope", refused(nirs4all_calibration_retention(imported))))
cat("role calibration retention: OK\n")
