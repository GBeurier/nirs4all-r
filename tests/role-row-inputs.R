# Named per-sample inputs of generic n4m role recipes (n4m ABI 2.28): EPO
# fitted and applied with the measured d of each row, aligned by sample ID.
library(nirs4all)
source(if (file.exists("helpers/core_roles.R"))
  "helpers/core_roles.R" else "tests/helpers/core_roles.R", local = TRUE)

refused <- function(expr) tryCatch({ force(expr); "" }, error = conditionMessage)
make_rows <- function(prefix, order) {
  i <- order - 1L
  X <- t(vapply(i, function(r) sin((r * 8 + 0:7) * 0.37) + (0:7) / 10, numeric(8)))
  rownames(X) <- sprintf("%s-%d", prefix, i)
  X
}
d_of <- function(ids) {
  k <- as.numeric(sub(".*-", "", ids))
  list(sample_ids = ids, values = 0.2 + 0.03 * k - 0.001 * k * k)
}
ridge <- list(class = "n4m:models.regularized.ridge", params = list(alpha = 0.125))
epo <- list(pipeline = list(list(class = "n4m:preprocessing.orthogonalization.epo",
                                 params = list(scale = TRUE)), ridge))
X <- make_rows("cal", seq_len(30L))
y <- seq_len(30L) / 10
ids <- rownames(X)
if (core_available) {
  fitted <- nirs4all_fit_role_recipe(epo, X, y, sample_ids = ids,
                                     row_inputs = list(external_parameter = d_of(ids)))
  Xn <- make_rows("ev", ((0:29) * 7L) %% 30L + 1L)
  idn <- rownames(Xn)
  out <- nirs4all_preprocess(fitted, Xn, sample_ids = idn,
                             row_inputs = list(external_parameter = d_of(idn)))

  # The n4m role pipeline called directly with the same d.
  direct <- n4m::n4m_estimator_fit(
    n4m::n4m_role_pipeline(list(list(method_id = "preprocessing.orthogonalization.epo",
                                     params = list(scale = TRUE)),
                                list(method_id = "models.regularized.ridge",
                                     params = list(alpha = 0.125)))),
    unname(X), y, external_parameter = d_of(ids)$values)
  expected <- n4m::n4m_estimator_transform(direct, unname(Xn),
                                           external_parameter = d_of(idn)$values)
  stopifnot(identical(unname(out), expected), identical(rownames(out), idn))
  # Current Methods EPO learns a fixed projection. The held-out d has no effect.
  calibration_only <- n4m::n4m_estimator_transform(direct, unname(Xn))
  stopifnot(identical(calibration_only, expected),
            identical(unname(nirs4all_preprocess(fitted, Xn)), calibration_only))

  # Held-out alignment: reversed rows (and their d) give the same values by ID.
  rev_n <- Xn[rev(seq_len(nrow(Xn))), , drop = FALSE]
  again <- nirs4all_preprocess(fitted, rev_n, row_inputs = list(external_parameter = d_of(rownames(rev_n))))
  stopifnot(identical(again[idn, , drop = FALSE], out))

  # A d keyed by other IDs, or in another order, is refused, never reordered.
  stopifnot(grepl("not aligned", refused(nirs4all_preprocess(
    fitted, Xn, row_inputs = list(external_parameter = d_of(rev(idn)))))))
  stopifnot(grepl("not aligned", refused(nirs4all_fit_role_recipe(
    epo, X, y, sample_ids = ids, row_inputs = list(external_parameter = d_of(rev(ids)))))))
  stopifnot(grepl("sample_ids", refused(nirs4all_preprocess(
    fitted, unname(Xn), row_inputs = list(external_parameter = d_of(idn))))))
  # n4m refuses the input when no step takes it.
  snv <- list(pipeline = list("n4m:preprocessing.scatter.snv", ridge))
  stopifnot(grepl("not used by any step", refused(nirs4all_fit_role_recipe(
    snv, X, y, sample_ids = ids, row_inputs = list(external_parameter = d_of(ids))))))
  cat("role row inputs: OK\n")
}
