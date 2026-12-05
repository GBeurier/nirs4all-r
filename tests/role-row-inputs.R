# Named per-sample inputs of generic n4m role recipes (n4m ABI 2.28): EPO
# fitted and applied with the measured d of each row, aligned by sample ID,
# and the typed component scores of a projection (LVSE / GCU encoding).
library(nirs4all)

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
# Without the held-out d: EPO's calibration-only transform.
stopifnot(!identical(unname(nirs4all_preprocess(fitted, Xn)), expected))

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
# EPO is column-aligned: spectra, not component scores.
stopifnot(grepl("column-aligned", refused(nirs4all_component_scores(fitted, Xn))))

for (case in list(
  list(params = list(kind = "lvse", width = 4L, rank = 2L),
       encoder = function(X) n4m::lvse_fit(X, width = 4L, rank = 2L)),
  list(params = list(kind = "gcu", rank = 1L, max_iter = 100L, tol = 1e-8),
       encoder = function(X) n4m::gcu_fit(X, rank = 1L, max_iter = 100L, tol = 1e-8)))) {
  recipe <- list(pipeline = list(list(class = "n4m:preprocessing.feature_selection.spectral_encoding",
                                      params = case$params), ridge))
  model <- nirs4all_fit_role_recipe(recipe, X, y, sample_ids = ids)
  scores <- nirs4all_component_scores(model, Xn)
  standalone <- n4m::spectral_transform(case$encoder(unname(X)), unname(Xn))
  stopifnot(identical(scores$name, "component_scores"), identical(scores$sample_ids, idn),
            identical(scores$values, standalone), identical(scores$axis, seq_len(ncol(standalone))),
            identical(scores$axis_unit, "component index"))
}
cat("role row inputs and component scores: OK\n")
