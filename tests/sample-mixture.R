# Supervised two-parent mixtures (n4m Mixup, LocalMixup) as training-only sample augmentation.
# The expected rows, targets, partners and weights are n4m's own n4m_augment() lineage output;
# R draws nothing and recomputes nothing.
library(nirs4all)

refused <- function(expr, pattern) {
  message <- tryCatch({ expr; NULL }, error = function(e) conditionMessage(e))
  if (is.null(message) || !grepl(pattern, message, fixed = TRUE))
    stop("expected refusal '", pattern, "', got: ", if (is.null(message)) "success" else message)
}
X <- outer(seq_len(12L), seq_len(6L), function(i, j) 2 + sin(i * j / 5) + (i + j) / 20)
ids <- sprintf("sample:%02d", seq_len(nrow(X)))
dimnames(X) <- list(ids, sprintf("band:%d", seq_len(ncol(X))))
y <- stats::setNames(cos(seq_len(nrow(X))) + seq_len(nrow(X)) / 4, ids)
train <- ids[1:9]
heldout <- X[10:12, , drop = FALSE]
base <- unname(X[train, , drop = FALSE])
base_y <- unname(y[train])

seen <- new.env()
capture <- nirs4all_controller(
  fit = function(X, y) { seen$X <- X; seen$y <- y; list() },
  predict = function(state, X) { seen$predict <- X; numeric(nrow(X)) },
  name = "capture")
mixed <- function(spec) {
  fitted <- nirs4all_fit(nirs4all_pipeline(learner = capture, augmentations = list(spec)),
                         X[train, , drop = FALSE], y[train])
  invisible(nirs4all_predict(fitted, heldout))
  stopifnot(identical(seen$predict, heldout))   # held-out rows are never augmented or fitted
  fitted
}
owner <- function(method, params)
  n4m::n4m_augment(do.call(n4m::n4m_constructor(method),
                           c(params, list(return_lineage = TRUE))), base, y = base_y)
generated <- paste0(train, "::augmentation:1")
check <- function(method, params) {
  fitted <- mixed(nirs4all_sample_augmentation(method, params, variation_scope = "batch"))
  expected <- owner(method, params)
  lineage <- fitted$augmentation_lineage[[1L]]
  partners <- expected$lineage$partner_indices
  stopifnot(
    identical(rownames(seen$X), c(train, generated)),
    identical(seen$X[train, ], X[train, ]),
    identical(unname(seen$X[generated, ]), expected$X),
    identical(colnames(seen$X), colnames(X)),
    # The learner gets the training targets, then the n4m mixed targets (never inherited).
    identical(unname(seen$y), c(base_y, expected$Y)),
    !identical(expected$Y, base_y),
    identical(lineage$targets, "mixed"), identical(lineage$method, method),
    identical(lineage$sample_ids, generated), identical(lineage$origin_ids, train),
    identical(lineage$origin_rows, seq_along(train)),
    identical(lineage$partner_rows, as.integer(partners)),
    identical(lineage$partner_ids, train[partners]),
    identical(lineage$primary_weights, expected$lineage$primary_weights),
    identical(lineage$y, expected$Y),
    identical(lineage$seeds, rep(as.double(params$seed), length(train))))
  invisible(lineage)
}
check("augmentation.mixup.mixup", list(alpha = 0.65, seed = 107))
local <- check("augmentation.mixup.local_mixup", list(alpha = 0.65, seed = 1, k_neighbors = 2L))
stopifnot(all(local$partner_rows != local$origin_rows))   # LocalMixup never draws itself

# Global Mixup may draw a row as its own partner: the row keeps both (equal) parent IDs.
self_seed <- Find(function(seed) {
  partners <- owner("augmentation.mixup.mixup", list(alpha = 0.65, seed = seed))$lineage$partner_indices
  any(partners == seq_along(partners))
}, 1:500)
stopifnot(!is.null(self_seed))
self <- check("augmentation.mixup.mixup", list(alpha = 0.65, seed = self_seed))
fixed <- which(self$partner_rows == self$origin_rows)
stopifnot(length(fixed) > 0L, identical(self$partner_ids[fixed], self$origin_ids[fixed]))

# A PLS learner: reproducible, and retrain on the same rows repeats the same draw.
spec <- nirs4all_sample_augmentation("augmentation.mixup.mixup", list(alpha = 0.65, seed = 107),
                                     variation_scope = "batch")
pls <- nirs4all_fit(nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(spec)),
                    X[train, , drop = FALSE], y[train])
again <- nirs4all_retrain(pls, X[train, , drop = FALSE], y[train])
plain <- nirs4all_fit(nirs4all_pipeline(learner = nirs4all_pls(2L)), X[train, , drop = FALSE], y[train])
stopifnot(identical(predict(pls, heldout), predict(again, heldout)),
          !identical(predict(pls, heldout), predict(plain, heldout)))

# Unnamed rows keep partner rows and weights without IDs.
fitted <- nirs4all_fit(nirs4all_pipeline(learner = capture, augmentations = list(spec)),
                       base, base_y)
stopifnot(is.null(rownames(seen$X)), nrow(seen$X) == 18L,
          is.null(fitted$augmentation_lineage[[1L]]$partner_ids),
          identical(fitted$augmentation_lineage[[1L]]$partner_rows,
                    as.integer(owner("augmentation.mixup.mixup",
                                     list(alpha = 0.65, seed = 107))$lineage$partner_indices)))

# Refusals outside the measured profile.
refused(nirs4all_sample_augmentation("augmentation.mixup.mixup", list(alpha = 0.65, seed = 1),
  variation_scope = "sample"), "variation_scope = \"batch\"")
refused(nirs4all_sample_augmentation("augmentation.mixup.mixup",
  list(alpha = 0.65, seed = 1, return_lineage = TRUE), variation_scope = "batch"),
  "do not set return_lineage")
refused(nirs4all_sample_augmentation("augmentation.mixup.mixup", list(alpha = 0.65),
  variation_scope = "batch"), "explicit seed")
refused(nirs4all_sample_augmentation("augmentation.mixup.local_mixup",
  list(seed = 1, k_neighbors = 2L), variation_scope = "batch",
  axis = seq(1100, 1150, length.out = 6L), axis_unit = "nm"), "takes no spectral axis")
refused(nirs4all_fit(nirs4all_pipeline(learner = capture, augmentations = list(spec,
  nirs4all_sample_augmentation("augmentation.noise.gaussian_noise", list(sigma = 0.1, seed = 1),
                               variation_scope = "batch"))), X[train, , drop = FALSE], y[train]),
  "only augmentation of its pipeline")
classifier <- nirs4all_controller(fit = function(X, y) list(),
  predict = function(state, X) factor(rep("a", nrow(X)), levels = c("a", "b")),
  name = "capture_classes", task = "classification")
refused(nirs4all_fit(nirs4all_pipeline(learner = classifier, augmentations = list(spec)),
  X[train, , drop = FALSE], factor(rep(c("a", "b"), length.out = length(train)))),
  "numeric regression targets")
# The owner refuses more neighbours than the other training rows.
refused(nirs4all_fit(nirs4all_pipeline(learner = capture, augmentations = list(
  nirs4all_sample_augmentation("augmentation.mixup.local_mixup",
    list(seed = 1, k_neighbors = 9L), variation_scope = "batch"))),
  X[train, , drop = FALSE], y[train]), "local_mixup")
# Folds and CV: the DAG route refuses before any process starts.
refused(nirs4all_dag_cv_refit_predict(
  nirs4all_pipeline(learner = nirs4all_pls(2L), augmentations = list(spec)),
  X, unname(y), folds = 2L, sample_ids = ids, cli = "/nonexistent/dag-ml-cli"),
  "runs in nirs4all_fit() only")
message("supervised mixtures keep both parents, weights and mixed targets")
