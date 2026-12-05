# Training-only sample augmentation with an n4m augmenter role.
#
# n4m owns the augmenter: its catalog manifest says which methods are
# single-parent augmenters, which parameters and fit inputs they take, and
# n4m_augment() runs the numerical kernel. This file only decides which
# training rows the kernel sees, with which seed, and appends the generated
# rows with their origin. R draws no random numbers and computes no coordinate.

.nirs4all_sample_augmentation_fields <- c("method", "params", "variation_scope",
  "count", "selection", "axis", "axis_unit")

.nirs4all_n4m_manifest_entry <- function(method) {
  if (!is.character(method) || length(method) != 1L || is.na(method) || !nzchar(method))
    stop("method must be one n4m catalog method id", call. = FALSE)
  manifest <- jsonlite::fromJSON(n4m::n4m_manifest_json(), simplifyVector = FALSE)
  for (entry in manifest$methods)
    if (identical(entry$method_id, method)) return(entry)
  stop("unknown n4m method: ", method, call. = FALSE)
}

.nirs4all_exact_seed <- function(seed, label) {
  if (!is.numeric(seed) || is.logical(seed) || length(seed) != 1L || is.na(seed) ||
      !is.finite(seed) || seed < 0 || seed > 2^53 - 1 || seed != floor(seed))
    stop(label, " must be an exact nonnegative integer up to 2^53-1", call. = FALSE)
  as.double(seed)
}

# The n4m role for one call; the owner constructor validates the parameters.
.nirs4all_sample_augmenter <- function(spec, seed = NULL) {
  params <- spec$params
  if (!is.null(seed)) params$seed <- seed
  do.call(n4m::n4m_constructor(spec$method), params)
}

#' Specify a training-only sample augmentation with an n4m augmenter
#'
#' Each training row receives one generated row, appended after the training
#' rows in their order. A generated row records its origin row and inherits
#' the origin's target. Prediction rows, held-out rows and the training rows
#' themselves are never changed.
#'
#' The method must be an n4m catalog augmenter that takes no target (the
#' single-parent augmenters). n4m's manifest supplies its parameters and
#' whether it uses a spectral axis; n4m's constructor validates `params`, and
#' `n4m::n4m_augment()` computes the generated rows. Mixup and LocalMixup
#' are refused: a mixed row has two parents and a mixed target, which needs a
#' joint lineage contract.
#'
#' @param method n4m catalog method id, for example
#'   `"augmentation.noise.gaussian_noise"`.
#' @param params Named list of n4m parameters of `method`. When the method
#'   takes a `seed`, it must be given explicitly as an exact nonnegative
#'   integer: no R or SDK default seed is derived.
#' @param variation_scope `"batch"`: one n4m call over all training rows with
#'   `seed`. `"sample"`: training row `i` is augmented alone with
#'   `seed + i - 1`. There is no default because the two recipes differ.
#' @param count Generated rows per training row. Only `1` is supported.
#' @param selection Training rows to augment. Only `"all"` is supported.
#' @param axis Spectral axis of the columns, required by augmenters whose
#'   n4m manifest requires an axis, optional for those that accept one, and
#'   refused for the others. It is passed to n4m unchanged.
#' @param axis_unit Unit of `axis`. n4m augmenters use nanometres, so it
#'   must be `"nm"`; R converts no coordinate.
#' @return A `nirs4all_sample_augmentation` specification for the
#'   `augmentations` argument of [nirs4all_pipeline()].
#' @export
nirs4all_sample_augmentation <- function(method, params = list(), variation_scope,
                                         count = 1L, selection = "all",
                                         axis = NULL, axis_unit = NULL) {
  entry <- .nirs4all_n4m_manifest_entry(method)
  if (!("augmenter" %in% unlist(entry$roles)))
    stop(method, " is not an n4m augmenter", call. = FALSE)
  if (!identical(entry$inputs$y, "none"))
    stop(method, " mixes targets of several parent rows; joint X/y augmentation ",
         "needs a multi-parent lineage contract", call. = FALSE)
  if (!is.list(params) || (length(params) && (is.null(names(params)) ||
      anyNA(names(params)) || any(!nzchar(names(params))) || anyDuplicated(names(params)))))
    stop("params must be a named list", call. = FALSE)
  known <- vapply(entry$params, function(param) param$name, character(1))
  unknown <- setdiff(names(params), known)
  if (length(unknown))
    stop("unknown ", method, " parameter: ", paste(unknown, collapse = ", "), call. = FALSE)
  if ("seed" %in% known) {
    if (is.null(params$seed))
      stop(method, " needs an explicit seed", call. = FALSE)
    params$seed <- .nirs4all_exact_seed(params$seed, "seed")
  }
  if (missing(variation_scope) || !is.character(variation_scope) ||
      length(variation_scope) != 1L || is.na(variation_scope) ||
      !(variation_scope %in% c("batch", "sample")))
    stop("variation_scope must be \"batch\" or \"sample\"", call. = FALSE)
  if (!is.numeric(count) || length(count) != 1L || is.na(count) || count != 1)
    stop("only count = 1 is supported", call. = FALSE)
  if (!identical(selection, "all"))
    stop("only selection = \"all\" is supported", call. = FALSE)
  need <- entry$inputs$axis
  if (is.null(axis)) {
    if (!is.null(axis_unit))
      stop("axis_unit declares the unit of an axis, which is missing", call. = FALSE)
    if (identical(need, "required"))
      stop(method, " requires a spectral axis", call. = FALSE)
  } else {
    if (identical(need, "none"))
      stop(method, " takes no spectral axis", call. = FALSE)
    if (!is.numeric(axis) || is.matrix(axis) || !length(axis) || anyNA(axis) ||
        any(!is.finite(axis)))
      stop("axis must be a finite numeric vector", call. = FALSE)
    if (!identical(axis_unit, "nm"))
      stop("n4m augmenters take the axis in nanometres: axis_unit must be \"nm\"",
           call. = FALSE)
    axis <- unname(as.double(axis))
  }
  spec <- structure(list(method = method, params = params,
                         variation_scope = variation_scope, count = 1L,
                         selection = "all", axis = axis, axis_unit = axis_unit),
                    class = "nirs4all_sample_augmentation")
  .nirs4all_sample_augmenter(spec)  # the owner refuses invalid parameters now
  spec
}

# Rebuild a specification from a mutable list (saved fit, DAG sidecar), so a
# changed field is validated again instead of trusted.
nirs4all_sample_augmentation_verified <- function(spec) {
  if (!is.list(spec) || !setequal(names(spec), .nirs4all_sample_augmentation_fields))
    stop("invalid sample augmentation specification", call. = FALSE)
  nirs4all_sample_augmentation(spec$method, spec$params, spec$variation_scope,
                               spec$count, spec$selection, spec$axis, spec$axis_unit)
}

# Appends one generated row per training row for each specification. Every
# specification augments the training rows, never rows generated before.
# Returns the learner's X and y and the lineage of the generated rows.
nirs4all_sample_augment_training <- function(X, y, augmentations) {
  if (!("n4m_augment" %in% getNamespaceExports("n4m")) ||
      !("n4m_manifest_json" %in% getNamespaceExports("n4m")))
    stop("n4m augmenter roles are unavailable", call. = FALSE)
  n <- nrow(X)
  ids <- rownames(X)
  base_X <- X
  base_y <- y
  out_X <- list(X)
  out_y <- y
  lineage <- list()
  for (step in seq_along(augmentations)) {
    spec <- nirs4all_sample_augmentation_verified(unclass(augmentations[[step]]))
    if (!is.null(spec$axis) && length(spec$axis) != ncol(X))
      stop("augmentation axis length differs from the number of features", call. = FALSE)
    seed <- spec$params$seed
    if (identical(spec$variation_scope, "batch")) {
      generated <- n4m::n4m_augment(.nirs4all_sample_augmenter(spec), unname(base_X),
                                    axis = spec$axis)
      seeds <- rep(if (is.null(seed)) NA_real_ else seed, n)
    } else {
      seeds <- if (is.null(seed)) rep(NA_real_, n) else seed + seq_len(n) - 1
      if (!is.null(seed)) .nirs4all_exact_seed(seeds[[n]], "seed + number of rows - 1")
      generated <- do.call(rbind, lapply(seq_len(n), function(i)
        n4m::n4m_augment(.nirs4all_sample_augmenter(spec,
                                                    if (is.null(seed)) NULL else seeds[[i]]),
                         unname(base_X[i, , drop = FALSE]), axis = spec$axis)))
    }
    if (!is.matrix(generated) || !is.numeric(generated) ||
        !identical(dim(generated), dim(base_X)) || anyNA(generated) ||
        any(!is.finite(generated)))
      stop("n4m augmenter returned rows of another shape or non-finite values",
           call. = FALSE)
    sample_ids <- if (is.null(ids)) NULL else
      paste0(ids, "::augmentation:", step)
    dimnames(generated) <- list(sample_ids, colnames(base_X))
    out_X[[length(out_X) + 1L]] <- generated
    out_y <- c(out_y, base_y)
    lineage[[step]] <- list(step = step, method = spec$method,
                            variation_scope = spec$variation_scope,
                            sample_ids = sample_ids, origin_ids = ids,
                            origin_rows = seq_len(n), seeds = seeds)
  }
  X <- do.call(rbind, out_X)
  if (!is.null(ids)) {
    if (anyDuplicated(rownames(X)))
      stop("generated sample IDs collide with training sample IDs", call. = FALSE)
    names(out_y) <- rownames(X)
  } else {
    names(out_y) <- NULL
  }
  list(X = X, y = out_y, lineage = lineage)
}

nirs4all_sample_augmented <- function(pipeline)
  length(pipeline$augmentations) > 0L &&
    inherits(pipeline$augmentations[[1L]], "nirs4all_sample_augmentation")
