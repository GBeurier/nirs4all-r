#' Define a row-wise standard normal variate step
#' @param ddof Degrees-of-freedom correction, normally zero.
#' @param with_mean Center each spectrum before scaling.
#' @param with_std Scale each spectrum by its standard deviation.
#' @export
nirs4all_snv <- function(ddof = 0L, with_mean = TRUE, with_std = TRUE) {
  if (length(ddof) != 1L || !is.numeric(ddof) || is.na(ddof) ||
      !is.finite(ddof) || ddof < 0L || ddof > .Machine$integer.max ||
      ddof != floor(ddof))
    stop("ddof must be a non-negative integer", call. = FALSE)
  if (!is.logical(with_mean) || length(with_mean) != 1L || is.na(with_mean) ||
      !is.logical(with_std) || length(with_std) != 1L || is.na(with_std))
    stop("with_mean and with_std must be single logical values", call. = FALSE)
  structure(list(kind = "snv", ddof = as.integer(ddof),
                 with_mean = with_mean, with_std = with_std),
            class = "nirs4all_step")
}

#' Define a local standard normal variate step
#' @param window Odd sliding-window length.
#' @param pad_mode One of `"reflect"`, `"edge"`, or `"constant"`.
#' @param constant_value Padding value in constant mode.
#' @export
nirs4all_local_snv <- function(window = 11L, pad_mode = "reflect",
                               constant_value = 0) {
  if (!is.numeric(window) || length(window) != 1L || !is.finite(window) ||
      window < 3L || window > .Machine$integer.max ||
      window != floor(window) || window %% 2L != 1L)
    stop("window must be an odd integer >= 3", call. = FALSE)
  if (!is.character(pad_mode) || length(pad_mode) != 1L || is.na(pad_mode) ||
      !(pad_mode %in% c("reflect", "edge", "constant")))
    stop("unsupported local SNV pad_mode", call. = FALSE)
  if (!is.numeric(constant_value) || length(constant_value) != 1L ||
      !is.finite(constant_value))
    stop("constant_value must be finite", call. = FALSE)
  structure(list(kind = "local_snv", window = as.integer(window),
                 pad_mode = pad_mode, constant_value = constant_value),
            class = "nirs4all_step")
}

#' Define a robust standard normal variate step
#' @param with_center Center by the row median.
#' @param with_scale Scale by robust dispersion.
#' @param k Positive robust scale factor.
#' @export
nirs4all_robust_snv <- function(with_center = TRUE, with_scale = TRUE,
                                k = 1.4826) {
  if (!is.logical(with_center) || length(with_center) != 1L || is.na(with_center) ||
      !is.logical(with_scale) || length(with_scale) != 1L || is.na(with_scale))
    stop("with_center and with_scale must be single logical values", call. = FALSE)
  if (!is.numeric(k) || length(k) != 1L || !is.finite(k) || k <= 0)
    stop("k must be positive and finite", call. = FALSE)
  structure(list(kind = "robust_snv", with_center = with_center,
                 with_scale = with_scale, k = k), class = "nirs4all_step")
}

#' Define an area normalization step
#' @param method One of `"sum"`, `"abs_sum"`, or `"trapz"`.
#' @export
nirs4all_area_normalization <- function(method = "sum") {
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !(method %in% c("sum", "abs_sum", "trapz")))
    stop("unsupported area normalization method", call. = FALSE)
  structure(list(kind = "area_normalization", method = method),
            class = "nirs4all_step")
}

#' Define a polynomial detrend step
#' @param polyorder Non-negative baseline polynomial order.
#' @export
nirs4all_detrend <- function(polyorder = 1L) {
  if (!is.numeric(polyorder) || length(polyorder) != 1L ||
      !is.finite(polyorder) || polyorder < 0L ||
      polyorder > .Machine$integer.max || polyorder != floor(polyorder))
    stop("polyorder must be a non-negative integer", call. = FALSE)
  structure(list(kind = "detrend", polyorder = as.integer(polyorder)),
            class = "nirs4all_step")
}

#' Define a train-fitted Multiplicative Scatter Correction step
#'
#' The reference spectrum is learned from the training rows only and saved
#' with the fitted pipeline. Validation and prediction reuse that reference.
#' @export
nirs4all_msc <- function() {
  structure(list(kind = "msc"), class = "nirs4all_step")
}

#' Define a train-fitted Extended Multiplicative Scatter Correction step
#' @param degree Positive polynomial degree; requires at least `degree + 2` features.
#' @export
nirs4all_emsc <- function(degree = 2L) {
  if (length(degree) != 1L || !is.numeric(degree) || !is.finite(degree) ||
      degree < 1L || degree > .Machine$integer.max - 2L ||
      degree != floor(degree))
    stop("degree must be a positive integer", call. = FALSE)
  structure(list(kind = "emsc", degree = as.integer(degree)),
            class = "nirs4all_step")
}

#' Define a train-fitted n4m SPA variable-selection step
#'
#' Successive Projections Algorithm selects wavelengths using the training
#' predictors and target. The selected column indices are stored in the fitted
#' pipeline and reused unchanged for validation and prediction.
#' @param top_k Number of input features to retain.
#' @param n_components Number of PLS components used by the n4m selector.
#' @export
nirs4all_spa <- function(top_k, n_components = 2L) {
  positive_integer <- function(value) is.numeric(value) && length(value) == 1L &&
    is.finite(value) && value >= 1L && value <= .Machine$integer.max &&
    value == floor(value)
  if (!positive_integer(top_k) || !positive_integer(n_components))
    stop("top_k and n_components must be positive integers", call. = FALSE)
  structure(list(kind = "spa", top_k = as.integer(top_k),
                 n_components = as.integer(n_components)),
            class = "nirs4all_step")
}

# The dispatcher currently exposes 25 names despite describing 24 selectors.
# This is an input schema, not a claim of per-method cross-language parity.
.nirs4all_selector_params <- list(
  spa_select = "top_k", cars_select = c("n_iterations", "min_features"),
  interval_select = c("interval_width", "step"), stability_select = "top_k",
  uve_select = c("noise_features", "noise_seed"),
  random_frog_select = c("n_iterations", "initial_size", "min_size",
                         "max_size", "top_k", "seed"),
  scars_select = c("n_iterations", "min_features", "sample_fraction", "seed"),
  ga_select = c("n_generations", "population_size", "min_features",
                "max_features", "mutation_rate", "seed"),
  pso_select = c("n_swarm", "n_iterations", "w", "c1", "c2", "v_max", "seed"),
  vissa_select = c("n_iterations", "n_submodels", "ratio_kept", "threshold",
                   "floor_probability", "seed"),
  shaving_select = c("n_steps", "min_features", "shave_fraction"),
  bve_select = c("n_steps", "min_features"),
  t2_select = c("alpha_thresholds", "min_selected"),
  wvc_select = c("top_k", "normalize"),
  wvc_threshold_select = c("normalize", "threshold", "threshold_factor",
                           "min_selected"),
  emcuve_select = c("noise_features", "noise_seed", "n_ensembles",
                    "vote_threshold"),
  randomization_select = c("n_permutations", "randomization_seed", "alpha"),
  bipls_select = c("interval_width", "min_intervals"),
  sipls_select = c("interval_width", "combination_size"),
  rep_select = c("n_steps", "min_features", "remove_count"),
  ipw_select = c("n_iterations", "top_k", "damping", "weight_floor"),
  st_select = c("thresholds", "min_selected"),
  iriv_select = c("max_rounds", "seed"),
  irf_select = c("n_iterations", "window_size", "initial_intervals", "top_k", "seed"),
  vip_spa_select = c("vip_threshold", "top_k"))

#' Define a train-fitted native n4m variable selector
#'
#' The selector sees only the training matrix and target. Its returned
#' `selected_indices` are checked, stored, and projected in original spectral
#' order on every later matrix. Methods with internal validation use n4m's
#' native validation plan. Availability here does not imply qualified portable
#' parity for each algorithm.
#' @param method One of the n4m dispatcher selector names ending in `_select`.
#' @param n_components Positive native component count.
#' @param params Named list of native method parameters.
#' @export
nirs4all_n4m_selector <- function(method, n_components = 2L, params = list()) {
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !(method %in% names(.nirs4all_selector_params)))
    stop("unsupported n4m selector", call. = FALSE)
  positive_integer <- function(value) is.numeric(value) && length(value) == 1L &&
    is.finite(value) && value >= 1L && value <= .Machine$integer.max &&
    value == floor(value)
  if (!positive_integer(n_components))
    stop("n_components must be a positive integer", call. = FALSE)
  allowed <- .nirs4all_selector_params[[method]]
  if (!is.list(params) || (length(params) &&
      (is.null(names(params)) || anyNA(names(params)) ||
       any(!nzchar(names(params))) || anyDuplicated(names(params)) ||
       !all(names(params) %in% allowed))))
    stop("unsupported or duplicate n4m selector parameter", call. = FALSE)
  if (!length(params)) names(params) <- character()
  vectors <- c("alpha_thresholds", "thresholds")
  integers <- c("top_k", "n_iterations", "min_features", "interval_width",
    "step", "noise_features", "noise_seed", "initial_size", "min_size",
    "max_size", "seed", "n_generations", "population_size", "n_swarm",
    "n_submodels", "n_steps", "min_selected", "normalize", "n_ensembles",
    "n_permutations", "randomization_seed", "min_intervals", "combination_size",
    "remove_count", "max_rounds", "window_size", "initial_intervals")
  seeds <- c("seed", "noise_seed", "randomization_seed")
  for (name in names(params)) {
    value <- params[[name]]
    if (!(is.numeric(value) || (identical(name, "normalize") && is.logical(value))) ||
        !length(value) || anyNA(value) || any(!is.finite(value)) ||
        (length(value) != 1L && !(name %in% vectors)))
      stop(sprintf("invalid n4m selector parameter '%s'", name), call. = FALSE)
    if (name %in% integers &&
        (any(value != floor(value)) || any(value < if (name %in% c(seeds, "normalize")) 0 else 1) ||
         any(value > .Machine$integer.max)))
      stop(sprintf("invalid integer selector parameter '%s'", name), call. = FALSE)
    if (identical(name, "normalize") && !(value %in% c(0, 1)))
      stop("normalize must be TRUE or FALSE", call. = FALSE)
    if (name %in% integers) params[[name]] <- as.integer(value)
    if (name %in% vectors) params[[name]] <- as.numeric(value)
  }
  if (method %in% c("t2_select", "st_select") &&
      is.null(params[[if (identical(method, "t2_select"))
        "alpha_thresholds" else "thresholds"]]))
    stop("selector requires a threshold vector", call. = FALSE)
  structure(list(kind = "n4m_selector", method = method,
                 n_components = as.integer(n_components), params = params),
            class = "nirs4all_step")
}

#' Define a Savitzky-Golay step
#' @param window_length Odd window length.
#' @param polyorder Polynomial order below the window length.
#' @param deriv Derivative order at most polyorder.
#' @param delta Wavelength spacing.
#' @param mode Boundary mode supported by `n4m`.
#' @param cval Fill value for constant boundary mode.
#' @export
nirs4all_savgol <- function(window_length, polyorder = 2L, deriv = 0L,
                            delta = 1, mode = "interp", cval = 0) {
  integer_scalar <- function(x) length(x) == 1L && is.numeric(x) &&
    is.finite(x) && x >= 0 && x <= .Machine$integer.max && x == floor(x)
  if (!integer_scalar(window_length) || window_length < 3L || window_length %% 2L != 1L)
    stop("window_length must be an odd integer >= 3", call. = FALSE)
  if (!integer_scalar(polyorder) || polyorder < 0L || polyorder >= window_length)
    stop("polyorder must be an integer below window_length", call. = FALSE)
  if (!integer_scalar(deriv) || deriv < 0L || deriv > polyorder)
    stop("deriv must be an integer between zero and polyorder", call. = FALSE)
  if (length(delta) != 1L || !is.numeric(delta) || !is.finite(delta) || delta <= 0)
    stop("delta must be positive and finite", call. = FALSE)
  if (length(mode) != 1L || is.na(mode) ||
      !(mode %in% c("mirror", "constant", "nearest", "wrap", "interp")))
    stop("unsupported Savitzky-Golay boundary mode", call. = FALSE)
  if (length(cval) != 1L || !is.numeric(cval) || !is.finite(cval))
    stop("cval must be finite", call. = FALSE)
  structure(list(kind = "savgol", window_length = as.integer(window_length),
                 polyorder = as.integer(polyorder), deriv = as.integer(deriv),
                 delta = delta, mode = mode, cval = cval), class = "nirs4all_step")
}

#' Concatenate parallel preprocessing branches
#'
#' Each branch starts from the same input matrix. Train-fitted states, such as
#' MSC references, are learned independently on the training rows of their
#' branch. Output columns are prefixed by the branch name.
#'
#' @param branches Named list of at least two non-empty lists of nirs4all steps.
#' @return A composable nirs4all preprocessing step.
#' @export
nirs4all_concat <- function(branches) {
  if (!is.list(branches) || length(branches) < 2L ||
      is.null(names(branches)) || anyNA(names(branches)) ||
      anyDuplicated(names(branches)) ||
      !all(grepl("^[A-Za-z][A-Za-z0-9_.-]*$", names(branches))) ||
      !all(vapply(branches, function(branch)
        is.list(branch) && length(branch) > 0L &&
          all(vapply(branch, inherits, logical(1), "nirs4all_step")), logical(1))))
    stop("branches must be named, non-empty preprocessing step lists", call. = FALSE)
  structure(list(kind = "concat", branches = branches), class = "nirs4all_step")
}

#' Define an R pipeline
#' @param steps List of preprocessing steps, applied in order.
#' @param augmentations Optional ordered list of seeded training-only
#'   augmentations, applied during fit before preprocessing and never to
#'   prediction X: either [nirs4all_native_augmentation()] specifications,
#'   which replace training X in place, or [nirs4all_sample_augmentation()]
#'   specifications, which append generated rows with their origin and
#'   inherited target. The two kinds cannot be mixed.
#' @param learner One controller from [nirs4all_pls()], [nirs4all_lm()],
#'   [nirs4all_ranger()] or [nirs4all_controller()].
#' @export
nirs4all_pipeline <- function(steps = list(), learner = nirs4all_pls(),
                             augmentations = list()) {
  # Older fitted portable bundles have no augmentation field. Treat their
  # missing/NULL recipe as the pre-existing empty training policy.
  if (is.null(augmentations)) augmentations <- list()
  if (!is.list(steps) || !all(vapply(steps, inherits, logical(1), "nirs4all_step")))
    stop("steps must be a list of nirs4all preprocessing steps", call. = FALSE)
  if (!inherits(learner, "nirs4all_controller"))
    stop("learner must be a nirs4all controller", call. = FALSE)
  if (!is.list(augmentations) ||
      !(all(vapply(augmentations, inherits, logical(1), "nirs4all_native_augmentation")) ||
        all(vapply(augmentations, inherits, logical(1), "nirs4all_sample_augmentation"))))
    stop(paste("augmentations must be native training-only augmentation specifications",
               "of one kind: in-place or sample augmentation"), call. = FALSE)
  structure(list(steps = steps, learner = learner,
                 augmentations = augmentations), class = "nirs4all_pipeline")
}

nirs4all_matrix <- function(X, n_features = NULL, allow_missing = FALSE,
                            allow_infinite = FALSE) {
  if (!is.matrix(X) || !is.numeric(X) || length(dim(X)) != 2L ||
      nrow(X) < 1L || ncol(X) < 1L || (!allow_infinite && any(is.infinite(X))) ||
      (!allow_missing && anyNA(X))) {
    expected <- if (allow_infinite) {
      if (allow_missing) "non-empty numeric matrix" else
        "non-empty numeric matrix without missing values"
    } else if (allow_missing) "non-empty numeric matrix without infinities" else
      "non-empty finite numeric matrix"
    stop("X must be a ", expected, call. = FALSE)
  }
  if (!is.null(n_features) && ncol(X) != n_features)
    stop(sprintf("X has %d features; expected %d", ncol(X), n_features), call. = FALSE)
  storage.mode(X) <- "double"
  X
}

nirs4all_controller_matrix <- function(X, pipeline, n_features = NULL) {
  passthrough <- !length(pipeline$steps) && !length(pipeline$augmentations) &&
    !identical(pipeline$preprocessing_owner, "native_n4mp")
  nirs4all_matrix(X, n_features,
    allow_missing = passthrough && isTRUE(pipeline$learner$allow_missing),
    allow_infinite = passthrough && isTRUE(pipeline$learner$allow_infinite))
}

nirs4all_concat_matrices <- function(matrices) {
  if (!is.list(matrices) || length(matrices) < 2L ||
      is.null(names(matrices)) || anyDuplicated(names(matrices)))
    stop("concat requires named branch matrices", call. = FALSE)
  rows <- vapply(matrices, nrow, integer(1))
  if (length(unique(rows)) != 1L)
    stop("concat branch row counts differ", call. = FALSE)
  labelled <- lapply(names(matrices), function(name) {
    output <- nirs4all_matrix(matrices[[name]])
    columns <- colnames(output)
    if (is.null(columns)) columns <- sprintf("feature:%08d", seq_len(ncol(output)))
    colnames(output) <- paste(name, columns, sep = "::")
    output
  })
  do.call(cbind, labelled)
}

nirs4all_transform <- function(X, steps, step_states = NULL) {
  if (is.null(step_states)) step_states <- rep(list(NULL), length(steps))
  if (!is.list(step_states) || length(step_states) != length(steps))
    stop("fitted preprocessing state does not match pipeline steps", call. = FALSE)
  for (index in seq_along(steps)) {
    step <- steps[[index]]
    input_dimnames <- dimnames(X)
    input_dim <- dim(X)
    if (identical(step$kind, "snv") && step$ddof >= ncol(X))
      stop("SNV ddof must be smaller than the feature count", call. = FALSE)
    X <- switch(step$kind,
      snv = n4m::snv_transform(
        X, with_mean = if (is.null(step$with_mean)) TRUE else step$with_mean,
        with_std = if (is.null(step$with_std)) TRUE else step$with_std,
        ddof = step$ddof),
      local_snv = n4m::local_snv_transform(
        X, window = step$window, pad_mode = step$pad_mode,
        constant_value = step$constant_value),
      robust_snv = n4m::robust_snv_transform(
        X, with_center = step$with_center, with_scale = step$with_scale,
        k = step$k),
      area_normalization = n4m::area_normalization_transform(X, step$method),
      detrend = n4m::detrend_transform(X, step$polyorder),
      msc = {
        reference <- step_states[[index]]
        if (is.null(reference))
          stop("MSC requires a fitted training reference", call. = FALSE)
        n4m::msc_transform(X, reference)
      },
      emsc = {
        reference <- step_states[[index]]
        if (is.null(reference))
          stop("EMSC requires a fitted training reference", call. = FALSE)
        n4m::emsc_transform(X, reference, step$degree)
      },
      spa = {
        selected <- step_states[[index]]
        if (!is.integer(selected) || length(selected) != step$top_k ||
            anyNA(selected) || anyDuplicated(selected) ||
            any(selected < 1L | selected > ncol(X)))
          stop("SPA requires valid fitted feature indices", call. = FALSE)
        # Python's SelectorMixin projects in original feature order.
        X[, sort(selected), drop = FALSE]
      },
      n4m_selector = {
        selected <- step_states[[index]]
        if (!is.integer(selected) || !length(selected) || anyNA(selected) ||
            anyDuplicated(selected) || any(selected < 1L | selected > ncol(X)))
          stop("n4m selector requires valid fitted feature indices", call. = FALSE)
        X[, sort(selected), drop = FALSE]
      },
      concat = {
        branch_states <- step_states[[index]]
        if (!is.list(branch_states) ||
            !identical(names(branch_states), names(step$branches)))
          stop("concat requires fitted state for each branch", call. = FALSE)
        matrices <- lapply(names(step$branches), function(name)
          nirs4all_transform(X, step$branches[[name]], branch_states[[name]]))
        names(matrices) <- names(step$branches)
        nirs4all_concat_matrices(matrices)
      },
      savgol = n4m::savgol_transform(X, step$window_length,
        step$polyorder, step$deriv, step$delta, step$mode, step$cval),
      external_transform = .nirs4all_external_transform(step, X,
                                                        step_states[[index]]),
      stop("unknown preprocessing step", call. = FALSE))
    if (!is.matrix(X) || !is.numeric(X) || anyNA(X) || any(!is.finite(X)))
      stop("preprocessing produced non-finite or invalid data", call. = FALSE)
    if (step$kind %in% c("snv", "local_snv", "robust_snv",
                         "area_normalization", "detrend", "msc", "emsc",
                         "savgol")) {
      if (!identical(dim(X), input_dim))
        stop("width-preserving preprocessing changed the feature shape",
             call. = FALSE)
      dimnames(X) <- input_dimnames
    }
  }
  X
}

nirs4all_fit_transform <- function(X, steps, y = NULL) {
  states <- rep(list(NULL), length(steps))
  for (index in seq_along(steps)) {
    if (identical(steps[[index]]$kind, "msc"))
      states[[index]] <- n4m::msc_fit(X)
    if (identical(steps[[index]]$kind, "emsc"))
      states[[index]] <- n4m::emsc_fit(X, steps[[index]]$degree)
    if (identical(steps[[index]]$kind, "spa")) {
      step <- steps[[index]]
      if (!is.numeric(y) || is.matrix(y) || length(y) != nrow(X) ||
          anyNA(y) || any(!is.finite(y)))
        stop("SPA requires a finite numeric training target", call. = FALSE)
      if (step$top_k > ncol(X) ||
          step$n_components > min(nrow(X) - 1L, ncol(X)))
        stop("SPA parameters exceed the training matrix dimensions", call. = FALSE)
      selected <- n4m::spa_select(X, y, step$n_components, step$top_k)$selected_indices
      states[[index]] <- as.integer(selected)
    }
    if (identical(steps[[index]]$kind, "n4m_selector")) {
      step <- steps[[index]]
      if (!is.numeric(y) || is.matrix(y) || length(y) != nrow(X) ||
          anyNA(y) || any(!is.finite(y)))
        stop("n4m selector requires a finite numeric training target", call. = FALSE)
      if (step$n_components > min(nrow(X) - 1L, ncol(X)))
        stop("selector n_components exceeds the training matrix rank", call. = FALSE)
      if (!is.null(step$params$top_k) && step$params$top_k > ncol(X))
        stop("selector top_k exceeds the input feature count", call. = FALSE)
      result <- n4m::n4m_method(step$method, X, y,
                                step$n_components, params = step$params)
      selected <- result$selected_indices
      if (!is.numeric(selected) || !length(selected) || anyNA(selected) ||
          any(!is.finite(selected)) || any(selected != floor(selected)) ||
          any(selected < 1L | selected > ncol(X)) || anyDuplicated(selected))
        stop("n4m selector returned invalid selected_indices", call. = FALSE)
      states[[index]] <- as.integer(selected)
    }
    if (identical(steps[[index]]$kind, "external_transform")) {
      # One package call both fits and transforms the training rows.
      fitted <- .nirs4all_external_fit(steps[[index]], X)
      states[[index]] <- fitted$state
      X <- fitted$X
      next
    }
    if (identical(steps[[index]]$kind, "concat")) {
      branch_fits <- lapply(steps[[index]]$branches, function(branch)
        nirs4all_fit_transform(X, branch, y))
      states[[index]] <- lapply(branch_fits, `[[`, "states")
      X <- nirs4all_transform(X, list(steps[[index]]), list(states[[index]]))
      next
    }
    X <- nirs4all_transform(X, list(steps[[index]]), list(states[[index]]))
  }
  list(X = X, states = states)
}

nirs4all_embedded_snv_savgol <- function(pipeline) {
  steps <- pipeline$steps
  spec <- pipeline$learner$spec
  if (length(steps) != 2L || !identical(steps[[1L]]$kind, "snv") ||
      !identical(steps[[1L]]$ddof, 0L) ||
      !identical(steps[[1L]]$with_mean, TRUE) ||
      !identical(steps[[1L]]$with_std, TRUE) ||
      !identical(steps[[2L]]$kind, "savgol") ||
      !identical(steps[[2L]]$deriv, 0L) ||
      !isTRUE(steps[[2L]]$delta == 1) ||
      !identical(steps[[2L]]$mode, "interp") ||
      !isTRUE(steps[[2L]]$cval == 0) ||
      !is.list(spec) || !identical(spec$learner, "pls") ||
      !identical(spec$algo, "pls_simpls") ||
      !all(vapply(spec[c("center_x", "scale_x", "center_y", "scale_y")],
                  identical, logical(1), TRUE)))
    return(NULL)
  c(steps[[2L]]$window_length, steps[[2L]]$polyorder)
}

#' Fit a pipeline on R matrices
#' @param pipeline A [nirs4all_pipeline()] definition.
#' @param X Numeric samples-by-features matrix.
#' @param y Finite numeric target vector for regression, or factor/character
#'   class labels for classification. A controller with `multi_output = TRUE`
#'   also accepts a finite numeric samples-by-responses matrix.
#' @param preprocessing `"legacy"` preserves the existing preprocessing path;
#'   `"native_n4mp"` fits a bounded, linear native N4MP chain for portable
#'   regression. Unsupported step semantics are rejected.
#' @return Fitted pipeline. Use [nirs4all_predict()] or [nirs4all_save()].
#'   With [nirs4all_sample_augmentation()] specifications, the learner is fitted
#'   on the training rows followed by the generated rows, and
#'   `augmentation_lineage` holds, per specification, the generated
#'   `sample_ids` (`<origin>::augmentation:<step>`, `NULL` when `X` has no
#'   row names), their `origin_ids` and `origin_rows`, and the n4m `seeds`.
#'   A supervised mixture also records `targets = "mixed"`, the second
#'   parents (`partner_ids`, `partner_rows`), the n4m `primary_weights` and
#'   the mixed targets `y` the learner received.
#' @export
nirs4all_fit <- function(pipeline, X, y = NULL,
                         preprocessing = c("legacy", "native_n4mp")) {
  preprocessing <- match.arg(preprocessing)
  if (!inherits(pipeline, "nirs4all_pipeline"))
    stop("pipeline must be a nirs4all_pipeline", call. = FALSE)
  if (inherits(X, "nirs4all_dataset")) {
    if (!is.null(y)) stop("y must come from the nirs4all_dataset", call. = FALSE)
    y <- X$y
    X <- X$X
  }
  X <- if (identical(preprocessing, "legacy")) {
    nirs4all_controller_matrix(X, pipeline)
  } else nirs4all_matrix(X)
  task <- pipeline$learner$task
  if (is.null(task)) task <- "regression"
  response_matrix <- is.matrix(y) && isTRUE(pipeline$learner$multi_output)
  if (identical(task, "classification")) {
    if (is.character(y)) y <- factor(y)
    if (!is.factor(y) || is.ordered(y) || is.matrix(y) ||
        length(y) != nrow(X) || anyNA(y) || nlevels(y) < 2L ||
        any(tabulate(as.integer(y), nbins = nlevels(y)) == 0L))
      stop("classification y must be a factor or character vector with at least two observed classes", call. = FALSE)
  } else if (response_matrix) {
    if (!is.numeric(y) || nrow(y) != nrow(X) || !ncol(y) || any(!is.finite(y)))
      stop("y must be a finite numeric response matrix with one row per sample", call. = FALSE)
    if (length(pipeline$augmentations) || !identical(preprocessing, "legacy"))
      stop("response matrices require a legacy local pipeline without augmentation", call. = FALSE)
  } else if (!identical(task, "regression") || !is.numeric(y) ||
             is.matrix(y) || length(y) != nrow(X) || anyNA(y) ||
             any(!is.finite(y))) {
    stop("y must be one finite numeric value per row of X", call. = FALSE)
  }
  target_ids <- if (response_matrix) rownames(y) else names(y)
  if (!is.null(rownames(X)) && !is.null(target_ids) &&
      !identical(rownames(X), target_ids))
    stop("X row names and y sample names differ", call. = FALSE)
  di_pls <- identical(pipeline$learner$spec$method, "di_pls")
  if (di_pls && length(pipeline$steps)) {
    if (!identical(preprocessing, "legacy"))
      stop("DI-PLS with preprocessing requires the qualified legacy step path",
           call. = FALSE)
    allowed <- c("snv", "local_snv", "robust_snv", "area_normalization",
                 "detrend", "msc", "emsc", "savgol")
    if (!all(vapply(pipeline$steps, function(step)
        inherits(step, "nirs4all_step") && step$kind %in% allowed,
        logical(1))))
      stop("DI-PLS target cohort cannot share selector or branch preprocessing state",
           call. = FALSE)
    target <- pipeline$learner$spec$params$X_target
    if (ncol(target) != ncol(X) ||
        (!is.null(colnames(target)) &&
         !identical(colnames(target), colnames(X))))
      stop("DI-PLS target cohort feature width, names or order differ from source X",
           call. = FALSE)
  }
  if (identical(preprocessing, "native_n4mp") &&
      (!identical(task, "regression") ||
       !(pipeline$learner$format %in% c("n4mm", "n4mm_affine"))))
    stop("native N4MP currently requires a portable regression learner", call. = FALSE)
  if (di_pls && length(pipeline$augmentations))
    stop("DI-PLS cannot augment source X without a qualified target-domain policy",
         call. = FALSE)
  lineage <- NULL
  if (nirs4all_sample_augmented(pipeline)) {
    augmented <- nirs4all_sample_augment_training(X, y, pipeline$augmentations)
    X <- augmented$X
    y <- augmented$y
    lineage <- augmented$lineage
  } else if (length(pipeline$augmentations)) {
    X <- nirs4all_augment_training(X, pipeline$augmentations)
  }
  embedded <- if (identical(task, "regression") &&
                  identical(preprocessing, "legacy"))
    nirs4all_embedded_snv_savgol(pipeline) else NULL
  if (identical(preprocessing, "native_n4mp")) {
    native_steps <- nirs4all_n4mp_steps(pipeline$steps)
    native_preprocessing <- n4m::n4m_preprocess_fit(X, native_steps)
    transformed <- nirs4all_n4mp_transform(native_preprocessing, X)
    state <- pipeline$learner$fit(transformed, as.numeric(y))
    states <- rep(list(NULL), length(pipeline$steps))
    owner <- "native_n4mp"
  } else if (!is.null(embedded)) {
    state <- n4m::n4m_fit(X, as.numeric(y), algo = "pls_simpls",
      n_components = pipeline$learner$spec$n_components,
      embedded_snv_savgol = embedded)
    states <- rep(list(NULL), length(pipeline$steps))
    owner <- "embedded_methods"
  } else {
    transformed <- nirs4all_fit_transform(X, pipeline$steps, y)
    fit_learner <- pipeline$learner
    if (di_pls && length(pipeline$steps)) {
      fit_params <- fit_learner$spec$params
      fit_params$X_target <- nirs4all_transform(target, pipeline$steps,
                                                transformed$states)
      fit_learner <- nirs4all_n4m_method("di_pls",
        fit_learner$spec$n_components, fit_params)
    }
    state <- fit_learner$fit(transformed$X,
      if (response_matrix || identical(task, "classification")) y else as.numeric(y))
    states <- transformed$states
    owner <- "external_r"
  }
  fitted <- structure(list(steps = pipeline$steps, learner = pipeline$learner,
                 augmentations = pipeline$augmentations,
                 augmentation_lineage = lineage,
                 state = state, step_states = states,
                 native_preprocessing = if (identical(owner, "native_n4mp"))
                   native_preprocessing else NULL,
                 preprocessing_owner = owner,
                 task = task,
                 classes = if (identical(task, "classification")) levels(y) else NULL,
                 n_features = ncol(X),
                 feature_names = colnames(X)), class = "nirs4all_fitted")
  if (response_matrix) {
    fitted$n_responses <- ncol(y)
    fitted$response_names <- colnames(y)
  }
  fitted
}

#' Retrain a fitted pipeline on fresh data
#'
#' Reuses only the recipe (preprocessing steps and learner configuration), not
#' any fitted preprocessing state or model weights. The ordered input feature
#' schema must match the original fit. This also accepts a pipeline imported
#' with [nirs4all_import_trained_pipeline()].
#' @param object A fitted [nirs4all_fit()] result.
#' @param X Numeric samples-by-features matrix or a [nirs4all_from_formats()]
#'   dataset.
#' @param y Target vector or a matrix for a multi-output controller, or `NULL`
#'   when `X` is a nirs4all dataset.
#' @param fit_inputs Additional fit inputs for a generic n4m role recipe. See
#'   [nirs4all_fit_role_recipe()].
#' @param axis_unit The declared unit of `fit_inputs$axis` for a generic n4m
#'   role recipe. With `fit_inputs$axis`, it defaults to, and must equal, the
#'   calibration unit that `object` records (see [nirs4all_spectral_axis()]);
#'   a pipeline that records none is refused. See
#'   [nirs4all_fit_role_recipe()].
#' @return A newly fitted pipeline with independent state.
#' @export
nirs4all_retrain <- function(object, X, y = NULL, fit_inputs = list(), axis_unit = NULL) {
  if (!inherits(object, "nirs4all_fitted"))
    stop("object must be a fitted nirs4all pipeline", call. = FALSE)
  input <- if (inherits(X, "nirs4all_dataset")) X$X else X
  role_pipeline <- identical(object$preprocessing_owner, "n4m_roles")
  input <- if (role_pipeline) {
    nirs4all_matrix(input, object$n_features, allow_missing = TRUE)
  } else nirs4all_controller_matrix(input, object, object$n_features)
  if (!is.null(object$feature_names) &&
      !identical(colnames(input), object$feature_names))
    stop("X feature names or order differ from training", call. = FALSE)
  if (role_pipeline && is.list(fit_inputs) && !is.null(fit_inputs$axis)) {
    # A retrain keeps the calibration unit; a new unit needs a new typed fit.
    calibration <- nirs4all_calibration_unit(object)
    if (is.null(axis_unit)) {
      axis_unit <- calibration
    } else if (!identical(axis_unit, calibration)) {
      stop(sprintf("axis_unit '%s' differs from the calibration unit '%s' of this pipeline",
                   paste(axis_unit, collapse = ", "), calibration), call. = FALSE)
    }
  }
  if (role_pipeline)
    return(nirs4all_fit_role_recipe(object$recipe, input,
      if (is.null(y) && inherits(X, "nirs4all_dataset")) X$y else y, fit_inputs = fit_inputs,
      axis_unit = axis_unit))
  if (!is.list(fit_inputs) || length(fit_inputs) || !is.null(axis_unit))
    stop("fit_inputs and axis_unit are supported for generic n4m role recipes", call. = FALSE)
  nirs4all_fit(nirs4all_pipeline(object$steps, object$learner,
                                augmentations = object$augmentations), X, y,
    preprocessing = if (identical(object$preprocessing_owner, "native_n4mp"))
      "native_n4mp" else "legacy")
}

#' Predict from a fitted pipeline
#' @param object Fitted pipeline.
#' @param X Numeric samples-by-features matrix.
#' @export
nirs4all_predict <- function(object, X) {
  if (!inherits(object, "nirs4all_fitted"))
    stop("object must be a fitted nirs4all pipeline", call. = FALSE)
  if (inherits(X, "nirs4all_dataset")) X <- X$X
  # n4m checks the width and column names of a role pipeline.
  if (identical(object$preprocessing_owner, "n4m_roles"))
    return(nirs4all_role_predict(object, nirs4all_matrix(X, allow_missing = TRUE)))
  X <- nirs4all_controller_matrix(X, object, object$n_features)
  out <- object$learner$predict(object$state, nirs4all_learner_input(object, X))
  if (identical(object$task, "classification")) {
    if (!is.factor(out) || length(out) != nrow(X) || anyNA(out) ||
        !identical(levels(out), object$classes))
      stop("controller returned invalid class predictions", call. = FALSE)
    return(out)
  }
  if (!is.null(object$n_responses)) {
    if (!is.matrix(out) || !is.numeric(out) || nrow(out) != nrow(X) ||
        ncol(out) != object$n_responses || any(!is.finite(out)))
      stop("controller returned an invalid response matrix", call. = FALSE)
    if (!is.null(object$response_names)) {
      if (!is.null(colnames(out)) && !identical(colnames(out), object$response_names))
        stop("controller prediction columns differ from the fitted responses", call. = FALSE)
      colnames(out) <- object$response_names
    }
    return(out)
  }
  if (!is.numeric(out) || length(out) != nrow(X) || anyNA(out) || any(!is.finite(out)))
    stop("controller returned invalid predictions", call. = FALSE)
  as.numeric(out)
}

# The matrix the learner of a fitted (non-role) pipeline receives for `X`, a
# matrix already checked against the fitted width. Embedded preprocessing runs
# inside the native model, which therefore receives `X` itself.
nirs4all_learner_input <- function(object, X) {
  if (!is.null(object$feature_names) && !identical(colnames(X), object$feature_names))
    stop("X feature names or order differ from training", call. = FALSE)
  if (identical(object$preprocessing_owner, "embedded_methods")) X else
    if (identical(object$preprocessing_owner, "native_n4mp"))
      nirs4all_n4mp_transform(object$native_preprocessing, X) else
        nirs4all_transform(X, object$steps, object$step_states)
}

#' Apply the fitted preprocessing of a pipeline
#'
#' Returns the samples-by-features matrix that the learner of a fitted pipeline
#' receives when [nirs4all_predict()] is called on `X`: the fitted preprocessing
#' and feature selection, without the learner. The owner of the fitted state
#' computes it. An n4m role pipeline ([nirs4all_fit_role_recipe()] or an
#' imported v8 envelope) runs n4m's role-pipeline transform: its transformers
#' and selectors (sample filters act on training rows only). A pipeline from
#' [nirs4all_fit()] or a trained-pipeline import replays its fitted step states
#' (legacy steps or the native N4MP chain). Training-only augmentations are
#' never applied.
#'
#' A pipeline whose preprocessing runs inside its native model (the embedded
#' SNV, Savitzky-Golay and SIMPLS profile) exposes no preprocessing output and
#' is refused, as is any object that is not a fitted local pipeline.
#' @param object A fitted pipeline.
#' @param X Numeric samples-by-features matrix or a [nirs4all_from_formats()]
#'   dataset, with the training width and, when training had column names, the
#'   same names in the same order.
#' @param sample_ids,row_inputs For an n4m role pipeline: the sample IDs of
#'   the rows of `X` and their named per-sample inputs, as in
#'   [nirs4all_fit_role_recipe()] (`external_parameter`, the measured d of
#'   EPO for each new row; without it EPO applies its calibration-only
#'   transform).
#' @return A numeric matrix with one row per row of `X`, in the same order and
#'   with the same row names. Width-preserving legacy and N4MP steps keep the
#'   input column names; legacy selectors keep the names of the selected
#'   columns, and concatenated branches prefix them with the branch name. The
#'   columns of an n4m role-pipeline output are positional (no names).
#' @export
nirs4all_preprocess <- function(object, X, sample_ids = NULL, row_inputs = list()) {
  if (!inherits(object, "nirs4all_fitted"))
    stop("object must be a fitted nirs4all pipeline", call. = FALSE)
  if (inherits(X, "nirs4all_dataset")) X <- X$X
  if (identical(object$preprocessing_owner, "n4m_roles")) {
    # n4m checks the width and column names of a role pipeline.
    aligned <- if (length(row_inputs)) {
      nirs4all_role_row_inputs(row_inputs, nirs4all_role_sample_ids(sample_ids, X))
    } else list()
    X <- nirs4all_matrix(X, allow_missing = TRUE)
    out <- if (length(aligned)) {
      n4m::n4m_estimator_transform(object$role_pipeline, X,
                                   external_parameter = aligned$external_parameter)
    } else {
      n4m::n4m_estimator_transform(object$role_pipeline, X)
    }
    rownames(out) <- rownames(X)
    return(out)
  }
  if (length(row_inputs))
    stop("row_inputs reach n4m role pipelines only", call. = FALSE)
  if (identical(object$preprocessing_owner, "embedded_methods"))
    stop(paste("the preprocessing of this pipeline runs inside its native model,",
               "which exposes no preprocessing output"), call. = FALSE)
  nirs4all_learner_input(object, nirs4all_controller_matrix(X, object, object$n_features))
}

#' Predict class probabilities from a fitted classifier
#' @param object Fitted classification pipeline.
#' @param X Numeric samples-by-features matrix.
#' @return A samples-by-classes matrix with columns in training class order,
#'   named by the class labels (the label table of an n4m role pipeline).
#' @export
nirs4all_predict_proba <- function(object, X) {
  roles <- inherits(object, "nirs4all_fitted") &&
    identical(object$preprocessing_owner, "n4m_roles")
  if (!inherits(object, "nirs4all_fitted") ||
      !identical(object$task, "classification") ||
      !(roles || is.function(object$learner$predict_proba)))
    stop("object must be a fitted classifier with probabilities", call. = FALSE)
  if (inherits(X, "nirs4all_dataset")) X <- X$X
  if (roles) {
    # n4m checks the width and column names of a role pipeline.
    X <- nirs4all_matrix(X)
    out <- stats::predict(object$role_pipeline, X, type = "prob")
  } else {
    X <- nirs4all_controller_matrix(X, object, object$n_features)
    if (!is.null(object$feature_names) && !identical(colnames(X), object$feature_names))
      stop("X feature names or order differ from training", call. = FALSE)
    transformed <- nirs4all_transform(X, object$steps, object$step_states)
    out <- object$learner$predict_proba(object$state, transformed)
  }
  if (!is.matrix(out) || !is.numeric(out) ||
      !identical(dim(out), c(nrow(X), length(object$classes))) ||
      !identical(colnames(out), object$classes) || anyNA(out) ||
      any(!is.finite(out)) || any(out < 0) || any(out > 1) ||
      any(abs(rowSums(out) - 1) > 1e-6))
    stop("controller returned invalid class probabilities", call. = FALSE)
  out
}

#' @export
predict.nirs4all_fitted <- function(object, newdata, ...) {
  if (length(list(...))) stop("unused prediction arguments", call. = FALSE)
  nirs4all_predict(object, newdata)
}
