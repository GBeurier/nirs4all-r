# Named external R package transform profiles.
#
# A profile binds one exported function of an installed third-party R package
# to a pipeline step with a fixed fitting role. The registry is closed: R code,
# package names and function names never come from recipes or user input, and
# nothing is installed, sourced or evaluated. The package computes every value;
# nirs4all only routes the training rows to the fitting call, reuses the fitted
# state on later matrices and checks the declared domain and output shape.
#
# `fit`/`transform` receive the bound callable. `fit` returns the fitted state
# and the transformed training matrix from the same call.
.nirs4all_external_transform_profiles <- list(
  prospectr.standardNormalVariate = list(
    package = "prospectr", callable = "standardNormalVariate",
    operation = "transform", fit_scope = "none", recipe_class = "r.prospectr.standardNormalVariate",
    fit = function(callable, X) list(state = NULL, X = callable(X)),
    transform = function(callable, X, state) callable(X)),
  prospectr.msc = list(
    package = "prospectr", callable = "msc",
    operation = "fit_transform", fit_scope = "training_rows", recipe_class = "r.prospectr.msc",
    # prospectr's own default reference, colMeans(X), is evaluated inside
    # prospectr::msc on the training rows; held-out rows reuse it through the
    # documented `ref_spectrum` argument.
    fit = function(callable, X) {
      out <- callable(X)
      reference <- attr(out, "Reference spectrum:", exact = TRUE)
      if (!is.numeric(reference) || length(reference) != ncol(X) ||
          anyNA(reference) || any(!is.finite(reference)))
        stop("prospectr::msc returned no finite reference spectrum", call. = FALSE)
      if (all(reference == reference[[1L]]))
        stop("prospectr::msc calibration reference spectrum is constant: ",
             "the offset/slope regression is singular", call. = FALSE)
      list(state = as.numeric(reference), X = out)
    },
    transform = function(callable, X, state) callable(X, ref_spectrum = state)))

#' Define a named external R package transform step
#'
#' Runs an installed third-party R package function as a preprocessing step of
#' a [nirs4all_pipeline()]. Only registered profiles are accepted; each one
#' fixes the package, the exported function, the fitting role and the
#' parameters (none for the current profiles), so recipes and fitted pipelines
#' never carry R code.
#'
#' - `"prospectr.standardNormalVariate"`: `prospectr::standardNormalVariate(X)`
#'   on every matrix (row-wise, nothing is fitted). It divides by the sample
#'   standard deviation, the n4m SNV role with `ddof = 1`.
#' - `"prospectr.msc"`: `prospectr::msc(X)` on the training rows, whose
#'   default reference `colMeans(X)` is the fitted state; validation and
#'   prediction rows use `prospectr::msc(X, ref_spectrum = reference)`, as in
#'   the prospectr documentation. This is the train-fitted n4m MSC role.
#'
#' The package must be installed; it is not a dependency of nirs4all. Its
#' version is recorded at fit time and a fitted pipeline refuses to transform
#' with another installed version. Rows that are exactly constant are outside
#' the domain of both profiles (zero standard deviation, zero MSC slope) and are
#' refused before the call, and a non-finite or reshaped package result is
#' refused. Pipelines with these steps run in [nirs4all_fit()] (legacy
#' preprocessing) and in [nirs4all_dag_cv_refit_predict()], where the R
#' adapter fits the step on each fold's training rows. They export only as
#' `scope = "r_native"` recipes ([nirs4all_export_pipeline()],
#' [nirs4all_r_pipeline_from_recipe()]) under the recipe class
#' `r.<profile>`; cross-language recipes, trained portable bundles, native N4MP
#' and Core/n4m role recipes refuse them.
#' @param profile Registered profile name.
#' @return A preprocessing step for [nirs4all_pipeline()].
#' @export
nirs4all_external_transform <- function(profile) {
  if (!is.character(profile) || length(profile) != 1L || is.na(profile) ||
      !(profile %in% names(.nirs4all_external_transform_profiles)))
    stop("unsupported external transform profile; registered profiles: ",
         paste(names(.nirs4all_external_transform_profiles), collapse = ", "),
         call. = FALSE)
  structure(list(kind = "external_transform", profile = profile),
            class = "nirs4all_step")
}

.nirs4all_external_recipe_classes <- function()
  vapply(.nirs4all_external_transform_profiles, `[[`, character(1), "recipe_class")

.nirs4all_external_profile <- function(step) {
  profile <- .nirs4all_external_transform_profiles[[step$profile]]
  if (is.null(profile))
    stop("unsupported external transform profile", call. = FALSE)
  profile
}

.nirs4all_external_callable <- function(profile) {
  if (!requireNamespace(profile$package, quietly = TRUE))
    stop(sprintf("external transform %s::%s requires the R package '%s', which is not installed",
                 profile$package, profile$callable, profile$package), call. = FALSE)
  getExportedValue(profile$package, profile$callable)
}

.nirs4all_external_label <- function(profile)
  paste0(profile$package, "::", profile$callable)

.nirs4all_external_check_input <- function(profile, X) {
  constant <- which(apply(X, 1L, function(row) all(row == row[[1L]])))
  if (length(constant))
    stop(sprintf("%s is undefined for constant rows (row %s)",
                 .nirs4all_external_label(profile), paste(constant, collapse = ", ")),
         call. = FALSE)
}

.nirs4all_external_output <- function(profile, out, X) {
  out <- as.matrix(out)
  if (!is.numeric(out) || !identical(dim(out), dim(X)))
    stop(sprintf("%s changed the matrix shape", .nirs4all_external_label(profile)),
         call. = FALSE)
  if (anyNA(out) || any(!is.finite(out)))
    stop(sprintf("%s returned non-finite values", .nirs4all_external_label(profile)),
         call. = FALSE)
  # Drop package attributes (such as the MSC reference); keep the input names.
  matrix(as.double(out), nrow(X), ncol(X), dimnames = dimnames(X))
}

# Fit on the training rows: the fitted state carries the provenance that a
# later transform requires.
.nirs4all_external_fit <- function(step, X) {
  profile <- .nirs4all_external_profile(step)
  callable <- .nirs4all_external_callable(profile)
  .nirs4all_external_check_input(profile, X)
  fitted <- profile$fit(callable, X)
  state <- list(profile = step$profile, package = profile$package,
                callable = profile$callable, operation = profile$operation,
                fit_scope = profile$fit_scope,
                package_version = as.character(utils::packageVersion(profile$package)),
                n_features = ncol(X), state = fitted$state)
  list(state = state, X = .nirs4all_external_output(profile, fitted$X, X))
}

.nirs4all_external_transform <- function(step, X, state) {
  profile <- .nirs4all_external_profile(step)
  if (!is.list(state) || !identical(state$profile, step$profile) ||
      !identical(state$package, profile$package) ||
      !identical(state$callable, profile$callable))
    stop("external transform requires its fitted state", call. = FALSE)
  if (!identical(state$n_features, ncol(X)))
    stop("external transform input width differs from its fit", call. = FALSE)
  callable <- .nirs4all_external_callable(profile)
  installed <- as.character(utils::packageVersion(profile$package))
  if (!identical(installed, state$package_version))
    stop(sprintf("this step was fitted with %s %s; %s is installed",
                 profile$package, state$package_version, installed), call. = FALSE)
  .nirs4all_external_check_input(profile, X)
  .nirs4all_external_output(profile, profile$transform(callable, X, state$state), X)
}
