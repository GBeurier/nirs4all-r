# Named external R package transform profiles.
#
# A profile binds one exported function of an installed third-party R package
# to a pipeline step with a fixed fitting role. The registry is closed: R code,
# package names and function names never come from recipes or user input, and
# nothing is installed, sourced or evaluated. The package computes every value;
# nirs4all only routes the training rows to the fitting call, reuses the fitted
# state on later matrices and checks the declared domain and output shape.
#
# `fit`/`transform` receive the bound callable and the step parameters; `fit`
# returns the fitted state and the transformed training matrix from the same
# call. `params` is the closed parameter schema (each parameter is required and
# takes one of the listed strings); `domain` returns NULL or the reason a
# matrix is outside the profile's domain, checked before any package call.
# `solver` names a second stock function of a composite profile.
.nirs4all_external_constant_rows <- function(label) function(X, params) {
  constant <- which(apply(X, 1L, function(row) all(row == row[[1L]])))
  if (length(constant))
    sprintf("%s is undefined for constant rows (row %s)", label,
            paste(constant, collapse = ", "))
}

.nirs4all_external_first <- function(bad, X) {
  index <- which(bad)[[1L]]
  sprintf("row %d, column %d: %.17g", as.integer((index - 1L) %% nrow(X) + 1L),
          as.integer((index - 1L) %/% nrow(X) + 1L), X[[index]])
}

# Kubelka-Munk reflectance unit adapter: the declared unit of the reflectance
# side (forward input, inverse output). mdatools::prep.ref2km takes absolute
# reflectance, so percent is divided by 100 before the call and the inverse
# root is multiplied by 100 after it, as in the Methods reference paths.
.nirs4all_km_scale <- function(params)
  switch(params$reflectance_unit, fraction = 1, percent = 100)

.nirs4all_km_forward_domain <- function(X, params) {
  scale <- .nirs4all_km_scale(params)
  bad <- !is.finite(X) | X <= 0 | X > scale | X / scale <= 0
  if (any(bad))
    sprintf(paste("mdatools::prep.ref2km requires reflectance in (0, %s] %s",
                  "(the Kubelka-Munk reflectance domain); outside at %s"),
            format(scale), if (scale == 1) "as a fraction" else "percent",
            .nirs4all_external_first(bad, X))
}

.nirs4all_km_inverse_label <- "stats::uniroot over mdatools::prep.ref2km"

.nirs4all_km_inverse_domain <- function(X, params) {
  bad <- !is.finite(X) | X < 0
  if (any(bad))
    sprintf(paste("%s requires finite non-negative Kubelka-Munk values",
                  "(negative F has no reflectance); outside at %s"),
            .nirs4all_km_inverse_label, .nirs4all_external_first(bad, X))
}

# The versioned composite inverse of the Methods reference path: for each F,
# stats::uniroot finds R in [sqrt(double.xmin), 1] with
# mdatools::prep.ref2km(R) = F (tol = 1e-16). F = 0 returns the bracket end 1
# exactly. No other formula is evaluated; uniroot's own refusals (F above the
# value at the lower bracket end, no convergence) are reported, not recovered.
.nirs4all_km_inverse <- function(callable, X, params) {
  uniroot <- .nirs4all_external_callable(list(package = "stats", callable = "uniroot"))
  km <- function(r) as.numeric(callable(matrix(r, 1L, 1L)))
  lower <- .Machine$double.xmin^0.5
  root <- function(f) tryCatch(withCallingHandlers(
      uniroot(function(r) km(r) - f, c(lower, 1), tol = 1e-16)$root,
      warning = function(w) stop(conditionMessage(w), call. = FALSE)),
    error = function(e) stop(sprintf(paste("%s found no converged root in [sqrt(double.xmin), 1]",
                                           "for F = %.17g: %s"),
                                     .nirs4all_km_inverse_label, f, conditionMessage(e)),
                             call. = FALSE))
  matrix(vapply(as.double(X), root, 0.0), nrow(X), ncol(X)) *
    .nirs4all_km_scale(params)
}

.nirs4all_external_transform_profiles <- list(
  prospectr.standardNormalVariate = list(
    package = "prospectr", callable = "standardNormalVariate",
    operation = "transform", fit_scope = "none", recipe_class = "r.prospectr.standardNormalVariate",
    domain = .nirs4all_external_constant_rows("prospectr::standardNormalVariate"),
    fit = function(callable, X, params) list(state = NULL, X = callable(X)),
    transform = function(callable, X, state, params) callable(X)),
  prospectr.msc = list(
    package = "prospectr", callable = "msc",
    operation = "fit_transform", fit_scope = "training_rows", recipe_class = "r.prospectr.msc",
    domain = .nirs4all_external_constant_rows("prospectr::msc"),
    # prospectr's own default reference, colMeans(X), is evaluated inside
    # prospectr::msc on the training rows; held-out rows reuse it through the
    # documented `ref_spectrum` argument.
    fit = function(callable, X, params) {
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
    transform = function(callable, X, state, params) callable(X, ref_spectrum = state)),
  mdatools.prep.ref2km = list(
    package = "mdatools", callable = "prep.ref2km",
    operation = "transform", fit_scope = "none", recipe_class = "r.mdatools.prep.ref2km",
    params = list(reflectance_unit = c("fraction", "percent")),
    domain = .nirs4all_km_forward_domain,
    fit = function(callable, X, params)
      list(state = NULL, X = callable(X / .nirs4all_km_scale(params))),
    transform = function(callable, X, state, params) callable(X / .nirs4all_km_scale(params))),
  mdatools.prep.ref2km.uniroot_inverse = list(
    package = "mdatools", callable = "prep.ref2km",
    solver = list(package = "stats", callable = "uniroot"),
    label = .nirs4all_km_inverse_label,
    operation = "transform", fit_scope = "none",
    recipe_class = "r.mdatools.prep.ref2km.uniroot_inverse",
    params = list(reflectance_unit = c("fraction", "percent")),
    domain = .nirs4all_km_inverse_domain,
    fit = function(callable, X, params)
      list(state = NULL, X = .nirs4all_km_inverse(callable, X, params)),
    transform = function(callable, X, state, params) .nirs4all_km_inverse(callable, X, params)))

#' Define a named external R package transform step
#'
#' Runs an installed third-party R package function as a preprocessing step of
#' a [nirs4all_pipeline()]. Only registered profiles are accepted; each one
#' fixes the package, the exported function, the fitting role and a closed set
#' of parameters, so recipes and fitted pipelines never carry R code.
#'
#' - `"prospectr.standardNormalVariate"`: `prospectr::standardNormalVariate(X)`
#'   on every matrix (row-wise, nothing is fitted). It divides by the sample
#'   standard deviation, the n4m SNV role with `ddof = 1`.
#' - `"prospectr.msc"`: `prospectr::msc(X)` on the training rows, whose
#'   default reference `colMeans(X)` is the fitted state; validation and
#'   prediction rows use `prospectr::msc(X, ref_spectrum = reference)`, as in
#'   the prospectr documentation. This is the train-fitted n4m MSC role.
#' - `"mdatools.prep.ref2km"`: the Kubelka-Munk remission function
#'   `mdatools::prep.ref2km(R)`, `(1 - R)^2 / (2 R)`, on every matrix (nothing is
#'   fitted). `reflectance_unit` (required) declares the input unit:
#'   `"fraction"` passes `X` unchanged, `"percent"` passes `X / 100`. The
#'   domain is reflectance in (0, 1] as a fraction or (0, 100] percent; other
#'   values, including zero, values above 1 (100 percent) and non-finite values,
#'   are refused. Unlike the n4m `KubelkaMunk` role, nothing is clamped (there
#'   is no `epsilon`).
#' - `"mdatools.prep.ref2km.uniroot_inverse"`: the inverse as a versioned
#'   composite of two stock functions, `stats::uniroot` over
#'   `mdatools::prep.ref2km`. For each value F, `stats::uniroot` solves
#'   `mdatools::prep.ref2km(R) = F` on `[sqrt(.Machine$double.xmin), 1]` with
#'   `tol = 1e-16`; F = 0 returns the bracket end 1. `reflectance_unit`
#'   (required) declares the output unit: `"percent"` multiplies the root by
#'   100. Negative or non-finite F is refused; so are F above the value at the
#'   lower bracket end and a solve that does not converge. The n4m
#'   `FromKubelkaMunk` role evaluates the closed form instead.
#'
#' The package must be installed; it is not a dependency of nirs4all. Its
#' version (with the R version for the `stats` solver) is recorded at fit time
#' and a fitted pipeline refuses to transform with another installed version.
#' Inputs outside a profile's domain are refused before the package call, never
#' coerced: exactly constant rows for both prospectr profiles (zero standard
#' deviation, zero MSC slope), and the reflectance and Kubelka-Munk domains
#' above. A non-finite or reshaped package result is refused. Pipelines with
#' these steps run in [nirs4all_fit()] (legacy preprocessing) and in
#' [nirs4all_dag_cv_refit_predict()], where the R adapter fits the step on each
#' fold's training rows. They export only as `scope = "r_native"` recipes
#' ([nirs4all_export_pipeline()], [nirs4all_r_pipeline_from_recipe()]) under
#' the recipe class `r.<profile>` with the profile parameters; cross-language
#' recipes, trained portable bundles, native N4MP and Core/n4m role recipes
#' refuse them.
#' @param profile Registered profile name.
#' @param ... Profile parameters: none for the prospectr profiles,
#'   `reflectance_unit = "fraction"` or `"percent"` for the Kubelka-Munk
#'   profiles.
#' @return A preprocessing step for [nirs4all_pipeline()].
#' @export
nirs4all_external_transform <- function(profile, ...) {
  if (!is.character(profile) || length(profile) != 1L || is.na(profile) ||
      !(profile %in% names(.nirs4all_external_transform_profiles)))
    stop("unsupported external transform profile; registered profiles: ",
         paste(names(.nirs4all_external_transform_profiles), collapse = ", "),
         call. = FALSE)
  params <- list(...)
  schema <- .nirs4all_external_transform_profiles[[profile]]$params
  if (is.null(schema)) {
    if (length(params))
      stop(sprintf("external transform profile '%s' takes no parameters", profile),
           call. = FALSE)
    return(structure(list(kind = "external_transform", profile = profile),
                     class = "nirs4all_step"))
  }
  given <- names(params)
  if (length(params) && (is.null(given) || anyNA(given) || any(!nzchar(given)) ||
                         anyDuplicated(given) || !all(given %in% names(schema))))
    stop(sprintf("external transform profile '%s' accepts only the parameters %s",
                 profile, paste(names(schema), collapse = ", ")), call. = FALSE)
  for (name in names(schema)) {
    value <- params[[name]]
    if (!is.character(value) || length(value) != 1L || is.na(value) ||
        !(value %in% schema[[name]]))
      stop(sprintf("external transform profile '%s' requires %s = one of %s",
                   profile, name, paste(sprintf('"%s"', schema[[name]]), collapse = ", ")),
           call. = FALSE)
  }
  structure(list(kind = "external_transform", profile = profile,
                 params = params[names(schema)]), class = "nirs4all_step")
}

.nirs4all_external_recipe_classes <- function()
  vapply(.nirs4all_external_transform_profiles, `[[`, character(1), "recipe_class")

.nirs4all_external_profile <- function(step) {
  profile <- .nirs4all_external_transform_profiles[[step$profile]]
  if (is.null(profile))
    stop("unsupported external transform profile", call. = FALSE)
  profile
}

.nirs4all_external_params <- function(step)
  if (is.null(step$params)) list() else step$params

.nirs4all_external_callable <- function(profile) {
  if (!requireNamespace(profile$package, quietly = TRUE))
    stop(sprintf("external transform %s::%s requires the R package '%s', which is not installed",
                 profile$package, profile$callable, profile$package), call. = FALSE)
  getExportedValue(profile$package, profile$callable)
}

.nirs4all_external_label <- function(profile)
  if (is.null(profile$label)) paste0(profile$package, "::", profile$callable) else profile$label

# Installed versions of every package the profile calls; `stats` is versioned
# with R.
.nirs4all_external_versions <- function(profile) {
  packages <- unique(c(profile$package, profile$solver$package))
  stats::setNames(lapply(packages, function(package)
    as.character(utils::packageVersion(package))), packages)
}

.nirs4all_external_check_input <- function(profile, X, params) {
  reason <- profile$domain(X, params)
  if (!is.null(reason)) stop(reason, call. = FALSE)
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
  params <- .nirs4all_external_params(step)
  callable <- .nirs4all_external_callable(profile)
  versions <- .nirs4all_external_versions(profile)
  .nirs4all_external_check_input(profile, X, params)
  fitted <- profile$fit(callable, X, params)
  state <- list(profile = step$profile, package = profile$package,
                callable = profile$callable, operation = profile$operation,
                fit_scope = profile$fit_scope,
                package_version = versions[[profile$package]],
                n_features = ncol(X), state = fitted$state)
  # Only parameterized or composite profiles add fields, so prospectr states
  # keep their original layout.
  if (length(params)) state$params <- params
  if (!is.null(profile$solver)) {
    state$solver <- paste0(profile$solver$package, "::", profile$solver$callable)
    state$package_versions <- versions
  }
  list(state = state, X = .nirs4all_external_output(profile, fitted$X, X))
}

.nirs4all_external_transform <- function(step, X, state) {
  profile <- .nirs4all_external_profile(step)
  params <- .nirs4all_external_params(step)
  if (!is.list(state) || !identical(state$profile, step$profile) ||
      !identical(state$package, profile$package) ||
      !identical(state$callable, profile$callable) ||
      !identical(if (is.null(state$params)) list() else state$params, params))
    stop("external transform requires its fitted state", call. = FALSE)
  if (!identical(state$n_features, ncol(X)))
    stop("external transform input width differs from its fit", call. = FALSE)
  callable <- .nirs4all_external_callable(profile)
  installed <- .nirs4all_external_versions(profile)
  fitted <- if (is.null(state$package_versions))
    stats::setNames(list(state$package_version), profile$package) else state$package_versions
  for (package in names(installed))
    if (!identical(installed[[package]], fitted[[package]]))
      stop(sprintf("this step was fitted with %s %s; %s is installed",
                   package, if (is.null(fitted[[package]])) "(unrecorded)" else fitted[[package]],
                   installed[[package]]), call. = FALSE)
  .nirs4all_external_check_input(profile, X, params)
  .nirs4all_external_output(profile, profile$transform(callable, X, state$state, params), X)
}
