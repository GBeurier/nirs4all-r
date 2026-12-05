library(nirs4all)

failure <- function(expr) tryCatch({ force(expr); NULL }, error = conditionMessage)
refused <- function(expr, pattern) {
  message <- failure(expr)
  if (is.null(message) || !grepl(pattern, message))
    stop("expected refusal matching '", pattern, "', got: ",
         if (is.null(message)) "no error" else message, call. = FALSE)
}

# The registry is closed: only named profiles become steps.
stopifnot(inherits(nirs4all_external_transform("prospectr.msc"), "nirs4all_step"),
          identical(unclass(nirs4all_external_transform("prospectr.standardNormalVariate")),
                    list(kind = "external_transform", profile = "prospectr.standardNormalVariate")))
refused(nirs4all_external_transform("prospectr::msc"), "unsupported external transform profile")
refused(nirs4all_external_transform(c("prospectr.msc", "prospectr.msc")), "unsupported")
refused(nirs4all:::.nirs4all_external_callable(list(package = "nirs4allNoSuchPackage",
                                                    callable = "f")), "not installed")
# Closed parameters: the prospectr profiles take none, the Kubelka-Munk
# profiles require an explicit reflectance unit.
refused(nirs4all_external_transform("prospectr.msc", reflectance_unit = "fraction"),
        "takes no parameters")
refused(nirs4all_external_transform("mdatools.prep.ref2km"), "requires reflectance_unit")
refused(nirs4all_external_transform("mdatools.prep.ref2km", reflectance_unit = "absorbance"),
        "requires reflectance_unit")
refused(nirs4all_external_transform("mdatools.prep.ref2km", reflectance_unit = "percent",
                                    epsilon = "0.1"), "accepts only the parameters")
refused(nirs4all_external_transform("mdatools.prep.ref2km.uniroot_inverse", "percent"),
        "accepts only the parameters")
stopifnot(identical(unclass(nirs4all_external_transform("mdatools.prep.ref2km",
                                                        reflectance_unit = "percent")),
                    list(kind = "external_transform", profile = "mdatools.prep.ref2km",
                         params = list(reflectance_unit = "percent"))))

if (!requireNamespace("prospectr", quietly = TRUE)) {
  if (identical(Sys.getenv("NIRS4ALL_REQUIRE_EXTERNAL_TRANSFORMS"), "1"))
    stop("prospectr is required for the external transform checks")
  message("SKIP external-transforms: prospectr is not installed; only the registry checks ran")
} else local({
  set.seed(20261205)
  p <- 14L
  base <- sin(seq(0, 3, length.out = p)) + 2
  make <- function(n, prefix) {
    X <- outer(runif(n, 0.7, 1.4), base) + runif(n, -0.3, 0.3) +
      matrix(rnorm(n * p, sd = 0.01), n, p)
    dimnames(X) <- list(sprintf("%s%02d", prefix, seq_len(n)), sprintf("nm%04d", 1000L + 2L * seq_len(p)))
    X
  }
  X <- make(30L, "cal"); E <- make(6L, "val")
  y <- stats::setNames(as.numeric(X %*% rnorm(p)), rownames(X))
  seen <- new.env()
  capture <- nirs4all_controller(
    fit = function(X, y) { seen$fit <- X; list() },
    predict = function(state, X) { seen$predict <- X; numeric(nrow(X)) },
    name = "capture")
  # Count the stock package calls the pipeline makes.
  calls <- new.env(); calls$snv <- 0L; calls$msc <- 0L
  count <- function(name) assign(name, get(name, calls) + 1L, envir = calls)
  trace("standardNormalVariate", where = asNamespace("prospectr"), print = FALSE,
        tracer = bquote(.(count)("snv")))
  trace("msc", where = asNamespace("prospectr"), print = FALSE,
        tracer = bquote(.(count)("msc")))
  on.exit({
    untrace("standardNormalVariate", where = asNamespace("prospectr"))
    untrace("msc", where = asNamespace("prospectr"))
  }, add = TRUE)
  strip <- function(M) { attr(M, "Reference spectrum:") <- NULL; M }
  close_to <- function(a, b) all(abs(a - b) <= 2e-12 + 2e-11 * abs(b))

  # SNV: row-wise, the training and held-out rows go through the package call.
  snv <- nirs4all_fit(nirs4all_pipeline(list(
    nirs4all_external_transform("prospectr.standardNormalVariate")), capture), X, y)
  stopifnot(calls$snv == 1L,
            identical(seen$fit, prospectr::standardNormalVariate(X)))
  calls$snv <- 0L
  invisible(nirs4all_predict(snv, E))
  stopifnot(calls$snv == 1L,
            identical(seen$predict, prospectr::standardNormalVariate(E)),
            identical(nirs4all_preprocess(snv, E), seen$predict),
            identical(dimnames(seen$predict), dimnames(E)),
            identical(snv$step_states[[1L]]$package_version,
                      as.character(utils::packageVersion("prospectr"))),
            is.null(snv$step_states[[1L]]$state))
  # Same role as n4m SNV with the sample standard deviation.
  native_snv <- nirs4all_preprocess(nirs4all_fit(nirs4all_pipeline(
    list(nirs4all_snv(ddof = 1L)), capture), X, y), E)
  stopifnot(close_to(seen$predict, native_snv))

  # MSC: prospectr fits its default reference on the training rows only.
  calls$msc <- 0L
  msc <- nirs4all_fit(nirs4all_pipeline(list(
    nirs4all_external_transform("prospectr.msc")), capture), X, y)
  stopifnot(calls$msc == 1L,
            identical(seen$fit, strip(prospectr::msc(X))),
            identical(msc$step_states[[1L]]$state, unname(colMeans(X))))
  calls$msc <- 0L
  held_out <- nirs4all_preprocess(msc, E)
  stopifnot(calls$msc == 1L,
            identical(held_out, strip(prospectr::msc(E, ref_spectrum = colMeans(X)))),
            # Refitting on the held-out rows would give another result.
            max(abs(held_out - strip(prospectr::msc(E)))) > 1e-6)
  native_msc <- nirs4all_fit(nirs4all_pipeline(list(nirs4all_msc()), capture), X, y)
  stopifnot(close_to(held_out, nirs4all_preprocess(native_msc, E)),
            close_to(msc$step_states[[1L]]$state, as.numeric(native_msc$step_states[[1L]])))

  # Domain and state refusals.
  constant <- E; constant[2L, ] <- 0.75
  refused(nirs4all_preprocess(snv, constant), "undefined for constant rows \\(row 2\\)")
  refused(nirs4all_preprocess(msc, constant), "prospectr::msc is undefined for constant rows")
  refused(nirs4all_fit(nirs4all_pipeline(list(nirs4all_external_transform("prospectr.msc")),
                                         capture), rbind(X, flat = 1), c(y, flat = 0)),
          "constant rows")
  flat <- matrix(rep(c(1, 2, 3), each = p), 3L, byrow = TRUE)
  flat[, 1L] <- flat[, 1L] + c(0.5, -0.25, -0.25)  # rows vary; column means are constant
  refused(nirs4all_fit(nirs4all_pipeline(list(nirs4all_external_transform("prospectr.msc")),
                                         capture), flat, c(1, 2, 3)), "reference spectrum is constant")
  other <- msc; other$step_states[[1L]]$package_version <- "0.0.1"
  refused(nirs4all_preprocess(other, E), "fitted with prospectr 0.0.1")
  other <- msc; other$step_states[[1L]] <- NULL
  refused(nirs4all_preprocess(other, E), "fitted state|does not match")
  refused(nirs4all_preprocess(msc, E[, -1L]), "features")

  # Saved pipelines keep the fitted reference and provenance.
  path <- tempfile(fileext = ".rds")
  pls <- nirs4all_fit(nirs4all_pipeline(list(
    nirs4all_external_transform("prospectr.msc")), nirs4all_pls(2L)), X, y)
  nirs4all_save(pls, path)
  stopifnot(identical(predict(nirs4all_load(path), E), predict(pls, E)))

  # R-native recipes carry the profile name, never code.
  pipeline <- nirs4all_pipeline(list(nirs4all_external_transform("prospectr.msc"),
    nirs4all_savgol(5L, 2L)), nirs4all_pls(2L))
  for (format in c("json", "yaml")) {
    text <- nirs4all_export_pipeline(pipeline, format = format, scope = "r_native")
    stopifnot(grepl("r.prospectr.msc", text, fixed = TRUE))
    imported <- nirs4all_r_pipeline_from_recipe(text)
    stopifnot(identical(imported$steps, pipeline$steps),
              identical(imported$learner$spec, pipeline$learner$spec),
              identical(predict(nirs4all_fit(imported, X, y), E),
                        predict(nirs4all_fit(pipeline, X, y), E)))
  }
  recipe <- jsonlite::fromJSON(nirs4all_export_pipeline(pipeline, scope = "r_native"),
                               simplifyVector = FALSE)
  refused(nirs4all_pipeline_from_portable(recipe), "not a cross-language step")
  refused(nirs4all_parse_execution_plan(recipe), "not a cross-language step")
  recipe$pipeline[[1L]]$params <- list(ref_spectrum = 1)
  refused(nirs4all_r_pipeline_from_recipe(recipe), "unsupported|parameter")
  recipe$pipeline[[1L]] <- list(class = "r.prospectr.detrend")
  refused(nirs4all_r_pipeline_from_recipe(recipe), "unsupported portable class")
  refused(nirs4all_export_pipeline(pipeline), "r_native")
  refused(nirs4all_export_pipeline(nirs4all_pipeline(list(nirs4all_concat(list(
    a = list(nirs4all_external_transform("prospectr.msc")), b = list(nirs4all_snv())))),
    nirs4all_pls(2L)), scope = "r_native"), "top-level")
  refused(nirs4all_export_trained_pipeline(pls), "cross-language|r_native")
  refused(nirs4all_fit(pipeline, X, y, preprocessing = "native_n4mp"), "N4MP")
  # The original R-native rule still holds without an external step.
  refused(nirs4all_r_pipeline_from_recipe(nirs4all_export_pipeline(
    nirs4all_pipeline(list(nirs4all_msc()), nirs4all_pls(2L)), scope = "r_native")),
    "closed R model stage")

  # Native DAG-ML: the R adapter fits the package step on each fold's training rows.
  cli <- Sys.getenv("NIRS4ALL_DAGML_CLI")
  if (!nzchar(cli)) cli <- Sys.which("dag-ml-cli")
  if (nzchar(cli) && file.exists(cli) && requireNamespace("dagml", quietly = TRUE)) {
    dag_pipeline <- nirs4all_pipeline(list(nirs4all_external_transform("prospectr.msc")),
                                      nirs4all_pls(2L))
    for (split_steps in c(FALSE, TRUE)) {
      outcome <- nirs4all_dag_cv_refit_predict(dag_pipeline, X, y, folds = 3L,
        root_seed = 7L, cli = cli, split_steps = split_steps)
      dsl <- jsonlite::read_json(file.path(outcome$workdir, "dsl.json"))
      oof <- outcome$oof_average_results[[1L]]$aggregated_predictions[[1L]]
      ids <- vapply(oof$unit_ids, `[[`, "", "id")
      values <- stats::setNames(vapply(oof$values, function(v) as.numeric(v[[1L]]), 1), ids)
      for (fold in dsl$split_invocation$fold_set$folds) {
        train <- unlist(fold$train_sample_ids); test <- unlist(fold$validation_sample_ids)
        local <- predict(nirs4all_fit(dag_pipeline, X[train, ], y[train]), X[test, ])
        stopifnot(identical(unname(values[test]), unname(local)))
      }
      stopifnot(identical(unname(nirs4all_dag_predict(outcome, E)), unname(predict(
        nirs4all_fit(dag_pipeline, X, y), E))))
    }
  } else message("SKIP external-transforms DAG: dagml or dag-ml-cli unavailable")
  message("external R package transform checks passed")
})

# Kubelka-Munk: mdatools::prep.ref2km forward and the versioned composite
# stats::uniroot over mdatools::prep.ref2km inverse.
if (!requireNamespace("mdatools", quietly = TRUE)) {
  if (identical(Sys.getenv("NIRS4ALL_REQUIRE_EXTERNAL_TRANSFORMS"), "1"))
    stop("mdatools is required for the external transform checks")
  message("SKIP external-transforms Kubelka-Munk: mdatools is not installed")
} else local({
  set.seed(20261206)
  p <- 9L
  make <- function(n, prefix) {
    X <- matrix(runif(n * p, 0.08, 0.95), n, p)
    dimnames(X) <- list(sprintf("%s%02d", prefix, seq_len(n)), sprintf("nm%04d", 1000L + 2L * seq_len(p)))
    X
  }
  X <- make(24L, "cal"); E <- make(5L, "val")
  y <- stats::setNames(as.numeric(X %*% rnorm(p)), rownames(X))
  seen <- new.env()
  capture <- nirs4all_controller(
    fit = function(X, y) { seen$fit <- X; list() },
    predict = function(state, X) { seen$predict <- X; numeric(nrow(X)) },
    name = "capture")
  calls <- new.env(); calls$km <- 0L; calls$uniroot <- 0L
  count <- function(name) assign(name, get(name, calls) + 1L, envir = calls)
  reset <- function() { calls$km <- 0L; calls$uniroot <- 0L }
  trace("prep.ref2km", where = asNamespace("mdatools"), print = FALSE,
        tracer = bquote(.(count)("km")))
  trace("uniroot", where = asNamespace("stats"), print = FALSE,
        tracer = bquote(.(count)("uniroot")))
  on.exit({
    untrace("prep.ref2km", where = asNamespace("mdatools"))
    untrace("uniroot", where = asNamespace("stats"))
  }, add = TRUE)
  close_to <- function(a, b) all(abs(a - b) <= 2e-12 + 2e-11 * abs(b))
  step <- function(profile, unit) nirs4all_external_transform(profile, reflectance_unit = unit)
  fit_with <- function(s, X) nirs4all_fit(nirs4all_pipeline(list(s), capture), X, y)
  n4m_apply <- function(estimator, X) n4m::n4m_estimator_transform(
    n4m::n4m_estimator_fit(estimator, unname(X)), unname(X))
  # The independent reference: the Methods R path, one 1 x 1 call per value.
  km1 <- function(r) as.numeric(mdatools::prep.ref2km(matrix(r, 1L, 1L)))
  inverse1 <- function(f) {
    if (f == 0) return(1)
    stats::uniroot(function(r) km1(r) - f, c(.Machine$double.xmin^0.5, 1), tol = 1e-16)$root
  }
  reference_inverse <- function(F) matrix(vapply(F, inverse1, 0.0), nrow(F))

  # Forward: one stock call per matrix, exact bytes; percent divides by 100.
  reset()
  forward <- fit_with(step("mdatools.prep.ref2km", "fraction"), X)
  stopifnot(calls$km == 1L, identical(seen$fit, mdatools::prep.ref2km(X)))
  reset()
  held <- nirs4all_preprocess(forward, E)
  stopifnot(calls$km == 1L, identical(held, mdatools::prep.ref2km(E)),
            identical(forward$step_states[[1L]]$params, list(reflectance_unit = "fraction")),
            is.null(forward$step_states[[1L]]$package_versions))
  percent <- fit_with(step("mdatools.prep.ref2km", "percent"), 100 * X)
  stopifnot(identical(seen$fit, mdatools::prep.ref2km(100 * X / 100)),
            identical(nirs4all_preprocess(percent, 100 * E), mdatools::prep.ref2km(100 * E / 100)),
            close_to(seen$fit, n4m_apply(n4m::n4m_kubelka_munk(is_percent = TRUE, epsilon = 1e-10),
                                         100 * X)),
            close_to(nirs4all_preprocess(forward, E),
                     n4m_apply(n4m::n4m_kubelka_munk(epsilon = 1e-10), E)))

  # Inverse: one stats::uniroot solve per value over the stock callable.
  F <- mdatools::prep.ref2km(X); F[2L, 3L] <- 0
  G <- mdatools::prep.ref2km(E)
  reset()
  inverse <- fit_with(step("mdatools.prep.ref2km.uniroot_inverse", "fraction"), F)
  stopifnot(calls$uniroot == length(F), calls$km > 2L * length(F),
            identical(unname(seen$fit), reference_inverse(F)),
            identical(seen$fit[2L, 3L], 1), identical(dimnames(seen$fit), dimnames(F)),
            identical(inverse$step_states[[1L]]$solver, "stats::uniroot"),
            identical(inverse$step_states[[1L]]$package_versions,
                      list(mdatools = as.character(utils::packageVersion("mdatools")),
                           stats = as.character(utils::packageVersion("stats")))))
  reset()
  held <- nirs4all_preprocess(inverse, G)
  stopifnot(calls$uniroot == length(G), identical(unname(held), reference_inverse(G)),
            close_to(held, E), close_to(held, n4m_apply(n4m::n4m_from_kubelka_munk(), G)))
  inverse_percent <- fit_with(step("mdatools.prep.ref2km.uniroot_inverse", "percent"), F)
  stopifnot(identical(unname(seen$fit), 100 * reference_inverse(F)),
            close_to(seen$fit, n4m_apply(n4m::n4m_from_kubelka_munk(is_percent = TRUE), F)))

  # Domains are refused before the stock call, never coerced.
  outside <- E; outside[3L, 2L] <- 0
  reset()
  refused(nirs4all_preprocess(forward, outside),
          "reflectance in \\(0, 1\\] as a fraction.*row 3, column 2: 0$")
  stopifnot(calls$km == 0L)
  outside[3L, 2L] <- 1.25
  refused(nirs4all_preprocess(forward, outside), "row 3, column 2: 1.25")
  outside <- 100 * E; outside[1L, 4L] <- 100.5
  refused(nirs4all_preprocess(percent, outside), "reflectance in \\(0, 100\\] percent.*column 4")
  outside[1L, 4L] <- 100
  stopifnot(identical(nirs4all_preprocess(percent, outside)[1L, 4L], 0))
  # Non-finite matrices are refused by the SDK input check before any profile.
  refused(nirs4all_preprocess(forward, E * NA), "finite")
  outside <- G; outside[1L, 1L] <- -1e-3
  refused(nirs4all_preprocess(inverse, outside), "finite non-negative Kubelka-Munk.*row 1, column 1")
  outside[1L, 1L] <- Inf
  refused(nirs4all_preprocess(inverse, outside), "finite")
  outside[1L, 1L] <- 1e160
  refused(nirs4all_preprocess(inverse, outside), "no converged root in \\[sqrt\\(double.xmin\\), 1\\]")
  # Exactly constant rows are inside the Kubelka-Munk domains.
  constant <- E; constant[2L, ] <- 0.5
  stopifnot(identical(nirs4all_preprocess(forward, constant), mdatools::prep.ref2km(constant)))
  # Provenance: another version of either called package, or other parameters.
  other <- inverse; other$step_states[[1L]]$package_versions$stats <- "0.0.1"
  refused(nirs4all_preprocess(other, G), "fitted with stats 0.0.1")
  other <- forward; other$step_states[[1L]]$package_version <- "0.0.1"
  refused(nirs4all_preprocess(other, E), "fitted with mdatools 0.0.1")
  other <- forward; other$steps[[1L]]$params$reflectance_unit <- "percent"
  refused(nirs4all_preprocess(other, E), "fitted state")

  # R-native recipes carry the profile name and its reflectance unit.
  pipeline <- nirs4all_pipeline(list(step("mdatools.prep.ref2km.uniroot_inverse", "percent")),
                                nirs4all_pls(2L))
  for (format in c("json", "yaml")) {
    text <- nirs4all_export_pipeline(pipeline, format = format, scope = "r_native")
    stopifnot(grepl("r.mdatools.prep.ref2km.uniroot_inverse", text, fixed = TRUE),
              grepl("percent", text, fixed = TRUE))
    imported <- nirs4all_r_pipeline_from_recipe(text)
    stopifnot(identical(imported$steps, pipeline$steps))
  }
  recipe <- jsonlite::fromJSON(nirs4all_export_pipeline(pipeline, scope = "r_native"),
                               simplifyVector = FALSE)
  refused(nirs4all_pipeline_from_portable(recipe), "not a cross-language step")
  recipe$pipeline[[1L]]$params <- list(reflectance_unit = "absorbance")
  refused(nirs4all_r_pipeline_from_recipe(recipe), "requires reflectance_unit")
  recipe$pipeline[[1L]]$params <- list(reflectance_unit = "percent", is_percent = TRUE)
  refused(nirs4all_r_pipeline_from_recipe(recipe), "unsupported or duplicate")
  recipe$pipeline[[1L]]$params <- structure(list(), names = character())
  refused(nirs4all_r_pipeline_from_recipe(recipe), "requires reflectance_unit")

  # Native DAG-ML: the adapter rebuilds the step with its parameters per fold.
  cli <- Sys.getenv("NIRS4ALL_DAGML_CLI")
  if (!nzchar(cli)) cli <- Sys.which("dag-ml-cli")
  if (nzchar(cli) && file.exists(cli) && requireNamespace("dagml", quietly = TRUE)) {
    dimnames(F) <- dimnames(X)
    outcome <- nirs4all_dag_cv_refit_predict(pipeline, F, y, folds = 3L,
      root_seed = 7L, cli = cli, split_steps = TRUE)
    dsl <- jsonlite::read_json(file.path(outcome$workdir, "dsl.json"))
    oof <- outcome$oof_average_results[[1L]]$aggregated_predictions[[1L]]
    ids <- vapply(oof$unit_ids, `[[`, "", "id")
    values <- stats::setNames(vapply(oof$values, function(v) as.numeric(v[[1L]]), 1), ids)
    for (fold in dsl$split_invocation$fold_set$folds) {
      train <- unlist(fold$train_sample_ids); test <- unlist(fold$validation_sample_ids)
      local <- predict(nirs4all_fit(pipeline, F[train, ], y[train]), F[test, ])
      stopifnot(identical(unname(values[test]), unname(local)))
    }
    stopifnot(identical(unname(nirs4all_dag_predict(outcome, G)), unname(predict(
      nirs4all_fit(pipeline, F[sort(rownames(F)), ], y[sort(rownames(F))]), G))))
  } else message("SKIP external-transforms Kubelka-Munk DAG: dagml or dag-ml-cli unavailable")
  message("external Kubelka-Munk transform checks passed")
})
