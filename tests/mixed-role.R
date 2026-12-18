library(nirs4all)

if (.Platform$OS.type == "unix") local({
  root <- tempfile("mixed role ")
  on.exit(unlink(root, recursive = TRUE))
  manifest <- list(controller_id = "controller:methods.r.regression",
    controller_version = "1.0.0", operator_kind = "model",
    capabilities = list("consumes_oof_predictions"))
  payload <- list(signed = manifest, trusted = manifest,
    operators = list(model = list(type = "n4m:models.regularized.ridge")),
    source_id = "nir", sample_ids = c("b", "a"),
    x = matrix(1:4, nrow = 2L), wavelengths = c(1100, 1000.5),
    target_names = list("protein"),
    targets = list(sample_ids = c("a", "b"), values = c(12, 14)))
  input <- rawConnection(charToRaw(jsonlite::toJSON(payload, auto_unbox = TRUE)))
  on.exit(close(input), add = TRUE)
  train <- nirs4all_prepare_mixed_role(input, file.path(root, "training"), "training")
  config <- readRDS(file.path(train$workdir, "config.rds"))
  stopifnot(file.access(train$adapter, 1L) == 0L, config$allow_fit,
    identical(config$sources$nir$sample_ids, c("b", "a")),
    identical(config$sources$nir$feature_names, c("wavelength:1100", "wavelength:1000.5")),
    identical(config$sources$nir$X, payload$x * 1.0),
    identical(config$targets$sample_ids, c("a", "b")),
    identical(config$targets$values, matrix(c(12, 14), ncol = 1L)))

  fresh <- payload
  fresh$targets <- NULL
  replay <- nirs4all_prepare_mixed_role(fresh, file.path(root, "replay"), "replay")
  current <- readRDS(file.path(replay$workdir, "config.rds"))
  stopifnot(!current$allow_fit, is.null(current$targets),
    identical(current$sources$nir$feature_names, config$sources$nir$feature_names))

  refused <- function(value, reason, phase = "training") {
    dest <- file.path(root, "refused")
    err <- tryCatch(nirs4all_prepare_mixed_role(value, dest, phase), error = identity)
    stopifnot(inherits(err, "error"), grepl(reason, conditionMessage(err), fixed = TRUE),
              !dir.exists(dest))
  }
  refused(payload, "only during training", "replay")
  refused(fresh, "only during training")
  refused(fresh, "training or replay", "predict")
  bad <- payload
  bad$trusted$capabilities <- list("consumes_oof_predictions", "unexpected")
  refused(bad, "independently trusted")
  bad <- payload
  bad$targets$sample_ids <- c("a", "other")
  refused(bad, "coverage")
  bad <- payload
  bad$x <- list(list(1, 2), list(3))
  refused(bad, "width")
  bad <- payload
  bad$wavelengths <- c(1000, 1000)
  refused(bad, "unique")
  bad <- payload
  bad$target_names <- c("protein", "moisture")
  refused(bad, "Target width")

  named <- function(name) {
    value <- payload
    id <- paste0(manifest$controller_id, ":", name)
    value$signed$controller_id <- value$trusted$controller_id <- id
    names(value$operators) <- paste0("model:r:", name)
    value
  }
  value <- named("batch_2")
  second <- nirs4all_prepare_mixed_role(value, file.path(root, "second"), "training")
  stopifnot(identical(second$manifest, value$trusted))
  for (name in c("", "R", "x/y", "x:y", "a\n", "../other"))
    refused(named(name), "named R")
  bad <- value
  bad$trusted <- manifest
  refused(bad, "independently trusted")
  bad <- value
  names(bad$operators) <- "model:r:other"
  refused(bad, "named R")
  bad <- value
  bad$operators$extra <- payload$operators$model
  refused(bad, "named R")
})
