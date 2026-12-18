# Decode JSON arrays without allowing unlist() to drop null cells or coerce IDs.
.nirs4all_mixed_vector <- function(value, check, label) {
  if (is.list(value) && is.null(names(value)) &&
      all(vapply(value, function(cell) check(cell) && length(cell) == 1L &&
        is.null(dim(cell)), logical(1)))) {
    value <- unlist(value, use.names = FALSE)
  }
  .nirs4all_role_require(check(value) && length(value) > 0L && is.null(dim(value)) &&
    is.null(names(value)), paste(label, "must be a nonempty vector of scalars"))
  value
}

.nirs4all_mixed_rows <- function(rows, width, label) {
  if (is.matrix(rows)) return(rows)
  .nirs4all_role_require(is.list(rows) && length(rows) > 0L && is.null(names(rows)),
    paste(label, "requires ordered rows"))
  rows <- lapply(rows, .nirs4all_mixed_vector, check = is.numeric, label = label)
  # rbind would otherwise recycle a short row, even without a warning.
  .nirs4all_role_require(all(lengths(rows) == width), paste(label, "row width mismatch"))
  do.call(rbind, rows)
}

#' Prepare one numeric source for a trusted mixed-language DAG host
#' @export
nirs4all_prepare_mixed_role <- function(payload, workdir, phase) {
  .nirs4all_role_require(identical(phase, "training") || identical(phase, "replay"),
    "Expected phase training or replay")
  fit <- identical(phase, "training")
  .nirs4all_role_require(is.character(workdir) && length(workdir) == 1L &&
    !is.na(workdir) && nzchar(workdir), "Expected a private work directory")
  if (inherits(payload, "connection"))
    payload <- jsonlite::fromJSON(payload, simplifyVector = FALSE, bigint_as_char = TRUE)
  payload <- .nirs4all_role_map(payload, "Mixed role payload", TRUE)
  fields <- c("signed", "trusted", "operators", "source_id", "sample_ids",
              "x", "wavelengths", "target_names", if (fit) "targets")
  .nirs4all_role_require(setequal(names(payload), fields),
    "Expected one mixed numeric source and targets only during training")
  source_id <- payload[["source_id"]]
  .nirs4all_role_require(is.character(source_id) && length(source_id) == 1L &&
    !is.na(source_id) && nzchar(trimws(source_id)), "Expected one source ID")
  ids <- .nirs4all_mixed_vector(payload[["sample_ids"]], is.character, "Sample IDs")
  names_y <- .nirs4all_mixed_vector(payload[["target_names"]], is.character, "Target names")
  axis <- .nirs4all_mixed_vector(payload[["wavelengths"]], is.numeric, "Wavelengths")
  .nirs4all_role_require(all(is.finite(axis)) && !anyDuplicated(axis),
    "Wavelengths must be finite and unique")
  source <- list(X = .nirs4all_mixed_rows(payload[["x"]], length(axis), "Source"),
    sample_ids = ids, wavelengths = axis, feature_names = sprintf("wavelength:%.17g", axis))
  targets <- NULL
  if (fit) {
    targets <- .nirs4all_role_map(payload[["targets"]], "Training targets", TRUE)
    target_ids <- .nirs4all_mixed_vector(targets[["sample_ids"]], is.character, "Target IDs")
    .nirs4all_role_require(setequal(ids, target_ids), "Target sample coverage mismatch")
    values <- targets[["values"]]
    targets$values <- if (is.numeric(values) && is.null(dim(values)))
      .nirs4all_mixed_vector(values, is.numeric, "Targets") else
      .nirs4all_mixed_rows(values, length(names_y), "Targets")
    targets$sample_ids <- target_ids
  }
  nirs4all_dag_role_adapter(
    sources = stats::setNames(list(source), source_id), operators = payload[["operators"]],
    controller_manifest = payload[["signed"]], trusted_manifest = payload[["trusted"]],
    target_names = names_y, targets = targets, allow_fit = fit,
    workdir = file.path(workdir, "role"))
}
