# Results-only `.n4a` of a DAG-ML chart procedure record.
#
# The archive holds the exact record and the four recipe texts that reproduce
# it, under the DAG-ML content types (`dagml::dagml_procedure_results_content_types()`),
# and references its raw inputs by their exact owner identities. Core writes
# and reads the container (n4a-write / n4a-read); R builds the manifest and
# checks the declared member identities, and parses nothing else. No package,
# fitted state, artifact or input value is stored. Readable is not executable:
# DAG-ML validates the record, and only a cold re-fit validated as a
# reproduction establishes the recipe.

# Member, artifact ID and archive path, in the DAG-ML member order. The paths
# and artifact IDs are those of Core's results-only procedure archives;
# readers find members by content type, never by path.
.nirs4all_procedure_results_members <- list(
  record = c("result", "dagml/procedure_record.json"),
  dsl = c("dsl", "recipe/dsl.json"),
  controller_manifests = c("controllers", "recipe/controller_manifests.json"),
  training_envelope = c("envelope", "recipe/training_envelope.json"),
  training_sample_ids = c("training_sample_ids", "recipe/training_sample_ids.json")
)

.nirs4all_procedure_results_types <- function() {
  if (!requireNamespace("dagml", quietly = TRUE) ||
      !"dagml_procedure_results_content_types" %in% getNamespaceExports("dagml"))
    stop(paste("Results-only procedure archives need the DAG-ML content types:",
               "install the dagml R package that exports",
               "dagml_procedure_results_content_types()"), call. = FALSE)
  types <- dagml::dagml_procedure_results_content_types()
  if (!identical(names(types), names(.nirs4all_procedure_results_members)))
    stop("dagml declares other results-only procedure archive members", call. = FALSE)
  types
}

.nirs4all_sha256_file <- function(path) digest::digest(file = path, algo = "sha256")

.nirs4all_is_sha256 <- function(x)
  is.character(x) && length(x) == 1L && !is.na(x) && grepl("^[0-9a-f]{64}$", x)

.nirs4all_procedure_results_inputs <- function(inputs) {
  ok <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (!is.list(inputs) || !length(inputs))
    stop("inputs must be a nonempty list of list(id, identity)", call. = FALSE)
  ids <- character()
  for (item in inputs) {
    identity <- item$identity
    if (!is.list(item) || !ok(item$id) || !grepl("^[A-Za-z][A-Za-z0-9_.-]*$", item$id) ||
        !is.list(identity) || !ok(identity$owner) || !ok(identity$schema) ||
        !identical(identity$fingerprint_profile, "sha256.raw.v1") ||
        !.nirs4all_is_sha256(identity$fingerprint) ||
        length(identity$schema_version) != 1L || is.na(identity$schema_version) ||
        identity$schema_version != as.integer(identity$schema_version) ||
        identity$schema_version < 1)
      stop(paste("each input must be list(id, identity) with an owner identity",
                 "(owner, schema, schema_version, fingerprint_profile = \"sha256.raw.v1\",",
                 "fingerprint = lowercase SHA-256)"), call. = FALSE)
    ids <- c(ids, item$id)
  }
  if (anyDuplicated(ids)) stop("input ids must be unique", call. = FALSE)
  inputs
}

#' Results-only archives of DAG-ML chart procedure records
#'
#' \code{nirs4all_procedure_results_write()} writes a results-only \code{.n4a}
#' through the Core \code{n4a-write} command: the exact DAG-ML procedure
#' record (a \code{result}), the four exact recipe texts that reproduce it
#' (DSL, controller manifests, REFIT training envelope, training sample IDs;
#' \code{recipe} facets linked \code{recipe_of} the record) and one
#' \code{dataset} reference per raw input, by its exact owner identity, linked
#' \code{dataset_of} the record. Role inputs of a chart (targets, row-paired
#' labels and groups) are referenced by the identity of their raw source; no
#' role value, package, fitted state or artifact is stored.
#' \code{nirs4all_procedure_results_read()} reads it back through Core
#' \code{n4a-read}, finds each member by its DAG-ML content type and checks its
#' kind, owner, identity and bytes.
#'
#' The content types come from \code{dagml::dagml_procedure_results_content_types()}.
#' Readable is not executable: DAG-ML validates the record, and only a cold
#' re-fit of the recipe on the referenced inputs, validated by DAG-ML as a
#' reproduction, establishes it. Chart role inputs are REFIT-only, so such an
#' archive is re-fit-only.
#'
#' @param record,dsl,controller_manifests,training_envelope,training_sample_ids
#'   Paths of the exact member files (the record is the exact
#'   \code{procedure_record_json} text). In-memory values are refused because
#'   re-encoding would change the bytes.
#' @param inputs Nonempty list of \code{list(id, identity)}: the raw inputs,
#'   each with a \code{sha256.raw.v1} owner identity
#'   (\code{owner, schema, schema_version, fingerprint_profile, fingerprint}).
#' @param destination New archive path.
#' @param container_id Container ID; by default
#'   \code{container:<package_id>.procedure-results}.
#' @param path Archive path.
#' @param directory New directory for the members.
#' @param expected_sha256 Optional expected archive SHA-256.
#' @param core_cli,memory_budget_bytes As in \code{\link{nirs4all_n4a_write}}.
#' @return \code{write}: a \code{nirs4all_n4a_exchange}. \code{read}: a list with
#'   the member file paths by member name, \code{inputs}, \code{archive_sha256}
#'   and the Core \code{exchange}.
#' @export
nirs4all_procedure_results_write <- function(record, dsl, controller_manifests,
    training_envelope, training_sample_ids, inputs, destination, container_id = NULL,
    core_cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"),
    memory_budget_bytes = NULL) {
  types <- .nirs4all_procedure_results_types()
  files <- list(record = record, dsl = dsl, controller_manifests = controller_manifests,
                training_envelope = training_envelope,
                training_sample_ids = training_sample_ids)
  for (member in names(files))
    files[[member]] <- .nirs4all_n4a_file(files[[member]], member)
  inputs <- .nirs4all_procedure_results_inputs(inputs)
  parsed <- jsonlite::fromJSON(files$record, simplifyVector = FALSE, bigint_as_char = TRUE)
  if (!.nirs4all_is_sha256(parsed$record_fingerprint) || !is.character(parsed$package_id))
    stop("record must be a DAG-ML procedure record with its record_fingerprint", call. = FALSE)
  envelope <- jsonlite::fromJSON(files$training_envelope, simplifyVector = FALSE)
  version <- if (is.null(envelope$schema_version)) 1L else envelope$schema_version
  if (!identical(as.integer(version), types$training_envelope$version))
    stop(paste("a results-only archive stores the version",
               types$training_envelope$version, "REFIT training envelope"), call. = FALSE)
  if (is.null(container_id))
    container_id <- paste0("container:", parsed$package_id, ".procedure-results")
  container_id <- .nirs4all_n4a_text(container_id, "container_id")

  members <- artifacts <- links <- entries <- list()
  for (member in names(.nirs4all_procedure_results_members)) {
    declared <- types[[member]]
    id <- .nirs4all_procedure_results_members[[member]][[1L]]
    path <- .nirs4all_procedure_results_members[[member]][[2L]]
    fingerprint <- if (identical(declared$kind, "result")) parsed$record_fingerprint else
      .nirs4all_sha256_file(files[[member]])
    # Core derives each member's length and SHA-256 from the file.
    members[[length(members) + 1L]] <- list(path = path, byte_length = 0L,
                                            sha256 = strrep("0", 64L))
    entries[[length(entries) + 1L]] <- list(path = path, file = files[[member]])
    artifacts[[length(artifacts) + 1L]] <- list(
      id = id, kind = declared$kind, owner = "dag-ml",
      content_type = list(id = declared$id, version = declared$version),
      identity = list(owner = "dag-ml", schema = declared$id,
                      schema_version = declared$version,
                      fingerprint_profile = declared$fingerprint_profile,
                      fingerprint = fingerprint),
      storage = list(kind = "embedded", root_member = path, member_paths = list(path)),
      requirements = NULL)
    if (identical(declared$kind, "recipe"))
      links[[length(links) + 1L]] <- list(id = paste0("link:", id), owner = "dag-ml",
        relation = "recipe_of", source_artifact = id, target_artifact = "result")
  }
  for (item in inputs) {
    id <- paste0("input.", item$id)
    identity <- item$identity
    identity$schema_version <- as.integer(identity$schema_version)
    artifacts[[length(artifacts) + 1L]] <- list(
      id = id, kind = "dataset", owner = identity$owner,
      content_type = list(id = identity$schema, version = identity$schema_version),
      identity = identity[c("owner", "schema", "schema_version", "fingerprint_profile",
                            "fingerprint")],
      storage = list(kind = "reference", root_sha256 = identity$fingerprint),
      requirements = NULL)
    links[[length(links) + 1L]] <- list(id = paste0("link:", id), owner = "dag-ml",
      relation = "dataset_of", source_artifact = id, target_artifact = "result")
  }
  manifest <- list(schema = "nirs4all.n4a.container.v1", schema_version = 1L,
                   minimum_reader_version = 1L, container_id = container_id,
                   required_features = list(), physical_profile = "zip-stored.v1",
                   members = members, artifacts = artifacts, links = links,
                   entrypoints = list())
  directory <- tempfile("nirs4all-procedure-results-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  manifest_path <- file.path(directory, "manifest.json")
  members_path <- file.path(directory, "members.json")
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE, null = "null", digits = NA),
             manifest_path, useBytes = TRUE)
  writeLines(jsonlite::toJSON(entries, auto_unbox = TRUE), members_path, useBytes = TRUE)
  nirs4all_n4a_write(manifest_path, members_path, destination, core_cli = core_cli,
                     memory_budget_bytes = memory_budget_bytes)
}

#' @rdname nirs4all_procedure_results_write
#' @export
nirs4all_procedure_results_read <- function(path, directory, expected_sha256 = NULL,
    core_cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"),
    memory_budget_bytes = NULL) {
  types <- .nirs4all_procedure_results_types()
  exchange <- nirs4all_n4a_read(path, directory, expected_sha256 = expected_sha256,
                                core_cli = core_cli, memory_budget_bytes = memory_budget_bytes)
  manifest <- jsonlite::fromJSON(exchange$manifest_file, simplifyVector = FALSE)
  # Core verified every member against the manifest; map archive paths to files.
  file_of <- list()
  for (member in exchange$report$members)
    file_of[[member$path]] <- file.path(directory, member$file)
  refuse <- function(...) stop(paste0(...), call. = FALSE)
  out <- list()
  record_identity <- NULL
  for (member in names(types)) {
    declared <- types[[member]]
    found <- Filter(function(a) identical(a$content_type$id, declared$id), manifest$artifacts)
    if (length(found) != 1L)
      refuse("This .n4a must hold exactly one ", declared$id, " artifact; it holds ",
             length(found), ".")
    artifact <- found[[1L]]
    identity <- artifact$identity
    if (!identical(artifact$owner, "dag-ml") ||
        !identical(as.integer(artifact$content_type$version), declared$version) ||
        !identical(artifact$kind, declared$kind) || !identical(identity$owner, "dag-ml") ||
        !identical(identity$schema, declared$id) ||
        !identical(as.integer(identity$schema_version), declared$version) ||
        !identical(identity$fingerprint_profile, declared$fingerprint_profile))
      refuse("Artifact `", artifact$id, "` does not carry the DAG-ML ", declared$id,
             " kind and identity.")
    storage <- artifact$storage
    if (!identical(storage$kind, "embedded") || length(storage$member_paths) != 1L ||
        !identical(storage$member_paths[[1L]], storage$root_member) ||
        is.null(file_of[[storage$root_member]]))
      refuse("Artifact `", artifact$id, "` must embed exactly its root member.")
    file <- file_of[[storage$root_member]]
    if (identical(declared$fingerprint_profile, "sha256.raw.v1") &&
        !identical(.nirs4all_sha256_file(file), identity$fingerprint))
      refuse("Artifact `", artifact$id, "` bytes differ from its sha256.raw.v1 identity.")
    if (identical(declared$kind, "result")) record_identity <- identity$fingerprint
    out[[member]] <- file
  }
  record <- jsonlite::fromJSON(out$record, simplifyVector = FALSE, bigint_as_char = TRUE)
  if (!identical(record$record_fingerprint, record_identity))
    refuse("The record artifact declares another identity than its record_fingerprint.")
  linked <- vapply(Filter(function(l) identical(l$relation, "dataset_of"), manifest$links),
                   function(l) l$source_artifact, character(1))
  references <- Filter(function(a) identical(a$kind, "dataset") &&
                         identical(a$storage$kind, "reference") && a$id %in% linked,
                       manifest$artifacts)
  out$inputs <- lapply(references, function(a)
    list(id = sub("^input[.]", "", a$id), identity = a$identity))
  out$archive_sha256 <- exchange$report$archive_sha256
  out$exchange <- exchange
  out
}
