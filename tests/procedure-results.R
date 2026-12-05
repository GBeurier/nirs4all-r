# Results-only .n4a of a DAG-ML procedure record through the native Core CLI.
#
# Argument refusals need no executable. The round trip needs:
#   NIRS4ALL_CORE_CLI           nirs4all-core-archive with n4a-write/n4a-read
#   the dagml package exporting dagml_procedure_results_content_types()
#   NIRS4ALL_REQUIRE_CORE_N4A=1 qualification mode: a missing prerequisite is an error
# The member texts are small stand-ins: R stores and checks bytes and identities and
# never validates the record (DAG-ML does). Nothing is claimed as passed unless
# R_PROCEDURE_RESULTS_PASS is printed.
library(nirs4all)

failure <- function(expr) tryCatch({ expr; NULL }, error = function(e) e)
directory <- tempfile("procedure-results-")
dir.create(directory)
text <- function(name, value) {
  path <- file.path(directory, name)
  writeLines(value, path, useBytes = TRUE)
  path
}
record <- text("record.json", paste0('{"schema_version":1,"package_id":"package:test",',
                                     '"record_fingerprint":"', strrep("a", 64L), '"}'))
dsl <- text("dsl.json", '{"id":"dsl:test"}')
manifests <- text("manifests.json", "[]")
envelope <- text("envelope.json", '{"schema_version":1}')
ids <- text("ids.json", '["s1","s2"]')
identity <- list(owner = "host.example", schema = "host.example.source", schema_version = 1L,
                 fingerprint_profile = "sha256.raw.v1", fingerprint = strrep("b", 64L))
inputs <- list(list(id = "source", identity = identity))

has_dagml <- requireNamespace("dagml", quietly = TRUE) &&
  "dagml_procedure_results_content_types" %in% getNamespaceExports("dagml")
if (has_dagml) {
  write <- function(...) nirs4all_procedure_results_write(record, dsl, manifests, envelope, ids, ...)
  bad <- function(change) { item <- identity; item[names(change)] <- change; list(list(id = "source", identity = item)) }
  stopifnot(inherits(failure(write(list(), file.path(directory, "a.n4a"))), "error"),
            inherits(failure(write(bad(list(fingerprint_profile = "sha256")), file.path(directory, "a.n4a"))), "error"),
            inherits(failure(write(bad(list(fingerprint = "ABC")), file.path(directory, "a.n4a"))), "error"),
            inherits(failure(write(c(inputs, inputs), file.path(directory, "a.n4a"))), "error"),
            inherits(failure(nirs4all_procedure_results_write(list(a = 1), dsl, manifests, envelope, ids,
                                                              inputs, file.path(directory, "a.n4a"))), "error"))
  v2 <- text("envelope2.json", '{"schema_version":2}')
  stopifnot(grepl("version 1 REFIT training envelope", failure(nirs4all_procedure_results_write(
    record, dsl, manifests, v2, ids, inputs, file.path(directory, "a.n4a")))$message, fixed = TRUE))
}

required <- identical(Sys.getenv("NIRS4ALL_REQUIRE_CORE_N4A"), "1")
cli <- Sys.getenv("NIRS4ALL_CORE_CLI", "")
if (!has_dagml || !nzchar(cli)) {
  if (required) stop("Missing dagml_procedure_results_content_types() or NIRS4ALL_CORE_CLI", call. = FALSE)
  message("NOT RUN procedure-results round trip: dagml export or NIRS4ALL_CORE_CLI missing")
} else local({
  archive <- file.path(directory, "results.n4a")
  written <- nirs4all_procedure_results_write(record, dsl, manifests, envelope, ids, inputs, archive)
  again <- nirs4all_procedure_results_write(record, dsl, manifests, envelope, ids, inputs,
                                            file.path(directory, "again.n4a"))
  stopifnot(identical(written$report$archive_sha256, again$report$archive_sha256))
  opened <- nirs4all_procedure_results_read(archive, file.path(directory, "out"),
                                            expected_sha256 = written$report$archive_sha256)
  for (member in c("record", "dsl", "controller_manifests", "training_envelope", "training_sample_ids"))
    stopifnot(identical(unname(tools::md5sum(opened[[member]])),
                        unname(tools::md5sum(list(record = record, dsl = dsl, controller_manifests = manifests,
                                                  training_envelope = envelope,
                                                  training_sample_ids = ids)[[member]]))))
  stopifnot(length(opened$inputs) == 1L, identical(opened$inputs[[1L]]$id, "source"),
            identical(opened$inputs[[1L]]$identity$fingerprint, identity$fingerprint))
  manifest <- jsonlite::fromJSON(opened$exchange$manifest_file, simplifyVector = FALSE)
  types <- dagml::dagml_procedure_results_content_types()
  kinds <- vapply(manifest$artifacts, function(a) a$kind, "")
  stopifnot(identical(kinds, c("result", rep("recipe", 4L), "dataset")),
            identical(vapply(manifest$artifacts[1:5], function(a) a$content_type$id, ""),
                      vapply(types, function(t) t$id, "", USE.NAMES = FALSE)),
            identical(vapply(manifest$links, function(l) l$relation, ""),
                      c(rep("recipe_of", 4L), "dataset_of")))
  # Core refuses an archive that is not the expected one.
  stopifnot(inherits(failure(nirs4all_procedure_results_read(archive, file.path(directory, "out2"),
                                                             expected_sha256 = strrep("0", 64L))), "nirs4all_n4a_refusal"))
  message("R_PROCEDURE_RESULTS_PASS")
})
unlink(directory, recursive = TRUE)
