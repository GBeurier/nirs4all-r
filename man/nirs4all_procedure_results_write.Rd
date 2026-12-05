\name{nirs4all_procedure_results_write}
\alias{nirs4all_procedure_results_write}
\alias{nirs4all_procedure_results_read}
\title{Results-only archives of DAG-ML chart procedure records}
\usage{
nirs4all_procedure_results_write(record, dsl, controller_manifests,
  training_envelope, training_sample_ids, inputs, destination, container_id = NULL,
  core_cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"),
  memory_budget_bytes = NULL)

nirs4all_procedure_results_read(path, directory, expected_sha256 = NULL,
  core_cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"),
  memory_budget_bytes = NULL)
}
\arguments{
\item{record, dsl, controller_manifests, training_envelope, training_sample_ids}{Paths of
  the exact member files (the record is the exact \code{procedure_record_json} text).
  In-memory values are refused because re-encoding would change the bytes.}
\item{inputs}{Nonempty list of \code{list(id, identity)}: the raw inputs, each with a
  \code{sha256.raw.v1} owner identity (\code{owner, schema, schema_version,
  fingerprint_profile, fingerprint}).}
\item{destination}{New archive path.}
\item{container_id}{Container ID; by default \code{container:<package_id>.procedure-results}.}
\item{path}{Archive path.}
\item{directory}{New directory for the members.}
\item{expected_sha256}{Optional expected archive SHA-256.}
\item{core_cli, memory_budget_bytes}{As in \code{\link{nirs4all_n4a_write}}.}
}
\value{
\code{write}: a \code{nirs4all_n4a_exchange}. \code{read}: a list with the member file
paths by member name (\code{record}, \code{dsl}, \code{controller_manifests},
\code{training_envelope}, \code{training_sample_ids}), \code{inputs},
\code{archive_sha256} and the Core \code{exchange}.
}
\description{
\code{nirs4all_procedure_results_write()} writes a results-only \code{.n4a} through the
Core \code{n4a-write} command: the exact DAG-ML procedure record (a \code{result}), the
four exact recipe texts that reproduce it (DSL, controller manifests, REFIT training
envelope, training sample IDs; \code{recipe} facets linked \code{recipe_of} the record)
and one \code{dataset} reference per raw input, by its exact owner identity, linked
\code{dataset_of} the record. Role inputs of a chart (targets, row-paired labels and
groups) are referenced by the identity of their raw source; no role value, package,
fitted state or artifact is stored. \code{nirs4all_procedure_results_read()} reads it
back through Core \code{n4a-read}, finds each member by its DAG-ML content type and
checks its kind, owner, identity and bytes.

The content types come from \code{dagml::dagml_procedure_results_content_types()}; without
that dagml export both functions refuse. Readable is not executable: DAG-ML validates the
record, and only a cold re-fit of the recipe on the referenced inputs, validated by DAG-ML
as a reproduction, establishes it. Chart role inputs are REFIT-only, so such an archive
is re-fit-only.
}
