\name{nirs4all_bind_training_runtimes}
\alias{nirs4all_bind_training_runtimes}
\title{Verify runtime installations before DAG training}
\description{
Core matches the full DAG training plan against host-approved local
installations. This reads the selected files without launching workers.
}
\usage{
nirs4all_bind_training_runtimes(training_request, request,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))
}
\arguments{
  \item{training_request}{Path to the original signed DAG training request.}
  \item{request}{A trusted \code{nirs4all.runtime-bind-training.v1} JSON
    string or named list with \code{schema}, \code{requirements} and
    \code{installations}. Supply one node, runtime and inventory digest
    per node and one local installation per distinct inventory.}
  \item{cli}{Path to the installed Core executable.}
}
\value{
A list with the training request fingerprint, controller identities,
requirements, predictor node IDs and zero-based \code{installation_indices}.
Add one before indexing an R list. The original Core response is available
as the \code{native_json} attribute.
}
\seealso{\code{\link{nirs4all_prepare_python_runtime}}, \code{\link{nirs4all_native_workspace}}}
