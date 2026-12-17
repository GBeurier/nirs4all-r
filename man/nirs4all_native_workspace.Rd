\name{nirs4all_native_workspace}
\alias{nirs4all_native_workspace}
\title{Access an append-only Core project without Python}
\usage{
nirs4all_native_workspace(path, operation, fields = list(), read_only = FALSE,
  methods_library = NULL,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))
}
\arguments{
  \item{path}{Local project directory. Creation requires a new path.}
  \item{operation}{One of \code{create}, \code{save_recipe}, \code{register},
    \code{append}, \code{list}, \code{query} or \code{predict}.}
  \item{fields}{Named list of operation fields. For append supply
    \code{run_id}, \code{recipe_id} and \code{artifact}, the path to a
    \code{nirs4all_native_multimodal_export} file.}
  \item{read_only}{Refuse changes to the catalog.}
  \item{methods_library}{Local Methods library for explicit prediction.}
  \item{cli}{Core executable providing the native workspace v1 command.}
}
\description{Read or update a native project. This command is separate from
the SDK workspace snapshot reader. Use lists for JSON arrays, including
singleton arrays. Inspection does not execute controllers.}
\value{A list with workspace and project identifiers, revision and result.
The \code{native_json} attribute preserves the original response.}
\examples{
\dontrun{
path <- tempfile()
nirs4all_native_workspace(path, "create", list(project_id = "fruit"))
nirs4all_native_workspace(path, "list", read_only = TRUE)
}
}
