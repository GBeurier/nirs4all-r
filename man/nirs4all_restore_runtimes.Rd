\name{nirs4all_restore_runtimes}
\alias{nirs4all_restore_runtimes}
\title{Restore approved installations for a retained training run}
\description{
Use \code{plan_installations} in \code{nirs4all_native_workspace} to
inspect a run. Verify its digests against trusted records before supplying
local tools and archives. Restoration can run local Python and R code.
}
\usage{
nirs4all_restore_runtimes(workspace, request, destination,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))
}
\arguments{
  \item{workspace}{Path to a local Core workspace.}
  \item{request}{A host-approved \code{nirs4all.runtime-restore.v1} JSON
    string or named list with \code{schema}, \code{workspace_id},
    \code{run_id}, \code{expected_revision} and \code{approvals}.
    Each approval requires \code{lock_sha256}, \code{resolution_sha256}
    and a local \code{source}. Supply \code{runtime = "python"} with
    \code{python}, \code{uv} and \code{wheelhouse} on POSIX, or
    \code{runtime = "r"} with \code{bundle} on Linux.}
  \item{destination}{Existing private cache directory outside the workspace.}
  \item{cli}{Path to the installed Core executable.}
}
\value{
A list with the workspace identity, revision, run ID and \code{prepared}
provider responses. Pass their installations to \code{verify_installations}
before dispatch. No workspace data are modified. A failure can leave
individually verified installations in the cache.
}
\seealso{\code{\link{nirs4all_native_workspace}}, \code{\link{nirs4all_prepare_python_runtime}}}
