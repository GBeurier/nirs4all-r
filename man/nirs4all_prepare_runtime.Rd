\name{nirs4all_prepare_runtime}
\alias{nirs4all_resolve_python_runtime}
\alias{nirs4all_resolve_r_runtime}
\alias{nirs4all_prepare_python_runtime}
\alias{nirs4all_prepare_r_runtime}
\title{Resolve or prepare a trusted local Python or R runtime with Core}
\description{
Resolve local Python wheels offline on POSIX without importing them.
On Linux, Core checks the R distribution against its preapproved inventory
before running the bundled \code{Rscript --vanilla} to check version bounds.
Resolution downloads and installs nothing. Review the resulting lock before
using it for preparation.
Explicitly prepare or reuse a Python environment on POSIX or an R
distribution on Linux. Only supply trusted inputs. Preparation runs local
tools and can import Python modules or load R namespaces.
}
\usage{
nirs4all_resolve_python_runtime(requirements, python, uv, wheelhouse,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))

nirs4all_resolve_r_runtime(requirements, bundle,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))

nirs4all_prepare_python_runtime(lock, destination, python, uv, wheelhouse,
  restore_inventory_sha256 = NULL,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))

nirs4all_prepare_r_runtime(lock, destination, bundle,
  restore_inventory_sha256 = NULL,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))
}
\arguments{
  \item{requirements}{JSON text or a named list. For
    \code{nirs4all.r-requirements.v1}, supply the approved
    \code{inventory_sha256}, a \code{version} range for R and a
    \code{packages} mapping of package names to version ranges.
    R compares each range using inclusive \code{min} and exclusive
    \code{before} version strings.
    For \code{nirs4all.python-requirements.v1}, supply
    \code{python_sha256}, \code{uv_sha256},
    \code{packages} mapping normalized distribution names to version
    constraints, and \code{imports} as a list of module names.}
  \item{lock}{A \code{nirs4all.python-wheels.v2}, original v1 or
    \code{nirs4all.r-library.v1} lock as JSON text or a named list.
    Preserve exact package names and use lists for singleton JSON arrays.}
  \item{destination}{Existing private directory for Core's runtime cache.}
  \item{python, uv}{Paths to the approved Python and uv executables.}
  \item{wheelhouse}{Directory containing approved local wheels for offline use.}
  \item{bundle}{Private R distribution directory with \code{R/bin/Rscript},
    \code{packages} and \code{lib}. Core verifies its copied inventory before
    starting R.}
  \item{restore_inventory_sha256}{Optional \code{inventory$lock_sha256}
    from a trusted earlier receipt. Use it to recover the same inventory
    in a fresh cache or to repair a damaged installation.}
  \item{cli}{Path to a Core executable with the requested provider.}
}
\value{
Resolution returns a \code{nirs4all.python-wheels.v2} or
\code{nirs4all.r-library.v1} lock as a named list. The R lock records
the exact R version and all package versions in the approved bundle.
Preparation returns a list with \code{resolution_sha256}, \code{installation},
\code{inventory} and \code{reused}. The \code{native_json} attribute
preserves the original JSON. The installation includes local paths.
}
\seealso{\code{\link{nirs4all_bind_training_runtimes}},
\code{\link{nirs4all_prepare_mixed_role}},
\code{\link{nirs4all_restore_runtimes}}}
\examples{
\dontrun{
requirements <- list(
  schema = "nirs4all.r-requirements.v1",
  inventory_sha256 = readLines("approved-inventory.sha256", n = 1L),
  version = list(min = "4.3.0", before = "4.5.0"),
  packages = list(jsonlite = list(min = "1.0", before = "3.0")))
candidate <- nirs4all_resolve_r_runtime(requirements, "r-distribution")
candidate$packages

# After reviewing and approving the lock
lock <- paste(readLines("trusted-r-lock.json", warn = FALSE), collapse = "\n")
cache <- tempfile("private-cache-")
stopifnot(dir.create(cache, mode = "0700"))
receipt <- nirs4all_prepare_r_runtime(lock, cache, "r-distribution")
receipt$inventory$lock_sha256
}
}
