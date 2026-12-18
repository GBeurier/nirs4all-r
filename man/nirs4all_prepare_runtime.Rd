\name{nirs4all_prepare_runtime}
\alias{nirs4all_resolve_python_runtime}
\alias{nirs4all_prepare_python_runtime}
\alias{nirs4all_prepare_r_runtime}
\title{Resolve Python wheels or prepare a trusted local runtime with Core}
\description{
Resolve local wheels offline on POSIX without importing them. Review the
resulting Python lock before using it for preparation.
Explicitly prepare or reuse a Python environment on POSIX or an R
distribution on Linux. Only supply trusted inputs. Preparation runs local
tools and can import Python modules or load R namespaces.
}
\usage{
nirs4all_resolve_python_runtime(requirements, python, uv, wheelhouse,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))

nirs4all_prepare_python_runtime(lock, destination, python, uv, wheelhouse,
  restore_inventory_sha256 = NULL,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))

nirs4all_prepare_r_runtime(lock, destination, bundle,
  restore_inventory_sha256 = NULL,
  cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive"))
}
\arguments{
  \item{requirements}{A \code{nirs4all.python-requirements.v1} request as
    JSON text or a named list. Supply \code{python_sha256}, \code{uv_sha256},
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
Resolution returns a \code{nirs4all.python-wheels.v2} lock as a named list.
Preparation returns a list with \code{resolution_sha256}, \code{installation},
\code{inventory} and \code{reused}. The \code{native_json} attribute
preserves the original JSON. The installation includes local paths.
}
\examples{
\dontrun{
lock <- paste(readLines("trusted-r-lock.json"), collapse = "\n")
receipt <- nirs4all_prepare_r_runtime(lock, "private-cache", "r-distribution")
receipt$inventory$lock_sha256
}
}
