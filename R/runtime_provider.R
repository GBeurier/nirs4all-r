#' Resolve an offline Python wheel lock for review
#' @export
nirs4all_resolve_python_runtime <- function(requirements, python, uv, wheelhouse,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-resolve-python",
    list(python = python, uv = uv, wheelhouse = wheelhouse),
    .nirs4all_pipeline_record(.nirs4all_json(requirements)), cli)
}

#' Resolve an approved local R distribution to an exact lock for review
#' @export
nirs4all_resolve_r_runtime <- function(requirements, bundle,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-resolve-r", list(bundle = bundle),
    .nirs4all_pipeline_record(.nirs4all_json(requirements)), cli)
}

#' Prepare a trusted Python runtime from local wheels
#' @export
nirs4all_prepare_python_runtime <- function(lock, destination, python, uv, wheelhouse,
    restore_inventory_sha256 = NULL,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-prepare-python",
    list(destination = destination, python = python, uv = uv, wheelhouse = wheelhouse,
         restore_inventory_sha256 = restore_inventory_sha256),
    .nirs4all_pipeline_record(.nirs4all_json(lock)), cli)
}

#' Prepare a trusted R runtime from a private Linux distribution
#' @export
nirs4all_prepare_r_runtime <- function(lock, destination, bundle,
    restore_inventory_sha256 = NULL,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-prepare-r",
    list(destination = destination, bundle = bundle,
         restore_inventory_sha256 = restore_inventory_sha256),
    .nirs4all_pipeline_record(.nirs4all_json(lock)), cli)
}

#' Explicitly restore approved installations for one retained training run
#' @export
nirs4all_restore_runtimes <- function(workspace, request, destination,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-restore",
    list(workspace = workspace, destination = destination),
    .nirs4all_pipeline_record(.nirs4all_json(request)), cli)
}

#' Verify installations before starting a DAG training run
#' @export
nirs4all_bind_training_runtimes <- function(training_request, request,
    cli = Sys.getenv("NIRS4ALL_CORE_CLI", "nirs4all-core-archive")) {
  .nirs4all_workflow_native_call("runtime-bind-training",
    list(training_request = training_request),
    .nirs4all_pipeline_record(.nirs4all_json(request)), cli)
}
