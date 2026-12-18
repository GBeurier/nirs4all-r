# The full installed producer/consumer journey lives in Core tests/parity/workflows.
library(nirs4all)

check_capabilities <- function(report) {
  stopifnot(identical(report$schema, "nirs4all.native-workspace-capabilities.v1"),
            identical(report$request_schema, "nirs4all.native-workspace.v1"),
            identical(report$operations$verify_sdk_v5$read_only, TRUE),
            identical(report$operations$create$read_only, FALSE),
            identical(jsonlite::fromJSON(attr(report, "native_json"), simplifyVector = FALSE,
                                         bigint_as_char = TRUE), structure(report, native_json = NULL)))
}

if (.Platform$OS.type == "unix") local({
  cli <- tempfile("workspace capabilities ")
  on.exit(unlink(cli))
  writeLines(c("#!/bin/sh", "set -eu",
               '[ "$#" -eq 3 ] && [ "$1" = workspace-capabilities ] && [ "$2" = --output ] || exit 1',
               'cat > "$3" <<\'JSON\'',
               '{"schema":"nirs4all.native-workspace-capabilities.v1",',
               ' "request_schema":"nirs4all.native-workspace.v1",',
               ' "operations":{"verify_sdk_v5":{"read_only":true},"create":{"read_only":false}}}',
               "JSON"), cli)
  Sys.chmod(cli, "0755")
  check_capabilities(nirs4all_native_workspace_capabilities(cli))
})

if (identical(Sys.getenv("NIRS4ALL_TEST_NATIVE_WORKSPACE"), "1")) {
  local({
    check_capabilities(nirs4all_native_workspace_capabilities())
    root <- tempfile("project with spaces ")
    on.exit(unlink(root, recursive = TRUE))
    created <- nirs4all_native_workspace(root, "create", list(project_id = "fruit"))
    requirement <- list(node = "learner", runtime = "r", lock_sha256 = strrep("a", 64))
    fields <- list(artifact_id = "example", controller = "lab.regressor",
                   requirements = list(requirement))
    fields$expected_revision <- created$revision
    saved <- nirs4all_native_workspace(root, "register", fields)
    stale <- try(nirs4all_native_workspace(root, "register", fields), silent = TRUE)
    stopifnot(inherits(stale, "try-error"), grepl("revision_conflict", stale))
    view <- nirs4all_native_workspace(root, "list", list(expected_revision = saved$revision),
                                     read_only = TRUE)
    stopifnot(identical(created$workspace_id, view$workspace_id),
              identical(saved$revision, 1L), identical(view$revision, 1L),
              identical(view$result$unavailable[[1L]]$missing, list(requirement)),
              nzchar(attr(view, "native_json")),
              inherits(try(nirs4all_native_workspace(root, "register", fields,
                read_only = TRUE), silent = TRUE), "try-error"))
    message("PASS native workspace single requirement and read-only access")
  })
}
