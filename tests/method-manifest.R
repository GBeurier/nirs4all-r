# Local Methods declarations must work without the optional Core archive CLI.
library(nirs4all)
local({
  old <- Sys.getenv("NIRS4ALL_CORE_CLI", unset = NA_character_)
  on.exit(if (is.na(old)) Sys.unsetenv("NIRS4ALL_CORE_CLI") else Sys.setenv(NIRS4ALL_CORE_CLI = old))
  Sys.setenv(NIRS4ALL_CORE_CLI = tempfile("no-core-cli-"))
  owner <- jsonlite::fromJSON(n4m::n4m_manifest_json(), simplifyVector = FALSE)$methods
  lookup <- get(".nirs4all_method_manifest", asNamespace("nirs4all"))
  stopifnot(length(owner) > 0L)
  for (method in owner) stopifnot(identical(lookup(method$method_id), method))
  missing <- tryCatch(lookup("unknown.method"), error = conditionMessage)
  stopifnot(identical(missing, "Expected an exact Methods catalog ID"))
})
