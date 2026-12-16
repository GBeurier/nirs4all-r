# Role fitting and selector execution use Core. Local replay can use n4m alone.
core_available <- nzchar(Sys.getenv("NIRS4ALL_CORE_CLI")) ||
  nzchar(Sys.which("nirs4all-core-archive"))
if (!core_available) {
  if (identical(Sys.getenv("NIRS4ALL_REQUIRE_R_ROLE_ADAPTER"), "1") ||
      identical(Sys.getenv("NIRS4ALL_REQUIRE_CORE_PORTABLE"), "1"))
    stop("Mandatory role and selector checks require nirs4all-core-archive")
  message("SKIP Core role and selector execution (nirs4all-core-archive unavailable)")
}
