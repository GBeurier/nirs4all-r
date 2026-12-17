# The creating R session supplies the trusted installation and library order.
# This launcher stays local to its work directory.
.nirs4all_write_adapter <- function(path, script, config = character()) {
  windows <- .Platform$OS.type == "windows"
  rscript <- file.path(R.home("bin"), if (windows) "Rscript.exe" else "Rscript")
  if (!file.exists(rscript)) stop("Rscript executable is unavailable", call. = FALSE)
  libs <- paste(.libPaths(), collapse = .Platform$path.sep)
  variables <- c(R_LIBS = libs, R_LIBS_SITE = "NULL", R_LIBS_USER = "NULL", config)
  if (windows) {
    # Percent signs are expanded even inside quoted batch arguments.
    escape <- function(x) gsub("%", "%%", x, fixed = TRUE)
    lines <- c("@echo off", "setlocal DisableDelayedExpansion",
      paste0('set "', names(variables), '=', escape(variables), '"'),
      paste(escape(shQuote(rscript, type = "cmd")), "--vanilla",
            escape(shQuote(script, type = "cmd")), "%*"))
  } else {
    lines <- c("#!/bin/sh", paste0("export ", names(variables), "=", shQuote(variables)),
      paste("exec", shQuote(rscript), "--vanilla", shQuote(script), '"$@"'))
  }
  writeLines(lines, path)
  if (!windows) Sys.chmod(path, "0755")
  invisible(path)
}
