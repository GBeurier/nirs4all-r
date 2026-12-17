# The parent selects a library order. Later environment changes must not
# affect adapter startup, even when the working directory contains profiles.
library(nirs4all)
local({
  root <- tempfile("R adapter ")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  worker <- file.path(root, "origin.R")
  result <- file.path(root, "origin.rds")
  profile <- file.path(root, ".Rprofile")
  environ <- file.path(root, ".Renviron")
  launcher <- file.path(root, if (.Platform$OS.type == "windows") "run.cmd" else "run")
  writeLines("options(n4a_test_startup = TRUE)", profile)
  writeLines("N4A_TEST_ENVIRON=unexpected", environ)
  writeLines(c(
    'stopifnot(is.null(getOption("n4a_test_startup")), !nzchar(Sys.getenv("N4A_TEST_ENVIRON")))',
    'suppressPackageStartupMessages(library(nirs4all))',
    'saveRDS(list(.libPaths(), find.package(c("nirs4all", "n4m"))), commandArgs(TRUE)[[1L]])'
  ), worker)
  expected <- list(.libPaths(), find.package(c("nirs4all", "n4m")))
  writer <- get(".nirs4all_write_adapter", envir = asNamespace("nirs4all"))
  writer(launcher, worker)
  overrides <- list(R_PROFILE_USER = profile, R_PROFILE = profile,
    R_ENVIRON_USER = environ, R_ENVIRON = environ, R_LIBS = root,
    R_LIBS_USER = root, R_LIBS_SITE = root, N4A_TEST_ENVIRON = "")
  previous <- Sys.getenv(names(overrides), unset = NA_character_)
  on.exit({
    Sys.unsetenv(names(previous)[is.na(previous)])
    do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
  }, add = TRUE)
  do.call(Sys.setenv, overrides)
  status <- system2(launcher, shQuote(result))
  stopifnot(status == 0L, identical(readRDS(result), expected))
})
