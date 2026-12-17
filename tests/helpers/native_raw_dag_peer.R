args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("expected outcome, spectra and result paths")
suppressPackageStartupMessages(library(nirs4all))
outcome <- readRDS(args[[1L]])
X <- readRDS(args[[2L]])
trace("nirs4all_fit", tracer = quote(stop("R refit during cold prediction")),
      where = asNamespace("nirs4all"), print = FALSE)
trace("n4m_fit", tracer = quote(stop("Methods refit during cold prediction")),
      where = asNamespace("n4m"), print = FALSE)
predictions <- nirs4all_dag_predict(outcome, X)
writeLines(as.character(jsonlite::toJSON(predictions, auto_unbox = FALSE,
                                          digits = NA)), args[[3L]])
