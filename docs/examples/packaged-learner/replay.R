# Each invocation starts a new process. Only load trusted local RDS files.
mode <- match.arg(commandArgs(trailingOnly = TRUE), c("predict", "missing", "changed"))
challenge <- readRDS("challenge.rds")
X <- challenge$X[c(3L, 1L, 4L, 2L), ]
cat("Consumer", Sys.getpid(), mode, "\n")

# Trap both the host fit and the learner's numerical fit, including direct calls.
trap <- quote(stop("Unexpected fit during replay", call. = FALSE))
invisible(trace("nirs4all_fit", where = asNamespace("nirs4all"), tracer = trap, print = FALSE))
invisible(trace("lm.fit", where = asNamespace("stats"), tracer = trap, print = FALSE))
refusal <- function(expr, message) {
  error <- tryCatch({ force(expr); NULL }, error = identity)
  stopifnot(inherits(error, "error"), grepl(message, conditionMessage(error), fixed = TRUE))
  invisible(error)
}
refusal(stats::lm.fit(), "Unexpected fit during replay")
refusal(nirs4all::nirs4all_fit(), "Unexpected fit during replay")
declaration <- nirs4all::nirs4all_dag_inspect("winner.n4a")
stopifnot(identical(declaration$refit$provider, "bandcontrast"),
          identical(declaration$refit$runtime$packages$bandcontrast, "0.1.0"),
          !"bandcontrast" %in% loadedNamespaces())

restore <- function(approved) {
  nirs4all::nirs4all_dag_import("winner.n4a", approved, mode)
}
sha <- readLines("approved.sha256")
if (mode == "missing") {
  stopifnot(!requireNamespace("bandcontrast", quietly = TRUE))
  refusal(restore(sha), "R replay requires bandcontrast 0.1.0")
  stopifnot(!dir.exists(mode))
} else {
  outcome <- restore(sha)
  stopifnot(!"bandcontrast" %in% loadedNamespaces())
  predicted <- nirs4all::nirs4all_dag_predict(outcome, X)
  stopifnot(length(predicted) == nrow(X), !anyDuplicated(rownames(X)),
            setequal(rownames(X), names(challenge$expected)),
            max(abs(predicted - challenge$expected[rownames(X)])) < 1e-10)
  print(setNames(predicted, rownames(X)))
  if (mode == "predict") {
    refusal(nirs4all::nirs4all_dag_predict(outcome, X[, 2:1]), "feature names or order differ")
  } else {
    refit <- outcome$bundle$refit_artifacts[[1L]]$artifact$uri
    cat("changed", file = refit, append = TRUE)
    refusal(nirs4all::nirs4all_dag_predict(outcome, X), "DAG refit artifact identity or content mismatch")
  }
}
