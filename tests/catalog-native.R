# Public catalog requests as R objects. The qualification runner also uses exact JSON.
if (nzchar(Sys.getenv("NIRS4ALL_CORE_CLI")) && nzchar(Sys.getenv("NIRS4ALL_WORKFLOW_DATASET"))) {
  library(nirs4all)
  input <- readLines(Sys.getenv("NIRS4ALL_WORKFLOW_DATASET"), warn = FALSE)
  data <- jsonlite::fromJSON(input)$dataset
  ids <- data$sample_ids
  X <- data$sources$array$values[[1]]
  step <- list(role = "regressor", method_id = "models.regularized.weighted_pls",
    params = list(n_components = 2L), fit_inputs = list(sample_weight = list(metadata = "weight")))
  recipe <- list(steps = list(step), candidates = list(list()))
  operands <- list(metadata = list(weight = rev(setNames(as.list(seq_along(ids)), ids))))
  model <- nirs4all_run_pipeline(input, recipe, operands = operands)
  cold <- nirs4all_pipeline_predict(model, X[1, , drop = FALSE], ids[1])
  fresh <- nirs4all_pipeline_retrain(model, input, operands = operands)
  stopifnot(identical(cold$outputs[[1]]$predictions,
    nirs4all_pipeline_predict(fresh, X[1, , drop = FALSE], ids[1])$outputs[[1]]$predictions))
  stopifnot(identical(cold$outputs[[1]]$predictions[[1]]$sample_ids, as.list(ids[1])))
  operands$metadata$weight[[ids[1]]] <- NULL
  refusal <- function(expr) tryCatch({ force(expr); "" }, error = conditionMessage)
  stopifnot(grepl("missing requested operand", refusal(nirs4all_run_pipeline(input, recipe, operands = operands))))

  params <- list(n_permutations = 2L)
  operation <- list(method_id = "diagnostics.permdisp", params = params,
    groups = list(sample_ids = rev(ids), values = rev(seq_along(ids) %% 2L)),
    draws = list(node_id = "chart:procedure", phase = "REFIT", sample_ids = ids,
      candidate = params, records = rbind(0:11, 11:0)))
  chart <- nirs4all_run_procedure_charts(X, ids, operation)
  stopifnot(length(jsonlite::fromJSON(chart$record_json, simplifyVector = FALSE)$procedure_results[[1]]$outputs) > 0)
  operation$draws$sample_ids <- rev(ids)
  stopifnot(grepl("recorded draws", refusal(nirs4all_run_procedure_charts(X, ids, operation))))

  # Prim edge order is a recorded draw scoped to the current population.
  cluster <- function(order) {
    params <- list(preset = "hdbscan_generic", allow_single_cluster = FALSE)
    chart <- nirs4all_run_procedure_charts(X, ids,
      list(method_id = "diagnostics.hdbscan", params = params,
        draws = list(node_id = "chart:procedure", phase = "REFIT", sample_ids = ids,
          candidate = params, records = matrix(order, nrow = 1L))))
    jsonlite::fromJSON(chart$record_json, simplifyVector = FALSE)$procedure_results[[1]]$outputs
  }
  order <- rev(seq_len(length(ids) - 1L) - 1L)
  stopifnot(length(cluster(order)) > 0L,
    grepl("Prim edge order", refusal(cluster(order[-1L]))))
}
