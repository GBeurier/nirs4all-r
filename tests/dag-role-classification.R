# A declared classification through the native Methods DAG role controller: Methods class ids on
# `oof`, one Methods column per class id on each auxiliary port, the ordered vocabulary bound in
# the RAW wrapper and refused in another order at hydrate. Full DAG pipelines (FIT_CV, REFIT,
# cold PREDICT) against the C++ references are qualified in DAG-ML's evidence lanes.
library(nirs4all)
source(if (file.exists("helpers/core_roles.R"))
  "helpers/core_roles.R" else "tests/helpers/core_roles.R", local = TRUE)
required <- identical(Sys.getenv("NIRS4ALL_REQUIRE_R_ROLE_ADAPTER"), "1")
if (.Platform$OS.type == "windows" ||
    !all(c("n4m_role_pipeline", "n4m_role_pipeline_import", "n4m_classes") %in% getNamespaceExports("n4m"))) {
  if (required) stop("The mandatory R role adapter gate requires POSIX and the native Methods role binding")
} else if (core_available) {
  role <- function(name) get(name, envir = asNamespace("nirs4all"))
  decode <- function(value) jsonlite::fromJSON(value, simplifyVector = FALSE)
  encode <- function(value) as.character(jsonlite::toJSON(value, auto_unbox = TRUE,
    null = "null", digits = I(17L)))
  wire <- function(value) decode(encode(value))
  object <- function() structure(list(), names = character())
  refused <- function(expr, text) {
    error <- tryCatch({ force(expr); NULL }, error = identity)
    stopifnot(inherits(error, "error"), grepl(text, conditionMessage(error), fixed = TRUE))
  }
  manifest <- list(controller_id = "controller:methods.r.regression", controller_version = "1.0.0",
    operator_kind = "model", capabilities = list("consumes_oof_predictions"))
  labels <- c("cedar", "fir", "spruce")
  ids <- sprintf("sample:%02d", seq_len(36L))
  class_ids <- (seq_along(ids) - 1L) %% 3L
  X <- outer(seq_along(ids), seq_len(6L), function(i, j) sin(i * j / 7) + cos(i + j) / 3)
  X[, 1L] <- X[, 1L] + 2 * class_ids
  X[, 4L] <- X[, 4L] - 1.5 * class_ids
  # Physical source order differs from the target order: the controller joins by identity.
  order <- rev(seq_along(ids))
  sources <- list(nir = list(X = X[order, , drop = FALSE], sample_ids = ids[order]))
  lda <- list(method_id = "models.classification.pls_lda", params = list(n_components = 2L))
  operators <- list("model:nir" = list(type = "N4mRolePipeline", steps = list(
    list(methodId = lda$method_id, params = lda$params))))
  declared <- function(order = labels) list(class_labels = order, prediction_ports = list("decision_scores"))
  prepare <- function(fit = TRUE, classification = declared(), current_operators = operators) {
    prepared <- nirs4all_dag_role_adapter(sources, current_operators, manifest, manifest,
      targets = if (fit) list(values = as.double(class_ids), sample_ids = ids) else NULL,
      target_names = "class", allow_fit = fit, classification = classification)
    list(prepared = prepared, controller = role(".nirs4all_role_controller")(
      readRDS(file.path(prepared$workdir, "config.rds"))))
  }
  train_ids <- ids[1:27]
  heldout_ids <- ids[28:36]
  task <- function(phase, selected) wire(list(run_id = "run:r-classification", phase = phase,
    variant_id = NULL, fold_id = NULL, seed = 7L, branch_path = list(),
    node_plan = list(node_id = "model:nir", kind = "model", controller_id = manifest$controller_id,
      controller_version = manifest$controller_version, params = object(),
      params_fingerprint = strrep("a", 64L)),
    input_handles = object(), prediction_inputs = object(), artifact_inputs = object(),
    data_views = list(x = list(partition = if (phase == "PREDICT") "predict" else "full_train",
      sample_ids = if (is.null(selected)) NULL else as.list(selected), source_ids = list("nir"),
      include_augmented = FALSE, include_excluded = phase == "PREDICT"))))
  rows <- function(values) do.call(rbind, lapply(values, function(row) as.double(unlist(row))))

  fitting <- prepare()
  refit <- fitting$controller$invoke(task("REFIT", train_ids))
  stopifnot(length(refit$predictions) == 2L)
  oof <- refit$predictions[[1L]]
  scores <- refit$predictions[[2L]]
  stopifnot(identical(oof$producer_port, "oof"), identical(unlist(oof$target_names), "class"),
    identical(scores$producer_port, "decision_scores"),
    identical(unlist(scores$target_names), paste0("class:", labels)),
    identical(unlist(oof$sample_ids), train_ids), identical(unlist(scores$sample_ids), train_ids))
  # The same Methods fit called directly gives the identical class ids and decision scores.
  native <- n4m::n4m_estimator_fit(n4m::n4m_role_pipeline(list(lda)), {
    train_X <- X[1:27, , drop = FALSE]; colnames(train_X) <- paste0("x/", 0:5); train_X
  }, as.double(class_ids[1:27]))
  stopifnot(identical(as.double(n4m::n4m_classes(native)), c(0, 1, 2)))
  test_X <- X[1:27, , drop = FALSE]
  colnames(test_X) <- paste0("x/", 0:5)
  stopifnot(identical(as.double(rows(oof$values)), as.double(predict(native, test_X, type = "class"))),
    identical(unname(rows(scores$values)), unname(predict(native, test_X, type = "decision"))))
  role(".nirs4all_role_dispose")(native)
  fit_event <- Filter(function(event) identical(event$operation, "fit"),
    lapply(readLines(fitting$prepared$audit_path), decode))[[1L]]
  stopifnot(identical(as.double(unlist(fit_event$class_ids)), c(0, 1, 2)))
  ref <- refit$artifacts[[1L]]
  payload <- fitting$controller$invoke(wire(list(operation = "export_artifact_payload",
    schema_version = 1L, artifact_id = ref$id)))$payload
  saved <- decode(rawToChar(as.raw(unlist(payload))))
  stopifnot(identical(saved$schema, "dagml.methods.classification.v1"),
    identical(unlist(saved$class_labels), labels), identical(ref$plugin, "dagml.methods.r.regression"))
  fitting$controller$close()

  hydrate <- function(controller) controller$invoke(wire(list(operation = "hydrate_artifact_payload",
    schema_version = 1L, request = list(controller_id = manifest$controller_id, node_id = "model:nir",
      params_fingerprint = strrep("a", 64L), artifact = ref), payload = payload)))$handle
  replay <- prepare(FALSE)
  handle <- hydrate(replay$controller)
  predict_task <- function(selected) {
    out <- task("PREDICT", selected)
    out$input_handles[["artifact:nir"]] <- handle
    out$artifact_inputs[["artifact:nir"]] <- list(node_id = "model:nir",
      controller_id = manifest$controller_id, artifact = ref, params_fingerprint = strrep("a", 64L))
    wire(out)
  }
  heldout <- replay$controller$invoke(predict_task(heldout_ids))$predictions
  # A PREDICT view without listed rows (dag-ml-cli session replay) selects every source row.
  every <- replay$controller$invoke(predict_task(NULL))$predictions
  stopifnot(identical(unlist(every[[1L]]$sample_ids), sources$nir$sample_ids))
  position <- match(heldout_ids, sources$nir$sample_ids)
  stopifnot(identical(rows(every[[1L]]$values)[position, , drop = FALSE], rows(heldout[[1L]]$values)),
    identical(rows(every[[2L]]$values)[position, , drop = FALSE], rows(heldout[[2L]]$values)))
  replay$controller$close()
  events <- vapply(lapply(readLines(replay$prepared$audit_path), decode), `[[`, "", "operation")
  stopifnot(!any(events == "fit"), sum(events == "PREDICT") == 2L)

  # The vocabulary order is bound: another declared order is refused at hydrate.
  reordered <- prepare(FALSE, declared(rev(labels)))
  refused(hydrate(reordered$controller), "Saved class vocabulary or order mismatch")
  reordered$controller$close()
  # Targets outside the declared vocabulary and undeclared ports are refused before any fit.
  refused(nirs4all_dag_role_adapter(sources, operators, manifest, manifest,
    targets = list(values = as.double(class_ids + 1L), sample_ids = ids), target_names = "class",
    allow_fit = TRUE, classification = declared()), "class ids of the declared vocabulary")
  refused(nirs4all_dag_role_adapter(sources, operators, manifest, manifest, target_names = "class",
    classification = list(class_labels = labels, prediction_ports = list("oof"))),
    "probabilities and decision_scores")
  # The declared task must match the terminal Methods role in both directions. Undeclared, the
  # targets stay a regression matrix, which the n4m classifier binding refuses itself.
  regressor <- list("model:nir" = list(type = "N4mRolePipeline", steps = list(
    list(methodId = "models.pls.pls_regression", params = list(n_components = 2L)))))
  wrong <- prepare(TRUE, declared(), regressor)
  refused(wrong$controller$invoke(task("REFIT", train_ids)), "not used by any step of the pipeline 'labels'")
  wrong$controller$close()
  undeclared <- prepare(TRUE, NULL)
  refused(undeclared$controller$invoke(task("REFIT", train_ids)), "not used by any step of the pipeline 'y'")
  undeclared$controller$close()
}
