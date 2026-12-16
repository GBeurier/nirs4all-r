library(nirs4all)
source(if (file.exists("helpers/core_roles.R"))
  "helpers/core_roles.R" else "tests/helpers/core_roles.R", local = TRUE)

X <- outer(seq_len(37L), seq_len(12L), function(i, j)
  sin(i * j / 11) + cos(i / 3 + j / 7) + i * j / 170)
y <- 0.9 + 0.6 * X[, 3L] - 0.4 * X[, 9L]
train <- seq_len(28L)
validation <- 29:37
source(if (file.exists("helpers/n4m_selector_cases.R"))
  "helpers/n4m_selector_cases.R" else "tests/helpers/n4m_selector_cases.R")
cases <- n4m_selector_cases()

if (core_available) {
  for (method in names(cases)) {
    step <- nirs4all_n4m_selector(method, params = cases[[method]])
    pipeline <- nirs4all_pipeline(list(step), nirs4all_pls(1L))
    fit <- nirs4all_fit(pipeline, X[train, , drop = FALSE], y[train])
    native <- n4m::n4m_estimator_fit(do.call(n4m::n4m_constructor(method), step$params),
      X[train, , drop = FALSE], y[train])
    selected <- fit$step_states[[1L]]
    stopifnot(identical(selected, as.integer(n4m::n4m_selected_indices(native))),
              length(selected) > 0L, !anyDuplicated(selected),
              identical(unname(nirs4all:::nirs4all_transform(
                X[validation, , drop = FALSE], fit$steps, fit$step_states)),
                unname(X[validation, sort(selected), drop = FALSE])))
    path <- tempfile(fileext = ".rds")
    nirs4all_save(fit, path)
    restored <- nirs4all_load(path)
    stopifnot(identical(restored$step_states, fit$step_states),
              max(abs(predict(restored, X[validation, , drop = FALSE]) -
                      predict(fit, X[validation, , drop = FALSE]))) < 1e-12)
    unlink(path)
  }

  # IRIV documents an owner refusal for this fixture's small retained pool.
  iriv <- nirs4all_n4m_selector("selection.iriv", 2L, list(n_folds = 3L, seed = 7L))
  refused <- tryCatch(nirs4all_fit(nirs4all_pipeline(list(iriv), nirs4all_pls(1L)),
    X[train, , drop = FALSE], y[train]), error = conditionMessage)
  stopifnot(is.character(refused), grepl("IRIV round", refused, fixed = TRUE))
}

# Test target leakage and branch isolation with a stochastic native selector.
step <- nirs4all_n4m_selector("selection.random_frog",
  params = cases$selection.random_frog)
pipeline <- nirs4all_pipeline(list(nirs4all_concat(list(
  selected = list(step), original = list(nirs4all_snv())))), nirs4all_pls(1L))
if (core_available) {
  fit <- nirs4all_fit(pipeline, X[train, , drop = FALSE], y[train])
  changed_y <- y
  changed_y[validation] <- changed_y[validation] + 1e6
  again <- nirs4all_fit(pipeline, X[train, , drop = FALSE], changed_y[train])
  stopifnot(identical(fit$step_states, again$step_states),
            identical(fit$step_states[[1L]]$selected[[1L]],
                      as.integer(n4m::n4m_selected_indices(n4m::n4m_estimator_fit(
                        do.call(n4m::n4m_constructor(step$method), step$params),
                        X[train, , drop = FALSE], y[train])))))
}

bad <- list(
  function() nirs4all_n4m_selector("ridge"),
  function() nirs4all_n4m_selector("selection.wvc", params = list(unknown = 1)),
  function() nirs4all_n4m_selector("selection.ga", params = list(seed = -1)),
  function() nirs4all_n4m_selector("selection.wvc", params = list(top_k = 1.5)),
  function() nirs4all_fit(nirs4all_pipeline(list(
    nirs4all_n4m_selector("selection.spa", params = list(top_k = 13L)))),
    X[train, , drop = FALSE], y[train]),
  function() nirs4all:::nirs4all_transform(X[validation, , drop = FALSE],
    list(step)))
stopifnot(all(vapply(bad, function(f)
  inherits(try(f(), silent = TRUE), "try-error"), logical(1))))

cli <- Sys.getenv("NIRS4ALL_DAGML_CLI")
if (core_available && nzchar(cli) && file.exists(cli) &&
    requireNamespace("dagml", quietly = TRUE)) {
  pipeline <- nirs4all_pipeline(list(
    nirs4all_n4m_selector("selection.wvc", 2L,
                          list(top_k = 5L, normalize = FALSE))),
    nirs4all_pls(1L))
  for (split_steps in c(FALSE, TRUE)) {
    outcome <- nirs4all_dag_cv_refit_predict(pipeline, X, y, folds = 3L,
      cli = cli, split_steps = split_steps)
    expected <- predict(nirs4all_fit(pipeline, X, y),
                        X[validation, , drop = FALSE])
    stopifnot(max(abs(nirs4all_dag_predict(outcome,
      X[validation, , drop = FALSE]) - expected)) < 1e-10)
    expected_oof <- numeric(nrow(X))
    for (fold in 0:2) {
      held <- seq_len(nrow(X))[(seq_len(nrow(X)) - 1L) %% 3L == fold]
      training <- setdiff(seq_len(nrow(X)), held)
      local <- nirs4all_fit(pipeline, X[training, , drop = FALSE], y[training])
      expected_oof[held] <- predict(local, X[held, , drop = FALSE])
    }
    ids <- sprintf("sample:%08d", seq_len(nrow(X)))
    for (average in outcome$oof_average_results) {
      block <- average$aggregated_predictions[[1L]]
      block_ids <- vapply(block$unit_ids, `[[`, "", "id")
      values <- vapply(block$values, function(value)
        as.numeric(value[[1L]]), numeric(1))
      stopifnot(length(values) == nrow(X),
                max(abs(values - expected_oof[match(block_ids, ids)])) < 1e-10)
    }
  }
  # Numeric vector parameters survive the JSON adapter boundary in both DAG
  # layouts as well as scalar and integer parameters above.
  vector_pipeline <- nirs4all_pipeline(list(nirs4all_n4m_selector(
    "selection.t2", params = cases$selection.t2)), nirs4all_pls(1L))
  for (split_steps in c(FALSE, TRUE)) {
    outcome <- nirs4all_dag_cv_refit_predict(vector_pipeline, X, y,
      folds = 3L, cli = cli, split_steps = split_steps)
    expected <- predict(nirs4all_fit(vector_pipeline, X, y),
                        X[validation, , drop = FALSE])
    stopifnot(max(abs(nirs4all_dag_predict(outcome,
      X[validation, , drop = FALSE]) - expected)) < 1e-10)
  }
}
