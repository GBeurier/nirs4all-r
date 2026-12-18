# R workflow guide

- [Installation and tested versions](../README.md)
- [Coding agent instructions](../AGENT_OPERATIONS.md)
- [Portable runner profiles](PORTABLE_RUNNER_PROFILES.md)
- [Trained pipeline envelopes](PORTABLE_TRAINED_PIPELINES.md)

## Catalog workflows in 0.10

Set `NIRS4ALL_CORE_CLI` to the Core 0.9 executable and `N4M_LIBRARY_PATH`
to a Methods 1.10 library. For chart requests supply its SHA-256 in
`N4M_EXPECTED_LIBRARY_SHA256`. Full catalog builds enable RFR and MIXEFF.
With a regression IO dataset package in `dataset`, run

```r
recipe <- list(
  steps = list(list(method_id = "models.regularized.ridge",
                    role = "regressor", params = list(alpha = 0.1))),
  candidates = list(list())
)
model <- nirs4all_run_pipeline(dataset, recipe)
nirs4all_pipeline_export(model, "ridge.json")
restored <- nirs4all_pipeline_load("ridge.json")
predictions <- nirs4all_pipeline_predict(restored, new_x, sample_ids = new_ids)
```

Pass sample-keyed operands separately. Use lists for singleton arrays and
exact JSON when a numeric ID exceeds R's exact integer range. The full
recipe retains training-only filters and augmentation for retraining.
A split, mask or analytical result has no predictor. Use
`nirs4all_run_procedure_charts()` for charts and
`nirs4all_run_numerical_procedure()` for structured analyses.
See [executable requests](../tests/catalog-native.R).

For a fixed-length SPA fit use
`nirs4all_spa(profile = "auswahl_0_9", top_k = 5L, n_components = 2L)`.
Use `profile = "authors"` for the author's bounded procedure. The two
profiles accept different parameters. Trained V3 and V5 retain selected
indices. V4 carries generic selector parameters in `method_params`.
R presents one-based indices and preserves the zero-based wire values.
Prediction projects the saved features. Retraining fits a new selector.
