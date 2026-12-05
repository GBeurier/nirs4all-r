\name{nirs4all_fit_role_recipe}
\alias{nirs4all_fit_role_recipe}
\title{Fit a recipe of generic n4m role steps}
\usage{
nirs4all_fit_role_recipe(recipe, X, y, fit_inputs = list(), axis_unit = NULL,
  sample_ids = NULL, row_inputs = list())
}
\arguments{
\item{recipe}{A recipe list, or JSON/YAML text or file (see \code{\link{nirs4all_load_pipeline}}).}
\item{X}{Numeric samples-by-features matrix. Missing values are passed to n4m, whose role steps determine whether they are supported.}
\item{y}{Responses (a numeric vector, or a matrix with one row per sample) for a final regressor, or class labels for a final classifier. Their length must equal \code{nrow(X)}: nothing is recycled.}
\item{fit_inputs}{Named list of additional fit inputs accepted by the n4m role binding, such as \code{blocks}, \code{feature_groups}, \code{axis} or \code{X_target}. Supply these values for each fit. The fitted envelope contains the model state.}
\item{axis_unit}{The unit label of \code{fit_inputs$axis} (for example \code{"nm"} or \code{"cm-1"}), required with that input and refused without it. The fitted pipeline is then checked with \code{\link{nirs4all_spectral_axis}}: a step that took the axis must publish the values it kept, equal to the declared axis, and any unit it requires, and the unit of typed feature names, must equal \code{axis_unit}. The result is stored as \code{spectral_axis} in the fitted pipeline.}
\item{sample_ids}{Optional unique, non-empty sample IDs of the rows of \code{X}, in row order; defaults to the row names of \code{X} when it has them. They label the calibration keep mask of the fit (see \code{\link{nirs4all_calibration_retention}}).}
\item{row_inputs}{Named per-sample inputs keyed by sample ID, routed by n4m to the steps that declare them: \code{external_parameter = list(sample_ids, values)}, the measured value of each row (n4m ABI 2.28, the external d of EPO). Its \code{sample_ids} must be \code{sample_ids} in the same order: a misaligned input is refused, never reordered.}
}
\value{A fitted pipeline. A recipe of sample filters only (a retention recipe) fits with no model: its result is \code{\link{nirs4all_calibration_retention}}, and it neither predicts nor exports.}
\description{Steps are \code{"n4m:<catalog method id>"} tokens (or \code{list(class = token, params = list(...))}): sample filters (they drop training rows), then transformers and selectors, then one regressor or classifier. The recipe is an n4m native role pipeline: n4m validates it, fits every step, routes every response column to the supervised steps, and stores the column names of \code{X} (a matrix without column names is positional). The result predicts with \code{\link{nirs4all_predict}}, retrains with \code{\link{nirs4all_retrain}} and exports with \code{\link{nirs4all_export_trained_pipeline}} as a version 8 envelope that the Python, JS/WASM and Rust n4m bindings replay identically.}
