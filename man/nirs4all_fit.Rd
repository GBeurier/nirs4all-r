\name{nirs4all_fit}
\alias{nirs4all_fit}
\alias{nirs4all_predict}
\alias{nirs4all_predict_proba}
\alias{predict.nirs4all_fitted}
\title{Fit and predict with a local R pipeline}
\description{Applies n4m preprocessing and delegates model fitting and prediction to the selected controller. This local fit/predict path is not a DAG-ML CV or HPO campaign.}
\usage{
nirs4all_fit(pipeline, X, y = NULL, preprocessing = c("legacy", "native_n4mp"))
nirs4all_predict(object, X)
nirs4all_predict_proba(object, X)
\method{predict}{nirs4all_fitted}(object, newdata, ...)
}
\arguments{
\item{pipeline}{Pipeline definition.}
\item{X}{Finite numeric samples-by-features matrix or a
\code{nirs4all_dataset} from \code{nirs4all_from_formats()}.}
\item{y}{Finite numeric regression targets or factor/character class labels, one element per row. Custom regression controllers with \code{multi_output = TRUE} also accept a finite samples-by-responses matrix for a local fit without augmentation. Omit for a dataset.}
\item{preprocessing}{\code{"legacy"} preserves the existing path;
\code{"native_n4mp"} fits a bounded, linear native N4MP chain for portable
regression and rejects unsupported step semantics.}
\item{object}{Fitted pipeline.}
\item{newdata}{Prediction matrix or \code{nirs4all_dataset}.}
\item{...}{Unused; retained for the S3 generic.}
}
\details{When a custom multi-output controller fits a response matrix, prediction returns a matrix in the fitted response order and preserves the fitted response names.}
\value{\code{nirs4all_fit} returns a fitted pipeline. With \code{\link{nirs4all_sample_augmentation}()} specifications, the learner is fitted on the training rows followed by the generated rows, and \code{augmentation_lineage} holds, per specification, the generated \code{sample_ids} (\code{<origin>::augmentation:<step>}, \code{NULL} when \code{X} has no row names), their \code{origin_ids} and \code{origin_rows}, and the n4m \code{seeds}. A supervised mixture also records \code{targets = "mixed"}, the second parents (\code{partner_ids}, \code{partner_rows}), the n4m \code{primary_weights} and the mixed targets \code{y} the learner received. Regression prediction returns a numeric vector (a samples-by-responses matrix for an n4m role pipeline fitted on several responses, see \code{\link{nirs4all_fit_role_recipe}}); classification prediction returns a factor, and \code{nirs4all_predict_proba} returns a samples-by-classes probability matrix whose columns follow the training class order and are named by the class labels (the label table of an n4m role pipeline ending with a classifier).}
