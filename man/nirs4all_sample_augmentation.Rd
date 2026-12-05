\name{nirs4all_sample_augmentation}
\alias{nirs4all_sample_augmentation}
\title{Specify a training-only sample augmentation with an n4m augmenter}
\description{Each training row receives one generated row, appended after the training rows in their order. A generated row records its origin row and inherits the origin's target. Prediction rows, held-out rows and the training rows themselves are never changed. The method must be an n4m catalog augmenter. The n4m manifest supplies its parameters, whether it uses a spectral axis and whether it mixes targets; the n4m constructor validates \code{params}, and \code{n4m::n4m_augment()} computes the generated rows.

A single-parent augmenter (no target input) gives each generated row one origin and the origin's target. A supervised mixture (an augmenter whose manifest requires the target and offers \code{return_lineage}: Mixup, LocalMixup) makes one n4m call over the training rows and their targets with \code{return_lineage}. Generated row \code{i} has training row \code{i} as primary parent, with the n4m primary weight, and the n4m partner row as second parent, with \code{1 - weight}; global Mixup can draw a row as its own partner. The row takes the n4m mixed target, never its origin's. This profile needs \code{variation_scope = "batch"}, an explicit seed, no axis, numeric regression targets and no other augmentation in the pipeline, and runs in \code{\link{nirs4all_fit}()} only: \code{\link{nirs4all_dag_cv_refit_predict}()} and the DAG controller refuse it, because no multi-origin scheduler proves fold-local parents. Do not set \code{return_lineage}: it is always requested.}
\usage{nirs4all_sample_augmentation(method, params = list(), variation_scope,
  count = 1L, selection = "all", axis = NULL, axis_unit = NULL)}
\arguments{
\item{method}{n4m catalog method id, for example \code{"augmentation.noise.gaussian_noise"}.}
\item{params}{Named list of n4m parameters of \code{method}. When the method takes a \code{seed}, it must be given explicitly as an exact nonnegative integer: no R or SDK default seed is derived.}
\item{variation_scope}{\code{"batch"}: one n4m call over all training rows with \code{seed}. \code{"sample"}: training row \code{i} is augmented alone with \code{seed + i - 1}. There is no default because the two recipes differ.}
\item{count}{Generated rows per training row. Only \code{1} is supported.}
\item{selection}{Training rows to augment. Only \code{"all"} is supported.}
\item{axis}{Spectral axis of the columns, required by augmenters whose n4m manifest requires an axis, optional for those that accept one, and refused for the others. It is passed to n4m unchanged.}
\item{axis_unit}{Unit of \code{axis}. n4m augmenters use nanometres, so it must be \code{"nm"}; R converts no coordinate.}
}
\value{A \code{nirs4all_sample_augmentation} specification for the \code{augmentations} argument of \code{\link{nirs4all_pipeline}()}. \code{\link{nirs4all_fit}()} records the generated sample IDs, origins and seeds in \code{augmentation_lineage}; a supervised mixture adds \code{targets = "mixed"}, \code{partner_ids}, \code{partner_rows}, \code{primary_weights} and the mixed targets \code{y}.}
