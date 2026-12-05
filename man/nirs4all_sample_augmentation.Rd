\name{nirs4all_sample_augmentation}
\alias{nirs4all_sample_augmentation}
\title{Specify a training-only sample augmentation with an n4m augmenter}
\description{Each training row receives one generated row, appended after the training rows in their order. A generated row records its origin row and inherits the origin's target. Prediction rows, held-out rows and the training rows themselves are never changed. The method must be an n4m catalog augmenter that takes no target (the single-parent augmenters). The n4m manifest supplies its parameters and whether it uses a spectral axis; the n4m constructor validates \code{params}, and \code{n4m::n4m_augment()} computes the generated rows. Mixup and LocalMixup are refused: a mixed row has two parents and a mixed target, which needs a joint lineage contract.}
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
\value{A \code{nirs4all_sample_augmentation} specification for the \code{augmentations} argument of \code{\link{nirs4all_pipeline}()}. \code{\link{nirs4all_fit}()} records the generated sample IDs, origins and seeds in \code{augmentation_lineage}.}
