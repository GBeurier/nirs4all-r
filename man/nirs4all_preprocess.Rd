\name{nirs4all_preprocess}
\alias{nirs4all_preprocess}
\title{Apply the fitted preprocessing of a pipeline}
\description{
Returns the samples-by-features matrix that the learner of a fitted pipeline
receives when \code{\link{nirs4all_predict}()} is called on \code{X}: the
fitted preprocessing and feature selection, without the learner. The owner of
the fitted state computes it. An n4m role pipeline
(\code{\link{nirs4all_fit_role_recipe}()} or an imported v8 envelope) runs
n4m's role-pipeline transform: its transformers and selectors (sample filters
act on training rows only). A pipeline from \code{\link{nirs4all_fit}()} or a
trained-pipeline import replays its fitted step states (legacy steps or the
native N4MP chain). Training-only augmentations are never applied.

A pipeline whose preprocessing runs inside its native model (the embedded
SNV, Savitzky-Golay and SIMPLS profile) exposes no preprocessing output and is
refused, as is any object that is not a fitted local pipeline.
}
\usage{
nirs4all_preprocess(object, X, sample_ids = NULL, row_inputs = list())
}
\arguments{
\item{object}{A fitted pipeline.}
\item{X}{Numeric samples-by-features matrix or a \code{nirs4all_dataset} from
\code{nirs4all_from_formats()}, with the training width and, when training had
column names, the same names in the same order.}
\item{sample_ids, row_inputs}{For an n4m role pipeline: the sample IDs of the
rows of \code{X} (default: its row names) and their named per-sample inputs,
as in \code{\link{nirs4all_fit_role_recipe}()} (\code{external_parameter},
the measured d of EPO for each new row; without it EPO applies its
calibration-only transform). Other pipelines refuse \code{row_inputs}.}
}
\value{
A numeric matrix with one row per row of \code{X}, in the same order and with
the same row names. Width-preserving legacy and N4MP steps keep the input
column names; legacy selectors keep the names of the selected columns, and
concatenated branches prefix them with the branch name. The columns of an n4m
role-pipeline output are positional (no names).
}
