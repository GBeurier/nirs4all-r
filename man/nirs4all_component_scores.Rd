\name{nirs4all_component_scores}
\alias{nirs4all_component_scores}
\title{Component scores of a role recipe}
\usage{
nirs4all_component_scores(object, X, sample_ids = NULL, row_inputs = list())
}
\arguments{
\item{object}{A pipeline fitted by \code{\link{nirs4all_fit_role_recipe}}.}
\item{X}{Numeric samples-by-features matrix of new rows.}
\item{sample_ids}{Unique sample IDs of the rows of \code{X}; defaults to its row names.}
\item{row_inputs}{Named per-sample inputs of the new rows, as in \code{\link{nirs4all_fit_role_recipe}}.}
}
\value{A list with \code{name} (\code{"component_scores"}), \code{sample_ids}, \code{values} (a rows-by-components matrix), \code{axis} (1 to the number of components), \code{axis_unit} (\code{"component index"}) and \code{axis_provenance}.}
\description{The typed \code{component_scores} result of new rows when the last transformer of a recipe fitted by \code{\link{nirs4all_fit_role_recipe}} projects them onto components (n4m does not report it column-aligned, as the LVSE / GCU spectral encoding role): one row per sample ID, in order, and one column per component in the n4m output order, numbered from 1. That number is the output order, not a spectral coordinate.}
