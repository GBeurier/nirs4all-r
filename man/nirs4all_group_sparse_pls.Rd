\name{nirs4all_group_sparse_pls}
\alias{nirs4all_group_sparse_pls}
\title{Native group-sparse PLS regression controller}
\usage{
nirs4all_group_sparse_pls(n_components = 2L, group_assignment, ...,
  keep_groups = 0L, mode = "regression", scale = TRUE, max_iter = 500L,
  tol = 1e-6)
}
\arguments{
\item{n_components}{Positive number of latent components.}
\item{group_assignment}{Non-negative integer group ID per transformed feature.
Optional names must match the transformed feature names in order.}
\item{...}{Unused. Historical positional penalty arguments are refused.}
\item{keep_groups}{Groups retained per component. Zero retains all groups.}
\item{mode}{Either \code{"regression"} or \code{"canonical"}.}
\item{scale}{Whether to standardize predictors and responses.}
\item{max_iter}{Maximum weight iterations per component.}
\item{tol}{Weight convergence tolerance.}
}
\description{Fits the Methods 1.7 group-PLS algorithm. Group IDs describe the
columns after preceding pipeline transformations.}
