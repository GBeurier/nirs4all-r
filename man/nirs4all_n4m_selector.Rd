\name{nirs4all_n4m_selector}
\alias{nirs4all_n4m_selector}
\title{Define a train-fitted native n4m variable selector}
\usage{
nirs4all_n4m_selector(method, n_components = NULL, params = list())
}
\arguments{
\item{method}{Exact Methods catalog ID, such as \code{"selection.wvc"}.}
\item{n_components}{Optional component count for methods declaring that parameter.}
\item{params}{Named list of native method parameters.}
}
\description{
The native selector sees only the training matrix and target. Its selected
indices are validated and stored in the fitted pipeline. Later matrices are
projected in original spectral order. The loaded Methods manifest defines the accepted parameters.
}
