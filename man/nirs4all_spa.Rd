\name{nirs4all_spa}
\alias{nirs4all_spa}
\title{Define a train-fitted SPA step}
\usage{
nirs4all_spa(..., profile, m_min = NULL, m_max = NULL,
  autoscaling = NULL, elimination = NULL, top_k = NULL, n_components = NULL,
  cv = NULL, scale = NULL)
}
\arguments{
\item{...}{Unused. Positional arguments from earlier releases are refused.}
\item{profile}{Either \code{"authors"} or \code{"auswahl_0_9"}.}
\item{m_min,m_max,autoscaling,elimination}{Authors-profile parameters.}
\item{top_k,n_components,cv,scale}{Auswahl-profile parameters. \code{top_k} is required.}
}
\value{A \code{nirs4all_step} definition.}
\description{Selects wavelengths on training rows using the declared Methods
profile. The authors profile can return a variable number of features.
Prediction applies the fitted indices in input column order.}
