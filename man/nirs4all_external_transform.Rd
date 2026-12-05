\name{nirs4all_external_transform}
\alias{nirs4all_external_transform}
\title{Define a named external R package transform step}
\description{Runs an installed third-party R package function as a preprocessing
step of \code{nirs4all_pipeline()}. Only registered profiles are accepted; each
one fixes the package, the exported function, the fitting role and the
parameters (none for the current profiles), so recipes and fitted pipelines
never carry R code. Nothing is installed or evaluated: the package computes
every value.}
\usage{
nirs4all_external_transform(profile)
}
\arguments{
\item{profile}{Registered profile name: \code{"prospectr.standardNormalVariate"}
or \code{"prospectr.msc"}.}
}
\details{
\describe{
\item{\code{"prospectr.standardNormalVariate"}}{\code{prospectr::standardNormalVariate(X)}
on every matrix (row-wise, nothing is fitted). It divides by the sample standard
deviation: the n4m SNV role with \code{ddof = 1}
(\code{nirs4all_snv(ddof = 1)}).}
\item{\code{"prospectr.msc"}}{\code{prospectr::msc(X)} on the training rows,
whose default reference \code{colMeans(X)} is the fitted state; validation and
prediction rows use \code{prospectr::msc(X, ref_spectrum = reference)}, as in
the prospectr documentation. This is the train-fitted n4m MSC role
(\code{nirs4all_msc()}).}
}
The package must be installed; it is only suggested by nirs4all. Its version
is recorded at fit time, and a fitted pipeline refuses to transform with another
installed version. Rows that are exactly constant are outside the domain of both
profiles (zero standard deviation, zero MSC slope) and are refused before the
call. A constant calibration reference spectrum and a non-finite or reshaped
package result are refused.

Pipelines with these steps run in \code{nirs4all_fit()} with legacy
preprocessing and in \code{nirs4all_dag_cv_refit_predict()}, where the R adapter
fits the step on each fold's training rows. They export only as top-level steps
of \code{scope = "r_native"} recipes (\code{nirs4all_export_pipeline()},
\code{nirs4all_r_pipeline_from_recipe()}) with the recipe class
\code{r.<profile>}, for example \code{r.prospectr.msc}. Cross-language recipes,
trained portable bundles, native N4MP preprocessing, n4m role recipes and Core
recipe execution refuse them: those owners run Methods catalog operations only.
}
\value{A preprocessing step for \code{nirs4all_pipeline()}.}
\examples{
\dontrun{
pipeline <- nirs4all_pipeline(list(nirs4all_external_transform("prospectr.msc")),
                              nirs4all_pls(2L))
fitted <- nirs4all_fit(pipeline, X_train, y_train)
predict(fitted, X_test)
}
}
