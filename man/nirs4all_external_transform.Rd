\name{nirs4all_external_transform}
\alias{nirs4all_external_transform}
\title{Define a named external R package transform step}
\description{Runs an installed third-party R package function as a preprocessing
step of \code{nirs4all_pipeline()}. Only registered profiles are accepted; each
one fixes the package, the exported function, the fitting role and a closed
set of parameters, so recipes and fitted pipelines never carry R code. Nothing is installed or evaluated: the package computes
every value.}
\usage{
nirs4all_external_transform(profile, ...)
}
\arguments{
\item{profile}{Registered profile name: \code{"prospectr.standardNormalVariate"},
\code{"prospectr.msc"}, \code{"mdatools.prep.ref2km"} or
\code{"mdatools.prep.ref2km.uniroot_inverse"}.}

\item{...}{Profile parameters: none for the prospectr profiles,
\code{reflectance_unit = "fraction"} or \code{"percent"} (required) for the
Kubelka-Munk profiles.}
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
\item{\code{"mdatools.prep.ref2km"}}{The Kubelka-Munk remission function
\code{mdatools::prep.ref2km(R)}, \eqn{(1 - R)^2 / (2R)}, on every matrix
(nothing is fitted). \code{reflectance_unit} declares the input unit:
\code{"fraction"} passes \code{X} unchanged, \code{"percent"} passes
\code{X / 100}. The domain is reflectance in (0, 1] as a fraction or (0, 100]
percent; zero, negative, larger and non-finite values are refused. Unlike the
n4m \code{KubelkaMunk} role, nothing is clamped (there is no \code{epsilon}).}
\item{\code{"mdatools.prep.ref2km.uniroot_inverse"}}{The inverse as a versioned
composite of two stock functions, \code{stats::uniroot} over
\code{mdatools::prep.ref2km}: for each value F, \code{stats::uniroot} solves
\code{mdatools::prep.ref2km(R) = F} on \code{[sqrt(.Machine$double.xmin), 1]}
with \code{tol = 1e-16}; F = 0 returns the bracket end 1.
\code{reflectance_unit} declares the output unit (\code{"percent"} multiplies
the root by 100). Negative or non-finite F is refused, and so are F above the
value at the lower bracket end and a solve that does not converge. The n4m
\code{FromKubelkaMunk} role evaluates the closed form instead.}
}
The package must be installed; it is only suggested by nirs4all. Its version
(with the R version for the \code{stats} solver) is recorded at fit time, and a
fitted pipeline refuses to transform with another installed version. Inputs
outside a profile's domain are refused before the package call, never coerced:
exactly constant rows for both prospectr profiles (zero standard deviation, zero
MSC slope) and the reflectance and Kubelka-Munk domains above. A constant
calibration reference spectrum and a non-finite or reshaped package result are
refused.

Pipelines with these steps run in \code{nirs4all_fit()} with legacy
preprocessing and in \code{nirs4all_dag_cv_refit_predict()}, where the R adapter
fits the step on each fold's training rows. They export only as top-level steps
of \code{scope = "r_native"} recipes (\code{nirs4all_export_pipeline()},
\code{nirs4all_r_pipeline_from_recipe()}) with the recipe class
\code{r.<profile>} and the profile parameters, for example
\code{r.prospectr.msc} or \code{r.mdatools.prep.ref2km} with
\code{params: {reflectance_unit: percent}}. Cross-language recipes,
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
km <- nirs4all_external_transform("mdatools.prep.ref2km", reflectance_unit = "percent")
}
}
