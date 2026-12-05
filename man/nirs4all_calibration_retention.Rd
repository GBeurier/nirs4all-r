\name{nirs4all_calibration_retention}
\alias{nirs4all_calibration_retention}
\title{Calibration keep mask of a role recipe fit}
\usage{
nirs4all_calibration_retention(object)
}
\arguments{
\item{object}{A pipeline fitted by \code{\link{nirs4all_fit_role_recipe}} with sample IDs. A pipeline fitted without them, or imported from an envelope (the mask is a fact of the fit, not of the N4ME states), is refused.}
}
\value{A list with \code{name} (\code{"calibration-keep-mask"}), \code{input_partition} (\code{"fit"}), \code{sample_ids} (the fit sample IDs in fit order), \code{values} (one logical per ID) and \code{retained_ids} (the kept IDs in fit order).}
\description{The typed \code{calibration-keep-mask} result of \code{\link{nirs4all_fit_role_recipe}}, input partition \code{fit}: which sample filters of the recipe kept each calibration row. The flags are the n4m role-pipeline fit keep mask (n4m ABI 2.27) of that very fit, labelled with the fit sample IDs by row; they cover the rows given to the fit only, never held-out rows. A recipe of sample filters only has this result and no model.}
