\name{band_learner}
\alias{band_learner}
\title{Create a two-band regression learner}
\usage{band_learner()}
\description{
Fits an intercept and slope by least squares on the difference between
two numeric features. A common additive offset cancels in the difference.
Training requires a nonconstant difference. Prediction uses the training
feature names in their original order.
}
\value{An untrained \code{mlr3::LearnerRegr} with response predictions.}
\examples{
learner <- band_learner()
task <- mlr3::TaskRegr$new("bands",
  data.frame(a = c(1, 3, 5), b = c(1, 2, 3), y = c(2, 5, 8)), target = "y")
learner$train(task)
learner$predict_newdata(data.frame(a = 7, b = 4))$response
}
