library(bandcontrast)
learner <- band_learner()
stopifnot(inherits(learner, "LearnerRegr"), is.null(learner$model))
task <- mlr3::TaskRegr$new("calibration", data.frame(
  a = c(1, 4, 7), b = c(1, 3, 5), y = c(3, 8, 13)), target = "y")
learner$train(task)
new_data <- data.frame(b = c(3, 7), a = c(6, 10))
stopifnot(max(abs(learner$predict_newdata(new_data)$response - 18)) < 1e-10)
