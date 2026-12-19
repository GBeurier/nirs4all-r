band_difference <- function(task, bands) {
  if (length(bands) != 2L || !setequal(task$feature_names, bands))
    stop("Expected two matching spectral bands", call. = FALSE)
  x <- task$data(cols = bands)
  x[[bands[1L]]] - x[[bands[2L]]]
}

calibrate <- function(delta, y) {
  fit <- stats::lm.fit(cbind(1, delta), y)
  if (fit$rank != 2L)
    stop("The training band difference must vary", call. = FALSE)
  fit$coefficients
}

BandLearner <- R6Class(
  "BandLearner", inherit = LearnerRegr,
  public = list(
    initialize = function() {
      super$initialize(
        id = "regr.bandcontrast", label = "Two-band calibration",
        feature_types = c("integer", "numeric"), packages = "bandcontrast"
      )
    }
  ),
  private = list(
    .train = function(task) {
      bands <- task$feature_names
      delta <- band_difference(task, bands)
      list(bands = bands, coefficients = calibrate(delta, task$truth()))
    },
    .predict = function(task) {
      delta <- band_difference(task, self$model$bands)
      b <- self$model$coefficients
      list(response = unname(b[1L] + b[2L] * delta))
    }
  )
)

band_learner <- function() BandLearner$new()
