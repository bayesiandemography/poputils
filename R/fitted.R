## 'is_fitted' and 'unfit' -----------------------------------------------------

#' Test Whether a Model Has Been Fitted
#'
#' Test whether a model has been fitted, for instance by calling
#' `fit()`.
#'
#' `is_fitted()` is a generic function. poputils does not supply
#' any methods: these come from modelling packages, such as bage and
#' popcounts, which re-export the generic.
#'
#' @param x A model object.
#' @param ... Arguments passed to methods.
#'
#' @returns `TRUE` or `FALSE`.
#'
#' @seealso [unfit()] Reset a model to its unfitted state.
#'
#' @export
is_fitted <- function(x, ...) {
  UseMethod("is_fitted")
}


#' Reset a Model to Its Unfitted State
#'
#' Remove the results of fitting a model, leaving the model
#' specification (data, priors and other settings) unchanged.
#'
#' `unfit()` is a generic function. poputils does not supply any
#' methods: these come from modelling packages, such as bage and
#' popcounts, which re-export the generic.
#'
#' Methods should return an object of the same class as `x`, for
#' which [is_fitted()] returns `FALSE`. Calling `unfit()` on a model
#' that has not been fitted should return the model unchanged.
#'
#' @param x A model object.
#' @param ... Arguments passed to methods.
#'
#' @returns A model object.
#'
#' @seealso [is_fitted()] Test whether a model has been fitted.
#'
#' @export
unfit <- function(x, ...) {
  UseMethod("unfit")
}


## 'refine_fit' and 'is_refined' -----------------------------------------------

#' Refine a Fitted Model
#'
#' Improve the approximation to the posterior of a model that has
#' already been fitted, for instance by integrating numerically over
#' a parameter whose posterior is poorly described by a normal
#' distribution. Refining is slower than fitting, and is a
#' deliberate second step once a model looks reasonable: fit to
#' explore and compare models, then refine the one to report.
#'
#' `refine_fit()` is a generic function. poputils does not supply
#' any methods: these come from modelling packages, such as
#' popcounts, which re-export the generic.
#'
#' Methods should return an object of the same class as `x`, for
#' which [is_refined()] returns `TRUE`, and should give an error if
#' `x` has not been fitted.
#'
#' @param x A fitted model object.
#' @param ... Arguments passed to methods.
#'
#' @returns A model object.
#'
#' @seealso [is_refined()], [is_fitted()]
#'
#' @export
refine_fit <- function(x, ...) {
  UseMethod("refine_fit")
}


#' Test Whether a Fitted Model Has Been Refined
#'
#' Test whether a model has been refined with [refine_fit()].
#'
#' `is_refined()` is a generic function. poputils does not supply any
#' methods: these come from modelling packages, such as popcounts,
#' which re-export the generic.
#'
#' @param x A model object.
#' @param ... Arguments passed to methods.
#'
#' @returns `TRUE` or `FALSE`.
#'
#' @seealso [refine_fit()], [is_fitted()]
#'
#' @export
is_refined <- function(x, ...) {
  UseMethod("is_refined")
}
