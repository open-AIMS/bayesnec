#' Class \code{bnecfit}: the parent class of fitted models
#'
#' \code{bnecfit} is a class shared by \code{\link{bayesnecfit}} and
#' \code{\link{bayesmanecfit}} objects, for methods that accept either.
#'
#' @name bnecfit-class
#' @aliases bnecfit
#' @docType class
#'
#' @details See \code{methods(class = "bnecfit")} for the available
#' methods.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecfit}},
#'   \code{\link{bayesmanecfit}}
#'
NULL

#' Checks if argument is a \code{\link{bnecfit}} object
#'
#' @param x An \R object
#'
#' @noRd
is_bnecfit <- function(x) {
  inherits(x, "bnecfit")
}
