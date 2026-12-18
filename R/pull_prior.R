#' The priors of a fitted model
#'
#' Returns the \code{\link[brms]{brmsprior}} of each fit: the full prior that
#' \pkg{brms} used, including the \pkg{brms} defaults and the duplicated rows
#' of vectorised priors.
#'
#' @param object A fitted \code{bayesnec} object.
#'
#' @details The result is for inspecting the priors of a fit.
#' \code{bnec(prior = )} does not accept it; \code{\link{get_priors}} returns
#' priors in the form that \code{\link{bnec}} takes.
#'
#' Before reusing these rows in a \pkg{brms} formula that adds population-level
#' coefficients to a non-linear parameter, check that the coefficients have the
#' same meaning and support. A prior that names the parameter but no
#' coefficient applies to every added coefficient, including any contrasts.
#' Rebuild the priors where necessary as described in \code{\link{get_priors}}.
#'
#' @return A one-element list containing the \code{brmsprior} for a
#' \code{bayesnecfit} or \code{bayesnecjointfit}; a list named by equation
#' for a \code{bayesmanecfit}; or a list named by component or level for a
#' \code{bayesnechurdlefit} or \code{bayesnecgroupfit}. Any other class raises
#' an error.
#'
#' @seealso \code{\link{get_priors}}, \code{\link{check_priors}}
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' pull_prior(manec_example)
#'
#' @export
pull_prior <- function(object) {
  UseMethod("pull_prior")
}

#' @rdname pull_prior
#' @export
pull_prior.bayesnecfit <- function(object) list(object$fit$prior)

#' @rdname pull_prior
#' @export
pull_prior.bayesmanecfit <- function(object) {
  out <- lapply(object$mod_fits, function(fit) fit$fit$prior)
  names(out) <- vapply(object$mod_fits, `[[`, character(1), "model")
  out
}

#' @rdname pull_prior
#' @export
pull_prior.bayesnechurdlefit <- function(object) {
  list(growth = pull_prior(object$growth),
       survival = pull_prior(object$survival))
}

#' @rdname pull_prior
#' @export
pull_prior.bayesnecgroupfit <- function(object) {
  group_method(object, NULL, function(fit, lev) pull_prior(fit))
}

#' @rdname pull_prior
#' @export
pull_prior.bayesnecjointfit <- function(object) list(object$fit$prior)

#' @rdname pull_prior
#' @export
pull_prior.default <- function(object) {
  stop("pull_prior() has no method for class ", class(object)[1], ".",
       call. = FALSE)
}
