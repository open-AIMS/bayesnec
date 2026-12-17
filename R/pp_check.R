#' Posterior predictive checks
#'
#' Runs \code{\link[brms]{pp_check}} on the \code{\link[brms]{brmsfit}} of a
#' \code{\link{bayesnecfit}}, or of each equation of a
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}}.
#'
#' @name pp_check
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}} as returned by
#' \code{\link{bnec}} or \code{\link{bnec_hurdle}}.
#' @param ... Further arguments passed to \code{\link[brms]{pp_check}}, for
#' example \code{type} and \code{ndraws}.
#'
#' @details \code{pp_check(x, type = "loo_pit_overlay")} gives a LOO-PIT
#' check, which uses the \code{loo} criterion that \code{\link{bnec}} adds to
#' every fit.
#'
#' For a \code{\link{bayesmanecfit}}, the check is run on each equation and not
#' on the model average, because \pkg{brms} has no object for the
#' model-averaged posterior predictive distribution. \code{\link{check_fit}}
#' checks the model average. For a \code{\link{bayesnechurdlefit}}, the check
#' is run on each component, because the growth component is fitted to the
#' survivors only and the survival component to every individual.
#'
#' @seealso \code{\link{check_fit}}, \code{\link{check_chains}},
#' \code{\link{check_priors}}
#'
#' @return For a \code{\link{bayesnecfit}}, a \code{\link[ggplot2]{ggplot}}
#' object. For a \code{\link{bayesmanecfit}}, a list of them named by
#' equation. For a \code{\link{bayesnechurdlefit}}, a list with elements
#' \code{growth} and \code{survival}, each the result for that component.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' pp_check(nec4param)
#' pp_check(nec4param, type = "loo_pit_overlay")
#' }
#'
#' @importFrom brms pp_check
#'
#' @export
pp_check.bayesnecfit <- function(object, ...) {
  pp_check(pull_brmsfit(object), ...)
}

#' @rdname pp_check
#' @order 2
#'
#' @inherit pp_check description return examples
#'
#' @importFrom brms pp_check
#'
#' @export
pp_check.bayesmanecfit <- function(object, ...) {
  out <- lapply(object$mod_fits, function(x) pp_check(x$fit, ...))
  names(out) <- names(object$mod_fits)
  out
}

#' @rdname pp_check
#' @order 3
#'
#' @inherit pp_check description return examples
#'
#' @importFrom brms pp_check
#'
#' @export
pp_check.bayesnechurdlefit <- function(object, ...) {
  list(growth = pp_check(object$growth, ...),
       survival = pp_check(object$survival, ...))
}
