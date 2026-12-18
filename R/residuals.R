#' Residuals of a fitted model
#'
#' \pkg{bayesnec} does not calculate residuals, and \code{residuals()} is
#' refused for every fitted model it returns. The residuals are the observed
#' response minus the \code{Estimate} column that \code{\link{fitted}}
#' returns, as in the example.
#'
#' @param object An object of class \code{\link{bnecfit}}.
#' @param ... Not used.
#'
#' @return None. The call is refused with an error.
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' y <- pull_brmsfit(manec_example, model = "nec4param")$data$y
#' y - fitted(manec_example)[, "Estimate"]
#'
#' @method residuals bnecfit
#' @importFrom stats residuals
#'
#' @export
residuals.bnecfit <- function(object, ...) {
  stop("bayesnec does not calculate residuals. Subtract the Estimate column ",
       "of fitted() from the observed response; see ?residuals.bnecfit.",
       call. = FALSE)
}
