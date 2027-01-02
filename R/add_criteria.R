#' Adds LOO to a \code{\link{prebayesnecfit}} object.
#'
#' @inheritParams bnec
#'
#' @param object An object of class \code{\link{prebayesnecfit}}
#' @param loo_f_controls A named \code{\link[base]{list}} containing the
#' desired arguments to be passed on to \code{\link[brms]{loo}}.
#'
#' @param overwrite Recompute stored criteria when the fit or scoring
#' settings may have changed. \code{FALSE} computes only missing criteria.
#'
#' @return An object of class \code{\link{prebayesnecfit}}
#'
#' @importFrom brms add_criterion
#'
#' @noRd
add_criteria <- function(object, loo_f_controls, model, overwrite = TRUE) {
  fit <- object$fit
  local_loo_list <- list(x = fit, criterion = "loo",
                         overwrite = overwrite)
  if (!"model_name" %in% names(loo_f_controls)) {
    loo_f_controls <- c(loo_f_controls, list(model_name = model))
  }
  loo_args <- c(local_loo_list, loo_f_controls)
  object$fit <- suppressWarnings(do.call(add_criterion, loo_args),
                                 classes = "posterior_warning_ess_capped")
  object
}
