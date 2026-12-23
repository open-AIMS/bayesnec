#' Posterior summary of the expected response
#'
#' Summarises the posterior draws of the expected response of a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}. For a
#' \code{bayesnecfit}, the call is passed to \code{\link[brms]{fitted.brmsfit}},
#' except for \code{hurdle_poisson}, \code{hurdle_negbinomial} and the growth
#' component of a factorised count hurdle, whose draws from
#' \code{\link{posterior_epred}} are summarised.
#' For a \code{bayesmanecfit}, the model-averaged draws returned by
#' \code{\link{posterior_epred}} are summarised.
#'
#' @name fitted
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param ... Further arguments to \code{\link[brms]{fitted.brmsfit}} for a
#' \code{\link{bayesnecfit}}, or to \code{\link{posterior_epred}} for a
#' \code{\link{bayesmanecfit}}, such as \code{newdata}.
#'
#' @return A matrix with one row per prediction point and the columns
#' \code{Estimate}, \code{Est.Error} and one column per value of \code{probs}.
#' With \code{summary = FALSE}, a matrix with one row per posterior draw and
#' one column per prediction point.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' # Summaries for the fitted rows
#' fitted(manec_example)
#' # Provide user-specified `newdata`
#' nd_ <- data.frame(x = seq(0, 3, length.out = 200))
#' fits <- fitted(manec_example, newdata = nd_)
#' nrow(fits) == 200
#' # Predictions for raw input data
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' fits <- fitted(nec4param)
#' x <- pull_brmsfit(nec4param)$data$x
#' plot(x, fits[, 1])
#' }
NULL

#' @rdname fitted
#' @order 2
#'
#' @method fitted bayesnecfit
#'
#' @inherit fitted description return examples
#' @inheritParams brms::fitted.brmsfit
#'
#' @importFrom stats fitted
#'
#' @export
fitted.bayesnecfit <- function(object, newdata = NULL, re_formula = NULL,
                               scale = c("response", "linear"), resp = NULL,
                               dpar = NULL, nlpar = NULL, ndraws = NULL,
                               draw_ids = NULL, sort = FALSE, summary = TRUE,
                               robust = FALSE, probs = c(0.025, 0.975), ...) {
  scale <- match.arg(scale)
  check_newdata_disp(object$bayesnecformula, newdata)
  fit <- object$fit
  if (!computes_count_mean(object$bayesnecformula, fit$family) ||
      scale == "linear" || !is.null(dpar) || !is.null(nlpar)) {
    return(fitted(
      fit, newdata = newdata, re_formula = re_formula, scale = scale,
      resp = resp, dpar = dpar, nlpar = nlpar, ndraws = ndraws,
      draw_ids = draw_ids, sort = sort, summary = summary, robust = robust,
      probs = probs, ...
    ))
  }
  draws <- factorised_count_epred(
    fit, object$bayesnecformula, newdata = newdata,
    re_formula = re_formula, resp = resp, ndraws = ndraws,
    draw_ids = draw_ids, sort = sort, ...
  )
  summarise_epred(draws, summary = summary, robust = robust, probs = probs)
}

#' Summarise posterior expected-response draws
#'
#' @param draws A draws-by-observation numeric matrix.
#' @param summary Whether to return summaries rather than draws.
#' @param robust Whether to use the median and MAD.
#' @param probs Quantiles to return.
#'
#' @return Either \code{draws} or a summary matrix.
#'
#' @importFrom brms posterior_summary
#'
#' @noRd
summarise_epred <- function(draws, summary = TRUE, robust = FALSE,
                            probs = c(0.025, 0.975)) {
  if (!summary) {
    return(draws)
  }
  out <- t(apply(
    draws, 2, posterior_summary, robust = robust, probs = probs
  ))
  colnames(out) <- c("Estimate", "Est.Error", paste0("Q", probs * 100))
  out
}

#' @rdname fitted
#' @order 3
#'
#' @param summary Whether to return summaries instead of the draws.
#'  Defaults to \code{TRUE}.
#' @param robust If \code{FALSE} (the default) the mean is used as
#'  the measure of central tendency and the standard deviation as
#'  the measure of variability. If \code{TRUE}, the median and the
#'  median absolute deviation (MAD) are used instead.
#'  Only used if \code{summary} is \code{TRUE}.
#' @param probs The probabilities of the quantiles to compute. Only used if
#'  \code{summary} is \code{TRUE}.
#'
#' @method fitted bayesmanecfit
#'
#' @inherit fitted description return examples
#'
#' @importFrom brms posterior_summary posterior_epred
#' @importFrom chk chk_lgl
#'
#' @export
fitted.bayesmanecfit <- function(object, summary = TRUE, robust = FALSE,
                                 probs = c(0.025, 0.975), ...) {
  chk_lgl(summary)
  chk_lgl(robust)
  chk_numeric(probs)
  av_post_preds <- posterior_epred(object, ...)
  if (!summary) {
    av_post_preds
  } else {
    out <- apply(av_post_preds, 2, posterior_summary,
                 robust = robust, probs = probs) |>
      t()
    colnames(out) <- c("Estimate", "Est.Error",
                       paste0("Q", probs * 100))
    out
  }
}
