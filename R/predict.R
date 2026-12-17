#' Posterior summary of predicted new observations
#'
#' Summarises the posterior predictive draws of a \code{\link{bayesnecfit}}
#' or \code{\link{bayesmanecfit}}. For a \code{bayesnecfit}, the call is
#' passed to \code{\link[brms]{predict.brmsfit}}. For a \code{bayesmanecfit},
#' the model-averaged draws of \code{\link{posterior_predict}} are summarised,
#' or the predictions of selected equations are returned.
#'
#' @name predict
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param ... Further arguments to \code{\link[brms]{predict.brmsfit}} for a
#' \code{\link{bayesnecfit}}, or to
#' \code{\link[brms]{posterior_predict.brmsfit}} for a
#' \code{\link{bayesmanecfit}}.
#'
#' @details A \code{newdata} for a fit with a \code{disp(~z)} term, where
#' \code{z} is a column other than the predictor, is treated as described in
#' \code{\link{posterior_predict}}: one without \code{z} is refused, a
#' placeholder \code{z} from \code{\link{bnec_newdata}} is replaced for each
#' posterior draw by the value in a row of the fitted data, and a \code{z}
#' that is not marked, or has been changed from the placeholder, is used as
#' given. For a model set, an \code{all_models} argument is ignored with a
#' warning; use \code{model} and \code{average}.
#'
#' @return A matrix with one row per prediction point and the columns
#' \code{Estimate}, \code{Est.Error} and one column per value of \code{probs},
#' or with \code{summary = FALSE} a matrix with one row per posterior draw, as
#' \code{\link[brms]{predict.brmsfit}} returns.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' # Predictions for the fitted rows
#' predict(manec_example)
#' # Provide user-specified `newdata`
#' nd_ <- data.frame(x = seq(0, 3, length.out = 200))
#' predict(manec_example, ecx_val = 50, newdata = nd_, make_newdata = FALSE)
#' # The model average followed by each equation, as a named list
#' preds_list <- predict(manec_example, average = "add")
#' names(preds_list)
#' # The predictions of nec4param alone
#' predict(manec_example, model = "nec4param")
#' # Predictions for raw input data
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' preds <- predict(nec4param, make_newdata = FALSE)
#' x <- pull_brmsfit(nec4param)$data$x
#' plot(x, preds[, 1])
#' }
NULL

#' @rdname predict
#' @order 2
#'
#' @method predict bayesnecfit
#'
#' @inherit predict description return examples
#'
#' @param newdata An optional \code{\link[base]{data.frame}} to predict over.
#'  Where it is \code{NULL}, the default, predictions are made for the fitted
#'  rows. See Details.
#'
#' @importFrom stats predict
#'
#' @export
predict.bayesnecfit <- function(object, newdata = NULL, ...) {
  disp_predict(pull_brmsfit(object), object$bayesnecformula,
               newdata = newdata, ...)
}

#' @rdname predict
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
#' @param model \code{NULL} (the default), or a \code{\link[base]{character}}
#'  vector naming equations, groups of equations (see \code{\link{models}}) or
#'  both. Equations of a named group that are absent from the set are omitted;
#'  a named equation that is absent from the set is reported. The selected
#'  equations keep the order of the fitted set.
#' @param average \code{TRUE} (the default) returns the model average of the
#'  selected equations; \code{FALSE} returns a list named by equation;
#'  \code{"add"} returns a named list with the average first, followed by
#'  each equation. A selection of one equation is returned once.
#'
#' @return For a \code{\link{bayesmanecfit}}, \code{average = TRUE} returns
#'  the model-averaged predictions in the form above. \code{average = FALSE}
#'  returns a list named by equation, and \code{average = "add"} returns that
#'  list with an \code{average} element first, also where one equation is
#'  selected.
#'
#' @method predict bayesmanecfit
#'
#' @inherit predict description examples
#'
#' @importFrom brms posterior_summary posterior_predict
#' @importFrom stats predict
#'
#' @export
predict.bayesmanecfit <- function(object, summary = TRUE,
                                  robust = FALSE,
                                  probs = c(0.025, 0.975), ...,
                                  model = NULL, average = TRUE) {
  # model and average follow the dots so that a positional argument after
  # probs still reaches posterior_predict() as it did before they existed.
  shown <- resolve_model_average(
    object, model, average,
    new_supplied = !missing(model) || !missing(average)
  )
  # all_models is ignored, not mapped as plot() and autoplot() map it:
  # mapping it would turn the matrix such a call returns into a list.
  if ("all_models" %in% ...names()) {
    warning("`all_models` is not an argument of predict() for a model set ",
            "and is ignored, as it always has been. Use `model` to name ",
            "equations whose predictions to return and `average` to choose ",
            "whether the model averaged predictions are returned.",
            call. = FALSE)
  }
  predict_average <- function() {
    if (inherits(shown$fit, "bayesnecfit") &&
        !inherits(shown$fit, "bayesmanecfit")) {
      return(disp_predict(shown$fit$fit, shown$fit$bayesnecformula,
                          summary = summary, robust = robust,
                          probs = probs, ...))
    }
    predict_manec_average(shown$fit, summary = summary, robust = robust,
                          probs = probs, ...)
  }
  if (isTRUE(average)) {
    return(predict_average())
  }
  out <- list()
  # Compute the model average before the equations, which also draw from the
  # random number stream, so that it matches predict() with model = NULL.
  if (shown$average) {
    out$average <- predict_average()
  }
  for (m in shown$model) {
    # Use the equation's brmsfit directly; pull_out() would rebuild the whole
    # bayesnecfit to reach it.
    out[[m]] <- disp_predict(object$mod_fits[[m]]$fit,
                             object$mod_fits[[m]]$bayesnecformula,
                             summary = summary, robust = robust,
                             probs = probs, ...)
  }
  out
}

#' The model averaged predictions of a model set
#'
#' Summarises the model-averaged \code{\link{posterior_predict}} draws, as
#' \code{predict.bayesmanecfit()} returns them with \code{model = NULL}.
#'
#' @importFrom brms posterior_summary posterior_predict
#'
#' @noRd
predict_manec_average <- function(object, summary, robust, probs, ...) {
  av_post_preds <- posterior_predict(object, ...)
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
