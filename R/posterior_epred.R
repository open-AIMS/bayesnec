#' Posterior draws of the expected response
#'
#' Returns posterior draws of the expected response of a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, computed by
#' \code{\link[brms]{posterior_epred}}. For \code{hurdle_poisson},
#' \code{hurdle_negbinomial} and the growth component of a factorised count
#' hurdle, bayesnec instead computes the zero-truncated mean of the counts from
#' the draws of \code{mu} and \code{shape}, and for the two hurdle families
#' multiplies it by the probability of a non-zero count. brms sums a truncated
#' count over a finite grid, which can omit much of its upper tail, and
#' returns \code{NaN} or \code{Inf} for a count hurdle where \code{mu} is
#' near 0. For a model
#' set, the draws of each equation are combined in proportion to its model
#' weight, using the draw
#' index stored with the set (\code{w_draw_index} in
#' \code{\link{bayesmanecfit}}), so that repeated calls return the same draws.
#'
#' @name posterior_epred
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param newdata An optional \code{\link[base]{data.frame}} to predict over.
#' Where it is \code{NULL}, the fitted rows are used. A fit with a
#' \code{disp(~...)} term requires every column named by that term in a
#' supplied \code{newdata}. \code{\link{bnec_newdata}} builds a grid of
#' predictor values.
#' @param ... Further arguments to \code{\link[brms]{posterior_epred}}, such
#' as \code{re_formula}.
#'
#' @return A matrix with one row per posterior draw and one column per row of
#' \code{newdata}, or of the fitted data. For a model set, the number of rows
#' is the number of draws in the model average.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' # Draws for the fitted rows
#' posterior_epred(manec_example)
#' # Provide user-specified `newdata`
#' nd_ <- data.frame(x = seq(0, 3, length.out = 200))
#' ppreds <- posterior_epred(manec_example, newdata = nd_)
#' ncol(ppreds) == 200 # columns are rows of nd_, rows are posterior draws
#' # Predictions for raw input data
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' preds <- posterior_epred(nec4param)
#' x <- pull_brmsfit(nec4param)$data$x
#' plot(sort(x), preds[1, order(x)], type = "l", col = alpha("black", 0.1),
#'      ylim = c(-6, 3))
#' for (i in seq_len(nrow(preds))[-1]) {
#'   lines(sort(x), preds[i, order(x)], type = "l", col = alpha("black", 0.1))
#' }
#' }
NULL

#' @rdname posterior_epred
#' @order 2
#'
#' @method posterior_epred bayesnecfit
#'
#' @inherit posterior_epred description return examples
#'
#' @importFrom brms posterior_epred
#'
#' @export
posterior_epred.bayesnecfit <- function(object, newdata = NULL, ...) {
  # Refused here with the term named, rather than by brms; see
  # check_newdata_disp().
  check_newdata_disp(object$bayesnecformula, newdata)
  factorised_count_epred(
    pull_brmsfit(object), object$bayesnecformula, newdata = newdata, ...
  )
}

#' @rdname posterior_epred
#' @order 3
#'
#' @method posterior_epred bayesmanecfit
#'
#' @inherit posterior_epred description return examples
#'
#' @importFrom brms posterior_epred
#'
#' @export
posterior_epred.bayesmanecfit <- function(object, newdata = NULL, ...) {
  mod_fits <- object$mod_fits
  model_set <- names(mod_fits)
  check_newdata_disp(mod_fits[[1]]$bayesnecformula, newdata)
  pred_list <- lapply(mod_fits, function(x, ...) {
    factorised_count_epred(x$fit, x$bayesnecformula,
                           newdata = newdata, ...)
  }, ...)
  sample_size <- min(sapply(pred_list, nrow))
  # Use the index stored when the object was built, so that repeated calls
  # return identical draws.
  draw_index <- pull_draw_index(object, model_set, sample_size,
                                draw_counts = vapply(pred_list, nrow, integer(1)))
  do_wrapper(model_set, w_pred_list_calc, pred_list, draw_index, fct = "rbind")
}
