#' The model frame of a fit or a formula
#'
#' Returns the data frame a \code{\link{bayesnecfit}} or one equation of a
#' \code{\link{bayesmanecfit}} was fitted to, or evaluates a
#' \code{\link{bayesnecformula}} against data.
#'
#' @name model.frame
#' @order 1
#'
#' @param formula An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnecformula}}.
#' @param ... For a \code{\link{bayesnecformula}}, further arguments to
#' \code{\link{check_formula}}. Unused otherwise.
#'
#' @details For a \code{\link{bayesnecformula}}, the data frame contains the
#' response, the predictor, the columns named in \code{trials()},
#' \code{cens()} and \code{rate()} terms, and the group-level variables. A
#' \code{weights()} term is not included. The \code{trials()} column is named
#' as the term, such as \code{trials(tr)}. Transformations of the response
#' and the predictor in the formula are evaluated, and the transformed values
#' are returned.
#'
#' @return For a \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, a
#' \code{\link[base]{data.frame}} of the data the fit used, as \pkg{brms}
#' stores it.
#'
#' For a \code{\link{bayesnecformula}}, a \code{\link[base]{data.frame}} with
#' two attributes. \code{"bnec_pop"} is a named character vector of the
#' population-level variables: \code{"y_var"} (the response), \code{"x_var"}
#' (the predictor), \code{"trials_var"} (the trials of a binomial response),
#' \code{"cens_var"} and \code{"cens_y2_var"} (the censoring indicator and the
#' upper bound of an interval-censored response) and \code{"rate_var"} (the
#' denominator of a \code{rate()} term). Only the variables the formula
#' names are present. \code{"bnec_group"} names the group-level variables,
#' and is \code{NA} where there are none.
#'
#' @examples
#' \donttest{
#' library(bayesnec)
#' # From a fitted object
#' model.frame(manec_example, model = "nec4param")
#' nec4param <- pull_out(manec_example, "nec4param")
#' model.frame(nec4param)
#' # From a bayesnecformula
#' nec3param <- function(beta, nec, top, x) {
#'   top * exp(-exp(beta) * (x - nec) *
#'     ifelse(x - nec < 0, 0, 1))
#' }
#' 
#' data <- data.frame(x = seq(1, 20, length.out = 10), tr = 100, wght = c(1, 2),
#'                    group_1 = sample(c("a", "b"), 10, replace = TRUE),
#'                    group_2 = sample(c("c", "d"), 10, replace = TRUE))
#' data$y <- nec3param(beta = -0.2, nec = 4, top = 100, data$x)
#' 
#' f_1 <- y ~ crf(x, "nec3param")
#' f_2 <- "y | trials(tr) ~ crf(sqrt(x), \"nec3param\")"
#' f_3 <- y | trials(tr) ~ crf(x, "nec3param") + ogl(group_1) + pgl(group_2)
#' f_4 <- y | trials(tr) ~ crf(x, "nec3param") + (nec + top | group_1)
#' 
#' m_1 <- model.frame(bnf(f_1), data)
#' attr(m_1, "bnec_pop")
#' model.frame(bnf(f_2), data)
#' m_3 <- model.frame(bnf(f_3), data)
#' attr(m_3, "bnec_group")
#' model.frame(bnf(f_4), data)
#' }
NULL

#' @rdname model.frame
#' @order 2
#'
#' @method model.frame bayesnecfit
#'
#' @inherit model.frame description return examples details
#'
#' @importFrom stats model.frame
#'
#' @export
model.frame.bayesnecfit <- function(formula, ...) {
  model.frame(formula$fit)
}

#' @rdname model.frame
#' @order 3
#'
#' @param model A \code{\link[base]{character}} string naming one equation of
#' the set. Required for a \code{bayesmanecfit}.
#'
#' @method model.frame bayesmanecfit
#'
#' @inherit model.frame description return examples details
#'
#' @importFrom stats model.frame
#' 
#' @importFrom chk chk_character
#'
#' @export
model.frame.bayesmanecfit <- function(formula, model, ...) {
  model.frame(selected_model_component(formula, model)$fit)
}
