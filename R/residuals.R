#' Residuals of a fitted model
#'
#' Computes the residuals of a fitted model by posterior draw. Each draw of
#' the expected response from \code{\link{posterior_epred}} is subtracted from
#' the observed response, at each row of the data the model was fitted to,
#' and the residual draws are summarised as \code{\link{fitted}} summarises
#' the expected response. For a \code{\link{bayesmanecfit}}, the expected
#' response is the model average, so the residuals are those of the model
#' average.
#'
#' @name residuals
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}}, \code{\link{bayesnecgroupfit}},
#' \code{\link{bayesnechurdlefit}} or \code{\link{bayesnecjointfit}}.
#' @param summary Whether to return summaries instead of the draws.
#'  Defaults to \code{TRUE}.
#' @param robust If \code{FALSE} (the default) the mean is used as
#'  the measure of central tendency and the standard deviation as
#'  the measure of variability. If \code{TRUE}, the median and the
#'  median absolute deviation (MAD) are used instead.
#'  Only used if \code{summary} is \code{TRUE}.
#' @param probs The probabilities of the quantiles to compute. Only used if
#'  \code{summary} is \code{TRUE}.
#' @param ... Further named arguments to \code{\link{posterior_epred}}, such as
#'  \code{ndraws} for a \code{\link{bayesmanecfit}}. For a
#'  \code{\link{bayesnecgroupfit}}, arguments to the \code{residuals()} method
#'  of each level's fit. \code{newdata}, \code{dpar} and \code{nlpar}, including
#'  partially matched names, are refused.
#'
#' @details The response is read with \code{\link[brms]{get_y}}, on the
#' scale of the expected response. A binomial response, for example, is the
#' number of successes, and its expected response is the number of trials
#' multiplied by the probability. A \code{weights()} term does not change the
#' residuals. A censored response is a bound rather than a value, so its
#' residual is \code{NA}.
#'
#' Residuals are computed only for the data the model was fitted to, and
#' \code{newdata} is refused. For other data, subtract the \code{Estimate}
#' column of \code{fitted(object, newdata = newdata)} from the response.
#'
#' For a \code{\link{bayesnecgroupfit}}, the residuals of each level are those
#' of the level's own fit. For a \code{\link{bayesnecjointfit}}, there is one
#' row per row of the refit's data, whose grouping column names the level of
#' each row.
#'
#' For a \code{\link{bayesnechurdlefit}}, \code{which = "combined"} gives one
#' row per individual exposed: the response, with a zero for each individual
#' that did not survive, minus the combined expected response, the product of
#' the growth and survival draws. The two components are paired draw by draw,
#' as in \code{\link{posterior_epred.bayesnechurdlefit}}. \code{which =
#' "growth"} gives the residuals of the growth component, one row per
#' survivor, and \code{which = "survival"} those of the survival component,
#' one row per individual, in which the response is 1 for a survivor and 0
#' otherwise. \code{fitted()} on a \code{bayesnechurdlefit} without
#' \code{newdata} summarises a grid of predictor values, not these rows.
#'
#' @return A matrix with one row per observation and the columns
#' \code{Estimate}, \code{Est.Error} and one column per value of \code{probs}.
#' With \code{summary = FALSE}, a matrix with one row per posterior draw and
#' one column per observation. The row, or column, of a censored response is
#' \code{NA}. For a \code{\link{bayesnecgroupfit}}, that matrix for one level,
#' or a list of them named by level.
#'
#' @seealso \code{\link{fitted}}, \code{\link{posterior_epred}}
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' # Residuals of the model average
#' res <- residuals(manec_example)
#' head(res)
#' # The Estimate column is the response minus the fitted values
#' y <- pull_brmsfit(manec_example, model = "nec4param")$data$y
#' all.equal(unname(res[, "Estimate"]),
#'           unname(y - fitted(manec_example)[, "Estimate"]))
NULL

#' @rdname residuals
#' @order 2
#'
#' @inheritParams brms::fitted.brmsfit
#'
#' @method residuals bayesnecfit
#'
#' @importFrom brms posterior_epred
#' @importFrom stats residuals
#'
#' @export
residuals.bayesnecfit <- function(object, re_formula = NULL, ndraws = NULL,
                                  draw_ids = NULL, summary = TRUE,
                                  robust = FALSE, probs = c(0.025, 0.975),
                                  ...) {
  check_residual_args(...names(), ...length())
  epred <- posterior_epred(object, re_formula = re_formula, ndraws = ndraws,
                           draw_ids = draw_ids, ...)
  residuals_from_fit(epred, object$fit, summary = summary, robust = robust,
                     probs = probs)
}

#' @rdname residuals
#' @order 3
#'
#' @method residuals bayesmanecfit
#'
#' @importFrom brms posterior_epred
#' @importFrom stats residuals
#'
#' @export
residuals.bayesmanecfit <- function(object, summary = TRUE, robust = FALSE,
                                    probs = c(0.025, 0.975), ...) {
  check_residual_args(...names(), ...length())
  epred <- posterior_epred(object, ...)
  # Every equation of a set is fitted to the same rows.
  residuals_from_fit(epred, object$mod_fits[[1]]$fit, summary = summary,
                     robust = robust, probs = probs)
}

#' @rdname residuals
#' @order 4
#'
#' @param level The name of one level of a \code{\link{bayesnecgroupfit}}, or
#'  \code{NULL} (the default) for every level.
#'
#' @method residuals bayesnecgroupfit
#'
#' @importFrom stats residuals
#'
#' @export
residuals.bayesnecgroupfit <- function(object, ..., level = NULL) {
  dots <- as.character(...names())
  check_residual_args(dots, ...length())
  if (any(startsWith("level", dots))) {
    stop("Use `level` to select a level of a grouped fit.", call. = FALSE)
  }
  group_method(object, level, function(fit, lev) residuals(fit, ...))
}

#' @rdname residuals
#' @order 5
#'
#' @param which For a \code{\link{bayesnechurdlefit}}, the residuals to
#'  return: \code{"combined"} (the default), \code{"growth"} or
#'  \code{"survival"}.
#'
#' @method residuals bayesnechurdlefit
#'
#' @importFrom brms posterior_epred
#' @importFrom stats residuals
#'
#' @export
residuals.bayesnechurdlefit <- function(object, which = "combined",
                                        summary = TRUE, robust = FALSE,
                                        probs = c(0.025, 0.975),
                                        re_formula = NULL, ...) {
  which <- hurdle_check_which(which)
  check_residual_args(...names(), ...length())
  if (which != "combined") {
    return(residuals(object[[which]], summary = summary, robust = robust,
                     probs = probs, re_formula = re_formula, ...))
  }
  s_fit <- component_fits(object$survival)[[1]]$fit
  g_fit <- component_fits(object$growth)[[1]]$fit
  # Predict growth at every exposed row, not only at the survivors.
  rows <- hurdle_growth_rows(object, s_fit$data)
  g <- posterior_epred(object$growth, newdata = rows,
                       re_formula = re_formula, ...)
  s <- posterior_epred(object$survival, re_formula = re_formula, ...)
  n <- min(nrow(g), nrow(s))
  epred <- g[seq_len(n), , drop = FALSE] * s[seq_len(n), , drop = FALSE]
  y <- hurdle_observed_response(object)
  cens <- hurdle_exposed_cens(g_fit, y)
  censored <- if (is.null(cens)) logical(length(y)) else cens$code != 0L
  residual_summary(epred, y, censored, summary = summary, robust = robust,
                   probs = probs)
}

#' @rdname residuals
#' @order 6
#'
#' @method residuals bayesnecjointfit
#'
#' @importFrom stats residuals
#'
#' @export
residuals.bayesnecjointfit <- function(object, re_formula = NULL,
                                       ndraws = NULL, draw_ids = NULL,
                                       summary = TRUE, robust = FALSE,
                                       probs = c(0.025, 0.975), ...) {
  dots <- as.character(...names())
  if (any(nzchar(dots) & startsWith("level", dots))) {
    stop("residuals() on a joint refit returns every row of its data and ",
         "takes no `level`. Column \"", object$group_var, "\" of ",
         "pull_brmsfit(object)$data names the level of each row.",
         call. = FALSE)
  }
  residuals.bayesnecfit(object, re_formula = re_formula, ndraws = ndraws,
                        draw_ids = draw_ids, summary = summary,
                        robust = robust, probs = probs, ...)
}

#' Refuse arguments that change what the residuals are taken from
#'
#' @param dots The names of the arguments passed in \code{...}.
#' @param n_dots The number of arguments passed in \code{...}.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @noRd
check_residual_args <- function(dots, n_dots) {
  dots <- as.character(dots)
  if (length(dots) < n_dots || any(!nzchar(dots))) {
    stop("Arguments passed through `...` to residuals() must be named.",
         call. = FALSE)
  }
  # R partially matches names after forwarding ..., so check their prefixes.
  matches <- function(arg) any(startsWith(arg, dots))
  if (matches("newdata")) {
    stop("residuals() is computed for the data the model was fitted to and ",
         "takes no `newdata`. For other data, subtract the Estimate column ",
         "of fitted(object, newdata = newdata) from the response.",
         call. = FALSE)
  }
  pars <- c("dpar", "nlpar")
  pars <- pars[vapply(pars, matches, logical(1))]
  if (length(pars) > 0) {
    stop("residuals() subtracts the expected response from the observed ",
         "response and takes no ", paste0("`", pars, "`", collapse = " or "),
         ".", call. = FALSE)
  }
  invisible(NULL)
}

#' Residuals at the rows of a brmsfit
#'
#' @param epred A draws-by-observation matrix of the expected response at
#' the rows of \code{fit$data}.
#' @param fit The \code{\link[brms]{brmsfit}} whose rows \code{epred}
#' describes.
#' @param summary,robust,probs As \code{residual_summary()} takes them.
#'
#' @return As \code{residual_summary()} returns.
#'
#' @importFrom brms get_y
#'
#' @noRd
residuals_from_fit <- function(epred, fit, summary, robust, probs) {
  y <- as.vector(get_y(fit))
  cens <- check_fit_cens(fit)
  censored <- if (is.null(cens)) logical(length(y)) else cens$code != 0L
  residual_summary(epred, y, censored, summary = summary, robust = robust,
                   probs = probs)
}

#' Subtract expected-response draws from the response and summarise them
#'
#' @param epred A draws-by-observation matrix of the expected response.
#' @param y The observed response, one value per column of \code{epred}.
#' @param censored A \code{\link[base]{logical}} vector, \code{TRUE} where the
#' response is censored.
#' @param summary,robust,probs As \code{summarise_epred()} takes them.
#'
#' @return The residual draws, or their summary, with \code{NA} for a
#' censored response.
#'
#' @importFrom chk chk_lgl chk_numeric
#'
#' @noRd
residual_summary <- function(epred, y, censored, summary, robust, probs) {
  chk_lgl(summary)
  chk_lgl(robust)
  chk_numeric(probs)
  if (length(y) != ncol(epred) || length(censored) != length(y)) {
    stop("The response has ", length(y), " values and the expected response ",
         ncol(epred), " columns, so the residuals cannot be computed.",
         call. = FALSE)
  }
  out <- t(y - t(epred))
  out[, censored] <- NA_real_
  if (!summary) {
    return(out)
  }
  # posterior_summary() refuses NA, so summarise the uncensored columns only.
  tab <- matrix(NA_real_, ncol(out), 2L + length(probs),
                dimnames = list(colnames(out),
                                c("Estimate", "Est.Error",
                                  paste0("Q", probs * 100))))
  keep <- !censored
  if (any(keep)) {
    tab[keep, ] <- summarise_epred(out[, keep, drop = FALSE], robust = robust,
                                   probs = probs)
  }
  tab
}
