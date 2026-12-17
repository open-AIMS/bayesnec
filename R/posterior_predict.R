#' Posterior predictive draws of new observations
#'
#' Returns draws from the posterior predictive distribution of a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, computed by
#' \code{\link[brms]{posterior_predict}}. For a model set, the draws of each
#' equation are combined in proportion to its model weight, using the draw
#' index stored with the set (\code{w_draw_index} in
#' \code{\link{bayesmanecfit}}). The simulated observations vary between calls
#' unless a seed is set with \code{\link[base]{set.seed}}.
#'
#' @name posterior_predict
#' @order 1
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param newdata An optional \code{\link[base]{data.frame}} to predict over.
#' Where it is \code{NULL}, the default, predictions are made for the fitted
#' rows, each with its own values. See Details for a fit whose formula has a
#' \code{disp(~...)} term naming a column other than the predictor.
#' @param ... Further arguments to \code{\link[brms]{posterior_predict}}.
#'
#' @details A \code{disp(~z)} term, with \code{z} a column other than the
#' predictor, models the dispersion parameter on \code{z}, so a
#' \code{newdata} must contain \code{z}, and one without it is refused with a
#' message naming the column. \code{\link{bnec_newdata}} writes such a column
#' at one fixed value, the first level of a factor or the median of a numeric
#' column, and marks it as a placeholder. Given such a \code{newdata}, each
#' posterior draw takes the value of \code{z}, or the values of every column
#' the term names, from a row sampled at random from the fitted data, so the
#' predictions describe a new observation from the mix of \code{z} in the
#' design. The sampling uses the session's random number stream, so
#' \code{\link[base]{set.seed}} before the call reproduces it. A
#' \code{newdata} whose \code{z} column is not marked, or whose marked values
#' have been changed from the placeholder, is used as given. To predict for
#' one value of \code{z}, set it in a grid from \code{bnec_newdata()}.
#'
#' @return A matrix with one row per posterior draw and one column per row of
#' \code{newdata}, or of the fitted data.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' # Draws for the fitted rows
#' posterior_predict(manec_example)
#' # Provide user-specified `newdata`
#' nd_ <- data.frame(x = seq(0, 3, length.out = 200))
#' ppreds <- posterior_predict(manec_example, ecx_val = 50, newdata = nd_,
#'                             make_newdata = FALSE)
#' ncol(ppreds) == 200 # columns are rows of nd_, rows are posterior draws
#' # Posterior predictions for raw input data
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' preds <- posterior_predict(nec4param, make_newdata = FALSE)
#' x <- pull_brmsfit(nec4param)$data$x
#' plot(sort(x), preds[1, order(x)], type = "l", col = alpha("black", 0.1),
#'      ylim = c(-8, 5))
#' for (i in seq_len(nrow(preds))[-1]) {
#'   lines(sort(x), preds[i, order(x)], type = "l", col = alpha("black", 0.1))
#' }
#' }
NULL

#' @rdname posterior_predict
#' @order 2
#'
#' @method posterior_predict bayesnecfit
#'
#' @inherit posterior_predict description return examples
#'
#' @importFrom brms posterior_predict
#'
#' @export
posterior_predict.bayesnecfit <- function(object, newdata = NULL, ...) {
  disp_posterior_predict(pull_brmsfit(object), object$bayesnecformula,
                         newdata = newdata, ...)
}

#' @rdname posterior_predict
#' @order 3
#'
#' @method posterior_predict bayesmanecfit
#'
#' @inherit posterior_predict description return examples
#'
#' @importFrom brms posterior_predict
#'
#' @export
posterior_predict.bayesmanecfit <- function(object, newdata = NULL, ...) {
  mod_fits <- object$mod_fits
  model_set <- names(mod_fits)
  pred_list <- lapply(mod_fits, function(x, ...) {
    disp_posterior_predict(x$fit, x$bayesnecformula, newdata = newdata, ...)
  }, ...)
  sample_size <- min(sapply(pred_list, nrow))
  # Use the index stored when the object was built, so that the weighting is
  # the same on every call. The simulated readings still vary, as they do for
  # a single brmsfit.
  draw_index <- pull_draw_index(object, model_set, sample_size,
                                draw_counts = vapply(pred_list, nrow, integer(1)))
  do_wrapper(model_set, w_pred_list_calc, pred_list, draw_index, fct = "rbind")
}

#' Refuse a newdata that lacks a column a disp(~...) term names
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param newdata A \code{\link[base]{data.frame}}, or \code{NULL}.
#'
#' @details Raised before \pkg{brms} sees \code{newdata}, whose error names
#' neither the term nor the remedy. A user's \code{newdata} is used as given,
#' never filled in.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @noRd
check_newdata_disp <- function(formula, newdata) {
  if (is.null(newdata)) {
    return(invisible(NULL))
  }
  absent <- setdiff(disp_covariates(formula), names(newdata))
  if (length(absent) == 0) {
    return(invisible(NULL))
  }
  one <- length(absent) == 1
  stop("`newdata` has no column ",
       paste0("\"", absent, "\"", collapse = ", "),
       ", which the disp() term of this fit names. brms computes the",
       " dispersion parameter on every row of `newdata`, for the expected",
       " response as well as for predicted readings, so ",
       if (one) "the column is" else "the columns are", " required. Add ",
       if (one) "it" else "them", " at the values to predict for, or build",
       " `newdata` with bnec_newdata(), which marks ",
       if (one) "it" else "them", " as a placeholder that posterior_predict()",
       " and predict() replace with values drawn from the fitted data.",
       call. = FALSE)
}

#' The marked disp(~...) columns of a newdata that still hold the placeholder
#'
#' @param newdata A \code{\link[base]{data.frame}}.
#' @param formula The \code{\link{bayesnecformula}} of the fit.
#' @param data The data the fit was made from, \code{fit$data}.
#'
#' @details A column is resolved by draws only where it is named in the
#' \code{"bnec_disp_placeholders"} attribute, is a \code{disp(~...)} column of
#' this fit, and still holds on every row the value \code{disp_fixed_value()}
#' gives it. The attribute survives assignment to a column, so a value the
#' user has set is used as given rather than replaced by draws.
#'
#' @return A \code{\link[base]{character}} vector, possibly empty.
#'
#' @noRd
disp_placeholder_columns <- function(newdata, formula, data) {
  marked <- intersect(attr(newdata, "bnec_disp_placeholders"),
                      disp_covariates(formula))
  unchanged <- vapply(marked, function(v) {
    fixed <- disp_fixed_value(data[[v]])
    same <- if (is.numeric(fixed)) {
      newdata[[v]] == fixed
    } else {
      as.character(newdata[[v]]) == as.character(fixed)
    }
    isTRUE(all(same))
  }, logical(1))
  marked[unchanged]
}

#' Predicted readings from one brmsfit, with disp(~...) placeholders resolved
#'
#' @param fit An object of class \code{\link[brms]{brmsfit}}.
#' @param formula The \code{\link{bayesnecformula}} it was fitted with.
#' @param newdata A \code{\link[base]{data.frame}}, or \code{NULL}.
#' @param ... Further arguments to \code{\link[brms]{posterior_predict}}.
#'
#' @details Without \code{newdata}, or with one that marks no placeholder, the
#' call is passed to \pkg{brms} unchanged.
#'
#' @return A \code{\link[base]{matrix}} of draws by rows of \code{newdata}.
#'
#' @importFrom brms posterior_predict
#'
#' @noRd
disp_posterior_predict <- function(fit, formula, newdata = NULL, ...) {
  if (is.null(newdata)) {
    return(posterior_predict(fit, ...))
  }
  check_newdata_disp(formula, newdata)
  marked <- disp_placeholder_columns(newdata, formula, fit$data)
  if (length(marked) == 0) {
    return(posterior_predict(fit, newdata = newdata, ...))
  }
  disp_marginal_draws(fit, newdata, marked, ...)$draws
}

#' The predict() counterpart of disp_posterior_predict()
#'
#' @inheritParams disp_posterior_predict
#' @param ... Further arguments to \code{\link[brms]{predict.brmsfit}}.
#'
#' @details Resolved draws are summarised as \code{\link[brms]{predict.brmsfit}}
#' summarises its own, with the same defaults, so the result has the same form.
#'
#' @return See \code{?brms::predict.brmsfit}.
#'
#' @importFrom brms posterior_summary
#' @importFrom stats predict
#'
#' @noRd
disp_predict <- function(fit, formula, newdata = NULL, ...) {
  if (is.null(newdata)) {
    return(predict(fit, ...))
  }
  check_newdata_disp(formula, newdata)
  marked <- disp_placeholder_columns(newdata, formula, fit$data)
  if (length(marked) == 0) {
    return(predict(fit, newdata = newdata, ...))
  }
  dots <- list(...)
  summary <- if (is.null(dots[["summary"]])) TRUE else dots[["summary"]]
  robust <- if (is.null(dots[["robust"]])) FALSE else dots[["robust"]]
  probs <- if (is.null(dots[["probs"]])) c(0.025, 0.975) else dots[["probs"]]
  dots[c("summary", "robust", "probs")] <- NULL
  draws <- do.call(disp_marginal_draws,
                   c(list(fit, newdata, marked), dots))$draws
  if (!isTRUE(summary)) {
    return(draws)
  }
  posterior_summary(draws, probs = probs, robust = robust)
}

#' Predicted readings marginalised over the fitted values of disp(~...) columns
#'
#' @param fit An object of class \code{\link[brms]{brmsfit}}.
#' @param newdata The grid, holding each column in \code{columns} at a
#' placeholder value.
#' @param columns The placeholder columns to resolve.
#' @param ndraws,draw_ids The posterior draws to predict for, as
#' \code{\link[brms]{posterior_predict}} takes them.
#' @param ... Further arguments to \code{\link[brms]{posterior_predict}}.
#'
#' @details Each posterior draw is paired with one row of the fitted data,
#' sampled with replacement and equal probability, and that row's values of
#' \code{columns} are put on the whole grid for that draw. Across draws the
#' values occur in the proportions the design holds; a \code{weights()} term
#' does not enter.
#'
#' @return A \code{\link[base]{list}} of \code{draws}, the matrix of draws by
#' grid rows, in increasing order of draw, as \pkg{brms} orders its own; and
#' \code{rows}, the row of the fitted data each draw was paired with.
#'
#' @importFrom brms posterior_predict ndraws
#'
#' @noRd
disp_marginal_draws <- function(fit, newdata, columns, ndraws = NULL,
                                draw_ids = NULL, ...) {
  # Sample a row per draw rather than fix one value or average over rows: a
  # fixed value gives the spread at that value alone, and averaging would not
  # return one reading per draw as posterior_predict() does.
  #
  # Call brms once per distinct value, with that value's draw_ids. Stacking
  # the grid once per value would hold draws x grid x values at once.
  #
  # The rows come from the session's stream, not a stored seed: like the
  # readings posterior_predict() simulates, they are drawn afresh on each call,
  # and set.seed() before the call reproduces both.
  if (is.null(draw_ids)) {
    n_total <- ndraws(fit)
    if (is.null(ndraws)) {
      draw_ids <- seq_len(n_total)
    } else {
      if (ndraws < 1 || ndraws > n_total) {
        stop("Argument 'ndraws' should be between 1 and the maximum number",
             " of draws (", n_total, ").", call. = FALSE)
      }
      draw_ids <- sample.int(n_total, ndraws)
    }
  }
  # brms returns a draw_ids call's draws in increasing order, so sort the ids
  # for the groups to be reassembled correctly.
  draw_ids <- sort(as.integer(draw_ids))
  obs <- fit$data[, columns, drop = FALSE]
  rows <- sample.int(nrow(obs), length(draw_ids), replace = TRUE)
  # Key rows by integer value IDs. Pasting the values themselves could merge
  # distinct tuples that contain the separator, and match() separates doubles
  # that print alike.
  key <- do.call(paste, c(lapply(obs, function(col) {
    match(col, unique(col))
  }), sep = ":"))
  value_row <- match(key, key)[rows]
  out <- matrix(NA, nrow = length(draw_ids), ncol = nrow(newdata))
  for (v in sort(unique(value_row))) {
    sel <- which(value_row == v)
    nd <- newdata
    for (col in columns) {
      nd[[col]] <- obs[[col]][v]
    }
    out[sel, ] <- posterior_predict(fit, newdata = nd,
                                    draw_ids = draw_ids[sel], ...)
  }
  list(draws = out, rows = rows)
}
