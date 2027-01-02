#' Class \code{prebayesnecfit} for a fitted equation before its estimates are
#' calculated
#'
#' A \code{prebayesnecfit} contains the \code{\link[brms]{brmsfit}} of one
#' equation, the equation's name, the initial values used and the validated
#' \code{\link{bayesnecformula}}. Each element of \code{mod_fits} in a
#' \code{\link{bayesmanecfit}} is a \code{prebayesnecfit}, and
#' \code{\link{expand_nec}} calculates a \code{\link{bayesnecfit}} from one.
#'
#' @name prebayesnecfit-class
#' @aliases prebayesnecfit
#' @docType class
#'
#' @details See \code{methods(class = "prebayesnecfit")} for the available
#' methods.
#'
#' @slot fit The fitted model, of class \code{\link[brms]{brmsfit}}.
#' @slot model A \code{\link[base]{character}} string naming the fitted
#' equation.
#' @slot init A \code{\link[base]{list}} of the initial values used to fit the
#' equation.
#' @slot bayesnecformula An object of class \code{\link{bayesnecformula}} and
#' \code{\link[stats]{formula}}.
#' @slot call_args A \code{\link[base]{list}} of settings of the fitting call:
#' \code{model_survival}, the survival equation of a hurdle fit;
#' \code{control} and \code{seed}, as passed to \code{\link[brms]{brm}};
#' \code{prior}, the prior supplied by the user; \code{prior_type},
#' \code{asymptote_observed} and \code{predictor_scale}, the arguments the
#' default priors were built with; and \code{x_control}, the control
#' concentration. \code{model_survival} is \code{NULL} outside a hurdle fit,
#' and \code{control}, \code{seed}, \code{prior} and \code{x_control} are
#' \code{NULL} where the call did not supply them.
#' \code{\link{amend}} uses \code{model_survival}, \code{control} and
#' \code{seed} for an added equation, and \code{\link{refit_joint}} uses the
#' prior settings. A fit made by an earlier version of \pkg{bayesnec} may lack
#' this element, or have only \code{model_survival}, \code{control} and
#' \code{seed}, after \code{\link[=update.bnecfit]{update}} or
#' \code{\link{amend}}.
#' @slot retained_data An optional \code{\link[base]{data.frame}} of columns
#' of the supplied data that \code{\link{bnec}} kept for plotting.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecfit}},
#'   \code{\link{bayesmanecfit}},
#'   \code{\link{bayesnecformula}}
#'
NULL

#' Checks if argument is a \code{\link{prebayesnecfit}} object
#'
#' @param x An \R object
#' 
#' @return A \code{\link[base]{logical}} vector.
#'
#' @noRd
is_prebayesnecfit <- function(x) {
  inherits(x, "prebayesnecfit")
}


#' @param x An \R object
#' 
#' @return A \code{\link[base]{logical}} vector.
#'
#' @noRd
recover_prebayesnecfit <- function(x) {
  if (is_bayesnecfit(x)) {
    keep <- c("fit", "model", "init", "bayesnecformula")
    if (!is.null(x[["call_args"]])) {
      keep <- c(keep, "call_args")
    }
    if (!is.null(x[["retained_data"]])) {
      keep <- c(keep, "retained_data")
    }
    out <- allot_class(x[keep],
                       "prebayesnecfit")
    out <- list(out = out)
    names(out) <- out$out$model
    out
  } else if (is_bayesmanecfit(x)) {
    retained_data <- x[["retained_data"]]
    for (i in seq_along(x$mod_fits)) {
      x$mod_fits[[i]] <- allot_class(x$mod_fits[[i]], "prebayesnecfit")
      if (!is.null(retained_data)) {
        x$mod_fits[[i]]$retained_data <- retained_data
      }
    }
    x$mod_fits
  } else {
    stop("Objects must be either of class bayesnecfit or bayesmanecfit.")
  }
}
