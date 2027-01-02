#' Explain an unsupported fit-class method
#'
#' @param generic The generic name.
#' @param object The supplied fit.
#' @param ... Text describing a supported alternative.
#' @return Never returns; raises a class-specific error.
#' @noRd
refuse_fit_method <- function(generic, object, ...) {
  stop(generic, "() is unavailable for class ", class(object)[1], ". ",
       ..., call. = FALSE)
}

#' @rdname compare_posterior
#' @method compare_posterior bayesnecfit
#' @export
compare_posterior.bayesnecfit <- function(x, ...) {
  if (is_hurdle_family(x$fit$family)) {
    return(compare_joint_hurdle(x, ...))
  }
  refuse_fit_method("compare_posterior", x,
                    "Pass a named list of fits to compare_posterior().")
}

#' @rdname compare_posterior
#' @method compare_posterior bayesmanecfit
#' @export
compare_posterior.bayesmanecfit <- function(x, ...) {
  equations <- names(x$mod_fits)
  fits <- lapply(equations, function(model) pull_equation(x, model))
  names(fits) <- equations
  compare_posterior(fits, ...)
}

#' @rdname compare_posterior
#' @method compare_posterior bayesnechurdlefit
#' @export
compare_posterior.bayesnechurdlefit <- function(x, comparison = "n(s)ec", ...) {
  check_comparison_choice(comparison,
                          c("nec", "n(s)ec", "nsec", "ecx", "fitted"))
  if (identical(comparison, "fitted")) {
    stop("comparison = \"fitted\" cannot contrast hurdle growth and",
         " survival: the mean growth of survivors and the probability of",
         " survival use different response scales.", call. = FALSE)
  }
  compare_posterior(list(growth = x$growth, survival = x$survival),
                    comparison = comparison, ...)
}

#' Joint refit of a fit that has no levels or components
#'
#' \code{\link{refit_joint}} refits a \code{\link{bayesnecgroupfit}} or a
#' \code{\link{bayesnechurdlefit}}. These methods stop with an error naming
#' what to use instead.
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnecjointfit}}.
#' @param ... Not used.
#' @return None; each method stops with an error. For a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, the message
#' asks for a fit from \code{\link{bnec}} with \code{factorise = TRUE}.
#' @method refit_joint bayesnecfit
#' @export
refit_joint.bayesnecfit <- function(object, ...) {
  refuse_fit_method("refit_joint", object,
                    "Use a bayesnecgroupfit or a bayesnechurdlefit, from",
                    " bnec(..., factorise = TRUE).")
}

#' @rdname refit_joint.bayesnecfit
#' @method refit_joint bayesmanecfit
#' @export
refit_joint.bayesmanecfit <- function(object, ...) {
  refuse_fit_method("refit_joint", object,
                    "Use a bayesnecgroupfit or a bayesnechurdlefit, from",
                    " bnec(..., factorise = TRUE).")
}

#' @rdname refit_joint.bayesnecfit
#' @return For a \code{\link{bayesnecjointfit}}, the message asks for
#' \code{update()} to refit it.
#' @method refit_joint bayesnecjointfit
#' @export
refit_joint.bayesnecjointfit <- function(object, ...) {
  refuse_fit_method("refit_joint", object,
                    "Use update() to refit an existing joint fit.")
}

#' Combining a joint refit with other fits
#'
#' \code{c()} and \code{+} stop with an error on a
#' \code{\link{bayesnecjointfit}}, because each level of a joint fit has
#' one equation and the fit is not a model set. To compare equations, fit
#' the candidate sets with \code{\link{bnec}} and \code{factorise = TRUE}.
#' To fit other equations jointly, name them in \code{crf()} of the formula
#' given to \code{\link{bnec}} or \code{\link{refit_joint}}.
#'
#' @param x An object of class \code{\link{bayesnecjointfit}}.
#' @param ... Other fits.
#' @return None; each method stops with an error.
#' @method c bayesnecjointfit
#' @export
c.bayesnecjointfit <- function(x, ...) {
  refuse_joint_combination(x)
}

#' @noRd
refuse_joint_combination <- function(x, generic = "c") {
  refuse_fit_method(generic, x,
                    "A joint fit cannot join a set. Fit candidate sets",
                    " with bnec(..., factorise = TRUE). To fit other",
                    " equations jointly, name them in crf() of the formula",
                    " given to bnec() or refit_joint().")
}

#' Percent effect at the NSEC of a single fit or model set
#'
#' The methods of \code{\link{ecnsec}} for a \code{\link{bayesnecfit}} and a
#' \code{\link{bayesmanecfit}}. See \code{\link{ecnsec}} for the arguments
#' and the method.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param ... Arguments of \code{\link{ecnsec}}.
#' @return A percentage summary or, with \code{posterior = TRUE}, one
#' percentage per posterior draw. For a \code{\link{bayesmanecfit}}, the
#' draws are taken from each equation in numbers proportional to its model
#' weight.
#' @method ecnsec bayesnecfit
#' @export
ecnsec.bayesnecfit <- function(object, ...) ecnsec.bnecfit(object, ...)

#' @rdname ecnsec.bayesnecfit
#' @method ecnsec bayesmanecfit
#' @export
ecnsec.bayesmanecfit <- function(object, ...) ecnsec.bnecfit(object, ...)

#' Exceedance probabilities of a single fit, model set or hurdle fit
#'
#' The methods of \code{\link{exceedance}} for a \code{\link{bayesnecfit}}, a
#' \code{\link{bayesmanecfit}} and a \code{\link{bayesnechurdlefit}}. See
#' \code{\link{exceedance}} for the arguments and the method.
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}}.
#' @param ... Arguments of \code{\link{exceedance}}, including
#' \code{threshold}.
#' @return A \code{\link[base]{data.frame}} with one row, or one row per level
#' of a group-level term read with \code{pool = "none"}, as described in
#' \code{\link{exceedance}}. For a \code{\link{bayesnechurdlefit}}, the
#' estimate compared is that of the curve selected by \code{which}, passed
#' in \code{...}, and by default of the combined curve.
#' @method exceedance bayesnecfit
#' @export
exceedance.bayesnecfit <- function(object, ...) exceedance.bnecfit(object, ...)

#' @rdname exceedance.bayesnecfit
#' @method exceedance bayesmanecfit
#' @export
exceedance.bayesmanecfit <- function(object, ...) {
  exceedance.bnecfit(object, ...)
}

#' @rdname exceedance.bayesnecfit
#' @method exceedance bayesnechurdlefit
#' @export
exceedance.bayesnechurdlefit <- function(object, ...) {
  exceedance.bnecfit(object, ...)
}

#' Failed models of a single fit, model set or joint refit
#'
#' The methods of \code{\link{failed_models}} for a
#' \code{\link{bayesnecfit}}, a \code{\link{bayesmanecfit}} and a
#' \code{\link{bayesnecjointfit}}. See \code{\link{failed_models}}.
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnecjointfit}}.
#' @param ... Not used.
#' @return An object of class \code{bnecfailures}, a named
#' \code{\link[base]{list}} of the models that failed to fit, empty where
#' every model fitted. A joint refit that fails stops with an error, so its
#' record is always empty.
#' @method failed_models bayesnecfit
#' @export
failed_models.bayesnecfit <- function(object, ...) {
  failed_models.bnecfit(object, ...)
}

#' @rdname failed_models.bayesnecfit
#' @method failed_models bayesmanecfit
#' @export
failed_models.bayesmanecfit <- function(object, ...) {
  failed_models.bnecfit(object, ...)
}

#' @rdname failed_models.bayesnecfit
#' @method failed_models bayesnecjointfit
#' @export
failed_models.bayesnecjointfit <- function(object, ...) {
  failed_models.bnecfit(object, ...)
}

#' Dispatch addition across the supported fit classes
#'
#' All concrete fit classes share this function object so that R's Ops
#' dispatch reaches a class-specific refusal for a mixed pair.
#' @param e1,e2 Fits to combine.
#' @return A combined fit, or a class-specific error for an invalid pair.
#' @noRd
fit_add_dispatch <- function(e1, e2) {
  # Share one function across the fit classes so Ops dispatch does not warn
  # about incompatible methods for a mixed pair.
  if (inherits(e1, "bayesnecjointfit") ||
      inherits(e2, "bayesnecjointfit")) {
    joint <- if (inherits(e1, "bayesnecjointfit")) e1 else e2
    return(refuse_joint_combination(joint, "+"))
  }
  if (inherits(e1, "bayesnecgroupfit") ||
      inherits(e2, "bayesnecgroupfit")) {
    if (!inherits(e1, "bayesnecgroupfit") ||
        !inherits(e2, "bayesnecgroupfit")) {
      other <- if (inherits(e1, "bayesnecgroupfit")) e2 else e1
      stop("+ cannot combine bayesnecgroupfit with class ", class(other)[1],
           ". Combine two grouped fits with the same levels and data.",
           call. = FALSE)
    }
    return(c.bayesnecgroupfit(e1, e2))
  }
  if (inherits(e1, "bayesnechurdlefit") ||
      inherits(e2, "bayesnechurdlefit")) {
    if (!inherits(e1, "bayesnechurdlefit") ||
        !inherits(e2, "bayesnechurdlefit")) {
      other <- if (inherits(e1, "bayesnechurdlefit")) e2 else e1
      stop("+ cannot combine bayesnechurdlefit with class ",
           class(other)[1], ". Combine two hurdle fits instead.",
           call. = FALSE)
    }
    return(c.bayesnechurdlefit(e1, e2))
  }
  add_bnec_fits(e1, e2)
}

#' Add a single fit or model set to another
#'
#' \code{e1 + e2} combines two single fits or model sets fitted to the same
#' data, as \code{\link{c.bayesnecfit}} does. See \code{\link{+.bnecfit}} for
#' examples. A grouped fit, hurdle fit or joint refit on either side is
#' refused.
#'
#' @param e1,e2 Objects of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @return A \code{\link{bayesnecfit}} where one distinct equation remains, or
#' a \code{\link{bayesmanecfit}} otherwise.
#' @method + bayesnecfit
#' @export
`+.bayesnecfit` <- fit_add_dispatch

#' @rdname plus-.bayesnecfit
#' @method + bayesmanecfit
#' @export
`+.bayesmanecfit` <- fit_add_dispatch

#' Combine two hurdle fits
#'
#' \code{e1 + e2} combines the growth components with each other and the
#' survival components with each other, as
#' \code{\link{c.bayesnechurdlefit}} does. An object of another class on
#' either side is refused.
#'
#' @param e1,e2 Objects of class \code{\link{bayesnechurdlefit}} with the
#' same response variable.
#' @return An object of class \code{\link{bayesnechurdlefit}}.
#' @method + bayesnechurdlefit
#' @export
`+.bayesnechurdlefit` <- fit_add_dispatch

#' Combine two grouped fits level by level
#'
#' \code{e1 + e2} combines the fits at each level, as
#' \code{\link{c.bayesnecgroupfit}} does. An object of another class on
#' either side is refused.
#'
#' @param e1,e2 Objects of class \code{\link{bayesnecgroupfit}} fitted to the
#' same data, with the same levels.
#' @return A \code{\link{bayesnecgroupfit}} whose fit at each level is the
#' combined model set.
#' @method + bayesnecgroupfit
#' @export
`+.bayesnecgroupfit` <- fit_add_dispatch

#' @rdname c.bayesnecjointfit
#' @param e1,e2 Fits to combine, at least one of class
#' \code{\link{bayesnecjointfit}}.
#' @method + bayesnecjointfit
#' @export
`+.bayesnecjointfit` <- fit_add_dispatch
