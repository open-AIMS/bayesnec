#' Check formulas stored in fitted objects
#'
#' Run \code{check_formula()} on each stored formula against the data used to
#' fit it. The result follows the structure returned by \code{formula()} for
#' the fit class.
#'
#' @param formula A fitted \code{bayesnecfit}, \code{bayesmanecfit},
#' \code{bayesnecgroupfit}, \code{bayesnechurdlefit} or
#' \code{bayesnecjointfit}.
#' @param ... Further checks, such as \code{run_par_checks}, passed to the
#' formula method.
#' @return The validated \code{bayesnecformula} for a single fit, or a named
#' list by equation, level or component for the other fit classes.
#' @method check_formula bayesnecfit
#' @export
check_formula.bayesnecfit <- function(formula, ...) {
  check_formula(stats::formula(formula), formula$fit$data, ...)
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesmanecfit
#' @export
check_formula.bayesmanecfit <- function(formula, ...) {
  lapply(formula$mod_fits, function(fit) {
    check_formula(fit$bayesnecformula, fit$fit$data, ...)
  })
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnecgroupfit
#' @export
check_formula.bayesnecgroupfit <- function(formula, ...) {
  lapply(formula$fits, check_formula, ...)
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnechurdlefit
#' @export
check_formula.bayesnechurdlefit <- function(formula, ...) {
  list(growth = check_formula(formula$growth, ...),
       survival = check_formula(formula$survival, ...))
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnecjointfit
#' @export
check_formula.bayesnecjointfit <- function(formula, ...) {
  lapply(stats::formula(formula), check_formula, data = formula$data, ...)
}
