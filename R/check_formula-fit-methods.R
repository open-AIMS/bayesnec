#' Check the formulas stored in a fitted object
#'
#' Runs \code{\link{check_formula}} on each formula stored in a fitted object,
#' against the data it was fitted to or against supplied data. The result has
#' the structure that \code{\link[=formula.bayesnecfit]{formula}} returns for the
#' class.
#'
#' @param formula A fitted \code{bayesnecfit}, \code{bayesmanecfit},
#' \code{bayesnecgroupfit}, \code{bayesnechurdlefit} or
#' \code{bayesnecjointfit}.
#' @param data An optional data frame to check every stored formula against.
#' Where it is omitted, each formula is checked against the data it was fitted
#' to. For a hurdle fit, supply the original response data: the method takes
#' the rows with a positive response for the growth component and adds the
#' \code{.alive} column for the survival component.
#' @param ... Further arguments to \code{\link{check_formula}}, such as
#' \code{run_par_checks}.
#' @return The validated \code{\link{bayesnecformula}} for a single fit, or a
#' list of them named by equation, level or component for the other classes.
#' @method check_formula bayesnecfit
#' @export
check_formula.bayesnecfit <- function(formula, data, ...) {
  if (missing(data)) data <- formula$fit$data
  check_formula(stats::formula(formula), data, ...)
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesmanecfit
#' @export
check_formula.bayesmanecfit <- function(formula, data, ...) {
  supplied <- !missing(data)
  lapply(formula$mod_fits, function(fit) {
    fit_data <- if (supplied) data else fit$fit$data
    check_formula(fit$bayesnecformula, fit_data, ...)
  })
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnecgroupfit
#' @export
check_formula.bayesnecgroupfit <- function(formula, data, ...) {
  if (missing(data)) {
    lapply(formula$fits, check_formula, ...)
  } else {
    lapply(formula$fits, check_formula, data = data, ...)
  }
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnechurdlefit
#' @export
check_formula.bayesnechurdlefit <- function(formula, data, ...) {
  if (missing(data)) {
    list(growth = check_formula(formula$growth, ...),
         survival = check_formula(formula$survival, ...))
  } else {
    if (!formula$y_var %in% names(data)) {
      stop("The response variable \"", formula$y_var,
           "\" is not a column in \"data\".", call. = FALSE)
    }
    y <- data[[formula$y_var]]
    check_hurdle_response(y, formula$y_var)
    growth_data <- data[y > 0, , drop = FALSE]
    survival_data <- data
    survival_data[[".alive"]] <- as.integer(y > 0)
    list(growth = check_formula(formula$growth, data = growth_data, ...),
         survival = check_formula(formula$survival,
                                  data = survival_data, ...))
  }
}

#' @rdname check_formula.bayesnecfit
#' @method check_formula bayesnecjointfit
#' @export
check_formula.bayesnecjointfit <- function(formula, data, ...) {
  if (missing(data)) data <- formula$data
  lapply(stats::formula(formula), check_formula, data = data, ...)
}
