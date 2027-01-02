#' A grid of predictor values for predictions
#'
#' Builds a data frame of predictor values spanning the data, or a supplied
#' range, for use as \code{newdata} in \code{\link{posterior_epred}},
#' \code{\link{posterior_predict}}, \code{\link{fitted}} and
#' \code{\link{predict}}.
#'
#' @param x An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} as returned by \code{\link{bnec}}, or of class
#' \code{\link{bayesnecjointfit}} as returned by \code{\link{refit_joint}}.
#' @param resolution A \code{\link[base]{numeric}} vector of length 1 giving
#' the number of predictor values. Defaults to 100.
#' @param x_range A \code{\link[base]{numeric}} vector of length 2 giving the
#' range of predictor values, on the scale of the predictor column in the
#' data. The default, \code{NA}, spans the data, starting from the control
#' concentration where one was supplied (\code{x_control} in
#' \code{\link{bnec}}).
#' @param ... Class-specific arguments, including \code{level} for a
#' \code{bayesnecgroupfit}.
#'
#' @return A \code{\link[base]{data.frame}} containing the predictor column.
#' For a \code{binomial} or \code{beta_binomial} family the trials column is 1,
#' and with a \code{rate()} term the denominator is 1, so that predictions are
#' proportions or rates. Single-equation fits, model sets and hurdle fits give
#' \code{resolution} rows; the grid of a model set is built from its first
#' equation. A \code{bayesnecjointfit} gives \code{resolution} rows per level,
#' with the level varying slowest. A \code{bayesnecgroupfit} gives one grid per
#' level, as a data frame with a leading \code{level} column where the grids
#' have the same columns, or as a named list otherwise. Selecting one level of
#' a grouped fit gives one data frame.
#'
#' Where the formula has a \code{disp(~...)} term naming a column other than
#' the predictor, the data frame contains that column at one fixed value, the
#' first level of a factor or the median of a numeric column, and names it in
#' the attribute \code{"bnec_disp_placeholders"}. The expected response does
#' not depend on that value. \code{\link{posterior_predict}} and
#' \code{\link{predict}} treat such a column as a placeholder, and replace it
#' for each posterior draw with the value in a row of the fitted data; see
#' \code{\link{posterior_predict}}. A column whose values have been changed
#' from the placeholder is used as given.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' # A grid with a chosen resolution and range
#' newdata <- bnec_newdata(nec4param, resolution = 200, x_range = c(0, 4))
#' nrow(newdata) == 200
#' all(range(newdata$x) == c(0, 4))
#' newdata2 <- bnec_newdata(manec_example) # default size
#' nrow(newdata2) == 100
#' }
#' 
#' @export
bnec_newdata <- function(x, resolution = 100, x_range = NA, ...) {
  UseMethod("bnec_newdata")
}

#' bnec_newdata.bayesnecfit
#' 
#' Create a dataset for predictions
#'
#' @inheritParams bnec_newdata
#' @inherit bnec_newdata description return examples
#' 
#' @importFrom stats model.frame
#' @noRd
#' @export
bnec_newdata.bayesnecfit <- function(x, resolution = 100, x_range = NA,
                                     ...) {
  check_unused_dots(list(...), "bnec_newdata")
  check_args_newdata(resolution, x_range)
  # Delegate, so that this, expand_nec() and posterior_on_grid() build the
  # same grid.
  prediction_grid(x$fit, x$bayesnecformula, x_range = x_range,
                  resolution = resolution,
                  x_control = recorded_x_control(x))$newdata
}

#' bnec_newdata.bayesmanecfit
#' 
#' Create a dataset for predictions
#'
#' @inheritParams bnec_newdata
#' @inherit bnec_newdata description return examples
#' @noRd
#' @export
bnec_newdata.bayesmanecfit <- function(x, resolution = 100, x_range = NA,
                                       ...) {
  check_unused_dots(list(...), "bnec_newdata")
  model_set <- names(x$mod_fits)
  bayesnecfit_x <- pull_out(x, model = model_set[1]) |>
    suppressMessages()
  bnec_newdata(bayesnecfit_x, resolution, x_range)
}
