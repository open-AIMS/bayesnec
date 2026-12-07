#' Curve priors built on the data of each grouped level
#'
#' @param level_spec The grouped joint model specification.
#' @param family The response family.
#' @param predictor,response The checked model-frame values.
#' @param prior_type,asymptote_observed,predictor_scale,x_control,
#'   x_control_fitted Arguments used to build the original priors.
#' @return A named list of prior sets, one per level.
#' @noRd
joint_level_priors <- function(level_spec, family, predictor, response,
                               prior_type, asymptote_observed,
                               predictor_scale, x_control,
                               x_control_fitted) {
  if (length(level_spec$groups) != length(predictor) ||
      length(response) != length(predictor)) {
    stop("The joint model frame cannot be aligned with grouped levels.",
         call. = FALSE)
  }
  out <- lapply(level_spec$levels, function(level) {
    rows <- which(level_spec$groups == level)
    model <- level_spec$models[[level]]
    defaults <- define_prior(
      model, family, predictor[rows], response[rows],
      prior_type = prior_type, asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted)
    supplied <- validate_priors(level_spec$source_priors[[level]], model)
    if (is.null(supplied)) return(defaults)
    fill_missing_priors(supplied, defaults, model)
  })
  names(out) <- level_spec$levels
  out
}

#' Effective prior row for one curve parameter in a separate fit
#' @param priors The level's applied or reconstructed priors.
#' @param nlpar The curve parameter name.
#' @return A one-row data frame.
#' @noRd
joint_curve_prior_row <- function(priors, nlpar) {
  p <- blank_bounds_to_na(as.data.frame(priors))
  p <- p[p$class == "b" & p$nlpar == nlpar & !nzchar(p$dpar) &
           nzchar(p$prior) & p$coef %in% c("", "Intercept"), , drop = FALSE]
  if (!nrow(p)) {
    stop("No prior was built for joint curve parameter ", nlpar, ".",
         call. = FALSE)
  }
  intercept <- which(p$coef == "Intercept")
  p[if (length(intercept)) intercept[[1]] else 1L, , drop = FALSE]
}

#' The bounds of one vector containing all levels' coefficients
#' @param rows One effective prior row per level.
#' @return A named numeric vector; NA means no bound on that side.
#' @noRd
joint_union_bounds <- function(rows) {
  bounds <- vapply(c("lb", "ub"), function(side) {
    values <- vapply(rows, function(row) {
      suppressWarnings(as.numeric(row[[side]][[1]]))
    }, numeric(1))
    if (anyNA(values)) return(NA_real_)
    if (side == "lb") min(values) else max(values)
  }, numeric(1))
  bounds
}

#' Add one brms prior row, preserving its prior class
#' @param priors An existing brmsprior or NULL.
#' @param value A prior distribution string.
#' @param ... Arguments to brms::prior_string().
#' @return A brmsprior.
#' @noRd
joint_add_prior <- function(priors, value, ...) {
  row <- brms::prior_string(value, ...)
  if (is.null(priors) || nrow(priors) == 0L) row else priors + row
}
