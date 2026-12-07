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

#' @noRd
joint_recorded_prior <- function(object, model) {
  fit <- if (is_bayesmanecfit(object)) {
    if (model %in% names(object$mod_fits)) object$mod_fits[[model]]
    else object$mod_fits[[1]]
  } else object
  fit$call_args$prior
}

#' @noRd
joint_recorded_disp_prior <- function(object, model, family) {
  fit <- if (is_bayesmanecfit(object)) {
    selected <- if (model %in% names(object$mod_fits)) model else
      names(object$mod_fits)[[1]]
    object$mod_fits[[selected]]$fit
  } else pull_brmsfit(object)
  if (is.null(fit$prior)) return(NULL)
  p <- blank_bounds_to_na(as.data.frame(fit$prior))
  p <- p[p$class == disp_dpar(family) & nzchar(p$prior), , drop = FALSE]
  if (!nrow(p)) return(NULL)
  p[1L, , drop = FALSE]
}

#' @noRd
joint_hurdle_priors <- function(priors, source, family, predictor, response,
                                prior_type, asymptote_observed,
                                predictor_scale, x_control,
                                x_control_fitted, tested_range,
                                user_prior = NULL, brms_formula = NULL,
                                model_data = NULL, group_spec = NULL) {
  parts <- split_hurdle_response(predictor, response)
  dpar <- hurdle_dpar(family)
  if (is.null(tested_range)) {
    tested_range <- range(predictor[is.finite(predictor)])
  }
  models <- source$models
  per_block <- list(
    growth = define_prior(
      models[["growth"]], hurdle_mu_family(family), parts$mu$x,
      parts$mu$y, prior_type = prior_type,
      asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted, tested_range = tested_range,
      group_spec = group_spec),
    survival = define_prior(
      models[["survival"]], brms::bernoulli(link = "identity"),
      parts$hu$x, parts$hu$y, prior_type = prior_type,
      asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted)
  )
  user_df <- if (is.null(user_prior)) NULL else as.data.frame(user_prior)
  for (block in names(per_block)) {
    model <- models[[block]]
    applied <- source$fits[[block]]$prior
    if (isTRUE(source$reuse_applied_prior) && !is.null(applied)) {
      per_block[[block]] <- applied
    } else {
      supplied <- validate_priors(source$source_priors[[block]], model)
      if (!is.null(supplied)) {
        per_block[[block]] <- fill_missing_priors(
          supplied, per_block[[block]], model)
      }
    }
    for (name in names(get(paste0("bf_", model))[[2]])) {
      target <- if (block == "growth") name else paste0(dpar, name)
      if (!is.null(user_df) && any(user_df$class == "b" &
                                   user_df$nlpar == target &
                                   !nzchar(user_df$dpar))) next
      row <- joint_curve_prior_row(per_block[[block]], name)
      old <- as.data.frame(priors)
      current <- old[old$class == "b" & old$nlpar == target &
                       !nzchar(old$dpar) & nzchar(old$prior), , drop = FALSE]
      if (nrow(current) && identical(current$prior[[1]], row$prior[[1]]) &&
          identical(as.character(current$lb[[1]]),
                    as.character(row$lb[[1]])) &&
          identical(as.character(current$ub[[1]]),
                    as.character(row$ub[[1]]))) next
      priors <- priors[!(old$class == "b" & old$nlpar == target &
                           !nzchar(old$dpar)), ]
      priors <- joint_add_prior(priors, row$prior[[1]], nlpar = target,
                                lb = row$lb[[1]], ub = row$ub[[1]])
    }
  }
  if (!is.null(brms_formula) && !is.null(model_data)) {
    priors <- joint_hurdle_group_priors(
      priors, per_block$growth, source$fits$growth, brms_formula,
      model_data, family, user_df)
  }
  priors
}

#' @noRd
joint_hurdle_group_priors <- function(priors, growth_priors, source_fit,
                                      formula, data, family, user_df = NULL) {
  if (is.null(source_fit$formula) || is.null(source_fit$data)) return(priors)
  source_terms <- as.data.frame(brms::get_prior(
    source_fit$formula, source_fit$data, family = source_fit$family))
  target_terms <- as.data.frame(brms::get_prior(formula, data, family = family))
  source_terms <- source_terms[source_terms$class == "sd" &
                                 nzchar(source_terms$group), , drop = FALSE]
  target_terms <- target_terms[target_terms$class == "sd" &
                                 nzchar(target_terms$group), , drop = FALSE]
  available <- paste(source_terms$nlpar, source_terms$group, sep = "\r")
  defaults <- as.data.frame(growth_priors)
  for (i in seq_len(nrow(target_terms))) {
    target <- target_terms[i, , drop = FALSE]
    if (!paste(target$nlpar, target$group, sep = "\r") %in% available) next
    if (!is.null(user_df) && any(user_df$class == "sd" &
                                 user_df$nlpar == target$nlpar &
                                 user_df$group %in% c("", target$group))) next
    own <- defaults[defaults$class == "sd" &
                      defaults$nlpar == target$nlpar &
                      defaults$group == target$group &
                      nzchar(defaults$prior), , drop = FALSE]
    if (!nrow(own)) own <- defaults[defaults$class == "sd" &
                                   defaults$nlpar == target$nlpar &
                                   !nzchar(defaults$group) &
                                   nzchar(defaults$prior), , drop = FALSE]
    if (!nrow(own)) next
    current <- as.data.frame(priors)
    matched <- current[current$class == "sd" &
                         current$nlpar == target$nlpar &
                         current$group == target$group &
                         nzchar(current$prior), , drop = FALSE]
    if (nrow(matched) && identical(matched$prior[[1]], own$prior[[1]])) next
    priors <- joint_add_prior(priors, own$prior[[1]], class = "sd",
                              nlpar = target$nlpar, group = target$group)
  }
  priors
}
