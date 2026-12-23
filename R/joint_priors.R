#' The supplied curve priors that apply to each level of a joint model
#'
#' @param prior The prior the caller supplied: a \code{\link[brms]{brmsprior}},
#' a list named by equation, or \code{NULL}.
#' @param spec The level specification.
#'
#' @details A row giving only the bounds of a coefficient vector has no
#' distribution and is not kept, so it cannot stand in for a missing prior on
#' \code{top}.
#'
#' @return A \code{\link[base]{list}} named by level of
#' \code{\link[brms]{brmsprior}} rows with untagged \code{nlpar} names, or
#' \code{NULL}.
#'
#' @noRd
joint_curve_overrides <- function(prior, spec) {
  if (is.null(prior)) return(NULL)
  if (!inherits(prior, "brmsprior")) {
    if (isTRUE(spec$composed)) {
      stop("With different equations, supply one brmsprior for the joint model.",
           " Use get_priors() to see the parameter names for each level.",
           call. = FALSE)
    }
    prior <- prior[[spec$models[[1]]]]
    if (is.null(prior)) return(NULL)
  }
  prior <- prior[prior$class == "b" & !nzchar(prior$dpar) &
                   nzchar(prior$prior), ]
  if (!isTRUE(spec$composed)) coefs <- level_coef_names(spec)
  stats::setNames(lapply(spec$levels, function(level) {
    pars <- equation_par_names(spec$models[[level]])
    if (isTRUE(spec$composed)) {
      tagged <- paste0(pars, spec$tags[[level]])
      out <- prior[prior$nlpar %in% tagged, ]
      out$nlpar <- pars[match(out$nlpar, tagged)]
      return(out)
    }
    prior[prior$nlpar %in% pars & prior$coef %in% c("", coefs[[level]]), ]
  }), spec$levels)
}

# Rebuild each level so an equation removed by screening still has a prior.
joint_level_priors <- function(level_spec, family, predictor, response,
                               prior_type, asymptote_observed,
                               predictor_scale, x_control,
                               x_control_fitted) {
  if (length(level_spec$groups) != length(predictor) ||
      length(response) != length(predictor)) {
    stop("The joint model frame cannot be aligned with grouped levels.",
         call. = FALSE)
  }
  level_xs <- joint_level_predictors(level_spec, predictor)
  out <- lapply(level_spec$levels, function(level) {
    rows <- which(level_spec$groups == level)
    model <- level_spec$models[[level]]
    source_values <- level_spec$source_values[[level]]
    level_x <- level_xs[[level]]
    level_y <- if (is.null(source_values)) response[rows] else
      source_values$response
    supplied <- validate_priors(level_spec$source_priors[[level]], model)
    given <- c(supplied_curve_pars(supplied),
               supplied_curve_pars(level_spec$overrides[[level]]))
    defaults <- define_prior(
      model, family, level_x, level_y, supplied_pars = given,
      prior_type = prior_type, asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted)
    if (is.null(supplied)) return(defaults)
    fill_missing_priors(supplied, defaults, model)
  })
  names(out) <- level_spec$levels
  out
}

# The predictor each level's priors are built from, named by level.
joint_level_predictors <- function(level_spec, predictor) {
  out <- lapply(level_spec$levels, function(level) {
    source_values <- level_spec$source_values[[level]]
    if (is.null(source_values)) predictor[level_spec$groups == level] else
      source_values$predictor
  })
  names(out) <- level_spec$levels
  out
}

# A supplied Intercept prior overrides the nlpar-wide row.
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

# brms bounds the whole vector, so use the union of the level bounds.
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


joint_add_prior <- function(priors, value, ...) {
  row <- brms::prior_string(value, ...)
  if (is.null(priors) || nrow(priors) == 0L) row else priors + row
}

joint_recorded_prior <- function(object, model) {
  fit <- if (is_bayesmanecfit(object)) {
    if (model %in% names(object$mod_fits)) object$mod_fits[[model]]
    else object$mod_fits[[1]]
  } else object
  fit$call_args$prior
}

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
joint_prior_values <- function(object, model, formula, family) {
  fit <- if (is_bayesmanecfit(object)) {
    selected <- if (model %in% names(object$mod_fits)) model else
      names(object$mod_fits)[[1]]
    object$mod_fits[[selected]]$fit
  } else pull_brmsfit(object)
  if (is.null(fit$data)) return(NULL)
  frame <- model.frame(formula, data = fit$data, run_par_checks = FALSE)
  x <- retrieve_var(frame, "x_var", error = TRUE)
  y <- retrieve_var(frame, "y_var", error = TRUE)
  if (canonical_fam_tag(family) %in% c("binomial", "beta_binomial")) {
    y <- y / retrieve_var(frame, "trials_var", error = TRUE)
  }
  denominator <- retrieve_var(frame, "rate_var")
  if (!is.null(denominator)) y <- y / denominator
  list(predictor = x, response = y)
}

# The growth prior can differ when only survivors inform its distribution.
joint_hurdle_priors <- function(priors, source, family, predictor, response,
                                prior_type, asymptote_observed,
                                predictor_scale, x_control,
                                x_control_fitted, tested_range,
                                user_prior = NULL, brms_formula = NULL,
                                model_data = NULL, group_spec = NULL,
                                tested_levels = NULL) {
  parts <- split_hurdle_response(predictor, response)
  dpar <- hurdle_dpar(family)
  if (is.null(tested_range)) {
    tested_range <- range(predictor[is.finite(predictor)])
  }
  if (is.null(tested_levels)) {
    tested_levels <- predictor
  }
  models <- source$models
  per_block <- list(
    growth = define_prior(
      models[["growth"]], hurdle_mu_family(family), parts$mu$x,
      parts$mu$y, prior_type = prior_type,
      asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted, tested_range = tested_range,
      group_spec = group_spec, tested_levels = tested_levels),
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
  if (!is.null(group_spec) && !is.null(brms_formula) &&
      !is.null(model_data)) {
    priors <- joint_hurdle_group_priors(
      priors, per_block$growth, source$fits$growth, brms_formula,
      model_data, family, user_df)
  }
  priors
}

# A group-specific row preserves an old term beside a new one.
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

# The pooled search needs one distribution per curve parameter. Use the
# pooled default for level-specific distributions, with the fitted bounds.
# Leave the individual distributions in the prior passed to brms.
joint_init_priors <- function(priors, defaults) {
  p <- as.data.frame(priors)
  p <- shared_prior_bounds(p[p$class == "b" & !nzchar(p$dpar), , drop = FALSE])
  p <- p[nzchar(p$prior), , drop = FALSE]
  p <- p[order(nzchar(p$coef)), , drop = FALSE]
  p <- p[!duplicated(p$nlpar), , drop = FALSE]
  if (is.data.frame(defaults)) {
    pooled <- defaults[defaults$class == "b" & !nzchar(defaults$dpar), ]
    idx <- match(p$nlpar, pooled$nlpar)
    use <- nzchar(p$coef) & !is.na(idx)
    p$prior[use] <- pooled$prior[idx[use]]
  }
  p
}
