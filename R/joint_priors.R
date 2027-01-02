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
    supplied <- validate_priors(
      level_spec$source_priors[[level]], model, prior_type, asymptote_observed,
      report_missing = is.null(level_spec$overrides))
    given <- c(supplied_curve_pars(supplied),
               supplied_curve_pars(level_spec$overrides[[level]]))
    defaults <- define_prior(
      model, family, level_x, level_y, supplied_pars = given,
      prior_type = prior_type, asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale, x_control = x_control,
      x_control_fitted = x_control_fitted)
    if (!is.null(supplied) || !is.null(level_spec$overrides)) {
      missing <- setdiff(defaults$nlpar, given)
      if (isTRUE(level_spec$composed)) {
        missing <- paste0(missing, level_spec$tags[[level]], recycle0 = TRUE)
      }
      label <- paste0(model, " at level \"", level, "\"")
      warn_default_priors(missing, label, prior_type, asymptote_observed)
    }
    if (is.null(supplied)) return(defaults)
    fill_missing_priors(supplied, defaults, model, report = FALSE)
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

# A prior for an individual coefficient overrides the nlpar-wide row.
joint_curve_prior_row <- function(priors, nlpar, coef = "Intercept",
                                  allow_bounds = FALSE) {
  p <- as.data.frame(priors)
  p <- p[p$class == "b" & p$nlpar == nlpar & !nzchar(p$dpar) &
           p$coef %in% c("", coef), , drop = FALSE]
  p <- shared_prior_bounds(p)
  if (allow_bounds && !any(nzchar(p$prior))) {
    # A component may have had a flat prior within explicit bounds.
    bounded <- !nzchar(p$coef) & (!is.na(p$lb) | !is.na(p$ub))
    if (any(bounded)) return(p[which(bounded)[1], , drop = FALSE])
  }
  p <- p[nzchar(p$prior), , drop = FALSE]
  if (!nrow(p)) {
    stop("No prior was built for joint curve parameter ", nlpar, ".",
         call. = FALSE)
  }
  specific <- which(p$coef == coef)
  p[if (length(specific)) specific[[1]] else 1L, , drop = FALSE]
}

# brms bounds the whole vector, so use the union of the level bounds.
joint_union_bounds <- function(rows, coefs, overrides, parameter) {
  flat <- vapply(rows, function(row) !nzchar(row$prior[[1]]), logical(1))
  flat <- flat & !coefs %in% overrides
  combine <- function(side, extreme) {
    values <- vapply(rows, function(row) {
      as.character(row[[side]][[1]])
    }, character(1))
    bounded <- !is.na(values) & nzchar(values)
    if (!all(bounded)) {
      result <- NA_real_
      widened <- bounded
    } else {
      # Leave a shared Stan expression intact.
      if (length(unique(values)) == 1L) return(values[[1]])
      numbers <- suppressWarnings(as.numeric(values))
      if (anyNA(numbers)) {
        stop("Cannot combine different ", side, " expressions across levels.",
             " Supply a common bound on the joint coefficient vector.",
             call. = FALSE)
      }
      result <- extreme(numbers)
      widened <- numbers != result
    }
    # The bounds alone define a flat prior. Removing one can make it improper.
    lost <- which(flat & widened)
    if (length(lost)) {
      stop("The joint bounds would widen the flat prior for ", parameter,
           " on ", coefs[[lost[[1]]]], ". Supply a common bound on the joint",
           " coefficient vector or a prior for that coefficient.", call. = FALSE)
    }
    result
  }
  list(lb = combine("lb", min), ub = combine("ub", max))
}


joint_add_prior <- function(priors, value, ...) {
  row <- brms::prior_string(value, ...)
  if (is.null(priors) || nrow(priors) == 0L) row else priors + row
}

joint_prior_equation <- function(object, model) {
  if (!is_bayesmanecfit(object)) return(object)
  if (model %in% names(object$mod_fits)) return(object$mod_fits[[model]])
  object$mod_fits[[1]]
}

joint_recorded_prior <- function(object, model, prior_args = NULL) {
  fit <- joint_prior_equation(object, model)
  # A parameter name can have a different meaning in a new equation.
  # Only a list named by equation can specify a prior for that addition.
  prior <- fit$call_args[["prior"]]
  if (!is.null(prior_args) && isTRUE(fit$model != model) &&
      inherits(prior, "brmsprior")) return(NULL)
  if (isTRUE(prior_args$reuse_applied_prior) && isTRUE(fit$model == model) &&
      !is.null(fit$fit$prior)) {
    # An added equation can use different settings from the first equation.
    # An update can also retain earlier defaults and vector bounds.
    settings <- recorded_prior_args(fit)
    if (isTRUE(fit$call_args$updated_priors) ||
        !identical(settings, prior_args[names(settings)])) {
      return(usable_prior(fit$fit$prior))
    }
  }
  prior
}

joint_recorded_disp_prior <- function(object, model, family) {
  dpar <- disp_dpar(family)
  if (is.null(dpar)) return(NULL)
  dispersion <- function(prior) {
    if (is.null(prior)) return(NULL)
    p <- blank_bounds_to_na(as.data.frame(prior))
    # An empty distribution can specify a flat prior within bounds.
    p <- p[p$class == dpar, , drop = FALSE]
    if (nrow(p)) p[1L, , drop = FALSE]
  }
  fit <- joint_prior_equation(object, model)
  prior <- fit$call_args[["prior"]]
  if (isTRUE(fit$model != model) && is.list(prior) &&
      !inherits(prior, "brmsprior")) {
    row <- dispersion(prior[[model]])
    if (!is.null(row)) {
      # brms adds the lower bound when it validates a dispersion prior.
      if (is.na(row$lb)) row$lb <- 0
      return(row)
    }
  }
  dispersion(fit$fit$prior)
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

# The control check precedes the joint fit. Use the same component priors
# and the survival prefix that the joint fit will use.
hurdle_inherited_pars <- function(source, family) {
  if (!identical(source$route, "hurdle")) return(character())
  inherited <- function(block) {
    applied <- source$fits[[block]]$prior
    if (isTRUE(source$reuse_applied_prior) && !is.null(applied)) {
      return(supplied_curve_pars(usable_prior(applied)))
    }
    supplied_curve_pars(validate_priors(
      source$source_priors[[block]], source$models[[block]],
      report_missing = FALSE))
  }
  c(inherited("growth"),
    paste0(hurdle_dpar(family), inherited("survival"), recycle0 = TRUE))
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
  per_block <- list()
  rebuilt_sd <- character(0)
  user_df <- if (is.null(user_prior)) NULL else as.data.frame(user_prior)
  for (block in c("growth", "survival")) {
    model <- models[[block]]
    applied <- source$fits[[block]]$prior
    if (isTRUE(source$reuse_applied_prior) && !is.null(applied)) {
      per_block[[block]] <- applied
    } else {
      supplied <- validate_priors(
        source$source_priors[[block]], model, prior_type, asymptote_observed,
        report_missing = is.null(user_prior))
      # The joint prior prefixes the survival parameters. Each component
      # uses the equation's own names when it checks for a supplied prior.
      pars <- equation_par_names(model)
      targets <- if (block == "growth") pars else paste0(dpar, pars)
      given <- c(supplied_curve_pars(supplied),
                 pars[targets %in% supplied_curve_pars(user_prior)])
      defaults <- if (block == "growth") {
        define_prior(
          model, hurdle_mu_family(family), parts$mu$x, parts$mu$y,
          prior_type = prior_type, asymptote_observed = asymptote_observed,
          predictor_scale = predictor_scale, x_control = x_control,
          x_control_fitted = x_control_fitted, tested_range = tested_range,
          group_spec = group_spec, tested_levels = tested_levels,
          supplied_pars = given)
      } else {
        define_prior(
          model, brms::bernoulli(link = "identity"), parts$hu$x, parts$hu$y,
          prior_type = prior_type, asymptote_observed = asymptote_observed,
          predictor_scale = predictor_scale, x_control = x_control,
          x_control_fitted = x_control_fitted, supplied_pars = given)
      }
      if (!is.null(supplied) || !is.null(user_prior)) {
        label <- paste0(model, " (", block, ")")
        warn_default_priors(targets[!pars %in% given], label, prior_type,
                            asymptote_observed)
        if (block == "growth") {
          pooled <- supplied$class == "sd" & !nzchar(supplied$group) &
            nzchar(supplied$prior)
          rebuilt_sd <- setdiff(defaults$nlpar[defaults$class == "sd"],
                                supplied$nlpar[pooled])
        }
      }
      per_block[[block]] <- if (is.null(supplied)) {
        defaults
      } else {
        fill_missing_priors(supplied, defaults, model, report = FALSE)
      }
    }
    for (name in names(get(paste0("bf_", model))[[2]])) {
      target <- if (block == "growth") name else paste0(dpar, name)
      if (!is.null(user_df) && any(user_df$class == "b" &
                                   user_df$nlpar == target &
                                   !nzchar(user_df$dpar))) next
      row <- joint_curve_prior_row(per_block[[block]], name, allow_bounds = TRUE)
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
      model_data, family, user_df, models[["growth"]], prior_type,
      asymptote_observed, rebuilt_sd)
  }
  priors
}

# The Intercept distribution takes precedence, but brms puts bounds on the
# group or on the pooled row. Copy the effective prior onto one group row.
joint_sd_prior_row <- function(priors, nlpar, group) {
  rows <- priors[priors$class == "sd" & priors$nlpar == nlpar &
                   priors$group %in% c("", group), , drop = FALSE]
  rows <- rows[order(rows$group == group, rows$coef == "Intercept",
                     decreasing = TRUE), , drop = FALSE]
  has_prior <- which(nzchar(rows$prior))
  if (!length(has_prior)) return(NULL)
  own <- rows[has_prior[1], , drop = FALSE]
  bounds <- which(!is.na(rows$lb) | !is.na(rows$ub))
  if (length(bounds)) {
    own$lb <- rows$lb[bounds[1]]
    own$ub <- rows$ub[bounds[1]]
  }
  own
}

# A group-specific row preserves an old term beside a new one.
joint_hurdle_group_priors <- function(priors, growth_priors, source_fit,
                                      formula, data, family, user_df = NULL,
                                      model = NULL, prior_type = "uninformative",
                                      asymptote_observed = TRUE,
                                      rebuilt_sd = character(0)) {
  target_terms <- sd_group_terms(brms::get_prior(formula, data, family = family))
  available <- character(0)
  if (!is.null(source_fit$formula) && !is.null(source_fit$data)) {
    source_terms <- sd_group_terms(brms::get_prior(
      source_fit$formula, source_fit$data, family = source_fit$family))
    available <- paste(source_terms$nlpar, source_terms$group, sep = "\r")
  }
  defaults <- blank_bounds_to_na(as.data.frame(growth_priors))
  pooled_bounds <- character(0)
  if (!is.null(user_df)) {
    pooled_bounds <- user_df$nlpar[user_df$class == "sd" &
                                     !nzchar(user_df$group) &
                                     !nzchar(user_df$prior)]
    user_df <- user_df[nzchar(user_df$prior), , drop = FALSE]
  }
  # Only groups without their own prior use the pooled standard deviation.
  pooled <- priors$nlpar[priors$class == "sd" & !nzchar(priors$group)]
  added <- if (!is.null(user_df)) {
    setdiff(pooled, user_df$nlpar[user_df$class == "sd" &
                                   !nzchar(user_df$group)])
  }
  report <- target_terms$nlpar %in% added
  for (i in seq_len(nrow(target_terms))) {
    target <- target_terms[i, , drop = FALSE]
    if (!is.null(user_df) && any(user_df$class == "sd" &
                                 user_df$nlpar == target$nlpar &
                                 user_df$group %in% c("", target$group))) {
      report[i] <- FALSE
      next
    }
    if (!paste(target$nlpar, target$group, sep = "\r") %in% available) next
    own <- joint_sd_prior_row(defaults, target$nlpar, target$group)
    if (is.null(own)) next
    # The earlier fit can supply the group term while the refit rebuilds
    # its prior under the new settings.
    report[i] <- target$nlpar %in% rebuilt_sd && !nzchar(own$group[[1]])
    bounded <- priors$class == "sd" & priors$nlpar == target$nlpar &
      priors$group == target$group & !nzchar(priors$prior)
    if (any(bounded)) {
      priors$prior[bounded] <- own$prior
    } else {
      # Even a copied lower bound of zero would mask the new pooled bounds.
      if (target$nlpar %in% pooled_bounds) own$lb <- own$ub <- NA
      priors <- joint_add_prior(priors, own$prior, class = "sd",
                                nlpar = target$nlpar, group = target$group,
                                lb = own$lb, ub = own$ub)
    }
  }
  if (any(report)) {
    used <- unique(target_terms$nlpar[report])
    warn_default_priors(sd_prior_labels(used, target_terms, report), model,
                        prior_type, asymptote_observed)
  }
  priors
}

# A pooled prior can omit the shared bound when just one coefficient has
# a supplied prior. A refit needs valid starts even for an equation with
# no earlier posterior from which to take them.
needs_level_starts <- function(level_spec, priors) {
  if (is.null(level_spec)) return(FALSE)
  isTRUE(level_spec$direct) || isTRUE(level_spec$composed) ||
    any(nzchar(priors$coef)) || any(!nzchar(priors$prior)) ||
    any(lengths(level_spec$source_priors) > 0)
}
