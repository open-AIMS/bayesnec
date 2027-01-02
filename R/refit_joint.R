#' Best crossed model combination from a factorised hurdle fit
#'
#' Returns the pair of growth and survival equations with the highest crossed
#' weight in \code{\link{crossed_weights}}.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @details The crossed weights are the outer product of the two components'
#' model weights, so the pair is the highest-weighted growth equation with the
#' highest-weighted survival equation. \code{\link{refit_joint}} refits the
#' same pair by default. A single pair leaves out the weight given to every
#' other combination, which can be substantial where the weights are spread;
#' the model-averaged estimates of the factorised fit include every
#' combination.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival} (the equation names) and \code{weight} (the crossed weight
#' of the pair). Where \code{\link{crossed_weights}} refuses the fit, the pair
#' is each component's highest-weighted equation and \code{weight} is
#' \code{NA}.
#'
#' @seealso \code{\link{crossed_weights}}, \code{\link{refit_joint}},
#' \code{\link{factorised_hurdle}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$y[nec_data$x > 2.5] <- 0
#' fit <- bnec(y ~ crf(x, c("nec3param", "nec4param", "ecx4param")),
#'             data = nec_data, family = zero_inflated_beta(),
#'             factorise = TRUE)
#' crossed_weights(fit)
#' best_crossed(fit)
#' }
#'
#' @export
best_crossed <- function(object) {
  if (!is_bayesnechurdlefit(object)) {
    stop("best_crossed requires an object of class bayesnechurdlefit.")
  }
  w <- hurdle_crossed_product(object)
  # Indexed positionally: crossed_weights() names the dimensions "growth" and
  # "survival", and arr.ind takes its column names from those rather than the
  # usual "row"/"col".
  best <- which(w == max(w), arr.ind = TRUE)[1, ]
  i <- best[[1]]
  j <- best[[2]]
  weight <- if (is.null(hurdle_crossed_refusal(object))) unname(w[i, j]) else
    NA_real_
  list(growth = rownames(w)[i], survival = colnames(w)[j], weight = weight)
}

#' Refit a factorised model as a single joint fit
#'
#' Refits the equations a factorised fit favoured as one model. For a
#' \code{\link{bayesnechurdlefit}}, the highest-weighted growth equation and
#' the highest-weighted survival equation are refitted together with the
#' corresponding two-block family (\code{hurdle_gamma},
#' \code{zero_inflated_beta}, \code{hurdle_poisson} or
#' \code{hurdle_negbinomial}). For a \code{\link{bayesnecgroupfit}}, the
#' equation each level favours is refitted in one model in which every curve
#' parameter takes a separate value per level of the grouping factor,
#' estimated in a single posterior.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}} or
#' \code{\link{bayesnecgroupfit}}, as returned by \code{\link{bnec}} with
#' \code{factorise = TRUE}.
#' @param formula An optional \code{\link{bayesnecformula}} to fit instead of
#' the one stored in \code{object}, for example to add a group-level term. It
#' must contain \code{crf()} and keep the response variable and predictor
#' expression of \code{object}, and may change other terms, including leaving
#' out \code{cens()}. A single equation in \code{crf()} is fitted at every
#' level of a grouped fit, or in the growth component of a hurdle fit, whether
#' or not \code{object} fitted it; for a hurdle fit,
#' \code{crf(..., survival = )} names the survival equation in the same way.
#' A set or group in \code{crf()} selects the highest-weighted equation among
#' those of the set fitted in \code{object}. With \code{by}, a named list
#' can specify a different equation or set for each observed level.
#' Without \code{formula}, the
#' highest-weighted equation is chosen for each component or level from all
#' those fitted in \code{object}. For a grouped fit, \code{by} in
#' \code{crf()} may name the grouping column of \code{object} and is otherwise
#' refused; the joint model has a curve per level of that column either way.
#' For a hurdle fit, \code{by} is refused.
#' @param disp_by_level A \code{\link[base]{logical}}. Should the family's
#' dispersion parameter also take a separate value per level? Defaults to
#' \code{TRUE}, which is refused where the formula to be fitted, whether
#' supplied or stored in \code{object}, has a \code{disp()} term. Grouped fits
#' only; refused for a hurdle fit.
#' @param prior_type,asymptote_observed,predictor_scale The arguments of
#' \code{\link{bnec}} that build the default priors. Each defaults to the value
#' \code{object} was fitted with, or to the \code{\link{bnec}} default where
#' \code{object} records none. Each must be named in full.
#' @param x_control The control concentration on the recorded predictor scale.
#' Defaults to the value recorded by the factorised fit. Where the components
#' or levels record different values, \code{x_control} must be supplied.
#' @param ... Further arguments passed to \code{\link[brms]{brm}}, such as
#' \code{prior}, \code{init}, \code{iter} or \code{control}.
#'
#' @details With the same equations and priors, the factorised and joint fits
#' give equivalent inference where the components or levels share no
#' parameter, and their estimates differ by Monte Carlo error. A joint refit of
#' a grouped fit can share a term across the levels, through a group-level
#' term or \code{disp_by_level = FALSE}, which makes their posteriors
#' dependent. In a hurdle refit a group-level term applies to the response
#' block only, so the two blocks share no parameter. Model sets are
#' compared and averaged in the factorised fit, because \code{refit_joint()}
#' fits one equation per component or level.
#'
#' The response, predictor, data and mean link are taken from \code{object}.
#' The dispersion link is retained unless each level has its own dispersion
#' parameter, in which case the refit uses the identity link for that parameter.
#' For a hurdle fit, the family follows the growth component, with
#' \code{hurdle_gamma} for a \code{Gamma} growth component,
#' \code{zero_inflated_beta} for a
#' \code{Beta} one, and \code{hurdle_poisson} or \code{hurdle_negbinomial}
#' for a count one. A left-censored survivor in a \code{Gamma} growth
#' component is refitted as an interval from zero to its recorded bound, which
#' conditions its response on survival, as the factorised fit does; the
#' returned data keep the recorded response. The same refit of a \code{Beta}
#' growth component is refused, because Stan fails to initialise when it
#' evaluates the beta CDF at zero with sampled shape parameters. A
#' \code{formula} without \code{cens()} fits those values as exact
#' observations at their recorded bounds instead.
#'
#' The default priors are built with the \code{prior_type},
#' \code{asymptote_observed} and \code{predictor_scale} that \code{object} was
#' fitted with, unless those arguments are supplied, and the recorded control
#' concentration is used again. After \code{update()} with new data, a new
#' family or a change to individual priors, the grouped refit retains
#' the fitted curve priors and their bounds. To rebuild the defaults
#' from the current data and family, specify \code{prior_type},
#' \code{asymptote_observed}, \code{predictor_scale} or \code{x_control}.
#' A curve parameter that takes a separate value
#' per level or hurdle component takes the prior that level or component was
#' fitted with, whether the default built on its own observations or a prior
#' supplied to the earlier fit. If a grouped refit introduces an equation
#' that was not fitted at a level, it uses the defaults for that equation
#' unless the earlier list names it or you supply a joint prior.
#' A dispersion parameter with a value per level takes that level's prior
#' on the scale of the dispersion itself. For a new equation, an explicit
#' dispersion prior in the earlier list takes precedence over the one
#' fitted at that level. A parameter shared across the levels and a term new in
#' the joint model take the default built on the pooled data. A \code{prior}
#' supplied here takes precedence. For a grouped fit, supply one
#' \code{\link[brms]{brmsprior}} for the joint model. Where the levels favour
#' different equations, it names the tagged parameters described in
#' \code{\link{bayesnecjointfit}}, such as \code{topCuLv1}. The \pkg{brms}
#' control arguments return to their defaults unless supplied.
#'
#' When no response was observed at \code{x_control}, a regularising refit
#' accepts a prior on \code{top} from the earlier fit or the current call
#' for each affected level or component. For a group-level standard
#' deviation in a hurdle refit, an existing growth term keeps its prior
#' and bounds. A new grouping factor takes its default from the pooled
#' data. A prior supplied for one factor overrides only that factor.
#'
#' Each chain starts from a different posterior draw of the earlier fit, for
#' every parameter the earlier fit also estimated. Any other parameter, such
#' as a new group-level term, and any value outside a bound of the joint
#' model, keeps its usual initial value. For curve parameters and
#' dispersion by level, automatic initial values must also lie inside
#' each uniform prior's interval.
#' For automatic initial values, use numbers for bounds that differ
#' across levels. Common bounds and uniform limits can also use arithmetic
#' on numbers. Use \code{0.5} for one half. Stan evaluates \code{1/2}
#' as zero. To keep \code{1.0/2.0} in a prior, use
#' \code{\link[brms]{prior_string}}.
#' A supplied \code{init} takes
#' precedence, and is refused where the levels favour different equations,
#' because the joint model renames their parameters. The element
#' \code{init_source} of the returned object records the source draw at each
#' level or component, the elements mapped and kept, and any values excluded
#' by a bound.
#'
#' A \code{disp()} term in the formula stored in \code{object} is kept, for a
#' grouped fit with \code{disp_by_level = FALSE}, including when the
#' equations differ. In a hurdle refit the
#' joint model fits the same variance function to the dispersion parameter of
#' the positive block as the growth component did. A supplied \code{formula}
#' replaces the stored one, so a \code{disp()} term is fitted only where that
#' formula includes one.
#'
#' For a grouped fit, each level is fitted the equation its own model weights
#' favour. Where every level favours the same equation, or \code{formula}
#' names one equation in \code{crf()}, each curve parameter has one
#' coefficient per level. A grouped fit with a two-block family is refused
#' because the joint refit cannot estimate a separate survival curve for
#' each level. Use the separate two-block fits in \code{object$fits}.
#' Where the levels favour different equations, each
#' level has its own curve parameters. The levels can share horizontal
#' deviations, offsets and deviations on compatible named parameters (see
#' \code{\link{bayesnecformula}}).
#' The grouping variable must be a syntactic R name, because it is written
#' into the formula; rename the column, for example with
#' \code{\link[base]{make.names}}, and fit the levels again with
#' \code{\link{bnec}}.
#'
#' With no shared terms and matching priors, the joint estimates differ
#' from those of the selected separate fits by Monte Carlo error. Where
#' all levels use one equation, however, each curve parameter is
#' bounded by the union of the levels' bounds, because \pkg{brms} cannot
#' bound one coefficient at a time. The same rule applies to dispersion
#' by level even when the equations differ. If this would widen a flat
#' prior, supply common bounds on the joint coefficient vector or a
#' replacement prior for the affected coefficient.
#' Where the levels share a parameter,
#' \code{\link{compare_posterior}} contrasts two levels between draws from the
#' same posterior iteration.
#' \code{disp_by_level = FALSE} fits one dispersion parameter for all levels,
#' which suits a measurement error that is a property of the assay and not of
#' the level.
#'
#' The returned \code{\link{bayesnecjointfit}} has the methods of a
#' \code{\link{bayesnecfit}}, each returning one result per level where it
#' returns one per fit. For example, \code{\link{ecx}}, \code{\link{nsec}},
#' \code{\link{nec}}, \code{\link{ecnsec}} and \code{\link{exceedance}}
#' return one row per level, and \code{\link{autoplot}} draws one panel per
#' level. \code{\link{amend}}, \code{\link{pull_out}}, \code{c()} and
#' \code{+} stop with a message. See \code{\link{bayesnecjointfit}}.
#'
#' @return For a \code{\link{bayesnechurdlefit}}, an object of class
#' \code{\link{bayesnecfit}} with a two-block family; for a
#' \code{\link{bayesnecgroupfit}}, an object of class
#' \code{\link{bayesnecjointfit}}.
#'
#' @seealso \code{\link{factorised_hurdle}}, \code{\link{factorised_levels}},
#' \code{\link{crossed_weights}}, \code{\link{best_crossed}}, \code{\link{bnec}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$y[nec_data$x > 2.5] <- 0
#' nec_data$tank <- factor(rep(1:10, length.out = nrow(nec_data)))
#' fit <- bnec(y ~ crf(x, c("nec3param", "nec4param", "ecx4param")),
#'             data = nec_data, family = zero_inflated_beta(),
#'             factorise = TRUE)
#' # the pair crossed_weights() favours, refitted as one model
#' fit_j <- refit_joint(fit)
#' # the same pair with a group-level effect added
#' fit_r <- refit_joint(fit, formula = y ~ crf(x, "nec3param") + (nec | tank))
#'
#' # a grouped fit, refitted as one model with a value per level
#' data(nec_data)
#' nec_data$site <- factor(rep(c("a", "b"), length.out = nrow(nec_data)))
#' fits <- bnec(y ~ crf(x, c("nec3param", "nec4param"), by = site),
#'             data = nec_data, factorise = TRUE)
#' joint <- refit_joint(fits)
#' }
#'
#' @export
refit_joint <- function(object, ...) {
  UseMethod("refit_joint")
}

#' @rdname refit_joint
#' @export
refit_joint.default <- function(object, ...) {
  stop("refit_joint requires an object of class bayesnechurdlefit or",
       " bayesnecgroupfit, as returned by bnec(..., factorise = TRUE).",
       call. = FALSE)
}

#' @rdname refit_joint
#' @export
refit_joint.bayesnechurdlefit <- function(object, formula = NULL, ...,
                                         prior_type = NULL,
                                         asymptote_observed = NULL,
                                         predictor_scale = NULL,
                                         x_control = NULL) {
  refuse_joint_arg(list(...), "disp_by_level", "bayesnecgroupfit",
                   "bayesnechurdlefit")
  refuse_joint_removed_args(list(...))
  # These follow `...` so that `prior` passed for brm() is not matched to
  # `prior_type` by partial matching.
  prior_args <- recorded_prior_args(object$growth, prior_type,
                                    asymptote_observed, predictor_scale)
  control_supplied <- !is.null(x_control)
  if (is.null(x_control)) {
    controls <- lapply(list(object$growth, object$survival),
                       recorded_x_control)
    stated <- Filter(Negate(is.null), controls)
    if (length(stated) > 1L &&
        !all(vapply(stated, identical, logical(1), stated[[1]]))) {
      stop("The hurdle components record different controls; supply",
           " `x_control` to choose one for the joint refit.", call. = FALSE)
    }
    x_control <- if (length(stated)) stated[[1]] else NULL
  }
  # Check the formula's names before swap_crf_model() below, which rebuilds
  # the crf() term from deparsed text and fails on a non-syntactic predictor
  # with a parse error naming neither the column nor the term. A supplied
  # formula has not passed the factorised fit's check.
  supplied_formula <- !is.null(formula)
  if (!supplied_formula) {
    formula <- object$formula
  }
  formula <- bayesnecformula(formula, env = parent.frame())
  by <- get_by_from_formula(formula)
  if (!is.null(by)) {
    stop("A hurdle fit has no levels, so the formula given to refit_joint()",
         " cannot name a `by` column, and \"", by, "\" is named in crf().",
         " Remove `by`.", call. = FALSE)
  }
  check_syntactic_names(formula)
  # Refuse a supplied crf(x - 1) here too, before the refit is announced.
  check_crf_formula_operator(formula)
  if (supplied_formula) check_joint_scale(formula, object$formula)
  # Each block's weights sum to one, so the row and column sums below select by
  # that block's own weight, under any weighting method.
  weights <- hurdle_crossed_product(object)
  growth_set <- if (supplied_formula) get_model_from_formula(formula) else rownames(weights)
  survival_set <- if (supplied_formula) get_survival_from_formula(formula) else NULL
  if (is.null(survival_set)) survival_set <- colnames(weights)
  growth_allowed <- if (length(growth_set) == 1L) growth_set else intersect(growth_set, rownames(weights))
  survival_allowed <- if (length(survival_set) == 1L) survival_set else intersect(survival_set, colnames(weights))
  if (!length(growth_allowed) || !length(survival_allowed)) {
    stop("No equation named in crf() was fitted in the corresponding",
         " factorised block, so weights cannot select a joint refit.", call. = FALSE)
  }
  growth <- if (length(growth_allowed) == 1L) growth_allowed else
    growth_allowed[which.max(rowSums(weights[growth_allowed, , drop = FALSE]))]
  survival <- if (length(survival_allowed) == 1L) survival_allowed else
    survival_allowed[which.max(colSums(weights[, survival_allowed, drop = FALSE]))]
  # A named scalar would change the keys of c(growth = ..., survival = ...).
  growth <- unname(growth)
  survival <- unname(survival)
  crossed_weight <- if (growth %in% rownames(weights) &&
                        survival %in% colnames(weights) &&
                        is.null(hurdle_crossed_refusal(object))) {
    weights[growth, survival]
  } else {
    NA_real_
  }
  growth_fit <- if (inherits(object$growth, "bayesmanecfit")) {
    object$growth$mod_fits[[1]]$fit
  } else {
    pull_brmsfit(object$growth)
  }
  mu_fam <- growth_fit$family$family
  joint_fam <- two_block_family_tag(mu_fam)
  if (length(joint_fam) == 0 || is.na(joint_fam)) {
    stop("There is no two-block family corresponding to a \"", mu_fam,
         "\" growth component, so this fit cannot be refitted jointly.",
         call. = FALSE)
  }
  # Check the disp() term before message() announces the refit, so that a
  # refusal can add the `formula` remedy, which bnec()'s own cannot name.
  disp_spec <- parse_disp_term(formula)
  if (!is.null(disp_spec)) {
    tryCatch(
      {
        check_disp_spec(disp_spec, joint_fam)
        if (shape_in_reported_mean(formula, joint_fam)) {
          check_disp_count_truncation(formula, joint_fam)
        }
      },
      error = function(e) {
        stop(conditionMessage(e), " To refit this fit jointly without the",
             " term, pass refit_joint() a `formula` that leaves out disp().",
             call. = FALSE)
      }
    )
  }
  formula <- swap_crf_survival(swap_crf_model(formula, growth), survival)
  formula <- mark_joint_survivor_cens(formula, object$data, joint_fam)
  joint_source <- list(route = "hurdle",
                       models = c(growth = growth, survival = survival),
                       reuse_applied_prior = is.null(prior_type) &&
                         is.null(asymptote_observed) &&
                         is.null(predictor_scale) && !control_supplied,
                       source_priors = list(
                         growth = joint_recorded_prior(object$growth, growth),
                         survival = joint_recorded_prior(object$survival,
                                                         survival)),
                       fits = list(growth = joint_posterior_fit(object$growth,
                                                                growth),
                                   survival = joint_posterior_fit(object$survival,
                                                                  survival)))
  message("Refitting jointly as a ", joint_fam, " with a ", growth,
          " response block and a ", survival, " survival block",
          if (!is.na(crossed_weight)) {
            paste0(" (crossed weight ", signif(crossed_weight, 3), ")")
          }, ".")
  # The recorded priors and starting values use the growth fit's link scale.
  links <- kept_links(growth_fit$family, "chosen")
  family <- bnec_default_family(joint_fam, links)
  bnec(formula, data = object$data, family = family,
       prior_type = prior_args$prior_type,
       asymptote_observed = prior_args$asymptote_observed,
       predictor_scale = prior_args$predictor_scale,
       x_control = x_control, .bayesnec_joint_source = joint_source, ...)
}

#' @rdname refit_joint
#'
#' @importFrom chk chk_logical
#'
#' @export
refit_joint.bayesnecgroupfit <- function(object, formula = NULL,
                                        disp_by_level = TRUE, ...,
                                        prior_type = NULL,
                                        asymptote_observed = NULL,
                                        predictor_scale = NULL,
                                        x_control = NULL) {
  chk_logical(disp_by_level)
  refuse_joint_removed_args(list(...))
  if (is_hurdle_family(object$family)) {
    stop("refit_joint() cannot estimate a separate survival curve for each",
         " level of a grouped two-block fit. Use the two-block fits in",
         " object$fits for estimates by level.", call. = FALSE)
  }
  # Shared terms use the settings of the first equation. An equation
  # added by amend() may have its own settings for the curve.
  prior_args <- recorded_prior_args(object$fits[[1]], prior_type,
                                    asymptote_observed, predictor_scale)
  prior_args$reuse_applied_prior <- is.null(prior_type) &&
    is.null(asymptote_observed) && is.null(predictor_scale) && is.null(x_control)
  if (is.null(x_control)) {
    controls <- lapply(object$fits, recorded_x_control)
    stated <- Filter(Negate(is.null), controls)
    if (length(stated) > 1L &&
        !all(vapply(stated, identical, logical(1), stated[[1]]))) {
      stop("The grouped fits record different controls; supply `x_control`",
           " to choose one for the joint refit.", call. = FALSE)
    }
    x_control <- if (length(stated)) stated[[1]] else NULL
  }
  eq_weights <- joint_equation_weights(object)
  supplied_formula <- !is.null(formula)
  if (!supplied_formula) {
    formula <- object$formula
  }
  formula <- bayesnecformula(formula, env = parent.frame())
  by <- get_by_from_formula(formula)
  if (!is.null(by) && !identical(by, object$group_var)) {
    stop("The formula names \"", by, "\" as its `by` column, but the levels",
         " of this fit are those of \"", object$group_var, "\". Name \"",
         object$group_var, "\" in crf(), or leave `by` out.", call. = FALSE)
  }
  check_syntactic_names(formula)
  check_crf_formula_operator(formula)
  recorded_formula <- strip_by_from_formula(object$formula)
  if (supplied_formula) {
    check_joint_scale(formula, recorded_formula)
    check_by_terms(formula, object$group_var)
  }
  requested <- if (supplied_formula) level_model_sets(formula, object$levels)
  models <- if (supplied_formula) {
    vapply(object$levels, function(level) {
      candidates <- requested[[level]]
      if (length(candidates) == 1L) return(candidates)
      weights <- fit_model_weights(object$fits[[level]])
      choices <- intersect(candidates, names(weights))
      if (!length(choices)) {
        stop("No equation named in crf() was fitted at level \"", level,
             "\", so weights cannot select a joint refit.", call. = FALSE)
      }
      choices[which.max(weights[choices])]
    }, character(1))
  } else {
    joint_level_equations(object)
  }
  share <- NA_real_
  common <- if (supplied_formula) unique(unlist(requested)) else names(eq_weights)
  if (length(common) == 1L && common %in% names(eq_weights)) {
    share <- unname(eq_weights[[common]]) / length(object$levels)
  }
  family <- unmark_family(validate_family(object$family, link_source = "chosen"))
  fit_joint_levels(strip_by_from_formula(formula), object$data, object$group_var,
                   models, family, disp_by_level, prior_args, x_control,
                   list(...), object = object, eq_weights = eq_weights,
                   share = share, supplied_formula = supplied_formula)
}

#' Build and fit one model with a curve for each level of a factor
#'
#' Shared by the direct joint fit in \code{\link{bnec}} and by
#' \code{refit_joint.bayesnecgroupfit()}.
#'
#' @param formula A \code{\link{bayesnecformula}} without \code{by}.
#' @param data The data to fit, all levels.
#' @param group_var The name of the grouping column.
#' @param models A named \code{\link[base]{character}} vector with one
#' equation per level, in coefficient order.
#' @param family The validated family.
#' @param disp_by_level Whether the dispersion takes a value per level.
#' @param prior_args A \code{\link[base]{list}} of \code{prior_type},
#' \code{asymptote_observed} and \code{predictor_scale}. For a grouped refit,
#' \code{reuse_applied_prior} indicates whether to keep the fitted curve
#' priors when the recorded settings alone cannot reproduce them.
#' @param x_control The control concentration, or \code{NULL}.
#' @param brm_args Arguments for \code{\link[brms]{brm}}.
#' @param object The \code{\link{bayesnecgroupfit}} being refitted, or
#' \code{NULL} for a direct fit.
#' @param eq_weights,share The summed model weights and the share recorded on a
#' refit.
#' @param supplied_formula Whether the caller named the equations; each level's
#' equation is then checked against that level's data.
#' @param timeout,x_range As in \code{\link{bnec}}.
#' @param prepare \code{NULL} to fit. \code{"formula"} returns a list with
#' element \code{joint}, the \code{\link[brms]{brmsformula}}, and
#' attributes \code{data} and \code{family}. \code{"priors"} returns the
#' \code{\link[brms]{brmsprior}} and draws no initial values.
#'
#' @return A \code{\link{bayesnecjointfit}}, or what \code{prepare} asks for.
#'
#' @noRd
fit_joint_levels <- function(formula, data, group_var, models, family,
                             disp_by_level, prior_args, x_control, brm_args,
                             object = NULL, eq_weights = NULL, share = NA_real_,
                             supplied_formula = TRUE, timeout = Inf,
                             prepare = NULL, x_range = NA) {
  direct <- is.null(object)
  levs <- names(models)
  if (prior_list_by_level(brm_args[["prior"]], levs)) {
    stop("For a joint model, supply one brmsprior with the joint",
         " coefficients. A list named by level requires",
         " bnec(..., factorise = TRUE).", call. = FALSE)
  }
  check_prior_input(brm_args[["prior"]])
  composed <- length(unique(models)) > 1
  # Refuse a non-syntactic grouping variable for every refit, whichever branch
  # the weights select: some branches write the name into formula text, which
  # cannot parse a name that needs backticks.
  if (!identical(group_var, make.names(group_var))) {
    stop("The grouping variable \"", group_var, "\" is not a",
         " syntactic R name. The joint fit writes it into the formula it",
         " builds, as `0 + ", group_var, "`, wherever every level is",
         " fitted one equation or the dispersion takes a value per level, and",
         " a name that has to be written in backticks cannot be parsed there.",
         " It is refused for every refit, so that whether a column is",
         " accepted does not depend on which equations the levels favour.",
         " Rename the column in the data, for example with make.names(),",
         " which gives \"", make.names(group_var), "\", and ",
         if (direct) "call bnec() again." else
           "fit the levels again with bnec(..., factorise = TRUE).",
         call. = FALSE)
  }
  if (isTRUE(disp_by_level) && has_disp_par(family)) {
    links <- list(family = canonical_fam_tag(family), link = family$link)
    for (name in grep("^link_", names(formals(brms::brmsfamily)),
                      value = TRUE)) {
      if (!is.null(family[[name]])) links[[name]] <- family[[name]]
    }
    links[[paste0("link_", disp_dpar(family))]] <- "identity"
    family <- do.call(brms::brmsfamily, links)
  }
  if (isTRUE(disp_by_level) && !is.null(parse_disp_term(formula))) {
    stop("The formula already has a disp() term, which models the",
         " dispersion parameter, so it cannot also be given a value per",
         " level. Set disp_by_level = FALSE, or drop the disp() term.",
         call. = FALSE)
  }
  # Set the levels explicitly. brms orders the coefficients by levels(), and a
  # character column would be levelled alphabetically, so this keeps `levels`
  # on the returned object in coefficient order.
  data[[group_var]] <- factor(data[[group_var]], levels = levs)
  # The composed branch builds its formula and priors from `models`, but
  # fit_bayesnec() still needs one equation, rep_model, for the model frame,
  # the data check and the failure record. Use the first level's, which is
  # one of the equations fitted.
  rep_model <- unname(models[[1]])
  formula <- swap_crf_model(formula, rep_model)
  level_spec <- list(group_var = group_var, levels = levs,
                     models = as.list(models), composed = composed,
                     nlpars = names(get(paste0("bf_", rep_model))[[2]]),
                     disp = isTRUE(disp_by_level),
                     direct = direct)
  if (!direct) {
    level_spec$source_disp_priors <- lapply(models, function(m) NULL)
    level_spec$source_priors <- lapply(models, function(m) NULL)
    for (level in levs) {
      fit <- object$fits[[level]]
      m <- models[[level]]
      level_spec$source_disp_priors[level] <- list(
        joint_recorded_disp_prior(fit, m, family))
      level_spec$source_priors[level] <- list(
        joint_recorded_prior(fit, m, prior_args))
    }
  }
  # A supplied init for ordinary curve names cannot initialise the tagged
  # parameters of a composed model.
  dot_names <- names(brm_args)
  if (composed && "init" %in% dot_names) {
    stop("`init` cannot be supplied where the levels favour different equations (",
         paste0("\"", levs, "\": ", unname(models), collapse = "; "),
         "), because each level's parameters are renamed for the composed",
         " model. Name one equation in crf() to fit it at every level, which keeps",
         " the parameter names the equation's own.", call. = FALSE)
  }
  # An explicit shift must have a target even if another term on the same
  # grouping factor would keep that factor in the model.
  if (direct || composed) {
    shared <- check_joint_terms(formula, models, family)
    if (composed) level_spec$shared <- shared
  }
  disp_note <- if (isTRUE(disp_by_level) && has_disp_par(family)) {
    paste0(", and a separate ", disp_dpar(family), " per level")
  } else {
    ""
  }
  # Announce the refit before building the data, so that a failure there
  # follows a message naming the equations chosen.
  action <- if (direct) "Fitting" else "Refitting"
  if (is.null(prepare) && composed) {
    message(action, " jointly as one model composing ",
            paste0(unname(models), " at \"", levs, "\"",
                   collapse = ", "),
            ", each level with its own curve parameters", disp_note, ".")
  } else if (is.null(prepare)) {
    message(action, " jointly as one ", rep_model,
            " model with a separate ",
            paste0(names(get(paste0("bf_", rep_model))[[2]]),
                   collapse = ", "),
            " per level of \"", group_var, "\"", disp_note, ".")
  }
  if (composed) {
    level_spec <- c(level_spec,
                    compose_level_data(formula, data, levs,
                                       group_var))
    data <- level_spec$data
    level_spec$data <- NULL
    level_spec$nlpars <- unlist(lapply(levs, function(l) {
      paste0(names(get(paste0("bf_", models[[l]]))[[2]]),
             level_spec$tags[[l]])
    }))
  }
  brm_args$family <- family
  bdat <- model.frame(formula, data = data)
  check_model_survival(get_survival_from_formula(formula), family, bdat)
  check_fit_x_control(x_control, formula,
                      retrieve_var(bdat, "x_var", error = TRUE),
                      x_range = x_range, predictor_scale = prior_args$predictor_scale)
  prior_spec <- level_spec
  prior_spec$overrides <- joint_curve_overrides(brm_args$prior, level_spec)
  if (supplied_formula || !is.null(x_control)) {
    for (level in levs) {
      level_frame <- bdat[data[[group_var]] == level, , drop = FALSE]
      attr(level_frame, "bnec_pop") <- attr(bdat, "bnec_pop")
      m <- models[[level]]
      tryCatch({
        if (supplied_formula && !length(check_models(m, family, level_frame))) {
          stop("Choose an equation that allows negative predictor values.")
        }
        check_fit_x_control(x_control, formula,
                            retrieve_var(level_frame, "x_var", error = TRUE),
                            x_range, prior_args$predictor_scale, report = FALSE)
        supplied <- prior_spec$overrides[[level]]
        if (direct) {
          check_asymptote_declaration(level_frame, family, m,
                                      prior_args$asymptote_observed, supplied)
          check_response_at_bound(level_frame, family, model = m,
                                  flat_remedy = "specify ecxflat for this level.")
        } else if (!"top" %in% supplied_curve_pars(supplied)) {
          supplied <- level_spec$source_priors[[level]]
        }
        check_control_top_prior(level_frame, family, m, supplied,
                                prior_args$prior_type, x_control, formula)
      }, error = function(e) {
        stop("At level \"", level, "\" (", m, "): ", conditionMessage(e),
             call. = FALSE)
      })
    }
  }
  # Report on the response only after every level has passed its checks, so
  # that no report precedes the refusal of a level.
  if (direct && is.null(prepare)) {
    blocks <- lapply(levs, function(level) {
      used <- uses_response_range_defaults(prior_spec$overrides[[level]],
                                           models[[level]], family)
      names(used)[used]
    })
    names(blocks) <- levs
    if (any(lengths(blocks))) {
      check_response_flattened(
        bdat, family, group = data[[group_var]], blocks = blocks,
        pool_dispersion = is.null(parse_disp_term(formula)),
        asymptote_observed = prior_args$asymptote_observed,
        x_control = fitted_x_control(x_control, formula)
      )
    }
  }
  source <- NULL
  if (!direct) {
    recorded_formula <- strip_by_from_formula(object$formula)
    prior_spec$source_values <- stats::setNames(lapply(levs, function(level) {
      joint_prior_values(object$fits[[level]], models[[level]],
                         swap_crf_model(recorded_formula, models[[level]]), family)
    }), levs)
    source <- list(route = "grouped", models = models,
                   disp_identity = isTRUE(disp_by_level),
                   fits = stats::setNames(lapply(levs, function(level) {
                     joint_posterior_fit(object$fits[[level]], models[[level]])
                   }), levs),
                   tags = level_spec$tags, shared = level_spec$shared,
                   levels = levs, group_var = group_var)
  }
  refit <- fit_bayesnec(formula = formula, data = data, model = rep_model,
                         brm_args = brm_args, level_spec = prior_spec,
                         joint_source = source, timeout = timeout,
                         prepare = prepare,
                         prior_type = prior_args$prior_type,
                         asymptote_observed = prior_args$asymptote_observed,
                         predictor_scale = prior_args$predictor_scale,
                         x_control = x_control)
  if (!is.null(prepare)) return(refit)
  out <- list(fit = refit$fit,
              model = if (composed) NA_character_ else rep_model,
              models = models, level_spec = level_spec,
              bayesnecformula = refit$bayesnecformula, init = refit$init,
              init_source = refit$init_source,
              group_var = group_var, levels = levs,
              disp_by_level = isTRUE(disp_by_level) && has_disp_par(family),
              data = data,
              family = family, model_weights = eq_weights,
              x_control = x_control,
              level_weights = if (!direct) joint_level_weights(object, models),
              model_weight_share = share)
  attr(out, "bnec_version") <- joint_version_table(out, version_record())
  out <- attach_bnec_record(out, models, models, NULL, refit$substitutions)
  allot_class(out, c("bayesnecjointfit", "bnecfit"))
}

#' Refuse an argument of the other refit_joint() method
#'
#' Each method passes \code{...} to \code{\link[brms]{brm}}, which fails on
#' an argument it does not take only after sampling.
#'
#' @param dots The \code{...} of the calling method, as a list.
#' @param arg The argument name to refuse.
#' @param owner The class whose method takes \code{arg}.
#' @param this The class of the object supplied.
#'
#' @return Invisibly \code{TRUE}, or an error.
#'
#' @noRd
refuse_joint_arg <- function(dots, arg, owner, this) {
  if (arg %in% names(dots)) {
    stop("`", arg, "` applies to refit_joint() on a ", owner, ", and this is",
         " a ", this, ". Remove it.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @noRd
refuse_joint_removed_args <- function(dots) {
  # refit_joint() passes `...` to bnec(), where `factorise` would fit the
  # factorised model again rather than the joint one.
  args <- as.character(names(dots))
  if (any(nzchar(args) & startsWith("factorise", args))) {
    stop("`factorise` is an argument of bnec(), not of refit_joint(), which",
         " always fits one joint model. Remove it.", call. = FALSE)
  }
  removed <- unique(vapply(names(dots), function(arg) {
    if (!nzchar(arg)) return(NA_character_)
    if (startsWith("model", arg)) return("model")
    if (startsWith("model_survival", arg)) return("model_survival")
    NA_character_
  }, character(1)))
  removed <- removed[!is.na(removed)]
  if (length(removed)) {
    stop("Name the equation in crf() in `formula` instead of passing `",
         paste(removed, collapse = "` or `"), "` to refit_joint().",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Refuse a joint formula on a different response or predictor scale
#'
#' @param formula The supplied formula.
#' @param original The factorised fit's formula.
#' @return Invisibly \code{TRUE}, or an error.
#' @noRd
check_joint_scale <- function(formula, original) {
  expression_parts <- function(x) {
    response <- hurdle_lhs_parts(formula.tools::lhs(x))$response
    terms <- rhs_term_calls(formula.tools::rhs(x))
    crf_terms <- Filter(function(term) is.call(term) &&
                          identical(term[[1]], quote(crf)), terms)
    if (length(crf_terms) != 1L) {
      stop("A supplied `formula` for refit_joint() must contain one crf()",
           " term naming the equation to fit.", call. = FALSE)
    }
    predictor <- match.call(crf, crf_terms[[1]])$x
    list(response = response, predictor = predictor)
  }
  old <- expression_parts(original)
  new <- expression_parts(formula)
  for (part in c("response", "predictor")) {
    if (!identical(old[[part]], new[[part]])) {
      stop("The supplied formula changes the ", part, " from `",
           deparse1(old[[part]]), "` to `", deparse1(new[[part]]),
           "`. Fit the grouped or hurdle model again on the new scale",
           " before calling refit_joint().", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' The equation each level of a grouped fit favours
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#'
#' @details The \code{\link{bayesnecgroupfit}} analogue of
#' \code{\link{best_crossed}}, which returns the best growth equation and the
#' best survival equation separately rather than one equation for the pair.
#'
#' @return A named \code{\link[base]{character}} vector, one equation per
#' level.
#'
#' @noRd
joint_level_equations <- function(object) {
  # Index by level, so that each name attached below matches its value and no
  # level is given another level's equation.
  out <- vapply(object$levels, function(l) {
    w <- fit_model_weights(object$fits[[l]])
    names(w)[which.max(w)]
  }, character(1))
  stats::setNames(out, object$levels)
}

#' The weight one equation holds at each level of a grouped fit
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param models A named \code{\link[base]{character}} vector, the equation to
#' report for each level.
#'
#' @details The share of each level's model weight held by the equation fitted
#' at that level, so it describes the fit, unlike the summed-weight share. An
#' equation \code{check_models()} dropped from a level holds zero there.
#'
#' @return A named \code{\link[base]{numeric}} vector, one per level.
#'
#' @noRd
joint_level_weights <- function(object, models) {
  out <- vapply(object$levels, function(l) {
    w <- fit_model_weights(object$fits[[l]])
    m <- unname(models[[l]])
    if (m %in% names(w)) unname(w[[m]]) else 0
  }, numeric(1))
  stats::setNames(out, object$levels)
}

#' The indicator columns and mask values a composed joint refit needs
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param data The data being fitted.
#' @param levels The factor levels, in coefficient order.
#' @param group_var The name of the factor column.
#'
#' @details Builds what \code{compose_level_formula()} reads from the data: a
#' tag per level, an indicator column per level written into the data, and a
#' mask value per level, the predictor value at which that level's equation is
#' evaluated on the rows it does not own.
#'
#' The mask value must be a value at which the level already evaluates its
#' equation, so it is the observation nearest the level's median, not the
#' median itself. It is read from the model frame, so a
#' \code{crf(log(x), ...)} formula masks on the transformed scale, and rows the
#' model frame dropped are dropped from the level vector too.
#'
#' @return A \code{\link[base]{list}} of \code{tags}, \code{inds},
#' \code{x_ref} and \code{data}.
#'
#' @importFrom stats model.frame median setNames
#'
#' @noRd
compose_level_data <- function(formula, data, levels, group_var) {
  tags <- level_par_tags(levels)
  inds <- setNames(paste0("bnecind", tags), levels)
  clash <- intersect(inds, names(data))
  if (length(clash) > 0) {
    stop("A joint refit across levels that favour different equations needs",
         " the column", if (length(clash) > 1) "s" else "", " ",
         paste0("\"", clash, "\"", collapse = ", "),
         ", which the data already ",
         if (length(clash) > 1) "hold" else "holds",
         ". Rename ", if (length(clash) > 1) "them" else "it",
         " and refit.", call. = FALSE)
  }
  mf <- model.frame(formula, data = data, run_par_checks = FALSE)
  keep <- seq_len(nrow(data))
  na_act <- attr(mf, "na.action")
  if (!is.null(na_act)) {
    keep <- keep[-as.integer(na_act)]
  }
  x_col <- retrieve_var(mf, "x_var", error = TRUE)
  lev_vec <- as.character(data[[group_var]])[keep]
  x_ref <- setNames(vapply(levels, function(l) {
    xv <- x_col[lev_vec == l & is.finite(x_col)]
    if (length(xv) == 0) {
      stop("Level \"", l, "\" has no usable predictor value, so a joint",
           " refit cannot be composed across the levels.", call. = FALSE)
    }
    xv[which.min(abs(xv - median(xv)))]
  }, numeric(1)), levels)
  for (l in levels) {
    data[[inds[[l]]]] <- as.numeric(as.character(data[[group_var]]) == l)
  }
  list(tags = as.list(tags), inds = as.list(inds), x_ref = as.list(x_ref),
       data = data)
}

#' The summed model weight of every equation in a grouped fit
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#'
#' @details The \code{\link{bayesnecgroupfit}} analogue of
#' \code{\link{best_crossed}}. Each level's weights sum to one, so an
#' equation's summed weight runs from zero to the number of levels, and
#' dividing by that number gives its share. An equation \code{check_models()}
#' dropped from a level contributes zero there rather than being left out,
#' because a level that could not fit it is evidence against fitting it
#' everywhere.
#'
#' It does not call \code{\link{crossed_group_weights}}, which refuses a fit
#' not weighted by pseudo-BMA. A sum over levels is defined under stacking too.
#'
#' @return A named \code{\link[base]{numeric}} vector, in decreasing order.
#'
#' @noRd
joint_equation_weights <- function(object) {
  per_level <- lapply(object$fits, fit_model_weights)
  models <- unique(unlist(lapply(per_level, names)))
  out <- vapply(models, function(m) {
    sum(vapply(per_level, function(w) {
      if (m %in% names(w)) w[[m]] else 0
    }, numeric(1)))
  }, numeric(1))
  sort(out, decreasing = TRUE)
}
