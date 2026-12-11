#' Best crossed model combination from a factorised hurdle fit
#'
#' Returns the growth and survival model pair carrying the highest crossed
#' weight, that is, the single combination \code{\link{crossed_weights}} favours.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @details The crossed weights are the outer product of the two components'
#' model weights (see \code{\link{crossed_weights}}), so the best pair is the
#' best growth model paired with the best survival model. It is returned as a
#' pair rather than assembled by eye because it is the natural starting point
#' for a joint refit: \code{\link{bnec_joint}} takes it directly.
#'
#' Selecting a single combination discards the rest of the crossed table, which
#' is a real loss where the weights are spread. Prefer model-averaged estimates
#' from the factorised fit itself unless a single fit is needed for a reason
#' the factorisation cannot serve – coupling the two blocks through a shared
#' group-level effect being the main one.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth},
#' \code{survival} (model names) and \code{weight} (the crossed weight of that
#' pair). Where both blocks are model sets weighted by a method other than
#' pseudo-BMA, the pair is each block's highest-weighted equation and
#' \code{weight} is \code{NA}, because \code{\link{crossed_weights}} has no
#' table for such a fit.
#'
#' @seealso \code{\link{crossed_weights}}, \code{\link{bnec_joint}},
#' \code{\link{bnec_hurdle}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$y[nec_data$x > 2.5] <- 0
#' fit <- bnec_hurdle(y ~ crf(x, c("nec3param", "nec4param", "ecx4param")),
#'                    data = nec_data)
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
#' Takes what a factorised fit favoured and refits it as one model expressing
#' structure the factorisation could not. For a
#' \code{\link{bayesnechurdlefit}} that is the model combination
#' \code{\link{crossed_weights}} favours, refitted with a two-block
#' (\code{hurdle_gamma}, \code{zero_inflated_beta}, \code{hurdle_poisson} or
#' \code{hurdle_negbinomial}) family. For a \code{\link{bayesnecgroupfit}} it
#' is the equation each level favours, composed into one model in which every
#' curve parameter takes a separate value per level of the grouping factor,
#' estimated in a single posterior.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}} returned by
#' \code{\link{bnec_hurdle}}, or of class \code{\link{bayesnecgroupfit}}
#' returned by \code{\link{bnec_group}}.
#' @param formula An optional \code{\link{bayesnecformula}} to fit instead of
#' the one held in \code{object}. Supply this to add structure the factorised
#' fit cannot include, for example a group-level term. A single equation in
#' \code{crf()} is fitted at every level of a grouped fit. For a hurdle fit,
#' \code{crf(..., survival = )} names the survival equation. A set or group
#' selects the highest-weighted equation among those fitted in \code{object}.
#' Without \code{formula}, the highest-weighted equation is chosen for each
#' block or level from the full set in \code{object}. A supplied formula must
#' contain \code{crf()} and keep the response variable and predictor expression
#' used in \code{object}. It may change other terms, including leaving out
#' \code{cens()}.
#' @param disp_by_level A \code{\link[base]{logical}}. Should the family's
#' dispersion parameter also take a separate value per level? Defaults to
#' \code{TRUE}. Grouped fits only; refused for a hurdle fit.
#' @param prior_type,asymptote_observed,predictor_scale The arguments of
#' \code{\link{bnec}} that build the default priors. Each defaults to the value
#' \code{object} was fitted with, and to the \code{\link{bnec}} default where
#' \code{object} does not record it, as a fit made by an earlier version of
#' \pkg{bayesnec} does not. Each must be named in full.
#' @param x_control The control concentration on the recorded predictor scale.
#' Defaults to the value recorded by the factorised fit.
#' @param ... Further arguments passed to \code{\link[brms]{brm}}.
#'
#' @details
#'
#' \bold{Why refit at all}
#'
#' The factorised and joint routes give equivalent inference where the two
#' components are independent, so a joint refit of the same pair of equations
#' adds nothing on its own – the estimates differ only by Monte Carlo noise.
#' What it adds is the ability to write structure that spans the two blocks,
#' which the factorisation cannot express by construction: a group-level effect
#' shared between response and survival makes the two posteriors dependent, and
#' a dependent posterior cannot be assembled from two fits run separately.
#'
#' The division of labour is therefore: fit the model sets with
#' \code{\link{bnec_hurdle}}, where all \code{n_growth * n_survival}
#' combinations can be compared from two fits; choose a combination from
#' \code{\link{crossed_weights}}; then refit that one jointly here, adding the
#' shared structure. Model averaging happens in the first step, because the
#' joint route can only average over the response block.
#'
#' \bold{Inputs from the earlier fit}
#'
#' The response variable, predictor and data are taken from \code{object}, and
#' the family follows the growth component: \code{hurdle_gamma} where that was
#' fitted as a Gamma, \code{zero_inflated_beta} where it was a Beta, and the
#' corresponding count hurdle where it was Poisson or negative binomial.
#' A left-censored survivor in a Gamma growth component is refitted as an
#' interval from zero to its recorded bound. This conditions its response on
#' known survival, as the factorised fit does. The recorded response stays
#' positive in the returned data and in the package's checks and plots.
#' The corresponding zero-inflated Beta joint refit is refused, because Stan
#' fails to initialise when it evaluates the beta CDF at zero with sampled
#' shape parameters. The factorised fit remains available. Supplying a
#' \code{formula} without \code{cens()} instead fits those values as exact
#' observations at their recorded bounds.
#' For either class, the default priors are built with the
#' \code{prior_type}, \code{asymptote_observed} and \code{predictor_scale}
#' \code{object} was fitted with, unless those arguments are supplied. A grouped
#' fit made with \code{asymptote_observed = FALSE} is therefore refitted under
#' the same declaration, and the recorded control concentration is used again.
#' A curve parameter that takes a separate value in each level or hurdle block
#' takes the prior that level or block was fitted with: the default built on
#' its own observations, or the prior supplied to the earlier fit. A
#' dispersion given a value per level likewise takes that level's prior, on
#' the scale of the dispersion itself rather than its logarithm. A parameter
#' shared across the levels, and a term new in the joint model, take the
#' default built on the pooled data. A \code{prior} supplied here takes
#' precedence over all of these; on the composed grouped route it names the
#' tagged parameters, such as \code{topCuLv1}. brms control arguments use
#' their defaults again unless supplied.
#'
#' Each chain starts from a different posterior draw of the earlier fit, for
#' every parameter the earlier fit also estimated. A parameter with no
#' counterpart there, such as a new group-level term, keeps its usual initial
#' value, as does any element whose draw falls outside a bound of the joint
#' model. A supplied \code{init} takes precedence. It is refused where the
#' grouped levels favour different equations, because the joint model renames
#' their parameters. The returned object's \code{init_source} records the
#' source draw at each level or hurdle block, the elements mapped and kept,
#' and any values excluded by a joint bound.
#'
#' A \code{disp()} term in the formula held in \code{object} is kept, and in
#' the joint model it applies to the dispersion parameter of the positive
#' block. The variance function is written in the component mean \code{mu} of
#' that block and centred on the positive responses, as it is for the growth
#' component, so the joint model fits the same variance function (see
#' \code{\link{bnec}}). A \code{formula} supplied here replaces the held one,
#' so a \code{disp()} term is fitted only where it is written in that formula.
#' A negative binomial growth component fitted with a \code{disp()} term is
#' refitted as a \code{hurdle_negbinomial} whose shape follows the same
#' sub-model.
#'
#' \bold{The joint refit of a grouped fit}
#'
#' \code{\link{bnec_group}} fits each level of a factor separately, and a
#' group-level term such as \code{ogl()} or \code{(nec | site)} pools the
#' levels towards a common curve. Neither fits one model in which every level
#' has its own curve parameters estimated together, which is what this route
#' adds. Where the levels share a parameter, through a group-level term in
#' \code{formula} or through \code{disp_by_level = FALSE}, their posteriors are
#' dependent, and a contrast between two levels is taken between their draws
#' from the same posterior iteration, as \code{\link{compare_posterior}} takes
#' it. Under the defaults the levels share no parameter,
#' so their posteriors are independent, as they are in a
#' \code{\link{bnec_group}} fit. With no shared term and the default
#' arguments, the joint model has the likelihood and priors of the separate
#' fits, so its estimates differ from theirs by Monte Carlo error alone, with
#' one exception. Where every level fits the same equation, brms cannot bound
#' one coefficient at a time, so each curve parameter is bounded by the union
#' of the levels' bounds rather than by each level's own.
#'
#' Each level is fitted the equation its own model weights favour, which is the
#' \code{\link{bayesnecgroupfit}} analogue of what \code{\link{best_crossed}}
#' does for a hurdle fit: that function returns the best growth equation and
#' the best survival equation separately, and the two blocks of one joint
#' hurdle model then carry different equations. One \pkg{brms} model can carry
#' a different functional form per level, because the mean is arbitrary
#' arithmetic over data columns and parameters: each level's equation is
#' multiplied by an indicator that is one on that level's rows and zero
#' elsewhere, and the terms are summed.
#'
#' Where every level favours the same equation the sum reduces to that equation
#' with each parameter's \code{~ 1} replaced by \code{~ 0 + <group_var>}, which
#' is dummy coding of the factor onto the curve, and that is what is built.
#' A supplied formula naming one equation in \code{crf()} fits that equation
#' at every level, giving the same reduced form.
#'
#' A group-level term cannot be added to a refit whose levels chose different
#' equations, because the levels then share no parameter for it to be written
#' on. Name one equation in \code{crf()} to fit it everywhere, which is the form
#' such a term applies to.
#'
#' \code{disp_by_level} decides whether the family's dispersion parameter is
#' also estimated per level. \code{FALSE} shares one dispersion across the
#' levels, which is the model for a measurement error that is a property of the
#' assay rather than of the level.
#'
#' \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{nec}},
#' \code{\link{ecnsec}} and \code{\link{exceedance}} on the returned object
#' give one row per level, and \code{\link{autoplot}} draws one panel per
#' level. \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{ecnsec}} and
#' \code{\link{exceedance}} return the \code{\link[base]{data.frame}} a
#' \code{\link{bayesnecgroupfit}} returns, and \code{\link{nec}} adds columns
#' naming each level's equation and the type of its estimate. Each level is
#' estimated on its own prediction grid, so the estimate for a level is read
#' off that level's curve alone.
#'
#' The returned \code{\link{bayesnecjointfit}} has the other methods of a
#' \code{\link{bayesnecfit}} as well, such as \code{summary()},
#' \code{plot()}, \code{\link{check_fit}}, \code{\link{rhat}} and
#' \code{update()}, each returning one result per level where it returns one
#' per fit; \code{\link{bayesnecjointfit}} lists them. \code{\link{amend}},
#' \code{\link{pull_out}}, \code{c()} and \code{+} stop on it with a message
#' naming what to use instead, because each of its levels has one equation
#' and it is not a model set.
#'
#' @return For a \code{\link{bayesnechurdlefit}}, an object of class
#' \code{\link{bayesnecfit}}; for a \code{\link{bayesnecgroupfit}}, an object
#' of class \code{\link{bayesnecjointfit}}.
#'
#' @seealso \code{\link{bnec_hurdle}}, \code{\link{bnec_group}},
#' \code{\link{crossed_weights}}, \code{\link{best_crossed}}, \code{\link{bnec}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$y[nec_data$x > 2.5] <- 0
#' nec_data$tank <- factor(rep(1:10, length.out = nrow(nec_data)))
#' fit <- bnec_hurdle(y ~ crf(x, c("nec3param", "nec4param", "ecx4param")),
#'                    data = nec_data)
#' # the pair crossed_weights() favours, refitted as one model
#' fit_j <- bnec_joint(fit)
#' # the same pair with a group-level effect the factorisation cannot carry
#' fit_r <- bnec_joint(fit, formula = y ~ crf(x, "nec3param") + (nec | tank))
#'
#' # a grouped fit, refitted as one model with a value per level
#' data(nec_data)
#' nec_data$site <- factor(rep(c("a", "b"), length.out = nrow(nec_data)))
#' fits <- bnec_group(y ~ crf(x, c("nec3param", "nec4param")),
#'                    data = nec_data, group_var = "site")
#' joint <- bnec_joint(fits)
#' }
#'
#' @export
bnec_joint <- function(object, ...) {
  UseMethod("bnec_joint")
}

#' @rdname bnec_joint
#' @export
bnec_joint.default <- function(object, ...) {
  stop("bnec_joint requires an object of class bayesnechurdlefit, as",
       " returned by bnec_hurdle(), or of class bayesnecgroupfit, as",
       " returned by bnec_group().", call. = FALSE)
}

#' @rdname bnec_joint
#' @export
bnec_joint.bayesnechurdlefit <- function(object, formula = NULL, ...,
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
  # formula has not passed bnec_hurdle()'s check.
  supplied_formula <- !is.null(formula)
  if (!supplied_formula) {
    formula <- object$formula
  }
  formula <- bayesnecformula(formula, env = parent.frame())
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
  # Matched case-insensitively: bayesnec's identity-link families report
  # lower-case tags ("gamma", "beta") while the map is keyed on the stats/brms
  # constructor names ("Gamma", "beta").
  joint_fam <- names(hurdle_mu_fams)[match(tolower(mu_fam),
                                           tolower(unname(hurdle_mu_fams)))]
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
             " term, pass bnec_joint() a `formula` that leaves out disp().",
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
  bnec(formula, data = object$data, family = joint_fam,
       prior_type = prior_args$prior_type,
       asymptote_observed = prior_args$asymptote_observed,
       predictor_scale = prior_args$predictor_scale,
       x_control = x_control, .bayesnec_joint_source = joint_source, ...)
}

#' @rdname bnec_joint
#'
#' @importFrom chk chk_logical
#'
#' @export
bnec_joint.bayesnecgroupfit <- function(object, formula = NULL,
                                        disp_by_level = TRUE, ...,
                                        prior_type = NULL,
                                        asymptote_observed = NULL,
                                        predictor_scale = NULL,
                                        x_control = NULL) {
  chk_logical(disp_by_level)
  refuse_joint_removed_args(list(...))
  # Every level is fitted by the same call, so the first records them all.
  prior_args <- recorded_prior_args(object$fits[[1]], prior_type,
                                    asymptote_observed, predictor_scale)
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
  n_lev <- length(object$levels)
  supplied_formula <- !is.null(formula)
  if (!supplied_formula) {
    formula <- object$formula
  }
  formula <- bayesnecformula(formula, env = parent.frame())
  # Check the formula before swap_crf_model(), as the bayesnechurdlefit method
  # does: a supplied formula has not passed bnec_group()'s check.
  check_syntactic_names(formula)
  check_crf_formula_operator(formula)
  if (supplied_formula) check_joint_scale(formula, object$formula)
  requested <- if (supplied_formula) get_model_from_formula(formula) else names(eq_weights)
  if (length(requested) == 1L) {
    models <- stats::setNames(rep(requested, n_lev), object$levels)
    share <- if (requested %in% names(eq_weights))
      unname(eq_weights[[requested]]) / n_lev else NA_real_
  } else {
    models <- vapply(object$levels, function(level) {
      weights <- fit_model_weights(object$fits[[level]])
      choices <- intersect(requested, names(weights))
      if (!length(choices)) {
        stop("No equation named in crf() was fitted at level \"", level,
             "\", so weights cannot select a joint refit.", call. = FALSE)
      }
      choices[which.max(weights[choices])]
    }, character(1))
    share <- NA_real_
  }
  composed <- length(unique(models)) > 1
  # Refuse a non-syntactic grouping variable for every refit. The name is
  # written into formula text, where a name needing backticks fails to parse,
  # wherever every level is fitted one equation or the dispersion takes a value
  # per level. Other refits never write it, but the branch taken follows from
  # the weights, not the call, so the rule does not depend on the branch.
  # bnec_group() accepts the name, because its fits never write it.
  if (!identical(object$group_var, make.names(object$group_var))) {
    stop("The grouping variable \"", object$group_var, "\" is not a",
         " syntactic R name. bnec_joint() writes it into the formula it",
         " builds, as `0 + ", object$group_var, "`, wherever every level is",
         " fitted one equation or the dispersion takes a value per level, and",
         " a name that has to be written in backticks cannot be parsed there.",
         " It is refused for every refit, so that whether a column is",
         " accepted does not depend on which equations the levels favour.",
         " Rename the column in the data, for example with make.names(),",
         " which gives \"", make.names(object$group_var), "\", and fit the",
         " grouped model again with bnec_group().", call. = FALSE)
  }
  family <- unmark_family(validate_family(object$family))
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
  group_var <- object$group_var
  data <- object$data
  # Set the levels explicitly. brms orders the coefficients by levels(), and a
  # character column would be levelled alphabetically, so this keeps `levels`
  # on the returned object in coefficient order.
  data[[group_var]] <- factor(data[[group_var]], levels = object$levels)
  # The composed branch builds its formula and priors from `models`, but
  # fit_bayesnec() still needs one equation, rep_model, for the model frame,
  # the data check and the failure record. Use the first level's, which is
  # one of the equations fitted.
  rep_model <- unname(models[[1]])
  formula <- swap_crf_model(formula, rep_model)
  level_spec <- list(group_var = group_var, levels = object$levels,
                     models = as.list(models), composed = composed,
                     nlpars = names(get(paste0("bf_", rep_model))[[2]]),
                     disp = isTRUE(disp_by_level),
                     source_disp_priors = lapply(object$levels, function(l) {
                       joint_recorded_disp_prior(object$fits[[l]],
                                                 models[[l]], family)
                     }),
                     source_priors = lapply(object$levels, function(l) {
                       joint_recorded_prior(object$fits[[l]], models[[l]])
                     }))
  names(level_spec$source_priors) <- object$levels
  names(level_spec$source_disp_priors) <- object$levels
  # A supplied init for ordinary curve names cannot initialise the tagged
  # parameters of a composed model.
  dot_names <- names(list(...))
  if (composed && "init" %in% dot_names) {
    stop("`init` cannot be supplied where the levels favour different equations (",
         paste0("\"", object$levels, "\": ", unname(models), collapse = "; "),
         "), because each level's parameters are renamed for the composed",
         " model. Name one equation in crf() to fit it at every level, which keeps",
         " the parameter names the equation's own.", call. = FALSE)
  }
  if (composed && !is.null(parse_group_terms(formula, rep_model))) {
    stop("The levels favour different equations (",
         paste0("\"", object$levels, "\": ", unname(models), collapse = "; "),
         "), so each level's curve is a separate set of parameters and a",
         " group-level term cannot be written across them. Name one equation in crf() to",
         " fit one equation at every level, which is the form a group-level",
         " term applies to.", call. = FALSE)
  }
  disp_note <- if (isTRUE(disp_by_level) && has_disp_par(family)) {
    paste0(", and a separate ", disp_dpar(family), " per level")
  } else {
    ""
  }
  # Announce the refit before building the data, so that a failure there
  # follows a message naming the equations chosen.
  if (composed) {
    message("Refitting jointly as one model composing ",
            paste0(unname(models), " at \"", object$levels, "\"",
                   collapse = ", "),
            ", each level with its own curve parameters", disp_note, ".")
  } else {
    message("Refitting jointly as one ", rep_model,
            " model with a separate ",
            paste0(names(get(paste0("bf_", rep_model))[[2]]),
                   collapse = ", "),
            " per level of \"", group_var, "\"", disp_note, ".")
  }
  if (composed) {
    level_spec <- c(level_spec,
                    compose_level_data(formula, data, object$levels,
                                       group_var))
    data <- level_spec$data
    level_spec$data <- NULL
    level_spec$nlpars <- unlist(lapply(object$levels, function(l) {
      paste0(names(get(paste0("bf_", models[[l]]))[[2]]),
             level_spec$tags[[l]])
    }))
  }
  brm_args <- list(...)
  brm_args$family <- family
  bdat <- model.frame(formula, data = data)
  check_fit_x_control(x_control, formula,
                      retrieve_var(bdat, "x_var", error = TRUE),
                      predictor_scale = prior_args$predictor_scale)
  if (!is.null(x_control) &&
      identical(prior_args$prior_type, "regularizing")) {
    for (level in object$levels) {
      level_frame <- bdat[data[[group_var]] == level, , drop = FALSE]
      attr(level_frame, "bnec_pop") <- attr(bdat, "bnec_pop")
      check_control_top_prior(level_frame, family, models[[level]],
                              brm_args$prior,
                              prior_args$prior_type, x_control, formula)
    }
  }
  prior_spec <- level_spec
  prior_spec$source_values <- stats::setNames(lapply(object$levels,
    function(level) joint_prior_values(object$fits[[level]], models[[level]],
                                       object$formula, family)),
    object$levels)
  refit <- fit_bayesnec(formula = formula, data = data, model = rep_model,
                         brm_args = brm_args, level_spec = prior_spec,
                         joint_source = list(route = "grouped",
                           models = models,
                           disp_identity = isTRUE(disp_by_level),
                           fits = stats::setNames(lapply(object$levels,
                             function(level) joint_posterior_fit(
                               object$fits[[level]], models[[level]])),
                             object$levels),
                           tags = level_spec$tags,
                           levels = object$levels,
                           group_var = group_var),
                         prior_type = prior_args$prior_type,
                         asymptote_observed = prior_args$asymptote_observed,
                         predictor_scale = prior_args$predictor_scale,
                         x_control = x_control)
  out <- list(fit = refit$fit,
              model = if (composed) NA_character_ else rep_model,
              models = models, level_spec = level_spec,
              bayesnecformula = refit$bayesnecformula, init = refit$init,
              init_source = refit$init_source,
              group_var = group_var, levels = object$levels,
              disp_by_level = isTRUE(disp_by_level), data = data,
              family = family, model_weights = eq_weights,
              x_control = x_control,
              level_weights = joint_level_weights(object, models),
              model_weight_share = share)
  attr(out, "bnec_version") <- joint_version_table(out, version_record())
  allot_class(out, c("bayesnecjointfit", "bnecfit"))
}

#' Refuse an argument of the other bnec_joint() method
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
    stop("`", arg, "` applies to bnec_joint() on a ", owner, ", and this is",
         " a ", this, ". Remove it.", call. = FALSE)
  }
  invisible(TRUE)
}

#' @noRd
refuse_joint_removed_args <- function(dots) {
  removed <- unique(vapply(names(dots), function(arg) {
    if (!nzchar(arg)) return(NA_character_)
    if (startsWith("model", arg)) return("model")
    if (startsWith("model_survival", arg)) return("model_survival")
    NA_character_
  }, character(1)))
  removed <- removed[!is.na(removed)]
  if (length(removed)) {
    stop("Name the equation in crf() in `formula` instead of passing `",
         paste(removed, collapse = "` or `"), "` to bnec_joint().",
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
      stop("A supplied `formula` for bnec_joint() must contain one crf()",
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
           " before calling bnec_joint().", call. = FALSE)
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
