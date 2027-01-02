#' Priors of a bayesnec model
#'
#' Returns priors in the form that \code{\link{bnec}} accepts through its
#' \code{prior} argument: either the priors a fit used, or those
#' \code{\link{bnec}} would generate from a formula and data, without
#' fitting.
#'
#' @param object A \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}
#' returned by \code{\link{bnec}}, a \code{\link{bayesnechurdlefit}} or
#' \code{\link{bayesnecgroupfit}} returned by \code{\link{bnec}} with
#' \code{factorise = TRUE}, or a \code{\link{bayesnecjointfit}}
#' returned by \code{\link{bnec}} or \code{\link{refit_joint}}. To inspect
#' priors before fitting, supply a \code{\link{bayesnecformula}}, a
#' \code{\link[stats]{formula}} or a \code{\link[base]{character}} string
#' that can be coerced to one.
#' @param ... For a grouped fit, \code{level}, one level or \code{NULL} (the
#' default) for every level. Any other argument is refused.
#'
#' @details For a fitted object, \code{get_priors()} returns the priors the
#' fit used, including any supplied through \code{prior}. For a
#' \code{\link{bayesnecgroupfit}}, the result is a list named by level.
#' Each entry is a \code{\link[brms]{brmsprior}} for one equation or a
#' list named by equation for a model set. If only one equation in a
#' set fitted successfully, its name is retained so that its priors
#' apply only to that equation on a second fit. To fit the levels separately
#' again, use \code{bnec(formula, data = data, family = fit$family,
#' factorise = TRUE, prior = get_priors(fit))} with the original formula.
#' See \code{\link{factorised_levels}} for the naming rules.
#'
#' For a formula and data, it returns the priors \code{\link{bnec}} would
#' generate, so that they can be inspected and edited before fitting. It
#' makes the checks \code{\link{bnec}} makes: unless a family is supplied it
#' is chosen from the data as \code{\link{bnec}} chooses it, equations not
#' valid for the family, or with no parameter for a group-level term of the
#' formula to act on, are dropped with the same message, and a substituted
#' response value is reported. It differs in two respects: it does not report
#' a response divided by its maximum or its control mean, and where every
#' observation of a bounded response is at one bound, a set of equations is
#' refused, whereas \code{\link{bnec}} fits \code{"ecxflat"} alone. For the
#' same formula, data, family and \code{prior}, the two routes give the same
#' priors.
#'
#' A supplied \code{prior} replaces the default for each parameter it sets.
#' Two settings that \code{\link{bnec}} refuses without a prior are then
#' accepted, as they are by \code{\link{bnec}}: \code{asymptote_observed =
#' FALSE} for a response with no floor, such as a \code{gaussian} response
#' below zero, given a prior on \code{bot}; and \code{prior_type =
#' "regularizing"} with no response at the control, given a prior on
#' \code{top}.
#'
#' For a formula with \code{by}, specify one equation per level to obtain
#' the joint priors. Curve priors use each level's data. Priors on shared
#' terms use the pooled data. Where the levels use a common equation,
#' each curve parameter has one coefficient per level. Where the family
#' has a separate dispersion parameter per level, its priors have class
#' \code{"b"}, with \code{coef} naming the level coefficient and
#' \code{dpar} the dispersion parameter. For the priors of separate fits, call
#' \code{get_priors()} on the \code{\link{bayesnecgroupfit}}. To inspect
#' them before fitting, omit \code{by} and call \code{get_priors()} on
#' each level's data with its equations and the common family.
#'
#' The result includes the priors on the parameters of each equation, on the
#' parameters \code{c0}, \code{c1} and \code{c2} of a variance function in
#' \code{disp()} (see \code{\link{bayesnecformula}}), and on the standard
#' deviations of group-level terms. It does not include a prior on the
#' family's dispersion parameter (\code{sigma}, \code{shape} or \code{phi})
#' where that parameter is constant, or on the coefficients of a
#' \code{disp(~x)} sub-model: \pkg{brms} sets those by its own defaults. A
#' prior on \code{sigma}, \code{shape} or \code{phi} can be added to the set
#' passed to \code{bnec(prior = )}. \pkg{brms} then uses it in place of its
#' default, Stan chooses the initial value of that parameter, and
#' \code{get_priors()} on the fit returns it. A prior on a coefficient of a
#' \code{disp(~x)} sub-model, of class \code{"b"} with \code{dpar} set, is
#' refused.
#'
#' \code{\link{pull_prior}} returns the whole \code{brmsprior} of a fit,
#' including the \pkg{brms} defaults and the duplicated rows that \pkg{brms}
#' adds, which \code{\link{bnec}} does not accept back through \code{prior}.
#'
#' In a single curve without \code{by}, each curve parameter has one
#' coefficient, its intercept. A prior naming the parameter and no
#' coefficient applies to that intercept. In a formula passed
#' directly to \code{\link[brms]{brm}} with a parameter extended, as in
#' \code{top ~ treatment}, the same prior applies to the intercept and to each
#' treatment contrast, although a contrast need not have the range of
#' \code{top}. Under \code{top ~ 0 + treatment}, each coefficient is the
#' \code{top} of one treatment, and a shared prior can be appropriate.
#' \code{\link[brms]{get_prior}} lists the coefficients of such a formula.
#' Adding \code{coef = "Intercept"} does not convert the priors, because
#' \pkg{brms} does not allow \code{coef} together with \code{lb} or
#' \code{ub}, which several of the generated priors set.
#'
#' @return For one equation, a \code{\link[brms]{brmsprior}}. For a model
#' set, a \code{\link[base]{list}} of them named by equation, in the form
#' \code{\link{bnec}} accepts. For a \code{\link{bayesnechurdlefit}}, a
#' \code{\link[base]{list}} of two such results, \code{growth} and
#' \code{survival}. For a \code{\link{bayesnecgroupfit}}, the result for one
#' level, or a named list of the results by level. For a
#' \code{\link{bayesnecjointfit}}, one \code{\link[brms]{brmsprior}},
#' because the levels share one fit. Where equations differ, each level's
#' curve parameters have a suffix as described in \code{\link{bayesnecjointfit}}.
#'
#' @seealso \code{\link{bnec}}, \code{\link{pull_prior}},
#' \code{\link{check_priors}}, \code{\link{show_params}}
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' # the priors a fit used, ready to pass back to bnec(prior = )
#' get_priors(manec_example)
#' # the priors bayesnec would generate, without fitting anything
#' get_priors(y ~ crf(x, "nec3param"), data = nec_data)
#'
#' @export
get_priors <- function(object, ...) {
  UseMethod("get_priors")
}

#' @noRd
#' @export
get_priors.default <- function(object, ...) {
  stop("get_priors() takes an object fitted by bnec, or a formula and data.",
       " You supplied an object of class \"", class(object)[1], "\".",
       call. = FALSE)
}

#' @noRd
#' @export
get_priors.bayesnecfit <- function(object, ...) {
  refuse_fit_dots(...)
  usable_prior(object$fit$prior)
}

#' @noRd
#' @export
get_priors.bayesnecjointfit <- function(object, ...) {
  refuse_fit_dots(...)
  usable_prior(object$fit$prior, joint = TRUE)
}

#' @noRd
#' @export
get_priors.bayesmanecfit <- function(object, ...) {
  refuse_fit_dots(...)
  lapply(object$mod_fits, function(x) usable_prior(x$fit$prior))
}

#' @noRd
#' @export
get_priors.bayesnechurdlefit <- function(object, ...) {
  refuse_fit_dots(...)
  # Two separate fits with two separate model sets, so two sets of priors; there
  # is no single prior object that would reproduce the pair.
  list(growth = get_priors(object$growth),
       survival = get_priors(object$survival))
}

#' @rdname get_priors
#'
#' @param data A \code{\link[base]{data.frame}} containing the variables the
#' formula names. It is required with a formula.
#' @param family A \code{\link[stats]{family}}, as passed to
#' \code{\link{bnec}}. The default \code{NULL} chooses it from the data as
#' \code{\link{bnec}} does.
#' @param prior Priors to use in place of the defaults, in the forms
#' \code{\link{bnec}} accepts: a \code{\link[brms]{brmsprior}}, or for a
#' model set a \code{\link[base]{list}} of them named by equation. A
#' formula with \code{by} specifies a joint model. Supply one
#' \code{brmsprior} with the joint coefficients. As in
#' \code{\link{bnec}}, a warning names the parameters completed from the
#' defaults and a message names any equation omitted from the list. Both
#' give the values of \code{prior_type} and \code{asymptote_observed}.
#' If the defaults cannot be built, a warning names the coefficients
#' that would have flat priors, including those of the survival equation,
#' a variance function or \code{ogl()}. For a single curve or a hurdle
#' component, a curve coefficient with bounds alone has a flat prior within
#' those bounds. Bounds on a group-level standard deviation restrict its
#' distribution. See \code{\link{bnec}}. The default \code{NULL} returns
#' the defaults.
#' @param prior_type A \code{\link[base]{character}} string, either
#' \code{"uninformative"} (the default) or \code{"regularizing"}. See
#' \code{\link{bnec}}.
#' @param asymptote_observed A \code{\link[base]{logical}} declaring whether
#' the response at the highest predictor level reached the lower asymptote of
#' the curve. The default is \code{TRUE}. \code{FALSE} replaces the
#' \code{bot} prior and removes the upper bound of the \code{nec} and
#' \code{ec50} priors, as in a fit with that declaration. See
#' \code{\link{bnec}}.
#' @param predictor_scale A \code{\link[base]{character}} string declaring
#' whether the predictor is a \code{"concentration"} or already on a
#' \code{"log"} scale. The default \code{"auto"} decides from the data. See
#' \code{\link{bnec}}.
#' @param x_control The control concentration on the recorded predictor scale,
#' as in \code{\link{bnec}}. It sets the lower bound of the default
#' \code{nec} and \code{ec50} priors. A regularising \code{top} prior needs an
#' observed response at this concentration, unless \code{prior} sets
#' \code{top}.
#'
#' @inherit get_priors return details examples
#'
#' @method get_priors formula
#'
#' @importFrom stats model.frame
#' @importFrom chk chk_flag
#'
#' @export
get_priors.formula <- function(object, data, family = NULL, prior = NULL,
                               prior_type = "uninformative",
                               asymptote_observed = TRUE,
                               predictor_scale = "auto", x_control = NULL,
                               ...) {
  # A bayesnecformula has class c("formula", "bayesnecformula"), so dispatch
  # reaches this method for both. The bayesnecformula method forwards here;
  # forwarding the other way would recurse.
  refuse_formula_dots(...)
  object <- bayesnecformula(object, env = parent.frame())
  if (missing(data)) {
    stop("Argument `data` is required when get_priors() is given a formula:",
         " every default prior is derived from the data. See ?get_priors.",
         call. = FALSE)
  }
  prior_type <- match.arg(prior_type, c("uninformative", "regularizing"))
  chk_flag(asymptote_observed)
  predictor_scale <- validate_predictor_scale(predictor_scale)
  if (!is.null(get_by_from_formula(object))) {
    link_source <- family_link_source(substitute(family), env = parent.frame())
    args <- if (is.null(family)) list() else list(family = family)
    if (!is.null(prior)) args$prior <- prior
    out <- direct_joint(object, data, args, link_source, prior_type,
                        asymptote_observed, predictor_scale, x_control,
                        prepare = "priors")
    rownames(out) <- NULL
    return(out)
  }
  check_prior_input(prior)
  bdat <- model.frame(object, data = data, run_par_checks = TRUE)
  # Check for missing values immediately after the model frame, as bnec()
  # does, so that no check below reads a frame with rows already dropped.
  check_complete_cases(bdat)
  validate_predictor_scale(
    predictor_scale, retrieve_var(bdat, "x_var", error = TRUE)
  )
  check_fit_x_control(x_control, object,
                      retrieve_var(bdat, "x_var", error = TRUE),
                      predictor_scale = predictor_scale, report = FALSE)
  # Read from `data`, as bnec() does: the variables of a disp(~...) term are
  # not in the model frame.
  check_disp_finite(object, data)
  # Run the sequence bnec() runs, through the same functions, so that the
  # priors returned are the priors bnec() would fit.
  link_source <- family_link_source(substitute(family), env = parent.frame())
  fam_args <- if (is.null(family)) list() else list(family = family)
  family <- retrieve_valid_family(fam_args, bdat, link_source = link_source)
  # Refuse a missing trials() term here, once, as bnec() does, before the
  # bound check and the substitution report read the response.
  check_trials_term(bdat, family)
  # Refuse a response at a bound once, before the substitution report below.
  # A curve equation has no prior on such a response, so a set holding one is
  # refused; ecxflat named alone is allowed. Unlike bnec(), this does not
  # substitute ecxflat for the set.
  requested <- get_model_from_formula(object)
  check_response_at_bound(bdat, family, model = requested)
  model <- check_models(requested, family, bdat)
  model <- check_group_terms(model, object)$model
  model_survival <- check_model_survival(
    get_survival_from_formula(object), family, bdat
  )
  check_control_top_prior(bdat, family, model, prior, prior_type,
                          x_control, object, model_survival = model_survival)
  if (length(model) == 0) {
    stop("No valid models have been supplied for this data type.",
         call. = FALSE)
  }
  # Report substitutions once, here: check_data() below runs once per model
  # and does not report them. The priors are built from the substituted
  # response, so the user must be told it differs from the data supplied.
  report_substitutions(
    substitution_record(retrieve_var(bdat, "y_var", error = TRUE),
                        retrieve_cens(bdat), family),
    on_fit = FALSE
  )
  disp_spec <- parse_disp_term(object)
  # The disp() checks bnec() makes before its model loop, in the same order and
  # on the same response, so a term bnec() refuses gets the same message here.
  if (!is.null(disp_spec)) {
    check_disp_spec(disp_spec, family, response = disp_response(bdat, family))
    if (shape_in_reported_mean(object, family)) {
      check_disp_count_truncation(object, family)
    }
  }
  out <- lapply(model, function(m) {
    single_form <- single_model_formula(object, m)
    m_dat <- model.frame(single_form, data = data, run_par_checks = TRUE)
    # Run check_data() as fit_bayesnec() does: it can shift the response the
    # prior is built from, for instance moving zeros off a bound.
    checked <- check_data(data = m_dat, family = family, model = m)
    y <- checked$mod_dat$y
    if (checked$family$family %in% c("binomial", "beta_binomial")) {
      y <- y / checked$mod_dat$trials
    }
    # Divide by a rate() denominator as well: top and bot are on the rate
    # scale, and a prior built from raw counts is misplaced without warning.
    if (!is.null(checked$mod_dat$denom)) {
      y <- y / checked$mod_dat$denom
    }
    group_spec <- parse_group_terms(single_form, m)
    build <- function(supplied_pars = character(0)) {
      define_prior(m, checked$family, checked$mod_dat$x, y,
                   prior_type = prior_type,
                   asymptote_observed = asymptote_observed,
                   model_survival = model_survival,
                   predictor_scale = predictor_scale,
                   x_control = x_control,
                   x_control_fitted = if (is.null(x_control)) NULL else
                     sub_x_transformation(x_control, single_form),
                   disp_spec = disp_spec,
                   group_spec = group_spec,
                   rate_response = !is.null(checked$mod_dat$denom),
                   truncated_response = isTRUE(attr(
                     single_form, "bayesnec_internal_truncation")),
                   tested_range = attr(single_form, "bayesnec_tested_range"),
                   tested_levels = attr(single_form, "bayesnec_tested_levels"),
                   supplied_pars = supplied_pars)
    }
    supplied <- validate_priors(prior, m, prior_type, asymptote_observed)
    if (is.null(supplied)) {
      return(build())
    }
    # Complete the supplied set as add_brm_defaults() does, so that the result
    # is the set bnec() fits, including the warning each path raises.
    defaults <- try(build(supplied_curve_pars(supplied)), silent = TRUE)
    completed <- if (inherits(defaults, "try-error")) {
      warn_unfilled_prior(supplied, m, checked$family, model_survival,
                          disp_spec, group_spec)
      supplied
    } else {
      fill_missing_priors(
        supplied, defaults, m, prior_type, asymptote_observed,
        group_terms = brms::get_prior(
          wrangle_model_formula(m, single_form, m_dat, checked$family,
                                model_survival = model_survival),
          write_back_checks(data, m_dat, "y_var", checked$mod_dat$y),
          family = checked$family))
    }
    check_transformed_par_bounds(completed, group_spec, checked$family)
    completed
  })
  names(out) <- model
  if (length(out) == 1) {
    out[[1]]
  } else {
    out
  }
}

#' @noRd
#' @export
get_priors.bayesnecformula <- function(object, data, ...) {
  get_priors.formula(object, data = data, ...)
}

#' @noRd
#' @export
get_priors.character <- function(object, data, ...) {
  get_priors.formula(bayesnecformula(object, env = parent.frame()),
                     data = data, ...)
}

#' Refuse arguments that get_priors() would not use
#'
#' \code{refuse_fit_dots()} serves the methods for a fitted object, which
#' return the stored priors; \code{refuse_formula_dots()} serves the formula
#' method.
#'
#' @param ... The \code{...} of the calling method.
#'
#' @return \code{NULL}, invisibly.
#'
#' @noRd
refuse_fit_dots <- function(...) {
  if (...length() > 0) {
    stop("get_priors() on a fitted object returns the priors that fit used",
         " and takes no further argument, but this call supplied ",
         dots_label(...), ". To build priors from a formula and data, pass",
         " those instead.", call. = FALSE)
  }
  invisible(NULL)
}

#' @noRd
refuse_formula_dots <- function(...) {
  if (...length() > 0) {
    stop("get_priors() does not use ", dots_label(...), ". With a formula it",
         " takes data, family, prior, prior_type, asymptote_observed,",
         " predictor_scale and x_control.", call. = FALSE)
  }
  invisible(NULL)
}

#' Name the arguments in a \code{...} for a message, without evaluating them
#'
#' @param ... The arguments.
#'
#' @return A \code{\link[base]{character}} string.
#'
#' @noRd
dots_label <- function(...) {
  given <- names(substitute(list(...)))[-1]
  if (is.null(given)) given <- rep("", ...length())
  given <- ifelse(nzchar(given), paste0("`", given, "`"),
                  "an unnamed argument")
  paste(given, collapse = ", ")
}

#' Reduce a fitted brmsprior to the rows bnec() will accept back
#'
#' @param prior The \code{\link[brms]{brmsprior}} stored in a
#' \code{\link[brms]{brmsfit}}.
#' @param joint Whether to retain the priors on individual coefficients of a
#' joint fit. These describe the curve and dispersion parameters at each level.
#'
#' @details \pkg{brms} stores more than was supplied: a duplicated
#' \code{coef = "Intercept"} row for each population-level prior, and its own
#' defaults for the dispersion parameter. Passed back as a \code{prior}
#' argument, the extra rows make \code{make_inits()} reject the set. Only rows
#' with \code{source == "user"} are kept.
#'
#' \pkg{brms} records an absent bound as \code{""}, where
#' \code{define_prior()} uses \code{NA}. The result uses \code{NA}, so that it
#' compares equal to a generated prior.
#'
#' @return An object of class \code{\link[brms]{brmsprior}}.
#'
#' @noRd
usable_prior <- function(prior, joint = FALSE) {
  if (is.null(prior) || nrow(prior) == 0) {
    return(prior)
  }
  # Keep class "b", which holds the curve's parameters and those of a
  # variance-function disp() term, and the auxiliary classes, so that a user
  # prior on any of them round trips. A prior brms chose itself is dropped.
  # A user Intercept can override a curve parameter or the sd for a group.
  # The empty Intercept rows added by brms have source "default".
  coef <- prior$coef == "" |
    (prior$class %in% c("b", "sd") & prior$coef == "Intercept" &
       nzchar(prior$prior)) |
    (joint & prior$class == "b" & prior$coef != "Intercept")
  keep <- prior$source == "user" & coef &
    (prior$class == "b" | prior$class %in% auxiliary_classes())
  out <- prior[keep, , drop = FALSE]
  for (bound in c("lb", "ub")) {
    if (bound %in% names(out)) {
      out[[bound]][!nzchar(out[[bound]])] <- NA_character_
    }
  }
  rownames(out) <- NULL
  out
}

#' Classes brms uses for a family parameter that is not part of the mean curve
#'
#' Dispersion classes (\code{sigma}, \code{shape}, \code{phi}), the mixing
#' probabilities \code{zi} and \code{hu}, and \code{sd}, a group-level
#' standard deviation. \code{usable_prior()} keeps a user prior on any of
#' them, and none takes an initial value from the curve's own search.
#'
#' \code{zi} has a class of its own only for \code{zero_inflated_poisson} and
#' \code{zero_inflated_negbinomial}, which are fitted as a single block. The
#' hurdle families and \code{zero_inflated_beta} are fitted as two blocks, and
#' the second block's priors are class \code{"b"} with a prefixed
#' \code{nlpar}, so these names match nothing generated for them.
#'
#' @return A \code{\link[base]{character}} vector.
#'
#' @noRd
auxiliary_classes <- function() {
  # "sd" is listed because bayesnec generates a prior for a group-level
  # standard deviation, and get_priors() must report it.
  c("sigma", "shape", "phi", "zi", "hu", "sd")
}
