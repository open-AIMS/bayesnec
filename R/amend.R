#' Add equations to, or drop equations from, a fitted model set
#'
#' Fits and adds equations to a \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnecfit}}, drops equations from a \code{bayesmanecfit}, or
#' recomputes the estimates and model weights with new settings. A
#' \code{\link{bayesnecgroupfit}} is amended level by level.
#'
#' @inheritParams bnec
#'
#' @param object An object of class \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnecfit}}, as returned by \code{\link{bnec}}, or of class
#' \code{\link{bayesnecgroupfit}}, as returned by \code{\link{bnec}} with
#' \code{factorise = TRUE} (see \code{\link{factorised_levels}}).
#' @param drop A \code{\link[base]{character}} vector naming the equations to
#' remove from the set. A \code{\link{bayesnecfit}} contains one equation, so
#' \code{drop} is refused for it.
#' @param add A \code{\link[base]{character}} vector naming the equations to
#' fit and add to the set. Adding an equation to a \code{\link{bayesnecfit}}
#' returns a \code{\link{bayesmanecfit}}. A name that is not an equation is
#' refused. An added equation is excluded where \code{\link{bnec}} would
#' exclude it for these data and this family, and the exclusion is recorded in
#' \code{\link{bnec_record}}.
#' @param loo_controls A named \code{\link[base]{list}} as for
#' \code{\link{bnec}}. An element not named is taken from \code{object}: its
#' "fitting", "leave_out" and "refit" arguments, and its "weights" arguments
#' where the weighting method is unchanged. A "weights" list that names no
#' method keeps the method of \code{object}. The \code{report_k} element
#' controls the diagnostic messages printed as the amended set is assembled,
#' and does not change the scores or weights. An equation cannot be added
#' while \code{leave_out} is \code{"kfold"}, whether supplied or taken from
#' \code{object}, because the added equation has no K-fold score; use
#' \code{leave_out = "group"}, then \code{\link{kfold_groups}} and
#' \code{\link{kfold_weights}}.
#' @param x_range,resolution,sig_val As for \code{\link{bnec}}. Each is taken
#' from \code{object} unless supplied, or is the \code{\link{bnec}} default
#' where \code{object} records none. The estimates of every equation in the
#' amended set, including those already fitted, are computed again with them.
#' Supplying these arguments alone recomputes the estimates without refitting
#' any equation.
#' @param priors The priors for the added equations: a
#' \code{\link[brms]{brmsprior}} object, or a named \code{\link[base]{list}}
#' with one element per equation, each name occurring once. Where
#' \code{priors} is not supplied, the \code{prior} of the call that fitted
#' \code{object} is used as described in Details, and default priors are set
#' for each parameter it does not cover.
#' @param prior_type A \code{\link[base]{character}} string selecting the set of
#' default priors for added equations, either \code{"uninformative"} or
#' \code{"regularizing"}. See \code{\link{bnec}}. Taken from \code{object}
#' unless supplied, and \code{"uninformative"} where \code{object} records
#' none.
#' @param asymptote_observed A \code{\link[base]{logical}} declaring whether
#' the response at the highest predictor level is at the lower asymptote of the
#' curve. It applies to the default priors and the initial-value search of
#' added equations. See \code{\link{bnec}}. Taken from \code{object} unless
#' supplied, and \code{TRUE} where \code{object} records none.
#' @param predictor_scale A \code{\link[base]{character}} string declaring
#' whether the predictor is supplied as a \code{"concentration"}, is already
#' \code{"log"} transformed, or is classified by the \code{"auto"} rule, for
#' the priors of added equations. See \code{\link{bnec}}. Taken from
#' \code{object} unless supplied, and \code{"auto"} where \code{object}
#' records none.
#'
#' @details An added equation is fitted with the settings of the call that
#' fitted \code{object}, as recorded on its first equation: \code{iter},
#' \code{warmup}, \code{thin}, \code{chains}, \code{sample_prior}, the backend,
#' \code{algorithm} and \code{save_pars}, and any \code{control} or
#' \code{seed} that the call passed to \code{\link[brms]{brm}}. Its default
#' priors use the recorded \code{prior_type}, \code{asymptote_observed} and
#' \code{predictor_scale} unless those are supplied. Other
#' \code{\link[brms]{brm}} arguments, such as \code{cores}, are not passed to
#' the added equation. The \code{timeout} of the original call is not used;
#' the \code{timeout} given to \code{amend()} applies. After
#' \code{\link{update.bnecfit}} with a different backend or algorithm, only the
#' \code{control} and \code{seed} supplied to that update are passed on.
#'
#' Where a \code{seed} is recorded, the model weights and the model-averaging
#' draw of the amended set are drawn under it, whether or not an equation is
#' added, so they do not depend on the plan or on the session's random number
#' stream. Otherwise they are drawn from that stream (see the section on
#' reproducibility in \code{\link{bnec}}).
#'
#' For a \code{\link{bayesnecgroupfit}}, \code{priors} applies to the
#' added equations at all levels. If it is omitted, each level uses its
#' own recorded call.
#'
#' Where \code{priors} is not supplied and \code{\link{bnec}} was given a list
#' named by equation, an added equation named in the list is given its element. A
#' single \code{\link[brms]{brmsprior}} given to \code{\link{bnec}} is not
#' applied to an added equation, because a parameter of the same name can have
#' a different role in another equation, as \code{beta} does. The added
#' equation is then given its default priors, and a message says so.
#'
#' Where \code{object} has a two-block family, such as \code{hurdle_gamma}, the
#' survival block of an added equation uses the equation the set was fitted
#' with: the one named by \code{crf(..., survival = )}, or, where the formula
#' names none, the one recorded with the call. Otherwise the added equation uses its
#' own equation in both blocks.
#'
#' Where \code{object} does not record its call, as for an object fitted by an
#' earlier version of \pkg{bayesnec}, no \code{control}, \code{seed} or
#' \code{prior} is passed to an added equation. The \code{\link{bnec}}
#' defaults are then used for \code{prior_type}, \code{asymptote_observed},
#' \code{predictor_scale}, \code{x_range}, \code{resolution}, \code{sig_val}
#' and \code{loo_controls}, and the survival-block equation is taken from the
#' stored formula or the fitted survival block.
#'
#' For a hormesis threshold equation such as \code{nechorme4}, the no-effect
#' estimate is the NSEC. A fit saved by an earlier version of \pkg{bayesnec}
#' stores the \code{nec} parameter instead, and \code{\link{nec}},
#' \code{\link{summary}} and the plots warn about it. \code{amend(object)},
#' with no other argument, recomputes the estimate from the stored fits without
#' refitting any equation. The same call rebuilds the stored predictions and
#' no-effect summary of a fit saved by an earlier version whose group-level
#' term spans the predictor; \code{\link{summary}} and the plots warn about
#' such a fit.
#'
#' A \code{\link{bayesnecgroupfit}} is amended level by level, with the same
#' arguments applied to the fit of each level. Each message, warning and error
#' raised for a level names that level, and an error stops the call.
#'
#' @return A \code{\link{bayesmanecfit}} if more than one equation remains
#' after the amendment, otherwise a \code{\link{bayesnecfit}}. Equations that
#' fail to fit are listed by \code{\link{failed_models}}. Where there is nothing
#' to amend, a message is printed and \code{object} is returned unchanged. For
#' a \code{\link{bayesnecgroupfit}}, an object of the same class containing the
#' amended fit of each level.
#'
#' @examples
#' \donttest{
#' library(bayesnec)
#' data(manec_example)
#' exmp <- amend(manec_example, drop = "nec4param")
#' }
#'
#' @export
amend <- function(object, drop, add, loo_controls, x_range = NULL,
                  resolution = NULL, sig_val = NULL, priors,
                  prior_type = NULL, asymptote_observed = NULL,
                  timeout = Inf, predictor_scale = NULL) {
  UseMethod("amend")
}

#' amend.bayesmanecfit
#'
#' Modifies an existing \code{\link{bayesmanecfit}} object, for example, by
#' adding or removing fitted models.
#'
#' @inheritParams amend
#'
#' @inherit amend return examples
#'
#' @importFrom chk chk_character chk_numeric chk_number chk_flag
#'
#' @noRd
#'
#' @export
amend.bayesmanecfit <- function(object, drop, add, loo_controls,
                                x_range = NULL, resolution = NULL,
                                sig_val = NULL, priors, prior_type = NULL,
                                asymptote_observed = NULL, timeout = Inf,
                                predictor_scale = NULL) {
  prior_args <- recorded_prior_args(object, prior_type, asymptote_observed,
                                    predictor_scale)
  check_timeout(timeout)

  if (missing(drop) && missing(add) && missing(loo_controls) &&
        is.null(x_range) && is.null(resolution) && is.null(sig_val) &&
        !needs_ne_rebuild(object) && !needs_observed_rebuild(object)) {
    message(amend_general_error())
    return(object)
  }

  if (!missing(drop)) {chk_character(drop)}
  if (!missing(add)) {chk_character(add)}
  check_expand_args(x_range, resolution, sig_val)
  if(!inherits(object, "bayesmanecfit")){
    stop("object is not of class bayesmanecfit")
  }

  amend_model_set(
    object = object, mod_fits = object$mod_fits,
    old_method = fit_weights_method(object),
    drop = if (missing(drop)) NULL else drop,
    add = if (missing(add)) NULL else add,
    loo_controls = if (missing(loo_controls)) NULL else loo_controls,
    x_range = x_range, resolution = resolution, sig_val = sig_val,
    priors = if (missing(priors)) NULL else priors,
    prior_type = prior_args$prior_type,
    asymptote_observed = prior_args$asymptote_observed,
    predictor_scale = prior_args$predictor_scale,
    timeout = timeout
  )
}

#' amend.bayesnecfit
#'
#' Modifies an existing \code{\link{bayesnecfit}} object, for example, by
#' adding further fitted models.
#'
#' @inheritParams amend
#'
#' @inherit amend return
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' single <- pull_out(manec_example, model = "nec4param")
#' both <- amend(single, add = "ecxexp")
#' }
#'
#' @importFrom chk chk_character chk_numeric chk_number chk_flag
#'
#' @noRd
#'
#' @export
amend.bayesnecfit <- function(object, drop, add, loo_controls,
                              x_range = NULL, resolution = NULL,
                              sig_val = NULL, priors, prior_type = NULL,
                              asymptote_observed = NULL, timeout = Inf,
                              predictor_scale = NULL) {
  prior_args <- recorded_prior_args(object, prior_type, asymptote_observed,
                                    predictor_scale)
  check_timeout(timeout)
  if (!missing(drop)) {
    chk_character(drop)
    # Refuse rather than ignore `drop`: a bayesnecfit holds one model, so
    # dropping it would leave nothing.
    stop("Cannot drop models from a bayesnecfit: it contains the single model",
         " \"", object$model, "\". To fit another equation, refit with bnec(),",
         " naming the equation in crf().", call. = FALSE)
  }
  if (missing(add) && missing(loo_controls) &&
        is.null(x_range) && is.null(resolution) && is.null(sig_val) &&
        !needs_ne_rebuild(object) && !needs_observed_rebuild(object)) {
    message(amend_general_error())
    return(object)
  }
  if (!missing(add)) {chk_character(add)}
  check_expand_args(x_range, resolution, sig_val)
  # Promote the single fit to a one-model set and use the same worker as the
  # bayesmanecfit method, so that the two cannot differ.
  amend_model_set(
    object = object, mod_fits = recover_prebayesnecfit(object),
    old_method = NULL, drop = NULL,
    add = if (missing(add)) NULL else add,
    loo_controls = if (missing(loo_controls)) NULL else loo_controls,
    x_range = x_range, resolution = resolution, sig_val = sig_val,
    priors = if (missing(priors)) NULL else priors,
    prior_type = prior_args$prior_type,
    asymptote_observed = prior_args$asymptote_observed,
    predictor_scale = prior_args$predictor_scale,
    timeout = timeout
  )
}

#' Check the x_range, resolution and sig_val a caller supplied
#'
#' @param x_range,resolution,sig_val The values passed, or \code{NULL} where
#' the caller passed none.
#'
#' @return \code{NULL}, invisibly. Called for its errors.
#'
#' @importFrom chk chk_numeric
#'
#' @noRd
check_expand_args <- function(x_range = NULL, resolution = NULL,
                              sig_val = NULL) {
  check_x_range(x_range)
  if (!is.null(resolution)) {
    chk_numeric(resolution)
    check_resolution(resolution)
  }
  if (!is.null(sig_val)) {
    check_sig_val(sig_val)
  }
  invisible(NULL)
}

#' Refuse a timeout that is not positive, or that cannot be applied
#'
#' A finite \code{timeout} needs \pkg{R.utils}, which is in Suggests. Check
#' it here, before any model is fitted, so that a model set does not record
#' every equation as failed for want of the package.
#'
#' @param timeout The value supplied.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @importFrom chk chk_number
#'
#' @noRd
check_timeout <- function(timeout) {
  chk_number(timeout)
  if (timeout <= 0) {
    stop("Argument `timeout` must be a positive number (or Inf).",
         call. = FALSE)
  }
  if (is.finite(timeout) && !has_r_utils()) {
    stop("Package \"R.utils\" is required to use the `timeout` argument.",
         " Install it, or leave `timeout` at Inf.", call. = FALSE)
  }
  invisible(NULL)
}

#' @noRd
has_r_utils <- function() {
  requireNamespace("R.utils", quietly = TRUE)
}

#' Refuse an x_range that is not NA or two increasing finite numbers
#'
#' @param x_range The value supplied, or \code{NULL} where none was.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @noRd
check_x_range <- function(x_range) {
  if (is.null(x_range) || (length(x_range) == 1 && is.na(x_range))) {
    return(invisible(NULL))
  }
  if (!is.numeric(x_range) || length(x_range) != 2 ||
        !all(is.finite(x_range)) || x_range[1] >= x_range[2]) {
    stop("`x_range` must be NA, or two finite numbers in increasing order",
         " giving the lowest and highest predictor values to predict over;",
         " it was ", deparse1(x_range), ".", call. = FALSE)
  }
  invisible(NULL)
}

#' amend_general_error
#'
#' The message returned whenever there is nothing for \code{\link{amend}} to do.
#'
#' @return A \code{\link[base]{character}} string.
#'
#' @noRd
amend_general_error <- function() {
  paste(
    "Nothing to amend, please specify a proper model to either add or drop, or",
    "changes to loo_controls;\n Returning original model set."
  )
}

#' amend_model_set
#'
#' Workhorse behind the \code{\link{amend}} methods. Operates on a named
#' \code{\link[base]{list}} of \code{\link{prebayesnecfit}} objects so that a
#' single-model \code{\link{bayesnecfit}} and a multi-model
#' \code{\link{bayesmanecfit}} share one implementation.
#'
#' @param object The original object, returned unchanged when there is nothing
#' to amend.
#' @param mod_fits A named \code{\link[base]{list}} of
#' \code{\link{prebayesnecfit}} objects.
#' @param old_method The LOO weighting method used by \code{object}, or
#' \code{NULL}.
#'
#' @inheritParams amend
#'
#' @inherit amend return
#'
#' @noRd
amend_model_set <- function(object, mod_fits, old_method, drop = NULL,
                            add = NULL, loo_controls = NULL, x_range = NULL,
                            resolution = NULL, sig_val = NULL, priors = NULL,
                            prior_type = "uninformative",
                            asymptote_observed = TRUE,
                            predictor_scale = "auto", timeout = Inf) {
  check_prior_input(priors, "priors")
  kfold_changed <- any(vapply(intersect(names(mod_fits),
                                         names(object$mod_fits)), function(m) {
    !identical(mod_fits[[m]]$fit$criteria$kfold,
               object$mod_fits[[m]]$fit$criteria$kfold)
  }, logical(1)))
  # handle_set() would otherwise drop nothing, or try to fit a misspelt name.
  check_equation_names(setdiff(c(drop, add), names(mod_groups)))
  general_error <- amend_general_error()
  fam_tag <- mod_fits[[1]]$fit$family$family
  expand_args <- recorded_expand_args(
    list(object), x_range = x_range, resolution = resolution,
    sig_val = sig_val, loo_controls = loo_controls, method = old_method,
    fam_tag = fam_tag
  )
  inherited <- recorded_expand_args(list(object), method = old_method,
                                    fam_tag = fam_tag)
  unchanged <- identical(expand_args, inherited) &&
    !needs_grid_rebuild(object, resolution)
  if (!is.null(loo_controls)) {
    if (identical(expand_args$loo_controls, inherited$loo_controls) &&
        !kfold_changed) {
      message("No new LOO fitting/weighting arguments have been specified;",
              " ignoring argument loo_controls.")
      if (is.null(drop) && is.null(add) && unchanged) {
        message(general_error)
        return(object)
      }
    }
  }
  loo_controls <- expand_args$loo_controls
  bnec_rec <- attr(object, "bnec_record")
  model_set <- names(mod_fits)
  if (!is.null(drop)) {
    candidate <- suppressMessages(handle_set(model_set, drop = drop))
    if (!identical(candidate, "wrong_model_output")) {
      model_set <- candidate
    }
  }
  if (!is.null(add)) {
    candidate <- suppressMessages(handle_set(model_set, add = add))
    if (!identical(candidate, "wrong_model_output")) {
      model_set <- candidate
    }
  }
  # A saved fit can need its observed-level display or its hormesis no-effect
  # estimate rebuilt with the same resolution and arguments it recorded.
  if (identical(model_set, names(mod_fits)) && unchanged && !kfold_changed &&
        !needs_observed_rebuild(object) && !needs_ne_rebuild(object)) {
    message("Nothing to amend, please specify a model to ",
            "either add or drop that differs from the original set.")
    message(general_error)
    return(object)
  }
  simdat <- extract_simdat(mod_fits[[1]])
  data <- mod_fits[[1]]$fit$data
  family <- mod_fits[[1]]$fit$family
  formula <- mod_fits[[1]]$bayesnecformula
  # Narrow the formula's environment, as bnec() does: amend() sends the model
  # frame, which holds it, to every worker. A fit made by an earlier version
  # of bayesnec still holds the session it was fitted in.
  formula <- narrow_formula_environment(formula, data)
  bdat <- model.frame(formula, data = data)
  validate_predictor_scale(
    predictor_scale, retrieve_var(bdat, "x_var", error = TRUE)
  )
  call_args <- amend_call_args(mod_fits, bdat)
  x_control <- call_args$x_control
  check_fit_x_control(x_control, formula,
                      retrieve_var(bdat, "x_var", error = TRUE),
                      expand_args$x_range, predictor_scale, report = FALSE)
  model_set <- check_models(model_set, family, bdat, record = TRUE)
  # Strip the attribute once read: `model_set` is passed on, and the attribute
  # makes it compare unequal to a plain character vector.
  amend_excluded <- attr(model_set, "excluded")
  model_set <- as.character(model_set)
  # Exclude an added equation that keeps no group-level term on a grouping
  # variable, as bnec() does, and record it with the exclusions above. Only
  # additions are tested: an equation already in the set kept its terms when
  # it was fitted. A call adding only such equations is refused.
  added <- model_set[!vapply(model_set, function(model) {
    inherits(try(mod_fits[[model]], silent = TRUE), "prebayesnecfit")
  }, logical(1))]
  if (length(added) > 0) {
    group_check <- check_group_terms(added, formula)
    model_set <- setdiff(model_set, group_check$excluded$model)
    amend_excluded <- rbind(amend_excluded, group_check$excluded)
  }
  old_fits <- mod_fits
  version_records <- stored_version(object)
  mod_fits <- vector(mode = "list", length = length(model_set))
  names(mod_fits) <- model_set
  failed <- list()
  # Only models not already in the set are fitted, and only they decide
  # whether a parallel plan is worth using.
  needs_fit <- !vapply(model_set, function(model) {
    inherits(try(old_fits[[model]], silent = TRUE), "prebayesnecfit")
  }, logical(1))
  if (identical(loo_controls$leave_out, "kfold") && any(needs_fit)) {
    stop("The weights are to use exact K-fold scores, which ",
         paste0(model_set[needs_fit], collapse = ", "), " would not have.",
         " Pass loo_controls = list(leave_out = \"group\") to weight the",
         " amended set by leaving out each level, then run kfold_groups()",
         " and kfold_weights() on it.", call. = FALSE)
  }
  # check_data() never runs on this route, which fits with skip_check = TRUE,
  # so refuse a missing trials() term and a response at a bound here, once,
  # before the loop. Only the equations to be fitted are tested: ecxflat alone
  # passes, and a curve equation added to such a response is refused, because
  # amend() does not substitute ecxflat as bnec() does. The trials check comes
  # first, because the bound test reads the trials.
  if (any(needs_fit)) {
    check_trials_term(bdat, family)
    check_response_at_bound(bdat, family, model = model_set[needs_fit])
  }
  # Keep the call's prior as recorded, so that an equation added later by
  # another amend() reads the same. A single brmsprior is not inherited: it
  # names parameters of the equations it was written for.
  call_prior <- if (is.null(priors)) call_args$prior else priors
  fit_prior <- call_prior
  if (is.null(priors) && inherits(call_prior, "brmsprior")) {
    fit_prior <- NULL
    if (any(needs_fit)) {
      message("The prior this set was fitted with is a single brmsprior,",
              " written for the parameters of the equations fitted then, so",
              " it is not applied to ",
              paste0(model_set[needs_fit], collapse = ", "), ". The default",
              " priors are built instead; pass `priors` to set them.")
    }
  }
  if (any(needs_fit)) {
    check_control_top_prior(bdat, family, model_set[needs_fit], fit_prior,
                            prior_type, x_control, formula,
                            model_survival = call_args$model_survival)
  }
  # Carry existing fits over here, in the parent. Returned from a worker, each
  # would be sent out and back under a parallel plan.
  for (m in which(!needs_fit)) {
    mod_fits[[model_set[m]]] <- old_fits[[model_set[m]]]
    if (is.null(mod_fits[[model_set[m]]]$call_args)) {
      mod_fits[[model_set[m]]]$call_args <- list(
        model_survival = call_args$model_survival, control = NULL, seed = NULL
      )
    }
  }
  # amend() rebuilds brm_args per model from the stored simdat rather than
  # taking one from the user, so what plan_model_set() decides has to be
  # passed into the loop body and merged there.
  set_plan <- plan_model_set(list(), sum(needs_fit), caller = "amend")
  # narrow_environment() keeps old_fits and the partly filled mod_fits, which
  # this frame holds, out of what future exports with the function.
  description_reader <- bayesnec_description
  fit_one <- narrow_environment(
    function(m) {
      model <- model_set[m]
      # No `init`: simdat$init holds initial values named for another
      # equation's parameters. Leaving it out requests the initial-value search.
      brm_args <- c(
        list(
          family = family, iter = simdat$iter, thin = simdat$thin,
          warmup = simdat$warmup, chains = simdat$chains,
          sample_prior = simdat$sample_prior
        ),
        call_args$brm_args,
        set_plan$brm_args
      )
      # Let the default for an added equation account for its own beta bound.
      if (identical(simdat$sample_prior, "yes")) brm_args$sample_prior <- NULL
      brm_args$prior <- fit_prior
      model_priors <- validate_priors(brm_args$prior, model, prior_type,
                                      asymptote_observed)
      if (is.null(model_priors)) {
        x <- retrieve_var(bdat, "x_var", error = TRUE)
        y <- retrieve_var(bdat, "y_var", error = TRUE)
        custom_name <- check_custom_name(family)
        if (family$family == "binomial" || family$family == "beta_binomial") {
          tr <- retrieve_var(bdat, "trials_var", error = TRUE)
          y <- y / tr
        }
        # Divide by the rate denominator, as by trials above, so that the
        # priors are on the scale the original fit used.
        denom <- retrieve_var(bdat, "rate_var")
        if (!is.null(denom)) {
          y <- y / denom
        }
        # Pass define_prior() every argument fit_bayesnec() passes it. Build it
        # here, outside the try() below, so an error from define_prior() stops
        # amend() once.
        single_form <- single_model_formula(formula, model)
        brm_args$prior <- define_prior(
          model, family, x, y, prior_type = prior_type,
          asymptote_observed = asymptote_observed,
          predictor_scale = predictor_scale,
          model_survival = call_args$model_survival,
          disp_spec = parse_disp_term(single_form),
          group_spec = parse_group_terms(single_form, model),
          rate_response = !is.null(denom),
          truncated_response = isTRUE(attr(
            single_form, "bayesnec_internal_truncation")),
          tested_range = attr(single_form, "bayesnec_tested_range"),
          tested_levels = attr(single_form, "bayesnec_tested_levels"),
          x_control = x_control,
          x_control_fitted = if (is.null(x_control)) NULL else
            sub_x_transformation(x_control, formula)
        )
      } else {
        brm_args$prior <- model_priors
      }
      fit <- try(
        fit_bayesnec(
          formula = formula, data = data, model = model,
          brm_args = brm_args, skip_check = TRUE, prior_type = prior_type,
          asymptote_observed = asymptote_observed,
          predictor_scale = predictor_scale,
          timeout = timeout, model_survival = call_args$model_survival,
          x_control = x_control
        ),
        silent = FALSE
      )
      # Workers can load an installation that predates the version helpers.
      attr(fit, "bnec_installation") <- list(
        description = description_reader(),
        R = as.character(getRversion())
      )
      fit
    },
    list(model_set = model_set, family = family, simdat = simdat,
         call_args = call_args, set_plan = set_plan, fit_prior = fit_prior,
         x_control = x_control,
         bdat = bdat,
         formula = formula, data = data, prior_type = prior_type,
         asymptote_observed = asymptote_observed,
         predictor_scale = predictor_scale, timeout = timeout,
         description_reader = description_reader)
  )
  attempts <- bnec_parallel_lapply(which(needs_fit), fit_one,
                                parallel = set_plan$parallel)
  # Assemble in the parent, as bnec() does: each attempt is the fit or a
  # try-error whose condition attribute failure_record() reads.
  for (i in seq_along(attempts)) {
    model <- model_set[which(needs_fit)[i]]
    fit_m <- attempts[[i]]
    if (!inherits(fit_m, "try-error")) {
      fit_m$call_args["prior"] <- list(call_prior)
      version_records <- rbind(version_records, attempt_version(model, fit_m))
      attr(fit_m, "bnec_installation") <- NULL
      mod_fits[[model]] <- fit_m
    } else {
      mod_fits[[model]] <- NA
      failed[[model]] <- failure_record(model, attr(fit_m, "condition"))
    }
  }
  formulas <- lapply(mod_fits, extract_formula)
  # Use the recorded seed, which any added equation was fitted with.
  mod_fits <- with_averaging_seed(call_args$brm_args[["seed"]], expand_manec(
    mod_fits, formula = formulas, x_range = expand_args$x_range,
    resolution = expand_args$resolution, sig_val = expand_args$sig_val,
    loo_controls = loo_controls
  ))
  if (length(mod_fits) > 1) {
    out <- allot_class(mod_fits, c("bayesmanecfit", "bnecfit"))
  } else {
    mod_fits <- expand_nec(mod_fits[[1]], formula = formula,
                           x_range = expand_args$x_range,
                           resolution = expand_args$resolution,
                           sig_val = expand_args$sig_val,
                           loo_controls = loo_controls, model = names(mod_fits))
    out <- allot_class(mod_fits, c("bayesnecfit", "bnecfit"))
  }
  # Only the models this call attempted. Failures recorded on the object being
  # amended are not carried forward: a model that failed then may have been
  # dropped now, or is being retried here with different priors.
  out <- attach_failed_models(out, failed)
  # Retained equations keep their installation record; added ones get the
  # current one. The request record is rebuilt below.
  out <- copy_fit_records(out, list(object), "dropped by amend()",
                          expand_args)
  # Rebuild the record, since the candidate set changed, but keep
  # `substitutions`: amend() fits the stored data with skip_check = TRUE, so
  # bnec()'s substitution still describes the response. An object with no
  # record gets none, rather than one that claims no substitution was made.
  if (!is.null(bnec_rec)) {
    out <- attach_bnec_record(
      out, amend_requested(bnec_rec$requested, add), model_set,
      amend_exclusions(bnec_rec, amend_excluded, model_set, add),
      bnec_rec$substitutions
    )
  }
  # Retained equations keep their record; added ones report their worker.
  out <- attach_version(out, version_records)
  report_mixed_versions(out)
  carry_retained_data(out, object)
}

#' The arguments of the original call that an added equation is fitted with
#'
#' Reads the record \code{fit_bayesnec()} stores on the first equation of the
#' set, as \code{extract_simdat()} reads the iteration settings. Where the
#' set records nothing, no \code{control}, \code{seed} or \code{prior} is
#' passed. The survival equation is read from the stored
#' \code{bayesnecformula}, the former call record, or the stored fit.
#'
#' @param mod_fits A named \code{\link[base]{list}} of
#' \code{\link{prebayesnecfit}} objects.
#' @param bdat The model frame of the set's formula and data.
#'
#' @return A \code{\link[base]{list}} with elements \code{model_survival},
#' \code{NULL} or one equation name; \code{prior}, the \code{prior} argument
#' of the original call or \code{NULL}; and \code{brm_args}, a named
#' \code{\link[base]{list}} holding the \code{backend}, \code{algorithm} and
#' \code{save_pars} the stored fit holds, and any \code{control} and
#' \code{seed} the original call supplied.
#'
#' @noRd
amend_call_args <- function(mod_fits, bdat) {
  first <- mod_fits[[1]]
  rec <- first$call_args
  # Leave out what a fit made by an earlier version of brms does not hold, so
  # that brm() falls back to its own default rather than receive NULL.
  brm_args <- Filter(Negate(is.null), list(
    backend = first$fit$backend, algorithm = first$fit$algorithm,
    save_pars = first$fit$save_pars
  ))
  model_survival <- recorded_model_survival(mod_fits, bdat)
  if (!is.null(rec)) {
    brm_args$control <- rec$control
    brm_args$seed <- rec$seed
  }
  if (!is_hurdle_family(first$fit$family)) {
    model_survival <- NULL
  }
  list(model_survival = model_survival, prior = rec[["prior"]],
       x_control = recorded_x_control(first),
       brm_args = brm_args)
}

#' Read the survival equation recorded by a fitted model set
#'
#' The formula takes precedence over a call record from the former interface.
#' A fit without either declaration can still identify a shared stored block.
#'
#' @param mod_fits A named list of \code{prebayesnecfit} objects.
#' @param bdat The model frame of the set's formula and data.
#'
#' @return \code{NULL}, or one survival equation name.
#' @noRd
recorded_model_survival <- function(mod_fits, bdat) {
  first <- mod_fits[[1]]
  survival <- get_survival_from_formula(first$bayesnecformula)
  if (is.null(survival)) survival <- first$call_args$model_survival
  if (is.null(survival)) survival <- stored_model_survival(mod_fits, bdat)
  survival
}

#' The survival-block equation of a set that records none
#'
#' Matches the second block of each stored \pkg{brms} formula against the block
#' each equation generates. Every equation of a set fitted with one shared
#' survival equation has the same second block; otherwise each equation has
#' its own.
#'
#' @param mod_fits A named \code{\link[base]{list}} of
#' \code{\link{prebayesnecfit}} objects.
#' @param bdat The model frame of the set's formula and data.
#'
#' @return \code{NULL}, or the name of the equation the set's second blocks
#' share. \code{NULL} for one equation whose second block is its own, because
#' a fit with that equation named explicitly stores the same block formula as
#' one that inherits the response equation.
#'
#' @noRd
stored_model_survival <- function(mod_fits, bdat) {
  family <- mod_fits[[1]]$fit$family
  if (!is_hurdle_family(family)) {
    return(NULL)
  }
  dpar <- hurdle_dpar(family)
  # Read the predictor column as wrangle_model_formula() does, or no
  # generated block matches the stored one.
  x_var <- names(bdat)[which(names(attr(bdat, "bnec_pop")) == "x_var")]
  forms <- lapply(mod_fits, function(m) m$fit$formula$pforms[[dpar]])
  survival <- unique(match_hu_models(forms, x_var, dpar))
  if (length(survival) != 1 || is.na(survival) ||
        identical(names(mod_fits), survival)) {
    return(NULL)
  }
  survival
}

#' The candidate set an amended object was asked for
#'
#' @param requested The \code{requested} element of the record being amended.
#' @param add The equations added by this call, or \code{NULL}.
#'
#' @return A \code{\link[base]{character}} vector.
#' @noRd
amend_requested <- function(requested, add) {
  union(as.character(requested), as.character(add))
}

#' The exclusions of an amended object, keeping requested partitioned exactly
#'
#' An equation can be requested but not attempted because \code{check_models()}
#' declined it now, it was declined in the call being amended and not asked for
#' again, or the user dropped it here. All three are recorded, so that
#' \code{requested} is split exactly between the set attempted and this table.
#'
#' @param bnec_rec The record being amended.
#' @param excluded The \code{excluded} attribute from this call's
#' \code{check_models()}.
#' @param attempted The set this call attempted.
#' @param add The equations added by this call, or \code{NULL}.
#' @param reason The reason recorded for an equation the record gives none
#' for. \code{joined_record()} passes its own.
#'
#' @return A \code{\link[base]{data.frame}} of equation and reason.
#' @noRd
amend_exclusions <- function(bnec_rec, excluded, attempted, add,
                             reason = "dropped by amend()") {
  out <- if (is.null(excluded)) {
    data.frame(model = character(), reason = character(),
               stringsAsFactors = FALSE)
  } else {
    excluded
  }
  requested <- amend_requested(bnec_rec$requested, add)
  unaccounted <- setdiff(requested, c(attempted, out$model))
  if (length(unaccounted) == 0) {
    return(out)
  }
  prior <- bnec_rec$excluded
  reasons <- vapply(unaccounted, function(m) {
    hit <- which(prior$model == m)
    if (length(hit) > 0) {
      prior$reason[hit[1]]
    } else {
      reason
    }
  }, character(1), USE.NAMES = FALSE)
  rbind(out, data.frame(model = unaccounted, reason = reasons,
                        stringsAsFactors = FALSE))
}
