#' Combine fits and model sets into one model set
#'
#' Combines \code{\link{bayesnecfit}} and \code{\link{bayesmanecfit}} objects
#' fitted to the same data into one object, and computes the model weights and
#' model-averaged estimates of the combined set of equations.
#'
#' @details The objects must be fitted to the same data with the same control
#' concentration, or the call is refused. Where an equation appears in more
#' than one object, the first copy is kept. Grouped and hurdle fits are
#' combined by their own \code{c()} methods, and a fit from
#' \code{\link{refit_joint}} cannot be combined.
#'
#' The combined set is weighted by the method that the inputs were weighted by,
#' where every input that records a method names the same one. Where no input
#' records a method, as when two \code{bayesnecfit} objects are combined, the
#' default pseudo-BMA method (\code{"pseudobma"}) is used. Where two inputs
#' name different methods, the default is used and a message names the
#' methods. \code{c()} takes no \code{loo_controls} argument; use
#' \code{\link{amend}} to set the weighting method.
#'
#' The estimates are computed with the \code{x_range}, \code{resolution},
#' \code{sig_val} and remaining \code{loo_controls} settings that the objects
#' were fitted with. Where two objects record different values of a setting,
#' or no object records one (as for an object fitted by an earlier version of
#' \pkg{bayesnec}), the \code{\link{bnec}} default is used. A message names
#' each setting on which the objects disagree.
#'
#' Where the equations retain different numbers of posterior draws, the model
#' average takes draws from each equation in proportion to its model weight,
#' and its total number of draws is that of the equation with the fewest.
#'
#' The records of the \pkg{bayesnec} installation used to fit each equation
#' (\code{\link{bnec_version}}), of the equations requested and attempted
#' (\code{\link{bnec_record}}) and of the equations that failed to fit
#' (\code{\link{failed_models}}) are joined. A message is printed where the
#' equations were fitted with different installations.
#'
#' @param x An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param ... Further objects of either class, fitted to the same data.
#'
#' @return A \code{bayesnecfit} where one distinct equation remains, otherwise
#' a \code{bayesmanecfit}. Called on any other class that inherits from
#' \code{bnecfit} and has no \code{c()} method of its own, the method raises an
#' error.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' ecx4param <- pull_out(manec_example, model = "ecx4param")
#' # Combining the equations of manec_example recovers manec_example.
#' c(nec4param, ecx4param)
#' # Add a bayesnecfit object to an existing bayesmanecfit object
#' nechorme4 <- nec_data |>
#'   dplyr::mutate(y = qlogis(y)) |>
#'   (\(.)bnec(formula = y ~ crf(x, model = "nechorme4"),
#'             data = ., iter = 200, warmup = 150, chains = 2,
#'             stan_model_args = list(save_dso = FALSE)))()
#' c(nechorme4, manec_example)
#' }
#'
#' @export
c.bnecfit <- function(x, ...) {
  stop("c() has no combination method for class ", class(x)[1],
       ". Use c() on bayesnecfit or bayesmanecfit objects, or combine",
       " grouped and hurdle fits with their own methods.", call. = FALSE)
}

#' Combine single-equation fits and model sets
#'
#' The \code{c()} methods for \code{\link{bayesnecfit}} and
#' \code{\link{bayesmanecfit}} objects. See \code{\link{c.bnecfit}} for the
#' conditions, the weighting of the combined set and the messages printed.
#'
#' @param x A \code{bayesnecfit} or \code{bayesmanecfit}.
#' @param ... Further objects of either class, fitted to the same data.
#' @return A \code{bayesnecfit} for one equation, or a
#' \code{bayesmanecfit} for a model set.
#' @method c bayesnecfit
#' @export
c.bayesnecfit <- function(x, ...) combine_bnec_fits(x, ...)

#' @rdname c.bayesnecfit
#' @method c bayesmanecfit
#' @export
c.bayesmanecfit <- function(x, ...) combine_bnec_fits(x, ...)

#' @noRd
combine_bnec_fits <- function(x, ...) {
  dots <- list(...)
  inputs <- c(list(x), dots)
  joint <- which(vapply(inputs, is_bayesnecjointfit, logical(1)))
  if (length(joint) > 0) {
    refuse_joint_combination(inputs[[joint[1]]])
  }
  ordinary <- vapply(inputs, function(z) {
    inherits(z, "bayesnecfit") || inherits(z, "bayesmanecfit")
  }, logical(1))
  if (!all(ordinary)) {
    bad <- class(inputs[[which(!ordinary)[1]]])[1]
    stop("c() cannot combine class ", bad, " with an ordinary fit or model",
         " set. Combine fits of that class through its own c() method.",
         call. = FALSE)
  }
  if (!all(c(is_bnecfit(x), vapply(dots, is_bnecfit, logical(1))))) {
    stop("All objects must be an object fitted by bnec.")
  } else {
    mod_fits <- recover_prebayesnecfit(x)
    for (i in seq_along(dots)) {
      mod_fits <- c(mod_fits, recover_prebayesnecfit(dots[[i]]))
    }
    check_data_equality(mod_fits)
  }
  controls <- vapply(mod_fits, control_x, numeric(1))
  if (any(controls != controls[[1]])) {
    stop("The objects use different control concentrations. Refit them with",
         " the same `x_control` before combining them.", call. = FALSE)
  }
  mod_fits <- mod_fits[!duplicated(names(mod_fits))]
  # Preserve c()'s input-level compatibility rule even where duplicate model
  # names are removed above. expand_manec() reads these sources only to decide
  # whether one retained frame can describe the combined set.
  attr(mod_fits, "retained_data_sources") <- inputs
  formulas <- lapply(mod_fits, extract_formula)
  # c() has no loo_controls argument, so keep the weighting method where every
  # input that records one names the same method. Otherwise expand_manec()
  # supplies the default, and a disagreement is reported.
  methods_in <- unique(unlist(lapply(c(list(x), dots), fit_weights_method)))
  if (length(methods_in) > 1) {
    message("The objects being combined were weighted by different methods (",
            paste0(methods_in, collapse = ", "), "); using the default",
            " \"pseudobma\". Use ?amend to set the method explicitly.")
    methods_in <- NULL
  }
  expand_args <- recorded_expand_args(
    inputs, method = methods_in, fam_tag = mod_fits[[1]]$fit$family$family
  )
  disagree <- attr(expand_args, "disagree")
  if (length(disagree) > 0) {
    message("The objects being combined record different values of ",
            paste0(disagree, collapse = ", "), "; using the bnec() default",
            " for ", if (length(disagree) > 1) "each" else "it", ".")
  }
  out <- expand_manec(mod_fits, formulas, x_range = expand_args$x_range,
                      resolution = expand_args$resolution,
                      sig_val = expand_args$sig_val,
                      loo_controls = expand_args$loo_controls)
  if (length(out) == 1) {
    model <- names(out)
    out <- expand_nec(out[[1]], formula = formulas[[model]],
                       x_range = expand_args$x_range,
                       resolution = expand_args$resolution,
                       sig_val = expand_args$sig_val,
                       loo_controls = expand_args$loo_controls, model = model)
    out <- allot_class(out, c("bayesnecfit", "bnecfit"))
    out$retained_data <- NULL
    out <- retain_shared_data(out, inputs)
  } else {
    out <- allot_class(out, c("bayesmanecfit", "bnecfit"))
  }
  out <- attach_failed_models(
    out, joined_failures(inputs, fit_equations(out))
  )
  out <- copy_fit_records(out, inputs,
                          "not in any of the objects c() combined",
                          expand_args)
  report_mixed_versions(out)
  out
}

#' Combine two fits with the + operator
#'
#' \code{e1 + e2} combines two \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} objects as \code{c(e1, e2)} does, including the
#' conditions and the weighting of the combined set described in
#' \code{\link{c.bnecfit}}.
#'
#' @param e1 An object of class \code{\link{bnecfit}}.
#' @param e2 An object of class \code{\link{bnecfit}}.
#'
#' @return A \code{bayesnecfit} where one distinct equation remains, otherwise
#' a \code{bayesmanecfit}. Called on any other class that inherits from
#' \code{bnecfit} and has no \code{+} method of its own, the method raises an
#' error.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' ecx4param <- pull_out(manec_example, model = "ecx4param")
#' # Combining the equations of manec_example recovers manec_example.
#' nec4param + ecx4param
#' # Add a bayesnecfit object to an existing bayesmanecfit object
#' nechorme4 <- nec_data |>
#'   dplyr::mutate(y = qlogis(y)) |>
#'   (\(.)bnec(formula = y ~ crf(x, model = "nechorme4"),
#'             data = ., iter = 200, warmup = 150, chains = 2,
#'             stan_model_args = list(save_dso = FALSE)))()
#' nechorme4 + manec_example
#' }
#'
#' @export
`+.bnecfit` <- function(e1, e2) {
  stop("+ has no combination method for class ", class(e1)[1],
       ". Use + on bayesnecfit or bayesmanecfit objects, or combine",
       " grouped and hurdle fits with their own methods.", call. = FALSE)
}

#' @noRd
add_bnec_fits <- function(e1, e2) {
  if (is.null(e2)) {
    return(e1)
  }
  if (!all(sapply(list(e1, e2), is_bnecfit))) {
    stop("Cannot add \"", class(e2)[1], "\" objects.")
  }
  combine_bnec_fits(e1, e2)
}

#' Refit a model with new data, a new family or new sampler settings
#'
#' Refits each equation of a \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} with \code{\link[brms]{update.brmsfit}},
#' reusing the priors of the original fit, and recomputes the estimates and,
#' for a model set, the model weights.
#'
#' @details Each equation is refitted with the family it was fitted with
#' unless \code{family} is supplied through \code{...}. The family is never
#' taken from \code{newdata}, so new data alone do not change the family or
#' require \code{force_fit = TRUE}.
#'
#' A supplied \code{family} is validated as \code{\link{bnec}} validates it:
#' \pkg{bayesnec} assigns the identity link unless the call names a link, and
#' an unsupported link is refused. Families are compared by name and links, so
#' \code{Gamma(link = "identity")} supplied for a \code{Gamma} fit is not a
#' change of family. A change of family or link requires
#' \code{force_fit = TRUE}, because the priors reused from the original fit
#' were set for the original family, and a message then repeats this. A family
#' that the stored formula cannot describe is refused whatever the value of
#' \code{force_fit}. Such families include \code{poisson} for a fit with a
#' \code{disp()} term, a family whose dispersion parameter has a different name
#' (\code{gaussian}, with \code{sigma}, for a \code{Beta} fit, with
#' \code{phi}), and a change that adds or removes the second block of a
#' two-block family such as \code{hurdle_gamma}. Fit such a model with
#' \code{\link{bnec}}.
#'
#' New data, and the stored data where only the family changes, are checked as
#' \code{\link{bnec}} checks its data, against the family the refit uses and
#' any variance function in \code{disp()}. Missing values are refused. A
#' response at a boundary that the family excludes, such as a zero for
#' \code{Gamma} or a 1 for \code{Beta}, is shifted off it, and the shift is
#' reported and stored in the fit's \code{\link{bnec_record}} where it has one.
#' A value that the family admits is kept, so a response of exactly 1 is kept
#' for a \code{gaussian} fit. A bounded response at one of its bounds in every
#' observation is refused, unless the fit is of the constant equation
#' \code{ecxflat} alone. Where a control concentration was supplied
#' (\code{x_control} in \code{\link{bnec}}), new data are checked against it.
#'
#' A request for fewer chains than the original fit used is refused. Every
#' refusal is made before any equation is refitted. The
#' \code{\link{bnec_version}} record of each refitted equation names the
#' installation of \pkg{bayesnec} used to refit it.
#'
#' @inheritParams bnec
#'
#' @param object An object of class \code{\link{bnecfit}} as fitted by function
#' \code{\link{bnec}}.
#' @param newdata Optional \code{\link[base]{data.frame}} of new data to refit
#' the model to. Priors that \code{\link{bnec}} set from the original data are
#' not recalculated.
#' @param recompile A \code{\link[base]{logical}}: whether to recompile the
#' Stan model. If \code{NULL} (the default), \pkg{brms} decides whether
#' recompilation is needed. If \code{FALSE}, arguments that would change the
#' Stan code are ignored.
#' @param force_fit Whether to refit where \code{family} names a family or
#' link that differs from the one the model was fitted with. New data alone
#' never require it.
#' @param x_range,resolution,sig_val As for \code{\link{bnec}}. Each is taken
#' from \code{object} unless supplied, or is the \code{\link{bnec}} default
#' where \code{object} records none, as for an object fitted by an earlier
#' version of \pkg{bayesnec}. An \code{x_range} of \code{NA}, the
#' \code{\link{bnec}} default, sets the range from the data the model is
#' refitted to.
#' @param loo_controls As for \code{\link{bnec}}. An element not named is
#' taken from \code{object}, as \code{\link{amend}} describes, so a model set
#' keeps its weighting method unless another is named.
#' \code{leave_out = "kfold"} is refused for a model set, because the refit
#' replaces the fits the K-fold scores were computed from; use
#' \code{leave_out = "group"}, then \code{\link{kfold_groups}} and
#' \code{\link{kfold_weights}}.
#'
#' @return A refitted \code{bayesnecfit} if one equation refits successfully,
#' or a \code{bayesmanecfit} if several do. Called on any other class that
#' inherits from \code{bnecfit} and has no \code{update()} method of its own,
#' the method raises an error.
#'
#' @importFrom stats update
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' # manec_example is stored without its compiled Stan model, so the refit
#' # must recompile it.
#' smaller_manec <- update(manec_example, chains = 2, iter = 50,
#'                         recompile = TRUE)
#' # manec_example was fitted with a gaussian family to logit-transformed
#' # nec_data$y. Refitting to the untransformed nec_data$y with a Beta family
#' # changes the family. This requires force_fit = TRUE. A message then says
#' # that the priors may not suit the new family.
#' beta_manec <- update(manec_example, newdata = nec_data, recompile = TRUE,
#'                      chains = 2, iter = 50,
#'                      family = Beta(link = "identity"), force_fit = TRUE)
#' }
#'
#' @export
update.bnecfit <- function(object, newdata = NULL, recompile = NULL,
                           x_range = NULL, resolution = NULL, sig_val = NULL,
                           loo_controls, force_fit = FALSE, ...) {
  stop("update() has no refit method for class ", class(object)[1],
       ". Use update() on a bayesnecfit, bayesmanecfit, bayesnecgroupfit,",
       " bayesnechurdlefit or bayesnecjointfit.", call. = FALSE)
}

#' Refit a single-equation fit or a model set
#'
#' The \code{update()} methods for \code{\link{bayesnecfit}} and
#' \code{\link{bayesmanecfit}} objects. See \code{\link{update.bnecfit}} for
#' the checks made, the refusals and the records kept.
#'
#' @inheritParams update.bnecfit
#' @return A \code{bayesnecfit} if the equation refits successfully.
#' @method update bayesnecfit
#' @export
update.bayesnecfit <- function(object, newdata = NULL, recompile = NULL,
                               x_range = NULL, resolution = NULL,
                               sig_val = NULL, loo_controls,
                               force_fit = FALSE, ...) {
  update_bnec_fit(object, newdata = newdata, recompile = recompile,
                  x_range = x_range, resolution = resolution,
                  sig_val = sig_val,
                  loo_controls = if (missing(loo_controls)) NULL else
                    loo_controls, force_fit = force_fit, ...)
}

#' @rdname update.bayesnecfit
#' @inheritParams update.bnecfit
#' @return A \code{bayesmanecfit} if several equations refit, or a
#' \code{bayesnecfit} if only one succeeds.
#' @method update bayesmanecfit
#' @export
update.bayesmanecfit <- update.bayesnecfit

#' @noRd
update_bnec_fit <- function(object, newdata = NULL, recompile = NULL,
                            x_range = NULL, resolution = NULL, sig_val = NULL,
                            loo_controls, force_fit = FALSE, ...) {
  original_class <- grep("bayes", class(object), value = TRUE)
  if (!original_class %in% c("bayesnecfit", "bayesmanecfit")) {
    stop("Object is not of class bayesnecfit or bayesmanecfit.")
  }
  # Check before the refit, which samples every model again.
  check_expand_args(x_range, resolution, sig_val)
  # Read before recover_prebayesnecfit() replaces `object`: expand_manec() and
  # expand_nec() build a new object, so the record must be re-attached at the
  # end.
  bnec_rec <- attr(object, "bnec_record")
  retained_data <- object[["retained_data"]]
  supplied_newdata <- !is.null(newdata)
  fitted <- object
  object <- recover_prebayesnecfit(object)
  # update() refits a set; it does not reweight it. Keep the method the set
  # was built with unless the caller names another. amend_model_set() resolves
  # loo_controls the same way, and the two must agree.
  expand_args <- recorded_expand_args(
    list(fitted), x_range = x_range, resolution = resolution,
    sig_val = sig_val,
    loo_controls = if (missing(loo_controls)) NULL else loo_controls,
    method = fit_weights_method(fitted),
    fam_tag = object[[1]]$fit$family$family
  )
  loo_controls <- expand_args$loo_controls
  check_refit_scores(object, loo_controls)
  dot_args <- list(...)
  # Validate the family here, not in brms::update(). Beta() and
  # Beta(link = "logit") are identical objects, so the caller's intent is
  # readable only from the unevaluated expression. Use substitute(), not
  # match.call(), which records a `...` forwarded from
  # update.bayesnechurdlefit() as `..1`. See family_link_source().
  if ("family" %in% names(dot_args)) {
    link_source <- family_link_source(substitute(list(...))[-1]$family,
                                      env = parent.frame())
    dot_args$family <- validate_family(dot_args$family,
                                       link_source = link_source)
  }
  check_refit_chains(object, dot_args[["chains"]])
  # Before the force_fit guard, because setting force_fit cannot make the
  # stored formula fit a family it does not describe.
  if (!is.null(newdata) || "family" %in% names(dot_args)) {
    for (m in object) {
      check_refit_family(
        extract_formula(m), m$fit$family,
        refit_family(m$fit$family, dot_args$family),
        data = if (is.null(newdata)) m$fit$data else newdata
      )
    }
  }
  # Compare the families before checking the data, so that a refused call
  # reports no shift. New data keep the fitted family; only a supplied one
  # can differ.
  if (family_changed(dot_args$family, object[[1]]$fit$family)) {
    if (!force_fit) {
      stop("The family or link supplied differs from the one the model was\n",
           "  fitted with. The priors reused from the original fit were built\n",
           "  for the original family and may not suit the new one.\n",
           "If this was intentional, set `force_fit = TRUE`; otherwise\n",
           "  please use function `bnec` instead to redefine priors.",
           call. = FALSE)
    } else {
      message("The family or link supplied differs from the one the model was\n",
              "  fitted with. The priors reused from the original fit were\n",
              "  built for the original family and may not suit the new one.\n",
              "  You may want to consider refitting models from scratch via\n",
              "  function `bnec`.")
    }
  }
  if (!is.null(newdata) || "family" %in% names(dot_args)) {
    data_to_check <- if (is.null(newdata)) object[[1]]$fit$data else newdata
    checked <- check_update_data(object, data_to_check, dot_args$family,
                                 on_fit = !is.null(bnec_rec))
    # The substitutions describe the data this call fitted, so they replace
    # bnec()'s; the candidate set is unchanged. Assign with `[`, not `$<-`,
    # which deletes the name when the value is NULL: attach_bnec_record()
    # keeps the element present and NULL.
    if (!is.null(bnec_rec)) {
      bnec_rec["substitutions"] <- list(checked$substitutions)
    }
    # Pass the corrected frame to brms::update(), so that the boundary shift
    # check_data() reported is the one fitted. This applies on the family-only
    # route too, where the stored data were checked. Where nothing was
    # corrected, newdata stays NULL, which tells brms to reuse the stored data
    # and keeps the data_name attribute it prints.
    if (!is.null(newdata) || !identical(checked$data, data_to_check)) {
      newdata <- checked$data
    }
  }
  stated_control <- recorded_x_control(object[[1]])
  if (!is.null(stated_control) && !is.null(newdata)) {
    frame <- model.frame(object[[1]]$bayesnecformula, data = newdata)
    scale <- object[[1]]$call_args$predictor_scale
    if (is.null(scale)) scale <- "auto"
    check_fit_x_control(stated_control, object[[1]]$bayesnecformula,
                        retrieve_var(frame, "x_var", error = TRUE),
                        expand_args$x_range, scale, report = FALSE)
  }
  # The marker validate_family() uses to stay idempotent is bayesnec's own and
  # the family is stored in the brmsfit, so it is dropped before brms sees it.
  if ("family" %in% names(dot_args)) {
    dot_args$family <- unmark_family(dot_args$family)
  }
  survivor_cens <- attr(object[[1]]$bayesnecformula,
                        "bayesnec_survivor_cens")
  if (!is.null(survivor_cens) && !is.null(newdata)) {
    newdata <- joint_survivor_cens_data(object[[1]]$bayesnecformula,
                                        newdata, survivor_cens)
  }
  object <- recover_update_args(object)
  for (i in seq_along(object)) {
    object[[i]] <- update_equation(object[[i]], newdata, recompile, dot_args)
  }
  # Without a supplied seed the refits were not seeded either, because brms
  # does not reuse the seed of the original fit.
  out <- with_averaging_seed(dot_args[["seed"]],
                             expand_updated_fits(object, expand_args))
  # Older fits have no record. Leave it absent.
  if (!is.null(bnec_rec)) {
    attr(out, "bnec_record") <- bnec_rec
  }
  out <- attach_version(out)
  out <- attach_expand_args(out, expand_args)
  if (supplied_newdata) {
    out <- retain_unused_data(out, newdata)
  } else if (!is.null(retained_data)) {
    out$retained_data <- retained_data
  }
  out
}

#' @noRd
check_refit_chains <- function(equations, chains) {
  if (is.null(chains)) return(invisible(NULL))
  # Fits combined with c() can have different numbers of chains.
  for (m in names(equations)) {
    original <- extract_simdat(equations[[m]])$chains
    if (chains < original) {
      stop("The number of specified chains (", chains, ") cannot be less",
           " than the number in the original fit of ", m, " (", original,
           ").", call. = FALSE)
    }
  }
}

#' @noRd
check_refit_scores <- function(object, loo_controls) {
  if (length(object) > 1 && identical(loo_controls$leave_out, "kfold")) {
    stop("A refit replaces the fits that the exact K-fold scores were",
         " computed from. Use amend(x, loo_controls = list(leave_out =",
         " \"group\")) before refitting, then run kfold_groups() and",
         " kfold_weights() on the refitted set.", call. = FALSE)
  }
}

#' @noRd
recover_update_args <- function(object) {
  if (any(vapply(object, function(fit) is.null(fit$call_args), logical(1)))) {
    # Recover the shared block before a refit can leave only one equation.
    bdat <- model.frame(object[[1]]$bayesnecformula,
                         data = object[[1]]$fit$data)
    model_survival <- recorded_model_survival(object, bdat)
    for (i in seq_along(object)) {
      if (is.null(object[[i]]$call_args)) {
        object[[i]]$call_args <- list(model_survival = model_survival,
                                     control = NULL, seed = NULL)
      }
    }
  }
  object
}

#' @noRd
update_equation <- function(equation, newdata, recompile, dot_args,
                            silent = FALSE) {
  fit_i <- equation$fit
  # Keep newdata a symbol. brms deparses it for the printed data name.
  upd_call <- as.call(c(quote(update), quote(fit_i),
                        list(formula. = NULL, newdata = quote(newdata),
                             recompile = quote(recompile)), dot_args))
  equation$fit <- try(
    with_fixed_notation(eval(upd_call, environment())), silent = silent
  )
  if (inherits(equation$fit, "try-error")) {
    class(equation) <- "somethingwentwrong"
  } else {
    source_data <- if (is.null(newdata)) fit_i$data else newdata
    equation$fit <- restore_joint_survivor_data(
      equation$fit, source_data, equation$bayesnecformula
    )
    # brms can restore the original backend with recompile = FALSE after
    # discarding settings because the caller requested a different one.
    old_backend <- fit_i$backend
    if (is.null(old_backend)) old_backend <- "rstan"
    backend <- if ("backend" %in% names(dot_args)) {
      dot_args$backend
    } else old_backend
    algorithm <- if ("algorithm" %in% names(dot_args)) {
      dot_args$algorithm
    } else fit_i$algorithm
    if (is.null(backend)) backend <- "rstan"
    if (is.null(algorithm)) algorithm <- "sampling"
    # brms accepts abbreviated backend and algorithm names.
    inherit <- startsWith(old_backend, backend) &&
      startsWith(fit_i$algorithm, algorithm)
    # Exact group refits read init from the equation. When reusing a compiled
    # model, brms reads its previous stan_args without updating them.
    if (!inherit || "init" %in% names(dot_args)) {
      equation["init"] <- list(dot_args[["init"]])
      equation$fit$stan_args["init"] <- equation["init"]
    }
    equation$call_args <- update_call_args(equation$call_args, dot_args,
                                            inherit, equation$model)
    # brms retains earlier defaults and vector bounds when updating
    # individual coefficients, changing family or replacing the data.
    if (!is.null(newdata) || !is.null(dot_args[["family"]]) ||
        !is.null(dot_args[["prior"]])) {
      equation$call_args$updated_priors <- TRUE
    }
  }
  equation
}

#' @noRd
expand_updated_fits <- function(object, expand_args) {
  loo_controls <- expand_args$loo_controls
  formulas <- lapply(object, extract_formula)
  x_range <- expand_args$x_range
  resolution <- expand_args$resolution
  sig_val <- expand_args$sig_val
  if (length(object) > 1) {
    mod_fits <- expand_manec(object, formula = formulas, x_range = x_range,
                             resolution = resolution, sig_val = sig_val,
                             loo_controls = loo_controls)
    # When only one equation refits, expand_manec() returns it unexpanded.
    if (length(mod_fits) > 1) {
      return(allot_class(mod_fits, c("bayesmanecfit", "bnecfit")))
    }
    object <- mod_fits
  }
  if (!length(object)) stop("Stan failed to update your objects.")
  if (inherits(object[[1]], "somethingwentwrong")) {
    stop("Your attempt to update the original model(s) failed. Perhaps you",
         " specified incorrect arguments? See ?update.bnecfit")
  }
  model <- names(object)
  out <- expand_nec(object[[1]], formula = formulas[[model]],
                    x_range = x_range, resolution = resolution,
                    sig_val = sig_val, loo_controls = loo_controls,
                    model = model)
  allot_class(out, c("bayesnecfit", "bnecfit"))
}

#' Bring the record of a fitting call up to date after a refit
#'
#' @param call_args The \code{call_args} element of a
#' \code{\link{prebayesnecfit}}, or \code{NULL} for a fit that records none.
#' @param dot_args The \code{\link[brms]{brm}} arguments passed to
#' \code{\link{update.bnecfit}}.
#' @param inherit Whether the backend and algorithm are unchanged, so that
#' \pkg{brms} reuses the original sampling settings.
#' @param model The equation being updated, for priors named by equation.
#'
#' @return \code{call_args} with the supplied seed and the updated prior
#' rows and control settings, as in \code{\link[brms]{update.brmsfit}}. When
#' \code{inherit = FALSE}, only supplied sampling settings are recorded.
#' \code{NULL} where \code{call_args} is.
#'
#' @noRd
update_call_args <- function(call_args, dot_args, inherit = TRUE, model = NULL) {
  if (is.null(call_args)) {
    return(NULL)
  }
  if (!inherit) {
    call_args[c("control", "seed")] <- list(NULL, NULL)
  }
  if ("seed" %in% names(dot_args)) call_args["seed"] <- dot_args["seed"]
  prior <- dot_args[["prior"]]
  if (!is.null(prior)) {
    # brms keeps the first row for each coefficient, with new rows first.
    # Keep only explicit priors so a joint refit can rebuild the defaults.
    old <- call_args[["prior"]]
    by_model <- is.list(old) && !inherits(old, "brmsprior")
    if (by_model) old <- old[[model]]
    if (!is.null(old)) prior <- unique(rbind(prior, old))
    if (by_model) {
      call_args$prior[[model]] <- prior
    } else {
      call_args$prior <- prior
    }
  }
  if (!is.null(dot_args$control)) {
    control <- call_args$control
    control[names(dot_args$control)] <- dot_args$control
    call_args["control"] <- list(control)
  }
  call_args
}
