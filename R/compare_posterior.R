#' compare_posterior
#'
#' Compares posterior estimates from fits, components or joint levels.
#'
#' @param x A named \code{\link[base]{list}} of \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}} objects;
#' a \code{\link{bayesnecgroupfit}}, \code{\link{bayesnecjointfit}},
#' \code{\link{bayesnechurdlefit}} or model set (\code{\link{bayesmanecfit}});
#' or a single joint two-block \code{\link{bayesnecfit}}. A hurdle fit inside
#' a named list is compared on its combined estimate.
#' @param comparison The posterior predictions to compare, takes values of
#' "nec", "n(s)ec", "nsec", "ecx" or "fitted".
#' @param make_newdata Only used if \code{comparison = "fitted"}. Should the
#' user allow the package to create \code{newdata} for predictions?
#' If so, arguments \code{resolution} and \code{x_range} will be used. Defaults
#' to TRUE. See details.
#' @param ... For \code{comparison = "fitted"} only, further arguments that
#' control posterior predictions via \code{\link[brms]{posterior_epred}}. The
#' other comparisons refuse any argument supplied here.
#' @param seed A \code{\link[base]{numeric}} vector of length 1. Passed to
#' \code{\link[base]{set.seed}} before the draws of the posteriors being
#' compared are paired, so that two calls on the same fits return the same
#' answer. The caller's saved RNG state is restored afterwards, and a
#' \code{\link[base]{set.seed}} in the session therefore does not change the
#' result. A different value gives another realisation of the same Monte
#' Carlo approximation. \code{NULL} is refused, because
#' \code{set.seed(NULL)} re-initialises the stream from the clock.
#' Reproducibility assumes the same RNG kind; the sampling algorithm is fixed
#' to \code{sample.kind = "Rejection"}. The saved RNG state is restored,
#' but the cached normal variate used by \code{normal.kind = "Box-Muller"}
#' is not part of that state. With Box-Muller, the next normal draw can change
#' after an odd number of preceding normal draws. Use R's default
#' \code{normal.kind = "Inversion"} to preserve subsequent normal draws.
#' 
#' @param resolution The number of grid points each curve is read over.
#' Defaults to 500 for the estimate comparisons, as in \code{\link{ecx}} and
#' \code{\link{nsec}}, and to 50 for \code{comparison = "fitted"}.
#' @inheritParams ecx
#' @inheritParams nsec
#' @param sig_val The control posterior quantile used for NSEC comparisons.
#' Unless supplied, an agreed recorded value is used. If the fits record
#' different values, 0.01 is used and a message is given. A single joint
#' refit uses its own record.
#'
#' @details \code{type} is passed to \code{\link{ecx}} and takes the same four
#' values, all measured from the control --- the predicted mean at the lowest
#' concentration in the supplied predictor, per posterior draw. "absolute" (the
#' default) measures to 0, "relative" to the equation's theoretical asymptote,
#' "range" to the lowest response the curve predicts, and "direct" takes a
#' response value rather than a percentage. See \code{\link{ecx}} for the full
#' definitions.
#'
#' The argument \code{make_newdata} is only used if
#' \code{comparison = "fitted"}. It is relevant to those who want the package
#' to create a data.frame from which to make predictions. This is done via
#' \code{\link{bnec_newdata}} and uses arguments \code{resolution} and
#' \code{x_range}. If \code{make_newdata = FALSE} and no additional
#' \code{newdata} argument is provided (via \code{...}), then the predictions
#' are made for the raw data. Else, to generate predictions for a specific
#' user-specific data.frame, set \code{make_newdata = FALSE} and provide
#' an additional data.frame via the \code{newdata} argument. For guidance
#' on how to structure \code{newdata}, see for example
#' \code{\link[brms]{posterior_epred}}.
#'
#' For separate fits, every comparison other than "fitted" is made by
#' \code{\link{compare_estimates}}, which describes the elements returned.
#' A hurdle fit compares its growth and survival components by that route.
#' A model set compares its fitted equations after \code{\link{pull_out}}
#' extracts each one. The equations use the same data, so the interpretation
#' of \code{prob_diff} is described under \emph{What the comparison estimates}
#' in \code{\link{compare_estimates}}. A joint two-block fit contrasts its
#' component estimates at aligned draws from the one posterior.
#' \code{comparison = "fitted"} is unavailable for either hurdle form:
#' mean growth of survivors and probability of survival have different
#' response scales. An ordinary single fit has no parts to compare.
#' Joint-level estimates have the same output structure. A
#' posterior draw that lies beyond the prediction range is not deleted from
#' the comparison. Where the censoring leaves the sign of some paired
#' differences unknown, \code{prob_diff} reports the probability as a lower
#' and an upper value, \code{prob_lower} and \code{prob_upper}, with the
#' censored fraction of each posterior, and \code{prob} is \code{NA}. See the
#' \emph{Censored estimates} section of \code{\link{compare_estimates}}.
#'
#' @inheritSection compare_estimates What the comparison estimates
#'
#' @seealso \code{\link{bnec}} \code{\link{ecx}} \code{\link{nsec}}
#' \code{\link{nec}} \code{\link{bnec_newdata}}
#' \code{\link{compare_estimates}}
#'
#' @return A named \code{\link[base]{list}} containing posterior differences,
#' probabilities and the draws for each fit, component or level. See Details.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' ecx4param <- pull_out(manec_example, model = "ecx4param")
#' compare_posterior(list("nec4param" = nec4param, "ecx4param" = ecx4param),
#'                   ecx_val = 50)
#' }
#'
#' @export
compare_posterior <- function(x, ...) {
  UseMethod("compare_posterior")
}

#' @rdname compare_posterior
#' @order 2
#'
#' @method compare_posterior default
#'
#' @inherit compare_posterior description return examples
#'
#' @export
compare_posterior.default <- function(x, comparison = "n(s)ec", ecx_val = 10,
                                      type = "absolute",
                                      sig_val = NULL, resolution,
                                      x_range = NA, make_newdata = TRUE,
                                      seed = 10, ...) {
  check_comparison_list(x)
  check_comparison_choice(comparison,
                          c("nec", "n(s)ec", "nsec", "ecx", "fitted"))
  check_removed_args(list(...))
  if (comparison != "fitted") {
    refuse_estimate_dots(...)
    if (missing(resolution)) {
      resolution <- 500
    }
    out <- compare_estimates(x = x, comparison = comparison, ecx_val = ecx_val,
                             type = type,
                             sig_val = sig_val, resolution = resolution,
                             x_range = x_range, seed = seed)
  } else {
    if (missing(resolution)) {
      resolution <- 50
    }
    out <- compare_fitted(x = x, resolution = resolution, x_range = x_range,
                          make_newdata = make_newdata, seed = seed, ...)
  }
  out
}

#' @rdname compare_posterior
#' @order 3
#'
#' @method compare_posterior bayesnecgroupfit
#'
#' @inherit compare_posterior description return examples
#'
#' @details For a \code{\link{bayesnecgroupfit}} the comparison is across the
#' levels of the grouping factor: each level was fitted independently, so the
#' per-level fits are already the named list this function takes, and the method
#' is dispatch rather than new machinery.
#'
#' This is the natural companion to \code{\link{crossed_group_weights}}. That
#' answers which \emph{equation} best describes each level; this answers whether
#' the levels differ in the \emph{quantity being reported} --- the \emph{NEC},
#' an ECx, or the fitted curve. A factor covariate analysis usually wants both,
#' and they can disagree: two levels can favour the same model form while
#' differing in where the threshold falls, and vice versa.
#'
#' The levels are fitted to separate data and share no parameters, so the
#' posteriors are independent and the pairwise probabilities are read directly,
#' with no multiple-comparison adjustment implied.
#'
#' @export
compare_posterior.bayesnecgroupfit <- function(x, ...) {
  compare_posterior(x$fits, ...)
}

#' @rdname compare_posterior
#' @order 4
#'
#' @method compare_posterior bayesnecjointfit
#' @inherit compare_posterior description return examples
#'
#' @details For a \code{\link{bayesnecjointfit}}, the levels are estimated in
#' one posterior, and each difference is taken between the levels' values at
#' the same posterior draw, so it keeps any dependence between them. Each
#' level's estimate is computed over its own prediction range, as
#' \code{\link{ecx}} computes it on a joint refit, whereas
#' \code{\link{compare_estimates}} computes every fit over one range common
#' to them all. The draws in \code{posterior_list} are those that
#' \code{\link{ecx}}, \code{\link{nsec}} or \code{\link{nec}} return for the
#' refit with \code{posterior = TRUE}. \code{seed} has no effect on these
#' estimate comparisons, whose draws are paired by position.
#'
#' Where a group term spans concentrations, each level is read at its own
#' observed group levels, as \code{\link{ecx}} reads it: each posterior draw
#' is given to one observed group level, in proportion to its observation
#' count. A group term is shared where one of its values, such as batch
#' \code{"b1"}, occurs in the data of more than one level, and a shared term
#' is read at the same value for every level at each draw. Where copper and
#' zinc were tested in the same batches, for example, each draw compares them
#' within one batch, as in a paired design. The levels are matched at every
#' draw where their observation counts over the shared values are in the same
#' proportions. Otherwise two levels are matched in the largest share of draws
#' those counts allow, the sum over values of the smaller of the two levels'
#' proportions, and the draws they cannot match are paired at random. With
#' more than two levels, each value is matched over the levels that have it,
#' so a level tested elsewhere does not reduce the matching of the others, but
#' not every pair can always reach its largest share at once. Terms the levels
#' do not share, such as plates that belong to one level, are chosen for each
#' level independently, in proportion to its counts within the shared value.
#'
#' With \code{comparison = "fitted"}, every level is predicted over one grid
#' spanning the levels' combined range, or at the rows of \code{newdata}: at
#' the observed group levels where a group term spans concentrations, as
#' \code{\link{ecx}} reads them, and on the population curve otherwise. The
#' band of \code{\link{autoplot}} is the population curve in both cases. Only \code{newdata}, \code{ndraws} and \code{draw_ids} are
#' taken through \code{...}, and \code{make_newdata = FALSE} requires
#' \code{newdata}. \code{seed} changes the result only where \code{ndraws}
#' selects the draws.
#'
#' \code{comparison = "nec"} requires a \code{nec} parameter at every level.
#' Where a level fits a smooth equation, \code{"n(s)ec"} compares the
#' no-effect estimate each level's equation supports.
#'
#' @export
compare_posterior.bayesnecjointfit <- function(x, comparison = "n(s)ec",
                                               ecx_val = 10,
                                               type = "absolute",
                                               sig_val = NULL, resolution,
                                               x_range = NA,
                                               make_newdata = TRUE,
                                               seed = 10, ...) {
  check_comparison_choice(comparison,
                          c("nec", "n(s)ec", "nsec", "ecx", "fitted"))
  if (length(x$levels) < 2L) {
    stop("A joint comparison needs at least two levels.", call. = FALSE)
  }
  chk_number(seed)
  check_removed_args(list(...))
  if (missing(resolution)) {
    resolution <- if (identical(comparison, "fitted")) 50 else 500
  }
  if (identical(comparison, "fitted")) {
    return(compare_joint_fitted(x, resolution, x_range, make_newdata,
                                seed, ...))
  }
  refuse_estimate_dots(...)
  chk_numeric(ecx_val)
  sig_val <- comparison_sig_val(list(x), sig_val)
  chk_numeric(resolution)
  type <- validate_ecx_type(type, match.call())
  if (identical(comparison, "nec")) {
    smooth <- !vapply(x$levels, joint_level_is_threshold, logical(1),
                      object = x)
    if (any(smooth)) {
      stop("comparison = \"nec\" needs a nec parameter at every level, and ",
           paste0("\"", x$levels[smooth], "\"", collapse = ", "),
           " fit(s) a smooth equation. Use comparison = \"n(s)ec\" to",
           " compare the no-effect estimate each level's equation supports.",
           call. = FALSE)
    }
  }
  warned <- options(bayesnec.relative_warned = TRUE)
  on.exit(options(warned), add = TRUE)
  # nec() reports curve arguments as unused where no level reads its curve,
  # and the user supplied none of these defaults.
  ne_args <- if (any(joint_curve_read(x, identical(comparison, "n(s)ec")))) {
    list(sig_val = sig_val, resolution = resolution, x_range = x_range)
  }
  posterior_list <- with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    switch(comparison,
      "nec" = do.call(nec, c(list(x, posterior = TRUE), ne_args)),
      "n(s)ec" = do.call(nec, c(list(x, no_effect = TRUE, posterior = TRUE),
                                ne_args)),
      "nsec" = nsec(x, sig_val = sig_val, resolution = resolution,
                    x_range = x_range, posterior = TRUE),
      "ecx" = ecx(x, ecx_val = ecx_val, type = type,
                  resolution = resolution, x_range = x_range,
                  posterior = TRUE)
    )
  })
  if (length(unique(lengths(posterior_list))) != 1L) {
    stop("Joint levels returned different numbers of posterior draws.",
         call. = FALSE)
  }
  compare_estimate_draws(posterior_list, posterior_list)
}

#' Compare the two blocks of one joint hurdle posterior
#'
#' @param x A two-block \code{bayesnecfit}.
#' @param comparison,ecx_val,type,sig_val,resolution,x_range,seed,... See
#' \code{compare_posterior()}.
#' @return The estimate comparison output of \code{compare_posterior()}.
#' @noRd
compare_joint_hurdle <- function(x, comparison = "n(s)ec", ecx_val = 10,
                                 type = "absolute", sig_val = NULL,
                                 resolution = 500, x_range = NA,
                                 make_newdata = TRUE, seed = 10, ...) {
  check_comparison_choice(comparison,
                          c("nec", "n(s)ec", "nsec", "ecx", "fitted"))
  if (identical(comparison, "fitted")) {
    stop("comparison = \"fitted\" cannot contrast hurdle growth and",
         " survival: the mean growth of survivors and the probability of",
         " survival use different response scales.", call. = FALSE)
  }
  check_removed_args(list(...))
  refuse_estimate_dots(...)
  chk_number(seed)
  chk_numeric(ecx_val)
  if (comparison != "ecx") {
    sig_val <- comparison_sig_val(list(x), sig_val)
  }
  chk_numeric(resolution)
  type <- validate_ecx_type(type, match.call())
  hu_dpar <- hurdle_dpar(x$fit$family)
  hu_model <- if (comparison %in% c("nec", "n(s)ec")) {
    x$call_args$model_survival
  }
  if (is.null(hu_model) && comparison %in% c("nec", "n(s)ec")) {
    hu_model <- identify_dpar_model(x, hu_dpar)
  }
  if (identical(comparison, "nec") &&
      (is.na(hu_model) || !has_nec_parameter(x$model, x$fit) ||
       !has_nec_parameter(hu_model, x$fit))) {
    stop("comparison = \"nec\" needs a nec parameter in both hurdle",
         " components. Use comparison = \"n(s)ec\" to compare their",
         " no-effect estimates.", call. = FALSE)
  }
  warned <- options(bayesnec.relative_warned = TRUE)
  on.exit(options(warned), add = TRUE)
  posterior_list <- with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    if (identical(comparison, "ecx")) {
      list(growth = ecx(x, ecx_val = ecx_val, type = type,
                        resolution = resolution, x_range = x_range,
                        dpar = "mu", posterior = TRUE),
           survival = ecx(x, ecx_val = ecx_val, type = type,
                          resolution = resolution, x_range = x_range,
                          dpar = hu_dpar, posterior = TRUE))
    } else if (identical(comparison, "nsec")) {
      list(growth = nsec(x, sig_val = sig_val, resolution = resolution,
                         x_range = x_range, dpar = "mu", posterior = TRUE),
           survival = nsec(x, sig_val = sig_val, resolution = resolution,
                           x_range = x_range, dpar = hu_dpar,
                           posterior = TRUE))
    } else {
      # A smooth response block can store the combined threshold here, so
      # read its own NSEC from the mu curve instead.
      list(growth = if (sampled_nec_is_no_effect(x$model, x$fit) &&
                        !is.null(x$hurdle$mu_ne_posterior)) {
             joint_hurdle_stored_ne(x, "mu")
           } else {
             nsec(x, sig_val = sig_val, resolution = resolution,
                  x_range = x_range, dpar = "mu", posterior = TRUE)
           },
           survival = if ((!is.na(hu_model) &&
                            sampled_nec_is_no_effect(hu_model, x$fit) ||
                           is.na(hu_model) &&
                            identical(x$hurdle$hu_ne_type, "nec")) &&
                          !is.null(x$hurdle$hu_ne_posterior)) {
             joint_hurdle_stored_ne(x, hu_dpar)
           } else {
             nsec(x, sig_val = sig_val, resolution = resolution,
                  x_range = x_range, dpar = hu_dpar, posterior = TRUE)
           })
    }
  })
  if (length(unique(lengths(posterior_list))) != 1L) {
    stop("Joint hurdle components returned different numbers of posterior",
         " draws.", call. = FALSE)
  }
  compare_estimate_draws(posterior_list, posterior_list)
}

#' Return one stored block's no-effect draws on the recorded scale
#' @param x A joint two-block fit.
#' @param dpar The response or zero-probability block.
#' @return Draws and their censoring record.
#' @noRd
joint_hurdle_stored_ne <- function(x, dpar) {
  values <- if (identical(dpar, "mu")) {
    x$hurdle$mu_ne_posterior
  } else {
    x$hurdle$hu_ne_posterior
  }
  cens <- attr(values, "censored")
  if (is.null(cens)) {
    bounds <- ne_grid_bounds(x)
    fitted <- sub_x_transformation(unlist(bounds), x$bayesnecformula)
    cens <- censoring_record(max(fitted), min(fitted),
                             values >= max(fitted), values <= min(fitted))
  }
  map <- recorded_xform(x, NULL)
  values <- map_draws(values, map, cens, "no-effect estimate")
  cens <- xform_censoring(cens, map)
  attr(values, "censored") <- cens
  censored_infinite(values)
}

#' Fitted-curve contrasts from one joint posterior
#'
#' Each level is predicted at its observed group levels, as \code{ecx()}
#' reads them, at the same draws for every level.
#'
#' @param x A joint refit.
#' @param resolution,x_range,make_newdata,seed,... See
#' \code{compare_posterior()}.
#' @return The fitted comparison output of \code{compare_posterior()}.
#' @noRd
compare_joint_fitted <- function(x, resolution, x_range, make_newdata,
                                 seed, ...) {
  dots <- list(...)
  extra <- setdiff(names(dots), c("newdata", "ndraws", "draw_ids"))
  if (length(extra)) {
    stop("A fitted comparison of a joint refit takes only `newdata`,",
         " `ndraws` and `draw_ids` through `...`, not ",
         paste0("`", extra, "`", collapse = ", "), ".", call. = FALSE)
  }
  supplied <- !is.null(dots$newdata)
  if (supplied && make_newdata) {
    stop("You cannot provide a \"newdata\" argument and set",
         " make_newdata = TRUE at the same time. Please use one or another.",
         " See details in help file ?compare_posterior", call. = FALSE)
  }
  if (supplied) check_newdata_disp(x$bayesnecformula, dots$newdata)
  if (!supplied && !make_newdata) {
    stop("make_newdata = FALSE needs `newdata` for a joint refit, whose data",
         " hold the rows of every level. Supply `newdata` with the predictor",
         " values at which to compare the levels.", call. = FALSE)
  }
  stated <- recorded_x_control(x)
  if (is.na(x_range[1])) {
    values <- unlist(lapply(x$levels, function(level) {
      joint_level_x(x, level)
    }))
    if (length(values)) {
      x_range <- c(if (is.null(stated)) min(values) else stated, max(values))
    }
  }
  n <- brms::ndraws(x$fit)
  check_draw_selection(dots$ndraws, dots$draw_ids, n)
  keep <- if (!is.null(dots$draw_ids)) {
    dots$draw_ids
  } else if (!is.null(dots$ndraws)) {
    with_preserved_rng_state({
      set.seed(seed, sample.kind = "Rejection")
      sample.int(n, dots$ndraws)
    })
  } else {
    seq_len(n)
  }
  x_vec <- NULL
  posterior_list <- lapply(x$levels, function(level) {
    level_spec <- joint_level_spec(x, level)
    if (supplied) {
      nd <- add_grid_levels(dots$newdata, level_spec, nrow(dots$newdata))
      x_var <- attr(model.frame(x$bayesnecformula, data = x$fit$data),
                    "bnec_pop")[["x_var"]]
      x_vec <<- dots$newdata[[x_var]]
    } else {
      grid <- prediction_grid(x$fit, x$bayesnecformula, x_range = x_range,
                              resolution = resolution,
                              level_spec = level_spec, x_control = stated)
      nd <- grid$newdata
      x_vec <<- grid$x_seq
    }
    spec <- observed_level_spec(joint_level_fit(x, level))
    if (is.null(spec)) {
      block_epred(x$fit, x$bayesnecformula, nd, re_formula = NA,
                  draw_ids = keep)
    } else {
      observed_grid_posterior(x$fit, x$bayesnecformula, nd, spec,
                              draw_ids = keep)
    }
  })
  names(posterior_list) <- x$levels
  compare_fitted_draws(posterior_list, posterior_list, x_vec)
}

#' Refuse arguments that an estimate comparison does not use
#'
#' Only \code{comparison = "fitted"} passes \code{...} on. Every other
#' comparison would otherwise accept a misspelt argument and ignore it.
#'
#' @param ... The \code{...} of the calling method.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
refuse_estimate_dots <- function(...) {
  if (...length()) {
    given <- names(list(...))
    if (is.null(given)) given <- rep("", ...length())
    given <- ifelse(nzchar(given), paste0("`", given, "`"),
                    "an unnamed argument")
    stop("Only comparison = \"fitted\" takes further arguments through",
         " `...`, but this call supplied ", paste(given, collapse = ", "),
         ".", call. = FALSE)
  }
  invisible(NULL)
}

#' Refuse an x that is not a named list of at least two fits
#'
#' A single fit is itself a named list, so it is tested for by class.
#'
#' @param x The object passed to a comparison.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_comparison_list <- function(x) {
  if (inherits(x, "bnecfit") || !is.list(x) || is.null(names(x)) ||
      any(!nzchar(names(x)))) {
    stop("Argument x must be a named list of fits, such as ",
         "list(a = fit_a, b = fit_b).", call. = FALSE)
  }
  if (length(x) < 2L) {
    stop("Argument x must hold at least two fits to compare.", call. = FALSE)
  }
  invisible(NULL)
}

#' Refuse a comparison that is not one of the choices
#'
#' @param comparison The \code{comparison} argument.
#' @param choices The values accepted.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_comparison_choice <- function(comparison, choices) {
  if (!is.character(comparison) || length(comparison) != 1L ||
      is.na(comparison) || !comparison %in% choices) {
    stop("comparison must be one of ", paste(choices, collapse = ", "), ".",
         call. = FALSE)
  }
  invisible(NULL)
}

#' Refuse a draw selection that the fits cannot supply
#'
#' @param ndraws,draw_ids As passed to \code{\link[brms]{posterior_epred}}.
#' @param n The number of posterior draws each fit holds.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_draw_selection <- function(ndraws, draw_ids, n) {
  if (!is.null(ndraws) &&
      (!is.numeric(ndraws) || length(ndraws) != 1L || !is.finite(ndraws) ||
       ndraws != round(ndraws) || ndraws < 1 || ndraws > n)) {
    stop("`ndraws` must be one whole number from 1 to ", n,
         ", the number of posterior draws the fits hold.", call. = FALSE)
  }
  if (!is.null(draw_ids) &&
      (!is.numeric(draw_ids) || !length(draw_ids) ||
       any(!is.finite(draw_ids)) || any(draw_ids != round(draw_ids)) ||
       any(draw_ids < 1) || any(draw_ids > n))) {
    stop("`draw_ids` must be whole numbers from 1 to ", n,
         ", the number of posterior draws the fits hold.", call. = FALSE)
  }
  invisible(NULL)
}

#' The number of posterior draws a fit holds
#'
#' @param object A fit from \code{\link{bnec}}.
#'
#' @return A \code{\link[base]{numeric}} value, \code{Inf} where the class
#' records none.
#' @noRd
fit_ndraws <- function(object) {
  if (inherits(object, "bayesmanecfit")) {
    return(object$sample_size)
  }
  if (inherits(object$fit, "brmsfit")) {
    return(brms::ndraws(object$fit))
  }
  Inf
}
