#' Class \code{bayesnechurdlefit} of models fitted with \code{\link{bnec_hurdle}}
#'
#' A pair of ordinary \pkg{bayesnec} fits describing the two components of a
#' hurdle concentration–response model, held together so that the combined
#' endpoint can be derived from them.
#'
#' @name bayesnechurdlefit
#' @docType class
#'
#' @details See \code{methods(class = "bayesnechurdlefit")} for an overview of
#' available methods.
#'
#' @slot growth An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} for the response of survivors.
#' @slot survival An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} for the probability of survival.
#' @slot data The \code{\link[base]{data.frame}} of all exposed individuals.
#' @slot formula The \code{\link{bayesnecformula}} supplied by the user.
#' @slot y_var The response variable name.
#' @slot n_exposed Number of individuals that entered the experiment.
#' @slot n_dead Number recorded as dead, that is, response equal to zero.
#'
#' @seealso \code{\link{bnec_hurdle}}, \code{\link{bnec}}
NULL

#' @noRd
is_bayesnechurdlefit <- function(x) {
  inherits(x, "bayesnechurdlefit")
}

#' Aligned component predictions from a hurdle fit
#'
#' Returns growth and survival posterior predictions on a common predictor
#' grid, with equal numbers of draws so that they can be multiplied row-wise.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param resolution The number of unique predictor values to predict over.
#' @param x_range A range of predictor values to predict over.
#' @param x_control The control reading, as \code{ecx()} takes it.
#' @param levels \code{TRUE} to mix the observed levels of a group term that
#' spans the series, or \code{FALSE} for the population curve, with group
#' deviations at zero, as the plotted band uses.
#' @param grid_limits Limits from \code{curve_extrapolate_limits()} to extend
#' the grid to, or \code{NULL}.
#' @param x_values A grid to predict at, used as given. It overrides
#' \code{resolution}, \code{x_range} and \code{grid_limits}.
#' @param re_formula Optional group-effects setting for both components.
#' @param ... Passed to each component posterior method.
#' @details Draws are paired by row, which is valid because the two posteriors
#' are independent. Where the fits hold different numbers of draws, both are
#' truncated to the smaller.
#'
#' The control is the prediction at the control concentration,
#' not the first column of the grid, so that \code{x_range} does not change
#' the control. It is computed here so that the control and the curve are
#' truncated to the same draws.
#'
#' @return A \code{\link[base]{list}} with elements \code{x}, \code{growth},
#' \code{survival} and \code{combined}; \code{control}, a list of the same
#' three names holding one control value per draw; and \code{original}, a
#' \code{\link[base]{logical}} vector marking the columns of the grid before
#' \code{grid_limits} extended it.
#'
#' @importFrom brms posterior_epred
#'
#' @noRd
hurdle_component_preds <- function(object, resolution = 1000, x_range = NA,
                                   x_control = "own", levels = TRUE,
                                   grid_limits = NULL, x_values = NULL,
                                   re_formula = NULL, fitted_grid = FALSE,
                                   ...) {
  if (!is.null(x_values)) x_range <- range(x_values)
  spec <- if (levels && is.null(object$observed_group)) {
    observed_level_spec(object)
  }
  if (!is.null(spec)) {
    if (is.na(x_range[1])) {
      x_range <- c(min(observed_level_controls(object, spec)),
                   max(unlist(spec$x)))
    }
    levels <- lapply(seq_len(nrow(spec$combinations)), function(i) {
      hurdle_component_preds(observed_level_fit(object, spec, i),
                             resolution = resolution, x_range = x_range,
                             x_control = x_control, grid_limits = grid_limits,
                             x_values = x_values,
                             re_formula = re_formula,
                             fitted_grid = fitted_grid, ...)
    })
    n <- min(vapply(levels, function(x) nrow(x$combined), integer(1)))
    owner <- observed_assignment(spec, n)
    # Row d of each combined matrix holds draw d of the level it was given to.
    combine <- function(name) {
      out <- levels[[1]][[name]][seq_len(n), , drop = FALSE]
      for (i in seq_along(levels)) {
        take <- which(owner == i)
        out[take, ] <- levels[[i]][[name]][take, , drop = FALSE]
      }
      out
    }
    controls <- function(name) {
      out <- levels[[1]]$control[[name]][seq_len(n)]
      for (i in seq_along(levels)) {
        take <- which(owner == i)
        out[take] <- levels[[i]]$control[[name]][take]
      }
      out
    }
    return(list(x = levels[[1]]$x, growth = combine("growth"),
                survival = combine("survival"), combined = combine("combined"),
                control = list(growth = controls("growth"),
                               survival = controls("survival"),
                               combined = controls("combined")),
                original = levels[[1]]$original))
  }
  if (!is.null(object$observed_group) && is.na(x_range[1])) {
    x_range <- level_read_span(object)
  }
  if (is.numeric(x_control)) {
    control_reading <- resolve_x_control(object, x_control, x_range)
    x_range <- control_reading$x_range
  }
  # Default every curve to the survival fit's range, the whole concentration
  # series. The growth data stop at the last survivor, and an older fit stores
  # a growth grid that stops there too.
  if (any(is.na(x_range))) {
    nd_s <- newdata_eval(object$survival, resolution = resolution,
                         x_range = NA)
    x_range <- range(nd_s$x_vec)
  } else {
    nd_s <- newdata_eval(object$survival, resolution = resolution,
                         x_range = x_range)
  }
  base_x <- nd_s$x_vec
  if (!is.null(x_values)) {
    nd_s <- newdata_eval(object$survival, length(x_values),
                         range(x_values), x_values = x_values)
    base_x <- x_values
  } else if (fitted_grid && !is.null(inline_x_transform(object))) {
    x_values <- fitted_curve_grid(object$survival, nd_s, grid_limits)
    if (is.null(x_values)) {
      x_values <- extend_grid_values(nd_s$x_vec, grid_limits)
    }
    if (!identical(x_values, nd_s$x_vec)) {
      nd_s <- newdata_eval(object$survival, length(x_values),
                           range(x_values), x_values = x_values)
    }
  } else if (!is.null(grid_limits)) {
    x_values <- extend_grid_values(nd_s$x_vec, grid_limits)
    if (!identical(x_values, nd_s$x_vec)) {
      nd_s <- newdata_eval(object$survival, length(x_values),
                           range(x_values), x_values = x_values)
    }
  }
  # The survival fit carries a different response column (.alive), so each
  # component's newdata must be built from its own model frame.
  nd_g <- newdata_eval(object$growth, resolution = length(nd_s$x_vec),
                       x_range = range(nd_s$x_vec), x_values = nd_s$x_vec)
  if (!is.null(object$observed_group)) {
    for (v in names(object$observed_group)) {
      nd_g$newdata[[v]] <- object$observed_group[[v]]
      nd_s$newdata[[v]] <- object$observed_group[[v]]
    }
  }
  re_formula <- if (is.null(re_formula)) {
    if (is.null(object$re_formula)) NA else object$re_formula
  } else re_formula
  g <- posterior_epred(object$growth, newdata = nd_g$newdata,
                       re_formula = re_formula, ...)
  s <- posterior_epred(object$survival, newdata = nd_s$newdata,
                       re_formula = re_formula, ...)
  x_at <- if (is.numeric(x_control)) control_reading$value else
    control_x(object)
  epred_part <- function(part) {
    function(nd) posterior_epred(part, newdata = nd,
                                re_formula = re_formula, ...)
  }
  c_g <- control_posterior(object$growth, nd_g$newdata, epred_part(object$growth),
                           x_at = x_at)
  c_s <- control_posterior(object$survival, nd_s$newdata,
                           epred_part(object$survival), x_at = x_at)
  n <- min(nrow(g), nrow(s))
  g <- g[seq_len(n), , drop = FALSE]
  s <- s[seq_len(n), , drop = FALSE]
  c_g <- c_g[seq_len(n)]
  c_s <- c_s[seq_len(n)]
  list(x = nd_g$x_vec, growth = g, survival = s, combined = g * s,
       control = list(growth = c_g, survival = c_s, combined = c_g * c_s),
       original = original_columns(nd_g$x_vec, base_x))
}

#' @noRd
hurdle_check_which <- function(which) {
  which <- match.arg(which, c("combined", "growth", "survival"))
  which
}

#' Extracts the predicted NEC value from a \code{\link{bayesnechurdlefit}}
#'
#' @inheritParams nec
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which Which component to return: \code{"combined"} (the default),
#' \code{"growth"} or \code{"survival"}.
#'
#' @details \code{extrapolate} is passed to each component and measured
#' against that component's own prediction range. The growth component stops
#' short of any concentration where nothing survived, so its range can end
#' below the survival component's, and a limit between the two is an extension
#' for one and inside the range for the other. Such a limit is refused, and
#' the refusal names which component raised it.
#'
#' The combined no-effect concentration is
#' \code{pmin(ne_growth, ne_survival)} evaluated per posterior draw, on the
#' scale the model was fitted on. If both components use monotone threshold
#' equations, their product is flat below both thresholds and departs that
#' plateau at the smaller one. With a smooth or hormesis threshold equation,
#' the minimum is a componentwise no-effect estimate; the NSEC of the combined
#' response curve can differ. The minimum, and the rule for censored draws
#' below, apply on the fitted scale, and the result is then returned on the
#' scale \code{xform} names. Under a decreasing transformation in
#' \code{crf()}, such as \code{crf(I(-x))}, the smaller fitted-scale value is
#' the larger of the two recorded values.
#' An \code{xform} changes the scale the value is reported on, not which
#' component estimate determines it.
#'
#' A component draw beyond the top of its prediction range is known only to
#' exceed that limit. Both components are predicted over the whole
#' concentration series, so they share their limits, unless a fit made before
#' that rule stores a growth range ending at the last concentration with
#' survivors. Where the limits differ and one component is known only to
#' exceed its limit while the other is estimated above that limit, the
#' combined draw is not identified. It is reported as beyond the top of the
#' range, at the smaller of the two components' upper limits, which is true
#' of every such draw.
#'
#' \bold{The combined estimate therefore reduces to the growth estimate
#' whenever growth is the more sensitive endpoint} –
#' which it usually is, since a contaminant that kills has generally slowed
#' growth at a lower concentration first. This is not a defect of the
#' combination: the minimum selects the more sensitive component's estimate.
#' Where the two components differ is in the \emph{magnitude} of effect
#' above that point, which is what \code{\link{ecx}} measures. Use
#' \code{ecx(which = "combined")} rather than this function where the question
#' is what the hurdle model adds over a survivors-only analysis.
#'
#' As for \code{\link{nec}} on any fit, what is returned is a sampled NEC only
#' where the underlying equations are monotone threshold models. A component
#' whose model set contains smooth or hormesis threshold equations contributes
#' NSEC draws instead. A combination of NEC and NSEC draws is labelled N(S)EC;
#' a message is emitted and \code{summary} labels each component. A component
#' fitted to a single smooth equation, such as \code{ecx4param}, contributes
#' the NSEC draws stored when it was fitted, although \code{nec()} refuses
#' that equation fitted on its own with \code{\link{bnec}}. Only the component
#' or components that \code{which} names are computed, so
#' \code{which = "growth"} reads nothing from the survival component.
#' \code{\link{nsec}} with \code{which = "combined"} is the alternative that
#' reads a single value off the combined curve itself rather than taking the
#' minimum of two component estimates, and it does not reduce to the growth
#' value.
#'
#' @return A vector containing the estimated no-effect value, including upper
#' and lower credible interval bounds, or one value per draw with
#' \code{posterior = TRUE}. Censored draws are \code{Inf} above the
#' search range and \code{-Inf} below it.
#'
#' @importFrom stats quantile
#' @importFrom chk chk_logical
#'
#' @method nec bayesnechurdlefit
#'
#' @export
nec.bayesnechurdlefit <- function(object, posterior = FALSE, xform = NULL,
                                  x_scale = c("recorded", "fitted"),
                                  prob_vals = c(0.5, 0.025, 0.975),
                                  extrapolate = FALSE,
                                  which = "combined", ..., pool = NULL) {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_no_effect_arg(list(...), object)
  check_unused_dots(list(...), "nec", nec_curve_args)
  chk_flag(posterior)
  which <- hurdle_check_which(which)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 || prob_vals[1] < prob_vals[2] ||
      prob_vals[1] > prob_vals[3] || prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.")
  }
  if (!is.null(pool)) validate_pool(pool, "nec")
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(object)
    if (!is.null(spec)) {
      result <- estimate_observed_levels(
        object, spec, "nec",
        function(level, control_value, range_override) {
          nec(level, posterior = TRUE, xform = xform, x_scale = x_scale,
              prob_vals = prob_vals, extrapolate = extrapolate,
              which = which, pool = "none", ...)
        }, pool, posterior, prob_vals
      )
      attr(result, "component") <- which
      return(result)
    }
  }
  # Check only the component or components that `which` reads.
  warn_stale_ne_type(if (which == "combined") object else object[[which]])
  # Muffle the component censoring and stale-estimate warnings, which are
  # raised once for the whole fit. `extrapolate` goes to each component, which
  # has its own prediction range, and a refusal is re-raised naming that
  # component, since an older fit's growth range can stop short of the
  # survival range.
  component_nec <- function(part, what) {
    call_it <- function() {
      without_stale_ne_warning(without_censored_warning(
        hurdle_component_ne(part, extrapolate = extrapolate, ...)
      ))
    }
    # Relabel an error only where extrapolate was given; otherwise an unrelated
    # error would be blamed on it.
    if (identical(extrapolate, FALSE)) {
      return(call_it())
    }
    tryCatch(call_it(), error = function(e) {
      stop("The ", what, " component refused extrapolate: ",
           conditionMessage(e), call. = FALSE)
    })
  }
  # Compute only what `which` names, so that the other component can neither
  # print a message nor stop the call.
  if (which == "growth") {
    g_post <- component_nec(object$growth, "growth")
    out <- unlist(g_post)
    cens <- attr(g_post, "censored")
  } else if (which == "survival") {
    s_post <- component_nec(object$survival, "survival")
    out <- unlist(s_post)
    cens <- attr(s_post, "censored")
  } else {
    g_post <- component_nec(object$growth, "growth")
    s_post <- component_nec(object$survival, "survival")
    n <- min(length(g_post), length(s_post))
    # Keep the minimum on the fitted scale, where each curve is flat below its
    # threshold. Under a decreasing crf() it is the larger recorded threshold,
    # which is where the product leaves its plateau for monotone thresholds.
    combined <- combine_censored_min(g_post, s_post, n)
    out <- combined$values
    cens <- combined$censored
    # Match the NSEC labels only: a fit that recorded no ne_type has the label
    # "no-effect estimate".
    kinds <- c(ne_label(object$growth), ne_label(object$survival))
    if (any(kinds %in% c("NSEC", "N(S)EC"))) {
      message("At least one component is a curve-read NSEC estimate, so the",
              " combined value is approximate. See ?nec.bayesnechurdlefit.")
    }
  }
  # The components return the fitted scale, and the map is applied once here.
  map <- recorded_xform(object, xform, extrapolate)
  out <- map_draws(out, map, cens, "no-effect estimate")
  cens <- xform_censoring(cens, map)
  attr(out, "censored") <- cens
  # A draw beyond the prediction range keeps its rank in the summary and is
  # given no number, rather than the bound as its value.
  warn_censored_draws(out, "no-effect estimate", cens = cens)
  estimate <- summarise_censored(out, prob_vals, cens)
  names(estimate) <- clean_names(estimate)
  parts <- if (which == "combined") c("growth", "survival") else which
  label <- ne_estimate_label(unlist(lapply(object[parts], fit_ne_types)))
  attr(estimate, "toxicity_estimate") <- label
  attr(out, "toxicity_estimate") <- label
  attr(estimate, "component") <- which
  if (!posterior) estimate else censored_infinite(out)
}

#' The no-effect draws one hurdle component contributes
#'
#' A component fitted to one smooth equation has no \code{nec} parameter, so
#' \code{nec()} refuses it. It contributes its stored NSEC draws instead. A
#' hormesis threshold equation also contributes its stored NSEC draws, rather
#' than its \code{nec} parameter.
#'
#' @param part The \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}
#' of one component.
#' @param extrapolate As for \code{\link{nec}}.
#' @param ... Passed to \code{\link{nec}}.
#'
#' @return The posterior on the fitted scale, as
#' \code{nec(part, posterior = TRUE, x_scale = "fitted")} returns it.
#' @noRd
hurdle_component_ne <- function(part, extrapolate, ...) {
  if (inherits(part, "bayesnecfit") &&
        !sampled_nec_is_no_effect(part$model, part$fit)) {
    if (!is.null(part$observed_group)) {
      sig <- recorded_expand_args(list(part))$sig_val
      return(nsec(part, sig_val = sig, posterior = TRUE,
                  x_scale = "fitted", extrapolate = extrapolate, ...))
    }
    return(necfit_ne(part, posterior = TRUE, xform = identity,
                     extrapolate = extrapolate, ...))
  }
  nec(part, posterior = TRUE, x_scale = "fitted", extrapolate = extrapolate,
      ...)
}

#' Extracts the predicted ECx value from a \code{\link{bayesnechurdlefit}}
#'
#' @inheritParams ecx
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which Which component to return: \code{"combined"} (the default),
#' \code{"growth"} or \code{"survival"}.
#'
#' @details The combined curve is the product of the growth curve and the
#' survival curve. Because both decline, the combined ECx is always reached at
#' or below either component's own ECx.
#' For a group term spanning concentrations, each observed level pairs its
#' growth and survival predictions before the endpoint is read. A level
#' observed at one concentration is excluded. \code{pool} and
#' \code{x_control} use the same rules as for a single fit.
#'
#' Without \code{x_range}, every ECx is read over the whole concentration
#' series, the range the survival component is fitted over. The growth
#' component is fitted to survivors only, so it has no observations above the
#' highest concentration at which anything survived. Those concentrations were
#' tested, so a growth ECx that falls there is reported as a value, read off
#' the growth curve, and its credible interval reflects that the curve there is
#' constrained by the data at lower concentrations. A supplied \code{x_range}
#' applies to all three curves alike. \code{\link{summary.bayesnechurdlefit}},
#' \code{\link{nsec.bayesnechurdlefit}},
#' \code{\link{ecnsec.bayesnechurdlefit}}, the plots and
#' \code{\link{posterior_epred.bayesnechurdlefit}} use the same range.
#'
#' @return A vector containing the estimated ECx value, including upper and
#' lower credible interval bounds, or one value per draw with
#' \code{posterior = TRUE}. Censored draws are \code{Inf} above the
#' search range and \code{-Inf} below it.
#'
#' @importFrom stats quantile
#' @importFrom chk chk_logical chk_numeric
#'
#' @method ecx bayesnechurdlefit
#'
#' @export
ecx.bayesnechurdlefit <- function(object, ecx_val = 10, resolution = 500,
                                  posterior = FALSE, type = "absolute",
                                  x_range = NA, xform = NULL,
                                  x_scale = c("recorded", "fitted"),
                                  prob_vals = c(0.5, 0.025, 0.975),
                                  which = "combined", ..., pool = NULL,
                                  x_control = "own", extrapolate = FALSE) {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_unused_dots(list(...), "ecx")
  chk_number(ecx_val)
  check_resolution(resolution)
  chk_flag(posterior)
  if (!is.null(pool)) validate_pool(pool, "ecx")
  which <- hurdle_check_which(which)
  # "relative" is refused below, so it is not warned about.
  type <- validate_ecx_type(type, match.call(), warn = FALSE)
  if (identical(type, "relative")) {
    # The combined endpoint, mu * (1 - hu), has no single bot parameter for
    # "relative" to measure towards.
    stop("type = \"relative\" is not defined for a hurdle fit, whose ",
         "asymptote is not a single fitted parameter. Use ",
         "type = \"absolute\" or type = \"range\".", call. = FALSE)
  }
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(object)
    if (!is.null(spec)) {
      result <- estimate_observed_levels(
        object, spec, "ecx",
        function(level, control_value, range_override) {
          ecx(level, ecx_val = ecx_val, resolution = resolution,
              posterior = TRUE, type = type, x_range = range_override,
              extrapolate = extrapolate, xform = xform, x_scale = x_scale,
              prob_vals = prob_vals, which = which,
              pool = "none", x_control = control_value)
        }, pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(ecx_val = ecx_val, resolution = resolution,
                          type = type, extrapolate = extrapolate,
                          xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                          which = which)
      )
      attr(result, "component") <- which
      return(result)
    }
  }
  # Every curve, growth included, over the whole concentration series.
  lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                   "ECx")
  preds <- if (is.null(lims)) {
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control,
                           fitted_grid = TRUE)
  } else {
    start <- curve_search_start(object, x_control)
    report_curve_read_lower_limit(extrapolate, lims, start,
                                  curve_start_label(object, x_control))
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control,
                           grid_limits = ecx_grid_limits(lims, start),
                           fitted_grid = TRUE)
  }
  p_samples <- preds[[which]]
  axis <- if (!is.null(inline_x_transform(object))) {
    inline_curve_axis(object, preds$x, xform)
  }
  x_vec <- if (is.null(axis)) preds$x else axis$x
  # Take the control from hurdle_component_preds(), at the control
  # concentration. p_samples[, 1] would make every estimate depend on x_range.
  control <- preds$control[[which]]
  out <- ecx_from_posterior(p_samples, x_vec, ecx_val, type, control,
                            NA_real_, preds$original)
  below <- attr(out, "below_range")
  above <- is.na(out) & !below
  attr(out, "below_range") <- NULL
  # As in ecx.bayesnecfit(). Build the record on the recorded grid, then remap
  # it: a decreasing crf() swaps its two ends.
  x_kept <- x_vec[is.finite(x_vec)]
  cens <- censoring_record(max(x_kept), min(x_kept), above, below)
  if (!is.null(axis)) {
    out <- map_draws(out, axis$map, cens, "ECx")
    cens <- xform_censoring(cens, axis$map)
  } else if (!returns_recorded(object, xform)) {
    to_fitted <- function(value) sub_x_transformation(value, object$formula)
    out <- to_fitted(out)
    cens <- xform_censoring(cens, to_fitted)
    if (!is.null(xform)) {
      out <- xform(out)
      cens <- xform_censoring(cens, xform)
    }
  }
  attr(out, "censored") <- cens
  # After xform, as in ecx.bayesnecfit: the bound the report names and the
  # numbers the caller is about to read are then on one scale.
  warn_censored_draws(out, paste0("ECx", ecx_val), cens = cens)
  estimate <- summarise_censored(out, prob_vals, cens)
  names(estimate) <- clean_names(estimate)
  attr(estimate, "ecx_val") <- ecx_val
  attr(estimate, "resolution") <- resolution
  attr(estimate, "toxicity_estimate") <- "ecx"
  attr(estimate, "component") <- which
  attr(out, "ecx_val") <- ecx_val
  attr(out, "toxicity_estimate") <- "ecx"
  if (!posterior) estimate else censored_infinite(out)
}

#' Crossed model weights for a \code{\link{bayesnechurdlefit}}
#'
#' Returns weights over every combination of the growth and survival model sets.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @details Because the hurdle likelihood factorises, the expected log
#' predictive density of a crossed model is the sum of its components'
#' (\code{elpd(a, b) = elpd_growth(a) + elpd_survival(b)}). Under pseudo-BMA,
#' \code{w_ab} is proportional to \code{exp(elpd_a + elpd_b)}, so the crossed
#' weights are exactly the outer product of the two components' weights. All
#' \code{n_growth * n_survival} combinations are therefore available from the
#' two fits alone.
#'
#' Note this identity is specific to pseudo-BMA. Stacking optimises a different
#' objective whose solution is not generally an outer product; obtaining stacked
#' crossed weights requires building the full pointwise matrix and is not done
#' here. A fit whose two blocks are both model sets weighted by another method
#' is therefore refused. Where one block is a single equation, the table is the
#' other block's own weights, and is returned under any method.
#'
#' @return A \code{\link[base]{matrix}} of weights, growth models in rows and
#' survival models in columns.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' # code a few individuals as having died
#' nec_data$y[nec_data$x > 2.5] <- 0
#' fit <- bnec_hurdle(y ~ crf(x, c("nec3param", "ecx4param")), data = nec_data)
#' crossed_weights(fit)
#' }
#'
#' @export
crossed_weights <- function(object) {
  if (!is_bayesnechurdlefit(object)) {
    stop("crossed_weights requires an object of class bayesnechurdlefit.")
  }
  refusal <- hurdle_crossed_refusal(object)
  if (!is.null(refusal)) {
    stop(refusal, call. = FALSE)
  }
  hurdle_crossed_product(object)
}

#' The product of the growth and survival weights of a hurdle fit
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @return A \code{\link[base]{matrix}}, growth equations in rows and survival
#' equations in columns. It is a table of crossed weights only where
#' \code{hurdle_crossed_refusal()} returns \code{NULL}; otherwise it serves
#' only to find each block's highest-weighted equation.
#'
#' @noRd
hurdle_crossed_product <- function(object) {
  wt <- function(x) {
    if (inherits(x, "bayesmanecfit")) {
      x$mod_stats$wi
    } else {
      stats::setNames(1, x$model)
    }
  }
  nm <- function(x) {
    if (inherits(x, "bayesmanecfit")) rownames(x$mod_stats) else x$model
  }
  w_g <- wt(object$growth)
  w_s <- wt(object$survival)
  out <- outer(as.vector(w_g), as.vector(w_s))
  dimnames(out) <- list(growth = nm(object$growth),
                        survival = nm(object$survival))
  out
}

#' Why a hurdle fit has no crossed table, if it has none
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @return \code{NULL} where the product of the two blocks' weights is a table
#' of crossed weights: under pseudo-BMA, or where either block is a single
#' equation. Otherwise the message that refuses it.
#'
#' @noRd
hurdle_crossed_refusal <- function(object) {
  blocks <- list(object$growth, object$survival)
  if (any(lengths(lapply(blocks, fit_model_weights)) == 1L)) {
    return(NULL)
  }
  observed <- unique(unlist(lapply(blocks, fit_weights_method)))
  if (length(observed) == 0L || identical(observed, "pseudobma")) {
    return(NULL)
  }
  if (length(observed) > 1L) {
    return(paste0(
      "The growth and survival blocks of this fit were weighted by different",
      " methods (", paste0("\"", observed, "\"", collapse = ", "), "). Their",
      " weights are not on a common footing, so there is no crossed table to",
      " return. Refit both blocks the same way."
    ))
  }
  paste0(
    "crossed_weights is defined for pseudo-BMA weights only, and both blocks",
    " of this fit are model sets weighted by \"", observed, "\". The product",
    " of a pair's growth and survival weights is its crossed weight because a",
    " pseudo-BMA weight is a function of that model's own elpd, which is",
    " additive over the two blocks. Stacking optimises a different objective",
    " whose solution is not an outer product, so multiplying stacked weights",
    " gives a table that looks right and is not. Refit with the default",
    " weighting, or read each block's weights off the fits directly."
  )
}

#' @noRd
#' @method print bayesnechurdlefit
#' @export
print.bayesnechurdlefit <- function(x, ...) {
  cat("Object of class bayesnechurdlefit\n\n")
  cat(" ", x$n_exposed, "individuals exposed;", x$n_dead, "recorded dead (",
      sprintf("%.1f%%", 100 * x$n_dead / x$n_exposed), ")\n\n")
  mods <- function(f) {
    if (inherits(f, "bayesmanecfit")) {
      paste0(length(f$mod_fits), " models: ",
             paste0(names(f$mod_fits), collapse = ", "))
    } else {
      f$model
    }
  }
  cat("  growth   (survivors) :", mods(x$growth), "\n")
  cat("  survival (all)       :", mods(x$survival), "\n\n")
  cat("Combined endpoint = growth * survival. Use nec(), ecx() with",
      "which = \"combined\" (default),\n\"growth\" or \"survival\";",
      "crossed_weights() for the full crossed model weights.\n")
  invisible(x)
}

#' Take the smaller of two component no-effect posteriors, keeping censoring
#'
#' Takes the minimum of the component no-effect draws, which must be on the
#' fitted scale, not the recorded one. Censoring flags and
#' upper limits decide whether an outside-range minimum is identified;
#' plain \code{pmin()} would misread a censored component draw, which has no
#' value.
#'
#' @param g,s The two component posteriors, each carrying its \code{"censored"}
#' record where it has one.
#' @param n The number of draws to combine.
#'
#' @return A \code{\link[base]{list}} with elements \code{values} and
#' \code{censored}.
#' @noRd
combine_censored_min <- function(g, s, n) {
  idx <- seq_len(n)
  g_cens <- subset_censoring(attr(g, "censored"), idx)
  s_cens <- subset_censoring(attr(s, "censored"), idx)
  g_v <- as.numeric(g)[idx]
  s_v <- as.numeric(s)[idx]
  if (is.null(g_cens) && is.null(s_cens)) {
    return(list(values = pmin(g_v, s_v), censored = NULL))
  }
  blank <- list(above = logical(n), below = logical(n),
                upper = Inf, lower = -Inf)
  g_cens <- if (is.null(g_cens)) blank else g_cens
  s_cens <- if (is.null(s_cens)) blank else s_cens
  # A draw censored above U against an identified draw above U: the minimum
  # lies between U and that value, so it is not identified. Setting the
  # censored draw to Inf alone would return the identified value. The test is
  # strict, because an identified value at U is the minimum. %in% TRUE leaves
  # an identified NA to pmin() below.
  g_known <- !g_cens$above & !g_cens$below
  s_known <- !s_cens$above & !s_cens$below
  unresolved <- ((g_cens$above & s_known & s_v > g_cens$upper) |
                   (s_cens$above & g_known & g_v > s_cens$upper)) %in% TRUE
  g_v[g_cens$above] <- Inf
  g_v[g_cens$below] <- -Inf
  s_v[s_cens$above] <- Inf
  s_v[s_cens$below] <- -Inf
  out <- pmin(g_v, s_v)
  out[unresolved] <- Inf
  above <- is.infinite(out) & out > 0
  below <- is.infinite(out) & out < 0
  # The record holds one bound per posterior: the smallest upper limit and the
  # largest lower one, as in concat_censoring(). Both are true of every
  # censored draw. The test above keeps every identified value at or below the
  # upper limit, which summarise_censored() assumes. Where the two feet
  # differ, an identified value can lie below the lower limit; correcting that
  # belongs in the summary, not in this record.
  combined <- censoring_record(min(g_cens$upper, s_cens$upper),
                               max(g_cens$lower, s_cens$lower),
                               above, below)
  # As in concat_censoring(): the two blocks of one fit share a formula and so
  # agree on whether the predictor was reversed.
  attr(combined, "swapped") <- isTRUE(attr(attr(g, "censored"), "swapped")) ||
    isTRUE(attr(attr(s, "censored"), "swapped"))
  list(values = out, censored = combined)
}
