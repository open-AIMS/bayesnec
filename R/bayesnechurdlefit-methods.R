# Methods for bayesnechurdlefit, the paired object of a factorised hurdle fit.
#
# Most methods take `which`, defaulting to "combined", to select one of the
# three curves. Methods that describe a curve compute it from both components;
# methods that describe a fit, such as diagnostics and priors, return one
# result per component.

#' @noRd
hurdle_check_which <- function(which) {
  match.arg(which, c("combined", "growth", "survival"))
}

#' Message used when a method has no combined analogue
#'
#' @noRd
hurdle_no_combined <- function(what) {
  paste0(what, " describes a single model fit, and the combined endpoint is",
         " not one -- it is derived from two. Returning one element per",
         " component.")
}

#' Posterior draws of the expected response of a
#' \code{\link{bayesnechurdlefit}}
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which The curve to return: \code{"combined"} (the default),
#' \code{"growth"} or \code{"survival"}.
#' @param resolution The number of unique predictor values to predict over.
#' Defaults to 1000.
#' @param x_range A range of predictor values to predict over. The default,
#' \code{NA}, is the range of the concentrations tested.
#' @param newdata An optional \code{\link[base]{data.frame}} of predictor
#' values. When supplied, \code{resolution} and \code{x_range} are ignored.
#' @param re_formula Passed to \code{posterior_epred()} for both components.
#' The default, \code{NULL}, sets group-level effects to zero, except that
#' without \code{newdata} a group term whose levels span concentrations is
#' predicted as described under Details.
#' @param ... Passed to the \code{posterior_epred()} method of each component,
#' for example \code{ndraws} or \code{draw_ids}.
#'
#' @details The combined curve is the product of the growth curve and the
#' probability of survival, that is, the expected response per individual
#' exposed. Growth and survival draws are multiplied row by row, which is
#' valid because the two components are fitted separately and their
#' posteriors are independent (see \code{\link{factorised_hurdle}}). Where the
#' components have different numbers of draws, both are truncated to the
#' smaller number.
#'
#' Without \code{newdata}, a fitted group term whose levels span
#' concentrations is predicted for each observed level, and the levels are
#' mixed in proportion to their observation counts. A level observed at only
#' one concentration is excluded.
#'
#' @return A \code{\link[base]{matrix}} with draws as rows and predictor
#' values as columns.
#'
#' @importFrom brms posterior_epred
#'
#' @method posterior_epred bayesnechurdlefit
#'
#' @export
posterior_epred.bayesnechurdlefit <- function(object, which = "combined",
                                              resolution = 1000, x_range = NA,
                                              newdata = NULL,
                                              re_formula = NULL, ...) {
  which <- hurdle_check_which(which)
  if (is.null(newdata)) {
    return(hurdle_component_preds(object, resolution = resolution,
                                  x_range = x_range,
                                  re_formula = re_formula, ...)[[which]])
  }
  # Use a supplied grid as given: a caller such as compare_fitted() pairs its
  # columns with its own x vector. Both components share the predictor term.
  re_formula <- if (is.null(re_formula)) NA else re_formula
  g <- posterior_epred(object$growth, newdata = newdata,
                       re_formula = re_formula, ...)
  s <- posterior_epred(object$survival, newdata = newdata,
                       re_formula = re_formula, ...)
  n <- min(nrow(g), nrow(s))
  g <- g[seq_len(n), , drop = FALSE]
  s <- s[seq_len(n), , drop = FALSE]
  switch(which, growth = g, survival = s, combined = g * s)
}

#' Summarised expected response of a \code{\link{bayesnechurdlefit}}
#'
#' Summarises the draws \code{\link{posterior_epred.bayesnechurdlefit}}
#' returns at each predictor value.
#'
#' @inheritParams posterior_epred.bayesnechurdlefit
#'
#' @param summary Should summary statistics be returned instead of the draws?
#' Defaults to \code{TRUE}.
#' @param robust If \code{FALSE} (the default), the mean is used as the
#' measure of central tendency and the standard deviation as the measure of
#' variability. If \code{TRUE}, the median and the median absolute deviation
#' are used instead.
#' @param probs The probabilities of the quantiles to compute. Defaults to
#' \code{c(0.025, 0.975)}.
#' @param ... Passed to \code{\link{posterior_epred.bayesnechurdlefit}}, for
#' example \code{newdata}, \code{re_formula} or \code{ndraws}.
#'
#' @return With \code{summary = TRUE}, a \code{\link[base]{matrix}} with one
#' row per predictor value and columns \code{Estimate}, \code{Est.Error} and
#' one per quantile, such as \code{Q2.5} and \code{Q97.5}. With
#' \code{summary = FALSE}, the matrix of draws
#' \code{\link{posterior_epred.bayesnechurdlefit}} returns.
#'
#' @importFrom brms posterior_summary
#' @importFrom chk chk_lgl chk_numeric
#' @importFrom stats fitted
#'
#' @method fitted bayesnechurdlefit
#'
#' @export
fitted.bayesnechurdlefit <- function(object, which = "combined",
                                     resolution = 1000, x_range = NA,
                                     summary = TRUE, robust = FALSE,
                                     probs = c(0.025, 0.975), ...) {
  chk_lgl(summary)
  chk_lgl(robust)
  chk_numeric(probs)
  preds <- posterior_epred(object, which = which, resolution = resolution,
                           x_range = x_range, ...)
  if (!summary) {
    return(preds)
  }
  out <- t(apply(preds, 2, posterior_summary, robust = robust, probs = probs))
  colnames(out) <- c("Estimate", "Est.Error", paste0("Q", probs * 100))
  out
}

#' Posterior predictive draws of the response of a
#' \code{\link{bayesnechurdlefit}}
#'
#' @inheritParams posterior_epred.bayesnechurdlefit
#'
#' @param newdata An optional \code{\link[base]{data.frame}} of predictor
#' values. When supplied, \code{resolution} and \code{x_range} are ignored.
#' Any other type of object is refused.
#' @param re_formula Passed to \code{posterior_predict()} and
#' \code{posterior_epred()} for both components. Defaults to \code{NA}, which
#' sets group-level effects to zero.
#' @param ... Passed to the \code{posterior_predict()} and
#' \code{posterior_epred()} methods of each component, for example
#' \code{ndraws} or \code{draw_ids}.
#'
#' @details With \code{which = "combined"}, a growth response is drawn from the
#' growth component, and a survival outcome is drawn from the survival
#' probability at the same posterior draw and predictor value. An individual
#' that does not survive contributes an exact zero, so the draws include zeros
#' in the proportion the model predicts, as the observed data do.
#' \code{\link{posterior_epred.bayesnechurdlefit}} returns the mean, which has
#' no such zeros.
#'
#' @return A \code{\link[base]{matrix}} with draws as rows and predictor
#' values as columns.
#'
#' @importFrom brms posterior_predict posterior_epred
#' @importFrom stats rbinom
#'
#' @method posterior_predict bayesnechurdlefit
#'
#' @export
posterior_predict.bayesnechurdlefit <- function(object, which = "combined",
                                                resolution = 1000,
                                                x_range = NA, newdata = NULL,
                                                re_formula = NA, ...) {
  which <- hurdle_check_which(which)
  nd <- if (is.null(newdata)) {
    hurdle_newdata_pair(object, resolution = resolution, x_range = x_range)
  } else {
    if (!is.data.frame(newdata)) {
      stop("newdata for a bayesnechurdlefit must be a data frame.",
           call. = FALSE)
    }
    list(growth = newdata, survival = newdata)
  }
  if (which == "growth") {
    return(posterior_predict(object$growth, newdata = nd$growth,
                             re_formula = re_formula, ...))
  }
  if (which == "survival") {
    return(posterior_predict(object$survival, newdata = nd$survival,
                             re_formula = re_formula, ...))
  }
  g <- posterior_predict(object$growth, newdata = nd$growth,
                         re_formula = re_formula, ...)
  s <- posterior_epred(object$survival, newdata = nd$survival,
                       re_formula = re_formula, ...)
  n <- min(nrow(g), nrow(s))
  g <- g[seq_len(n), , drop = FALSE]
  s <- s[seq_len(n), , drop = FALSE]
  # A non-survivor contributes an exact zero, not a small response.
  g * matrix(rbinom(length(s), 1, s), nrow = nrow(s))
}

#' Summarised posterior predictions of the response of a
#' \code{\link{bayesnechurdlefit}}
#'
#' Summarises the draws \code{\link{posterior_predict.bayesnechurdlefit}}
#' returns at each predictor value.
#'
#' @inheritParams fitted.bayesnechurdlefit
#'
#' @param ... Passed to \code{\link{posterior_predict.bayesnechurdlefit}},
#' for example \code{newdata}, \code{re_formula} or \code{ndraws}.
#'
#' @return With \code{summary = TRUE}, a \code{\link[base]{matrix}} with one
#' row per predictor value and columns \code{Estimate}, \code{Est.Error} and
#' one per quantile. With \code{summary = FALSE}, the matrix of draws
#' \code{\link{posterior_predict.bayesnechurdlefit}} returns.
#'
#' @importFrom brms posterior_summary
#' @importFrom chk chk_lgl chk_numeric
#' @importFrom stats predict
#'
#' @method predict bayesnechurdlefit
#'
#' @export
predict.bayesnechurdlefit <- function(object, which = "combined",
                                      resolution = 1000, x_range = NA,
                                      summary = TRUE, robust = FALSE,
                                      probs = c(0.025, 0.975), ...) {
  chk_lgl(summary)
  preds <- posterior_predict(object, which = which, resolution = resolution,
                             x_range = x_range, ...)
  if (!summary) {
    return(preds)
  }
  out <- t(apply(preds, 2, posterior_summary, robust = robust, probs = probs))
  colnames(out) <- c("Estimate", "Est.Error", paste0("Q", probs * 100))
  out
}

#' Predictor grid for both components of a \code{\link{bayesnechurdlefit}}
#'
#' The two components carry different response columns and, because the growth
#' fit only sees non-zero rows, different observed predictor ranges. Both grids
#' therefore have to be built separately but must span the same range.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param resolution The number of unique predictor values.
#' @param x_range A range of predictor values.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth},
#' \code{survival} and \code{x}.
#'
#' @noRd
hurdle_newdata_pair <- function(object, resolution = 1000, x_range = NA) {
  if (any(is.na(x_range))) {
    nd_s <- newdata_eval(object$survival, resolution = resolution,
                         x_range = NA)
    x_range <- range(nd_s$x_vec)
  } else {
    nd_s <- newdata_eval(object$survival, resolution = resolution,
                         x_range = x_range)
  }
  nd_g <- newdata_eval(object$growth, resolution = resolution,
                       x_range = x_range)
  list(growth = nd_g$newdata, survival = nd_s$newdata, x = nd_g$x_vec)
}

#' Predictor grid for a \code{\link{bayesnechurdlefit}}
#'
#' Builds the grid from the survival component, which is fitted to every
#' individual and so spans the whole concentration series. See
#' \code{\link{bnec_newdata}}.
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param resolution The number of unique predictor values. Defaults to 100.
#' @param x_range A range of predictor values. The default, \code{NA}, is the
#' range of the concentrations tested.
#' @param ... Not used; any argument supplied here is refused.
#'
#' @return A \code{\link[base]{data.frame}} with \code{resolution} rows. Where
#' the formula has a \code{disp(~...)} term naming a column other than the
#' predictor, that column is added as \code{\link{bnec_newdata}} describes,
#' with its value taken from the survivors the growth component is fitted to.
#'
#' @method bnec_newdata bayesnechurdlefit
#'
#' @export
bnec_newdata.bayesnechurdlefit <- function(x, resolution = 100,
                                           x_range = NA, ...) {
  check_unused_dots(list(...), "bnec_newdata")
  object <- x
  # Taken from the survival component, which sees every row and therefore the
  # full exposed predictor range; the growth component stops short of any
  # concentration where nothing survived.
  newdata <- bnec_newdata(object$survival, resolution = resolution,
                          x_range = x_range)
  hurdle_disp_placeholders(newdata, object)
}

#' The growth component's disp(~...) columns on a hurdle fit's grid
#'
#' @param newdata A grid built from the survival component.
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @details A grid built from the survival formula, which has no \code{disp()}
#' term, lacks the columns the growth term names, and \pkg{brms} would stop on
#' it. The columns are added at the growth component's fixed values and marked
#' as placeholders, as \code{prediction_grid()} does for a single fit.
#'
#' @return \code{newdata}, unchanged where the growth component's formula has
#' no such column.
#'
#' @noRd
hurdle_disp_placeholders <- function(newdata, object) {
  if (length(disp_covariates(object$formula)) == 0) {
    return(newdata)
  }
  growth <- object$growth
  if (inherits(growth, "bayesmanecfit")) {
    growth <- growth$mod_fits[[1]]
  }
  add_disp_placeholders(newdata, growth$fit$data, object$formula)
}

#' NSEC of a \code{\link{bayesnechurdlefit}}
#'
#' Estimates the NSEC of the combined, growth or survival curve of a hurdle
#' fit. The arguments and the method are those of \code{\link{nsec}}; this
#' page describes what differs for a hurdle fit.
#'
#' @inheritParams nsec
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which The curve to use: \code{"combined"} (the default),
#' \code{"growth"} or \code{"survival"}.
#' @param posterior Should the full posterior be returned instead of a summary?
#' Defaults to \code{FALSE}.
#'
#' @details Without \code{x_range}, the NSEC of every curve, the growth curve
#' included, is searched for over the whole concentration series, as described
#' in \code{\link{ecx.bayesnechurdlefit}}. Where a curve has not fallen to the
#' reference by the highest concentration tested, the NSEC is censored at that
#' concentration; \code{extrapolate} extends the search range.
#'
#' With a fitted group term whose levels span concentrations, the growth and
#' survival predictions of each observed level are multiplied before the NSEC
#' is calculated. \code{pool} and \code{x_control} follow the rules given in
#' \code{\link{nsec}}.
#'
#' @return The NSEC estimate and its credible limits, or one value per draw
#' with \code{posterior = TRUE}. A censored draw is \code{Inf} above the
#' search range and \code{-Inf} below it.
#'
#' @importFrom stats quantile
#' @importFrom chk chk_logical
#'
#' @method nsec bayesnechurdlefit
#'
#' @export
nsec.bayesnechurdlefit <- function(object, sig_val = NULL, resolution = 500,
                                   x_range = NA,
                                   xform = NULL, x_scale = c("recorded", "fitted"),
                                   prob_vals = c(0.5, 0.025, 0.975),
                                   extrapolate = FALSE, ...,
                                   posterior = FALSE, which = "combined",
                                   pool = NULL, x_control = "own") {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_nsec_no_type(list(...))
  check_unused_dots(list(...), "nsec")
  sig_val <- recorded_expand_args(list(object$growth, object$survival),
                                  sig_val = sig_val)$sig_val
  check_sig_val(sig_val)
  check_resolution(resolution)
  chk_flag(posterior)
  if (!is.null(pool)) validate_pool(pool, "nsec")
  which <- hurdle_check_which(which)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(object)
    if (!is.null(spec)) {
      result <- estimate_observed_levels(
        object, spec, "nsec",
        function(level, control_value, range_override) {
          nsec(level, sig_val = sig_val, resolution = resolution,
               x_range = range_override, xform = xform, x_scale = x_scale,
               prob_vals = prob_vals, extrapolate = extrapolate,
               posterior = TRUE, which = which, pool = "none",
               x_control = control_value)
        }, pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(sig_val = sig_val, resolution = resolution,
                          xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                          extrapolate = extrapolate, which = which)
      )
      attr(result, "component") <- which
      return(result)
    }
  }
  lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                   "NSEC")
  at <- curve_search_start(object, x_control)
  report_curve_read_lower_limit(extrapolate, lims, at,
                                curve_start_label(object, x_control))
  preds <- if (is.null(lims)) {
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control,
                           fitted_grid = TRUE)
  } else {
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control,
                           grid_limits = lims, fitted_grid = TRUE)
  }
  p_samples <- preds[[which]]
  axis <- if (!is.null(inline_x_transform(object))) {
    inline_curve_axis(object, preds$x, xform)
  }
  x_vec <- if (is.null(axis)) preds$x else axis$x
  at_axis <- if (is.null(axis)) at else axis$at(at)
  # The control is read at the control concentration, not the first grid
  # column, so x_range does not change the reference.
  reference <- quantile(preds$control[[which]], sig_val)
  out <- nsec_from_posterior(p_samples, reference, x_vec, at_axis,
                             preds$control[[which]])
  at_control <- attr(out, "at_control")
  below <- attr(out, "below_range")
  above <- is.na(out) & !below
  searched_from <- attr(out, "x_searched_from")
  attr(out, "n_below_range") <- NULL
  attr(out, "below_range") <- NULL
  attr(out, "at_control") <- NULL
  attr(out, "x_searched_from") <- NULL
  # The lower bound is where the search started, not the foot of the grid,
  # which can reach below the control. Build the record on the recorded grid,
  # then remap it: a decreasing crf() swaps its two ends.
  cens <- censoring_record(max(x_vec), searched_from, above, below)
  if (!is.null(axis)) {
    out <- map_draws(out, axis$map, cens, "NSEC")
    if (is.null(xform)) out[at_control] <- at
    cens <- xform_censoring(cens, axis$map)
  } else if (!returns_recorded(object, xform)) {
    out <- hurdle_xform_x(object, out)
    cens <- xform_censoring(cens, function(value) {
      hurdle_xform_x(object, value)
    })
    if (!is.null(xform)) {
      out <- xform(out)
      cens <- xform_censoring(cens, xform)
    }
  }
  attr(out, "censored") <- cens
  # After xform, so that the bound the warning names is on the scale of the
  # numbers returned.
  warn_censored_draws(out, "NSEC", cens = cens)
  estimate <- summarise_censored(out, prob_vals, cens)
  names(estimate) <- clean_names(estimate)
  attr(estimate, "toxicity_estimate") <- "nsec"
  attr(estimate, "component") <- which
  attr(out, "toxicity_estimate") <- "nsec"
  effect <- as.numeric((preds$control[[which]] - reference) /
                         preds$control[[which]] * 100)
  effect[at_control] <- 0
  attr(estimate, "ecnsec_relativeP") <-
    stats::quantile(effect, probs = prob_vals, na.rm = TRUE)
  attr(out, "ecnsec_relativeP") <- effect
  if (!posterior) estimate else censored_infinite(out)
}

#' Back-transform predictor values through any function applied inside crf()
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param out A \code{\link[base]{numeric}} vector of predictor values.
#'
#' @return A \code{\link[base]{numeric}} vector.
#'
#' @importFrom stats terms
#'
#' @noRd
hurdle_xform_x <- function(object, out) {
  sub_x_transformation(out, object$formula)
}

# ---------------------------------------------------------------------------
# Summary
# ---------------------------------------------------------------------------

#' Summary of a \code{\link{bayesnechurdlefit}}
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Passed to \code{\link{nec}} and, with \code{ecx = TRUE}, to
#' \code{\link{ecx}} for each curve, so that an argument such as \code{xform}
#' applies to every estimate in the table. \code{x_range} is passed to
#' \code{\link{ecx}} only, and must be given by its full name; an
#' abbreviation is refused.
#' @param ecx Should ECx estimates be included? Defaults to \code{FALSE}.
#' @param ecx_vals The ECx levels, as percentages. Defaults to 10, 50 and 90.
#'
#' @details The no-effect estimate is given for the combined, growth and
#' survival curves, labelled by type (Fisher et al. 2023). A component is
#' labelled NEC where every equation in its model set is a threshold equation
#' without hormesis, such as \code{nec3param}; NSEC where every equation is a
#' smooth equation, such as \code{ecx4param}, or a hormesis threshold
#' equation, such as \code{nechorme4}; and N(S)EC otherwise. The combined estimate is
#' the smaller of the two component estimates at each posterior draw (see
#' \code{\link{nec.bayesnechurdlefit}}), so it is labelled NEC only where both
#' components are.
#'
#' The no-effect estimates are calculated from the posterior stored when each
#' component was fitted, and are censored at the end of the prediction range
#' stored then; \code{extrapolate}, passed to \code{\link{nec}}, extends that
#' range. With \code{ecx = TRUE}, the ECx rows are calculated over the
#' prediction range stored with the survival component, which is the whole
#' concentration series, so each row equals \code{\link{ecx}} on the same
#' curve with its default range. An \code{x_range} in \code{...} replaces that
#' range for the ECx rows only, and \code{x_range = NULL} uses the range
#' \code{\link{ecx}} builds by default.
#'
#' @return An object of class \code{hurdlesummary}, a
#' \code{\link[base]{list}} that \code{print()} displays. Its elements include
#' the number of individuals exposed (\code{n_exposed}) and recorded as zero
#' (\code{n_dead}), the growth family, the equations of each component, the
#' no-effect estimates (\code{ne}) and their types (\code{ne_types}), the ECx
#' estimates (\code{ecs}) where requested, and any models that failed to fit
#' (\code{failed_models}).
#'
#' @references
#' Fisher R, Fox DR, Negri AP, van Dam J, Flores F, Koppel D (2023). Methods for
#' estimating no-effect toxicity concentrations in ecotoxicology. Integrated
#' Environmental Assessment and Management. doi: 10.1002/ieam.4809.
#'
#' @importFrom chk chk_lgl chk_numeric
#'
#' @method summary bayesnechurdlefit
#'
#' @export
summary.bayesnechurdlefit <- function(object, ..., ecx = FALSE,
                                      ecx_vals = c(10, 50, 90)) {
  chk_lgl(ecx)
  chk_numeric(ecx_vals)
  xform <- summary_ecx_xform(list(...))
  x_scale <- summary_ecx_x_scale(list(...))
  resolved <- resolve_estimator_xform(object, xform, x_scale)
  if (!is.null(attr(resolved, "bayesnec_recorded_xform"))) {
    old <- options(bayesnec.recorded_xform_warned = TRUE)
    on.exit(options(old), add = TRUE)
  }
  warn_stale_ne_type(object)
  # The dots go to nec() and, with ecx = TRUE, to ecx(), so look for
  # posterior = TRUE as each of them will match it.
  check_summary_posterior(nec, c(list(which = "combined"), list(...)))
  ecs <- NULL
  if (ecx) {
    check_summary_ecx_posterior(list(...))
    # Read every ECx row over the survival component's stored grid, the whole
    # concentration series, so that the rows match the no-effect estimates
    # above them. NULL, where there is no stored grid, lets ecx() build one.
    # The x_range formal takes a caller's x_range out of `...`, so ecx() does
    # not receive it twice. It follows `...`, so it matches only the full name.
    ecx_row <- function(w, v, ..., x_range = hurdle_summary_range(object)) {
      if (is.null(x_range)) {
        ecx(object, ecx_val = v, which = w, ...)
      } else {
        ecx(object, ecx_val = v, which = w, x_range = x_range, ...)
      }
    }
    ecs <- lapply(c("combined", "growth", "survival"), function(w) {
      out <- lapply(ecx_vals, function(v) ecx_row(w, v, ...))
      names(out) <- paste0("ec", ecx_vals)
      out
    })
    names(ecs) <- c("combined", "growth", "survival")
  }
  # Suppress nec()'s N(S)EC message: the table labels every estimate by type.
  # nec_row() drops x_range, which cannot change a no-effect estimate read
  # from the stored posterior; it sets the grid of the ECx rows only.
  nec_row <- function(w, ..., x_range) {
    without_stale_ne_warning(suppressMessages(nec(object, which = w, ...)))
  }
  nes <- lapply(c("combined", "growth", "survival"), function(w) {
    nec_row(w, ...)
  })
  names(nes) <- c("combined", "growth", "survival")
  mods <- function(f) {
    if (inherits(f, "bayesmanecfit")) names(f$mod_fits) else f$model
  }
  # The combined estimate is the smaller of the two per draw, so it is a NEC
  # only where both components' ne_type is NEC.
  ne_type_of <- function(f) {
    if (is.null(f$ne_type)) NA_character_ else f$ne_type
  }
  ne_types <- c(growth = ne_type_of(object$growth),
                survival = ne_type_of(object$survival))
  combined_type <- if (anyNA(ne_types)) {
    NA_character_
  } else if (all(ne_types == "NEC")) {
    "NEC"
  } else if (all(ne_types == "NSEC")) {
    "NSEC"
  } else {
    "N(S)EC"
  }
  ne_types <- c(combined = combined_type, ne_types)
  # The growth component may be model-averaged, in which case pull_brmsfit()
  # needs a model to pull; every model in the set shares the family, so the
  # first will do.
  growth_fit <- if (inherits(object$growth, "bayesmanecfit")) {
    object$growth$mod_fits[[1]]$fit
  } else {
    pull_brmsfit(object$growth)
  }
  out <- list(
    n_exposed = object$n_exposed, n_dead = object$n_dead,
    # brms records Gamma() as "gamma". Print the tag the fit reported.
    growth_family = canonical_fam_tag(growth_fit$family$family),
    growth_models = mods(object$growth),
    survival_models = mods(object$survival),
    ne = nes, ne_types = ne_types, ecs = ecs,
    growth_averaged = inherits(object$growth, "bayesmanecfit"),
    survival_averaged = inherits(object$survival, "bayesmanecfit"),
    failed_models = failed_models(object),
    bnec_version = bnec_version(object)
  )
  allot_class(out, "hurdlesummary")
}

#' @noRd
#' @method print hurdlesummary
#' @export
print.hurdlesummary <- function(x, ...) {
  cat("Object of class bayesnechurdlefit\n\n")
  cat("  ", x$n_exposed, "individuals exposed;", x$n_dead, "recorded as zero (",
      sprintf("%.1f%%", 100 * x$n_dead / x$n_exposed), ")\n\n")
  cat("  growth   :", x$growth_family, "--",
      paste0(x$growth_models, collapse = ", "), "\n")
  cat("  survival : bernoulli --",
      paste0(x$survival_models, collapse = ", "), "\n\n")
  # Directly under the model lists, unlike the other print methods, because it
  # explains why either list is shorter than requested.
  print_failed_models(x$failed_models)
  # One matrix rather than one line per component: a per-line cat() prefix puts
  # the label above the column headings rather than beside the values.
  cat("No-effect toxicity estimates\n")
  ne_mat <- do.call(rbind, x$ne)
  tp <- x$ne_types[names(x$ne)]
  rownames(ne_mat) <- ifelse(is.na(tp), names(x$ne),
                             paste0(names(x$ne), " (", tp, ")"))
  # rbind() drops the censoring marks, so collect and attach them again, or a
  # censored estimate would print here as a bare number.
  attr(ne_mat, "censored_summary") <- row_censoring(x$ne)
  print_mat(ne_mat)
  print_row_censoring_notes(attr(ne_mat, "censored_summary"),
                            rownames(ne_mat))
  if (any(x$ne_types != "NEC", na.rm = TRUE)) {
    cat("\nNSEC values come from smooth or hormesis threshold equations;",
        "N(S)EC\ncombines sampled NEC and curve-read NSEC estimates",
        "(Fisher et al. 2023).\n")
  }
  if (!is.null(x$ecs)) {
    cat("\nECx estimates\n")
    ec_flat <- unlist(x$ecs, recursive = FALSE, use.names = FALSE)
    ec_mat <- do.call(rbind, ec_flat)
    rownames(ec_mat) <- unlist(lapply(names(x$ecs), function(w) {
      paste0(w, " ", names(x$ecs[[w]]))
    }))
    attr(ec_mat, "censored_summary") <- row_censoring(ec_flat)
    print_mat(ec_mat)
    print_row_censoring_notes(attr(ec_mat, "censored_summary"),
                              rownames(ec_mat))
  }
  cat("\nThe combined endpoint is the expected response per individual",
      "exposed,\ni.e. growth * survival. Use which = to select a component.\n\n")
  print_version(x$bnec_version)
  invisible(x)
}

# ---------------------------------------------------------------------------
# Delegating methods
#
# These describe a model fit, and the combined endpoint is not one, so each
# returns one element per component.
# ---------------------------------------------------------------------------

#' @noRd
hurdle_delegate <- function(object, fun, ..., .quiet = FALSE) {
  list(growth = fun(object$growth, ...), survival = fun(object$survival, ...))
}

#' The brmsfit objects of both components of a
#' \code{\link{bayesnechurdlefit}}
#'
#' Calls \code{\link{pull_brmsfit}} on the growth and the survival component.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Passed to \code{\link{pull_brmsfit}} for each component. Where
#' a component is a model set, name the equation with \code{model}; it must
#' have been fitted in every component that is a model set.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival}, each a \code{\link[brms]{brmsfit}}.
#'
#' @method pull_brmsfit bayesnechurdlefit
#'
#' @export
pull_brmsfit.bayesnechurdlefit <- function(object, ...) {
  hurdle_delegate(object, pull_brmsfit, ...)
}

#' Rhat values for both components of a \code{\link{bayesnechurdlefit}}
#'
#' Calls \code{\link{rhat}} on the growth and the survival component.
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Passed to \code{\link{rhat}} for each component.
#' @param rhat_cutoff The Rhat value used to test each component for
#' convergence. Defaults to 1.01.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival}, each what \code{\link{rhat}} returns for that component.
#'
#' @method rhat bayesnechurdlefit
#'
#' @export
rhat.bayesnechurdlefit <- function(x, ..., rhat_cutoff = 1.01) {
  hurdle_delegate(x, rhat, rhat_cutoff = rhat_cutoff, ...)
}

#' Chain plots for both components of a \code{\link{bayesnechurdlefit}}
#'
#' Calls \code{\link{check_chains}} on the growth and the survival component,
#' with a message that the combined curve has no chains of its own.
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param filename An optional file name for the chain plots. A component
#' fitted with a model set writes \code{<filename>-growth.pdf} or
#' \code{<filename>-survival.pdf}. A component fitted with one equation
#' uses the current graphics device, as do both components when
#' \code{filename = NA} (the default).
#' @param ... Passed to \code{\link{check_chains}} for each component.
#'
#' @return Invisibly, a \code{\link[base]{list}} with elements \code{growth}
#' and \code{survival}, each what \code{\link{check_chains}} returns. Called
#' for the plots.
#'
#' @method check_chains bayesnechurdlefit
#'
#' @export
check_chains.bayesnechurdlefit <- function(x, filename = NA, ...) {
  message(hurdle_no_combined("check_chains"))
  invisible(list(
    growth = check_chains(x$growth, plot_filename(filename, "growth"), ...),
    survival = check_chains(x$survival, plot_filename(filename, "survival"), ...)
  ))
}

#' Prior checks for both components of a \code{\link{bayesnechurdlefit}}
#'
#' Calls \code{\link{check_priors}} on the growth and the survival component,
#' with a message that the combined curve has no priors of its own.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param filename An optional file name for a pdf of the plots. A component
#' that is a model set writes \code{<filename>-growth.pdf} or
#' \code{<filename>-survival.pdf}; a component with one equation writes no file,
#' as \code{\link{check_priors}} describes. Defaults to \code{NA}, which
#' writes no file.
#' @param ask Should the user be asked to press enter before each new page?
#' Defaults to \code{TRUE}.
#' @param ... Not used; any argument supplied here is refused.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival}, each what \code{\link{check_priors}} returns.
#'
#' @method check_priors bayesnechurdlefit
#'
#' @export
check_priors.bayesnechurdlefit <- function(object, filename = NA,
                                           ask = TRUE, ...) {
  check_unused_dots(list(...), "check_priors")
  message(hurdle_no_combined("check_priors"))
  list(
    growth = check_priors(object$growth, plot_filename(filename, "growth"),
                          ask = ask),
    survival = check_priors(object$survival, plot_filename(filename, "survival"),
                            ask = ask)
  )
}


#' Model frames of both components of a \code{\link{bayesnechurdlefit}}
#'
#' @param formula An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Passed to the \code{model.frame()} method of each component.
#'
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival}, each the model frame of that component. The growth frame
#' contains the survivors only.
#'
#' @importFrom stats model.frame
#'
#' @method model.frame bayesnechurdlefit
#'
#' @export
model.frame.bayesnechurdlefit <- function(formula, ...) {
  list(growth = model.frame(formula$growth, ...),
       survival = model.frame(formula$survival, ...))
}

#' Formulas of both components of a \code{\link{bayesnechurdlefit}}
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Passed to the \code{formula()} method of each component.
#' @param model The name of one equation, to return its formula from each
#' component, or \code{NULL} (the default) for every equation.
#' @return A \code{\link[base]{list}} with elements \code{growth} and
#' \code{survival}. Each is a \code{\link{bayesnecformula}} for a single
#' fit, or a list of those formulas named by equation for a model set.
#' @method formula bayesnechurdlefit
#' @export
formula.bayesnechurdlefit <- function(x, ..., model = NULL) {
  list(growth = group_model_method(x$growth, model, stats::formula, ...),
       survival = group_model_method(x$survival, model, stats::formula, ...))
}


# ---------------------------------------------------------------------------
# Model-set operations
#
# Each applies to both components, which must stay in step: their fits must
# describe the same data.
# ---------------------------------------------------------------------------

#' @noRd
hurdle_rewrap <- function(object, growth, survival) {
  object$growth <- growth
  object$survival <- survival
  object
}

#' Adds or drops models from both components of a
#' \code{\link{bayesnechurdlefit}}
#'
#' @inheritParams amend
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @details The same change is applied to the growth and the survival
#' component. An equation that is not valid for the family of one component
#' is dropped from that component only, so the two model sets can differ; for
#' example, the survival component is bounded between 0 and 1 and the growth
#' component may not be. If either component cannot be amended, the call
#' stops with an error naming that component.
#'
#' An argument that is not supplied is taken by each component from its own
#' fit, as \code{\link{amend}} describes, so the growth component keeps the
#' whole concentration series as its \code{x_range}.
#'
#' @return An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @method amend bayesnechurdlefit
#'
#' @export
amend.bayesnechurdlefit <- function(object, drop, add, loo_controls,
                                    x_range = NULL, resolution = NULL,
                                    sig_val = NULL, priors, prior_type = NULL,
                                    asymptote_observed = NULL, timeout = Inf,
                                    predictor_scale = NULL) {
  if (!is.null(predictor_scale)) {
    predictor_scale <- validate_predictor_scale(predictor_scale)
    # Validate against the whole stored predictor before either component is
    # refitted: the growth data omit deaths, and growth is amended first.
    validate_predictor_scale(predictor_scale, hurdle_raw_data(object)$x)
  }
  args <- list(x_range = x_range, resolution = resolution, sig_val = sig_val,
               prior_type = prior_type,
               asymptote_observed = asymptote_observed,
               predictor_scale = predictor_scale,
               timeout = timeout)
  if (!missing(priors)) args$priors <- priors
  if (!missing(drop)) args$drop <- drop
  if (!missing(add)) args$add <- add
  if (!missing(loo_controls)) args$loo_controls <- loo_controls
  amend_part <- function(part, label) {
    tryCatch(do.call(amend, c(list(part), args)), error = function(e) {
      stop("Could not amend the ", label, " component: ",
           conditionMessage(e), call. = FALSE)
    })
  }
  hurdle_rewrap(object, amend_part(object$growth, "growth"),
                amend_part(object$survival, "survival"))
}

#' Refuse a component's new response where it is at a bound of its refit
#' family in every observation
#'
#' @param part One component of a \code{\link{bayesnechurdlefit}}: a
#' \code{\link{bayesnecfit}} or a \code{\link{bayesmanecfit}}.
#' @param data The data that component's refit is given.
#' @param family The validated family passed to \code{update()}, or
#' \code{NULL}.
#' @param subject The subject of the message, naming the component.
#' @param flat_remedy How to fit \code{ecxflat} to the component; see
#' \code{check_response_at_bound()}.
#'
#' @details Makes the check \code{check_update_data()} makes per model, once
#' for a whole component, so that both components are checked before either
#' is refitted. A component fitted with \code{ecxflat} alone passes, as there.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @noRd
check_refit_bound <- function(part, data, family = NULL, subject = NULL,
                              flat_remedy = NULL) {
  fits <- recover_prebayesnecfit(part)
  bdat <- model.frame(extract_formula(fits[[1]]), data = data,
                      run_par_checks = TRUE)
  # First, as in check_update_data(): model.frame() drops a row with a missing
  # value, and the bound would otherwise be read without it.
  check_complete_cases(bdat)
  check_response_at_bound(bdat, refit_family(fits[[1]]$fit$family, family),
                          subject = subject, model = names(fits),
                          flat_remedy = flat_remedy)
}

#' The growth component a hurdle \code{update()} refits
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param family The validated family passed to \code{update()}, or
#' \code{NULL}.
#'
#' @details Checks a supplied growth family against the stored growth formula
#' as \code{\link{update.bnecfit}} checks it. Gives the growth formulas
#' \code{trunc(lb = 1)} where it is a count family and removes it where it is
#' not. Without a family the stored formulas are kept, and a growth component
#' that holds the truncation still needs the \pkg{brms} version the
#' factorised fit needs.
#'
#' @return The growth component, a \code{\link{bayesnecfit}} or a
#' \code{\link{bayesmanecfit}}, for \code{update()} to refit.
#'
#' @noRd
hurdle_refit_growth <- function(object, family = NULL) {
  growth <- object$growth
  fits <- recover_prebayesnecfit(growth)
  if (is.null(family)) {
    truncated <- vapply(fits, function(m) {
      is_factorised_count_formula(m$bayesnecformula, m$fit$family)
    }, logical(1))
    if (any(truncated)) {
      check_count_truncation_support()
    }
    return(growth)
  }
  # Before check_hurdle_count_growth(), the order bnec() checks in, so that
  # both routes refuse a disp() term on poisson with the same message.
  for (m in fits) {
    check_refit_family(m$bayesnecformula, m$fit$family, family)
  }
  check_hurdle_count_growth(object$formula, family)
  set_hurdle_growth_truncation(growth, is_hurdle_count_growth(family))
}

#' Set the count-hurdle truncation on every equation of a growth component
#'
#' @param part The growth component of a \code{\link{bayesnechurdlefit}}: a
#' \code{\link{bayesnecfit}} or a \code{\link{bayesmanecfit}}.
#' @param truncate Whether each response should hold \code{trunc(lb = 1)}.
#'
#' @details Rewrites both formulas of each equation. \pkg{brms} refits from the
#' one stored in the \code{brmsfit}, and the \pkg{bayesnec} methods read the
#' truncation off the other.
#'
#' @return \code{part}, rewritten.
#'
#' @noRd
set_hurdle_growth_truncation <- function(part, truncate) {
  set_one <- function(m) {
    m$bayesnecformula[[2]] <- hurdle_truncation_lhs(lhs(m$bayesnecformula),
                                                    truncate)
    attr(m$bayesnecformula, "bayesnec_internal_truncation") <-
      if (truncate) TRUE
    m$fit$formula$formula[[2]] <- hurdle_truncation_lhs(
      m$fit$formula$formula[[2]], truncate
    )
    m
  }
  if (is_bayesmanecfit(part)) {
    part$mod_fits <- lapply(part$mod_fits, set_one)
  } else {
    part <- set_one(part)
  }
  part
}

#' Updates both components of a \code{\link{bayesnechurdlefit}}
#'
#' Refits the growth and the survival component with
#' \code{\link{update.bnecfit}}, growth first. This page describes what
#' differs for a hurdle fit.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param newdata Optional new data, containing every individual exposed, as
#' for \code{\link{bnec}}. See Details.
#' @param recompile As for \code{\link{update.bnecfit}}.
#' @param x_range As for \code{\link{update.bnecfit}}. The default,
#' \code{NULL}, keeps the range recorded by each component. Where
#' \code{newdata} is supplied and \code{bnec()} was given no
#' \code{x_range}, the growth component is predicted over the whole
#' concentration series of \code{newdata}.
#' @param ... Further arguments passed to \code{\link{update.bnecfit}} for
#' each component. A \code{family} is the two-block family of the whole
#' response, and only its growth family is passed on; the survival component
#' is always refitted as \code{bernoulli}. See Details.
#'
#' @details \code{newdata} is split into the growth and survival data as
#' \code{\link{bnec}} splits its data, so that a zero is again a death and
#' not a small response. It is checked as \code{bnec()} checks its data, with
#' the same messages: \code{newdata} without the response column
#' is refused, as is a response that is not numeric, contains a missing or
#' negative value, or has no zero or no value above zero, and a row that is
#' both zero and censored. Both components are
#' then checked against their families before either is refitted, so new data
#' that put the growth component at a bound of its family in every
#' observation, such as a \code{Beta} growth component equal to 1 throughout,
#' are refused with a message naming that component.
#'
#' Each component is refitted with the family it was fitted with unless a
#' \code{family} is supplied. A supplied \code{family} is the two-block family
#' of the whole response, as for \code{\link{bnec}}, and the growth component
#' is refitted with its growth family: \code{family = hurdle_gamma(link =
#' "log")} refits it as \code{Gamma(link = "log")}. It is checked before
#' either component is refitted. A family with one block, such as
#' \code{Gamma}, is refused, with a message naming the two-block family to
#' pass, as are \code{zero_inflated_poisson}, \code{zero_inflated_negbinomial}
#' and a family that the growth component's \code{disp()} term cannot be
#' fitted with, such as \code{hurdle_poisson} (see
#' \code{\link{update.bnecfit}}). With \code{hurdle_poisson} or
#' \code{hurdle_negbinomial}, the growth component is refitted with the
#' zero-truncated likelihood of \code{\link{factorised_hurdle}} fits, which
#' requires \pkg{brms} 2.23.2 or later.
#'
#' @return An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @importFrom stats update
#'
#' @method update bayesnechurdlefit
#'
#' @export
update.bayesnechurdlefit <- function(object, newdata = NULL, recompile = NULL,
                                     x_range = NULL, ...) {
  # Read the family argument unevaluated, so that the caller's link policy
  # applies to the growth family built from it.
  link_source <- family_link_source(substitute(list(...))[-1]$family,
                                    env = parent.frame())
  # A supplied family is the two-block family of the whole response. The
  # growth component is refitted with its base family, validated here so that
  # update.bnecfit() keeps it as it is.
  supplied <- if ("family" %in% ...names()) {
    validate_family(
      factorised_growth_family(list(...)[["family"]],
                               link_source = link_source, route = "update"),
      link_source = "chosen"
    )
  }
  # Take `family` out of `...`: the survival component is always refitted as
  # bernoulli, and the growth component receives the family built above.
  update_survival <- function(..., family) {
    update(object$survival, recompile = recompile, x_range = x_range, ...)
  }
  update_growth <- function(part, newdata, x_range, ..., family) {
    if (is.null(supplied)) {
      update(part, newdata = newdata, recompile = recompile,
             x_range = x_range, ...)
    } else {
      update(part, newdata = newdata, recompile = recompile,
             x_range = x_range, family = supplied, ...)
    }
  }
  if (!is.null(newdata)) {
    y <- newdata[[object$y_var]]
    if (is.null(y)) {
      stop("\"newdata\" must contain the response column \"", object$y_var,
           "\".", call. = FALSE)
    }
    check_hurdle_response(y, object$y_var)
    # Check newdata for rows that are both zero and censored, as bnec()
    # checks its data.
    check_hurdle_cens(check_hurdle_aterms(object$formula), newdata, y,
                      object$y_var)
  }
  growth <- hurdle_refit_growth(object, supplied)
  if (is.null(newdata)) {
    return(hurdle_rewrap(
      object, update_growth(growth, newdata = NULL, x_range = x_range, ...),
      update_survival(newdata = NULL, ...)
    ))
  }
  growth_data <- newdata[y > 0, , drop = FALSE]
  surv_data <- newdata
  surv_data[[".alive"]] <- as.integer(y > 0)
  # Check both components before either is refitted, naming the component
  # rather than the generated .alive column.
  check_refit_bound(
    growth, growth_data, supplied,
    subject = paste0("The growth component of the response \"", object$y_var,
                     "\" (its ", sum(y > 0), " non-zero values)"),
    flat_remedy = hurdle_growth_flat_remedy()
  )
  check_refit_bound(
    object$survival, surv_data,
    subject = paste0("The survival component of the response \"",
                     object$y_var, "\" (", sum(y == 0), " deaths of ",
                     length(y), ")")
  )
  # Refit in turn, growth first, rather than inside hurdle_rewrap(), whose
  # argument evaluation would set the order.
  series <- hurdle_growth_series(object, newdata, x_range)
  growth <- update_growth(growth, newdata = growth_data,
                          x_range = inherit_arg(series, x_range, NULL), ...)
  survival <- update_survival(newdata = surv_data, ...)
  out <- hurdle_rewrap(object, growth, survival)
  out$data <- newdata
  out$n_exposed <- length(y)
  out$n_dead <- sum(y == 0)
  out
}

#' The x_range a hurdle update() predicts the growth component over
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param newdata The new data, whole.
#' @param x_range The range the caller supplied, or \code{NULL}.
#'
#' @details A factorised hurdle fit predicts the growth component over the
#' concentration series unless the caller supplied an \code{x_range}, which it
#' passes to both components. The survival component's record therefore holds
#' \code{NA} where the growth component's holds the series.
#'
#' @return The range of the series in \code{newdata}, on the recorded scale,
#' or \code{NULL} where the caller passes an \code{x_range} or
#' \code{bnec()} was given one.
#'
#' @importFrom stats model.frame
#'
#' @noRd
hurdle_growth_series <- function(object, newdata, x_range = NULL) {
  if (!is.null(x_range)) {
    return(NULL)
  }
  supplied <- attr(object$survival, "bnec_expand_args")$x_range
  if (!is.null(supplied) && !all(is.na(supplied))) {
    return(NULL)
  }
  frame <- model.frame(object$formula, data = newdata)
  range(newdata[[attr(frame, "bnec_pop")[["x_var"]]]])
}

#' @noRd
hurdle_check_pair <- function(objects) {
  if (!all(vapply(objects, is_bayesnechurdlefit, logical(1)))) {
    stop("All objects must be of class bayesnechurdlefit. Hurdle fits cannot",
         " be combined with ordinary bnec fits, because each carries two",
         " component model sets rather than one.", call. = FALSE)
  }
  y_vars <- vapply(objects, function(z) z$y_var, character(1))
  if (length(unique(y_vars)) > 1) {
    stop("All objects must share the same response variable.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Combines the model sets of several \code{\link{bayesnechurdlefit}} objects
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Further objects of class \code{\link{bayesnechurdlefit}}, with
#' the same response variable.
#'
#' @details The growth components are combined with each other, and the
#' survival components with each other, as \code{\link{c.bayesnecfit}} combines
#' single fits and model sets. An object of any other class is refused.
#'
#' @return An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @method c bayesnechurdlefit
#'
#' @export
c.bayesnechurdlefit <- function(x, ...) {
  objects <- c(list(x), list(...))
  hurdle_check_pair(objects)
  hurdle_rewrap(x,
                do.call(c, lapply(objects, `[[`, "growth")),
                do.call(c, lapply(objects, `[[`, "survival")))
}

# ---------------------------------------------------------------------------
# Plotting
#
# which = "all" draws the components as separate panels: growth is in
# response units and survival is a probability, so they share no y-axis.
# ---------------------------------------------------------------------------

#' @noRd
hurdle_check_plot_which <- function(which) {
  match.arg(which, c("combined", "growth", "survival", "all"))
}

# The title of each curve, named by the `which` value that selects it. The
# panels of a joint two-block fit use the same titles.
hurdle_panel_names <- c(combined = "Response per individual exposed",
                        growth = "Response of survivors",
                        survival = "Probability of survival")

#' Raw observed data underlying a \code{\link{bayesnechurdlefit}}
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param recorded \code{FALSE}, the default, returns the predictor as
#' \code{crf()} transforms it, the scale the model is fitted on. \code{TRUE}
#' returns the column \code{crf()} names, the scale the plots and the
#' prediction grid are on.
#'
#' @return A \code{\link[base]{data.frame}} with columns \code{x} and \code{y}.
#'
#' @importFrom stats terms
#'
#' @noRd
hurdle_raw_data <- function(object, recorded = FALSE) {
  x_expr <- crf_x_call(object$formula)
  if (recorded) {
    x_expr <- as.name(all.vars(x_expr)[1])
  }
  # Evaluate in the formula's environment, not eval()'s default, so that a
  # user's function in crf(sq(x), ...) resolves.
  data.frame(x = eval(x_expr, object$data,
                      enclos = formula_env(object$formula)),
             y = object$data[[object$y_var]])
}

#' Plot data for one panel of a \code{\link{bayesnechurdlefit}}
#'
#' @noRd
hurdle_panel <- function(object, which, resolution, x_range) {
  preds <- hurdle_component_preds(object, resolution = resolution,
                                  x_range = x_range, levels = FALSE)
  p <- preds[[which]]
  # On the recorded scale, as preds$x is.
  raw <- hurdle_raw_data(object, recorded = TRUE)
  if (which == "survival") {
    # The observed analogue of a survival curve is the proportion non-zero at
    # each predictor value, not the individual responses.
    obs <- survival_by_x(raw$x, raw$y)
    raw <- data.frame(x = obs$x, y = obs$y)
  } else if (which == "growth") {
    raw <- raw[raw$y > 0, , drop = FALSE]
  }
  list(x = preds$x,
       est = apply(p, 2, median),
       lo = apply(p, 2, quantile, 0.025),
       up = apply(p, 2, quantile, 0.975),
       raw = raw,
       ylab = hurdle_panel_names[[which]])
}

#' The map the hurdle plots apply to the points and the curve
#'
#' \code{xform}, except where \code{crf()} transforms the predictor inline. The
#' points and the grid are then left on the recorded scale, as the
#' \code{\link{bayesnecfit}} plots leave them.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param xform The function the caller supplied, or \code{NULL}.
#'
#' @return A \code{\link[base]{function}}.
#' @noRd
hurdle_axis_xform <- function(object, xform) {
  if (is.null(xform) ||
      (!is.null(inline_x_transform(object)) &&
       is.null(attr(xform, "bayesnec_recorded_xform")))) {
    return(identity)
  }
  xform
}

#' The xform a hurdle plot gives nec() for its no-effect line
#'
#' The plot and \code{nec()} use the same resolved \code{xform}, including
#' a function marked for the recorded scale.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param xform The function the caller supplied, or \code{NULL}.
#'
#' @return A \code{\link[base]{function}}, or \code{NULL}.
#' @noRd
hurdle_ne_axis_map <- function(object, xform) {
  xform
}

#' Plots a \code{\link{bayesnechurdlefit}}
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param ... Further arguments to \code{\link[graphics]{plot}}.
#' @param which The curve to plot: \code{"combined"} (the default),
#' \code{"growth"}, \code{"survival"}, or \code{"all"} for all three in
#' separate panels.
#' @param CI Should the 95% credible band be drawn? Defaults to \code{TRUE}.
#' @param add_nec Should the no-effect estimate from \code{\link{nec}} be
#' drawn? Defaults to \code{TRUE}.
#' @param resolution The number of unique predictor values to predict over.
#' Defaults to 1000.
#' @param x_range A range of predictor values to plot over. The default,
#' \code{NA}, is the range of the concentrations tested.
#' @param xform \code{NULL}, the default, or a function applied to the
#' predictor axis and to the no-effect estimate. Where \code{crf()} transforms
#' the predictor, a function other than \code{identity} gives a warning that
#' it is applied to the recorded concentration.
#' @param ylab Y axis label. Defaults to a label naming the curve.
#' @param xlab X axis label. Defaults to \code{"Predictor"}.
#'
#' @details The default draws the combined curve, the expected response per
#' individual exposed, with every observation. The growth panel shows the
#' non-zero observations, and the survival panel the proportion of
#' individuals surviving at each concentration. With \code{which = "all"} the
#' three curves are drawn in separate panels, each with its own y axis,
#' because the growth curve is in response units and the survival curve is a
#' probability. Each curve is the posterior median with group-level effects
#' set to zero.
#'
#' The predictor is drawn on its recorded scale, as \code{\link{plot}} draws
#' a \code{\link{bayesnecfit}}; the scales differ where \code{crf()}
#' transforms the predictor, as in \code{crf(log(concentration))}. The
#' no-effect line is the estimate \code{\link{nec}} returns by default, with
#' its credible limits.
#'
#' @return \code{x}, invisibly. Called for the plot.
#'
#' @importFrom graphics abline legend lines par polygon
#' @importFrom grDevices adjustcolor
#' @importFrom stats median quantile
#' @importFrom chk chk_lgl
#'
#' @method plot bayesnechurdlefit
#'
#' @export
plot.bayesnechurdlefit <- function(x, ..., which = "combined", CI = TRUE,
                                   add_nec = TRUE, resolution = 1000,
                                   x_range = NA, xform = NULL,
                                   ylab = NULL, xlab = "Predictor") {
  which <- hurdle_check_plot_which(which)
  chk_lgl(CI)
  chk_lgl(add_nec)
  check_xform(xform)
  xform <- resolve_estimator_xform(x, xform, "recorded")
  panels <- if (which == "all") {
    c("combined", "growth", "survival")
  } else {
    which
  }
  if (length(panels) > 1) {
    old_par <- par(mfrow = c(1, length(panels)))
    on.exit(par(old_par), add = TRUE)
  }
  axis_x <- hurdle_axis_xform(x, xform)
  if (add_nec) {
    # Check only the components the panels read.
    warn_stale_ne_type(if (identical(panels, "growth") ||
                             identical(panels, "survival")) x[[panels]] else x)
    ne_map <- hurdle_ne_axis_map(x, xform)
  }
  for (w in panels) {
    p <- hurdle_panel(x, w, resolution, x_range)
    xv <- axis_x(p$x)
    plot(axis_x(p$raw$x), p$raw$y, pch = 16, cex = 1.5,
         col = adjustcolor(1, alpha.f = 0.25),
         ylab = if (is.null(ylab)) p$ylab else ylab, xlab = xlab,
         ylim = range(c(p$raw$y, p$lo, p$up), na.rm = TRUE), ...)
    if (CI) {
      lines(xv, p$up, lty = 2)
      lines(xv, p$lo, lty = 2)
    }
    lines(xv, p$est)
    if (add_nec) {
      # Give nec() the map rather than apply it to the summary, so that a
      # decreasing map keeps the interval and its censoring marks in order.
      # Suppress its messages, which describe the estimate, not the figure.
      ne <- without_stale_ne_warning(
        suppressMessages(nec(x, which = w, xform = ne_map))
      )
      abline(v = ne, col = "red", lty = c(1, 3, 3))
      ne_tag <- attr(ne, "toxicity_estimate")
      ne_tag <- if (is.null(ne_tag)) "N(S)EC" else toupper(ne_tag)
      legend("topright", bty = "n", lty = 1, col = "red",
             legend = paste0(ne_tag, ": ", bound_prefix(ne, 1),
                             signif(ne[[1]], 2), " (", bound_prefix(ne, 2),
                             signif(ne[[2]], 2), "-", bound_prefix(ne, 3),
                             signif(ne[[3]], 2), ")"))
    }
  }
  invisible(x)
}

#' Refuse an argument a hurdle plot would ignore
#'
#' The hurdle plot methods take every argument they use as a formal after
#' \code{...}, so what reaches \code{...} is unused. \code{dpar} is left to
#' \code{check_plot_dpar()}, whose message names the remedy.
#'
#' @param dots The calling method's \code{list(...)}.
#' @param what The function name, as \code{"autoplot"}.
#'
#' @return \code{NULL}, invisibly, or an error.
#' @noRd
hurdle_check_plot_dots <- function(dots, what) {
  nms <- names(dots)
  if (is.null(nms)) {
    nms <- rep("", length(dots))
  }
  unused <- unique(nms[nzchar(nms) & nms != "dpar"])
  if (length(unused) > 0) {
    stop(what, "() on a bayesnechurdlefit does not use ",
         paste0("`", unused, "`", collapse = ", "), ". See ?", what,
         ".bayesnechurdlefit for the arguments it takes.", call. = FALSE)
  }
  if (any(!nzchar(nms))) {
    stop(what, "() on a bayesnechurdlefit takes every argument after the",
         " fit by name, as in `which = \"all\"`.", call. = FALSE)
  }
  invisible(NULL)
}

#' Data underlying a \code{\link{bayesnechurdlefit}} plot
#'
#' Returns the curves and observations that
#' \code{\link{autoplot.bayesnechurdlefit}} draws, without the estimates.
#'
#' @param x An object of class \code{\link{bayesnechurdlefit}}.
#' @param add_nec,add_ecx \code{FALSE}, the default. \code{TRUE} is refused,
#' because the data contain no estimates: calculate them with
#' \code{\link{nec}} or \code{\link{ecx}} and \code{which}, or draw them with
#' \code{\link{autoplot.bayesnechurdlefit}}.
#' @param xform \code{NULL}, the default, or a function to apply to the
#' predictor on the scale \code{x_scale} selects. Where \code{crf()}
#' transforms the predictor, a function applied on the default recorded scale
#' gives a warning.
#' @param x_scale \code{"recorded"} (the default) or \code{"fitted"}.
#' \code{"fitted"} returns the predictor on the scale transformed inside
#' \code{crf()}, with axis breaks labelled in recorded units in the attribute
#' \code{"x_axis"}.
#' @param ... Not used. \code{dpar} is refused, because \code{which} selects
#' the curve, and any other argument is refused as well.
#' @param which The curve or curves to return: \code{"combined"} (the
#' default), \code{"growth"}, \code{"survival"} or \code{"all"}. See
#' \code{\link{plot.bayesnechurdlefit}}.
#' @param resolution The number of unique predictor values. Defaults to 1000.
#' @param x_range A range of predictor values. The default, \code{NA}, is the
#' range of the concentrations tested.
#'
#' @return A \code{\link[base]{list}} of two \code{\link[base]{data.frame}}s.
#' \code{curve} contains the columns \code{panel}, \code{x}, \code{y} (the
#' posterior median), \code{lo} and \code{up} (the 95% credible limits).
#' \code{raw} contains the observations plotted on each panel, in the columns
#' \code{panel}, \code{x} and \code{y}. \code{panel} is a factor naming the
#' curve.
#'
#' @method ggbnec_data bayesnechurdlefit
#'
#' @export
ggbnec_data.bayesnechurdlefit <- function(x, add_nec = FALSE,
                                          add_ecx = FALSE, xform = NULL, ...,
                                          which = "combined", resolution = 1000,
                                          x_range = NA,
                                          x_scale = c("recorded", "fitted")) {
  which <- hurdle_check_plot_which(which)
  chk_lgl(add_nec)
  chk_lgl(add_ecx)
  if (add_nec || add_ecx) {
    stop("ggbnec_data() on a bayesnechurdlefit returns the curves and the",
         " observations only, so it cannot add the estimates `add_nec` and",
         " `add_ecx` ask for. Read them with nec() or ecx() and `which`, or",
         " draw them with autoplot(x, nec = TRUE, ecx = TRUE).",
         call. = FALSE)
  }
  check_xform(xform)
  check_plot_dpar(list(...), x)
  hurdle_check_plot_dots(list(...), "ggbnec_data")
  x_scale <- plot_x_scale(x, x_scale, xform)
  xform <- resolve_estimator_xform(x, xform, x_scale)
  panels <- if (which == "all") {
    c("combined", "growth", "survival")
  } else {
    which
  }
  axis_x <- hurdle_axis_xform(x, xform)
  if (x_scale == "fitted") {
    grid <- plot_fitted_grid(x, resolution = resolution, x_range = x_range)
    growth_grid <- newdata_eval(x$growth, resolution = resolution,
                                x_range = range(grid$recorded))$newdata
    x_var <- inline_x_transform(x)$variable
    growth_grid[[x_var]] <- grid$recorded
    g <- posterior_epred(x$growth, newdata = growth_grid, re_formula = NA)
    s <- posterior_epred(x$survival, newdata = grid$newdata,
                         re_formula = NA)
    n <- min(nrow(g), nrow(s))
    g <- g[seq_len(n), , drop = FALSE]
    s <- s[seq_len(n), , drop = FALSE]
    preds <- list(growth = g, survival = s, combined = g * s)
    raw_all <- hurdle_raw_data(x, recorded = TRUE)
  }
  curve <- list()
  raw <- list()
  for (w in panels) {
    if (x_scale == "fitted") {
      observed <- raw_all
      if (w == "survival") {
        obs <- survival_by_x(observed$x, observed$y)
        observed <- data.frame(x = obs$x, y = obs$y)
      } else if (w == "growth") {
        observed <- observed[observed$y > 0, , drop = FALSE]
      }
      p <- list(x = grid$x,
                est = apply(preds[[w]], 2, median),
                lo = apply(preds[[w]], 2, quantile, 0.025),
                up = apply(preds[[w]], 2, quantile, 0.975),
                raw = observed,
                ylab = hurdle_panel_names[[w]])
      p$raw$x <- as.numeric(sub_x_transformation(p$raw$x, x$formula))
    } else {
      p <- hurdle_panel(x, w, resolution, x_range)
    }
    curve[[w]] <- data.frame(panel = p$ylab, x = axis_x(p$x), y = p$est,
                             lo = p$lo, up = p$up)
    raw[[w]] <- data.frame(panel = p$ylab, x = axis_x(p$raw$x), y = p$raw$y)
  }
  curve <- do.call(rbind, curve)
  raw <- do.call(rbind, raw)
  # Fix panel order; the default factor ordering would be alphabetical.
  lev <- unique(curve$panel)
  curve$panel <- factor(curve$panel, levels = lev)
  raw$panel <- factor(raw$panel, levels = lev)
  out <- list(curve = curve, raw = raw)
  if (x_scale == "fitted") {
    attr(out, "x_axis") <- plot_x_axis(raw_all$x, x$formula)
  }
  out
}

hurdle_plot_estimate <- function(object, which, kind, xform, ecx_val) {
  x_scale <- if (identical(xform, identity)) "fitted" else "recorded"
  if (kind == "nec") {
    return(suppressMessages(nec(object, which = which, xform = xform, x_scale = x_scale)))
  }
  suppressMessages(ecx(object, which = which, ecx_val = ecx_val,
                       xform = xform, x_scale = x_scale))
}

hurdle_estimate_data <- function(object, panels, kind, xform, ecx_val,
                                 panel_names, panel_levels) {
  values <- lapply(panels, function(w) {
    hurdle_plot_estimate(object, w, kind, xform, ecx_val)
  })
  bounds <- lapply(values, function(value) {
    cens <- attr(value, "censored_summary")
    if (is.null(cens)) rep("", length(value)) else cens$bound
  })
  bound <- unlist(bounds, use.names = FALSE)
  line <- rep(c(1, 2, 2), length(panels))
  line[bound != ""] <- 3
  data.frame(panel = factor(rep(panel_names[panels], each = 3),
                            levels = panel_levels),
             estimate = as.numeric(unlist(values)), line = line,
             bound = bound)
}

#' Creates a \pkg{ggplot2} plot of a \code{\link{bayesnechurdlefit}}
#'
#' @inheritParams ggbnec_data.bayesnechurdlefit
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which The curve to draw: \code{"combined"} (the default),
#' \code{"growth"}, \code{"survival"}, or \code{"all"} for all three in
#' separate panels.
#' @param x_scale \code{"recorded"} (the default) or \code{"fitted"}.
#' \code{"fitted"} draws the predictor on the scale transformed inside
#' \code{crf()}, with the axis labelled in recorded units.
#' @param CI Should the 95% credible band be drawn? Defaults to \code{TRUE}.
#' @param nec Should the no-effect estimate from \code{\link{nec}} and its
#' credible limits be drawn on each panel? Defaults to \code{TRUE}.
#' @param ecx Should the ECx estimate from \code{\link{ecx}} and its credible
#' limits be drawn on each panel? Defaults to \code{FALSE}.
#' @param ecx_val The percentage effect for \code{ecx}. Defaults to 10.
#' @param xlab X axis label. Defaults to \code{"Predictor"}.
#' @param ylab Y axis label. Defaults to \code{NULL}, which labels each panel
#' with the curve it shows.
#' @param point_alpha The opacity of the observation points, a single number
#' from 0 to 1 that multiplies the opacity of the first colour of the current
#' R palette. Defaults to 0.25.
#'
#' @details The panels and the observations shown on each are those of
#' \code{\link{plot.bayesnechurdlefit}}. With \code{which = "all"}, each panel
#' has its own y axis, because the growth curve is in response units and the
#' survival curve is a probability. An estimate is drawn as a solid vertical
#' line and its credible limits as broken lines. A value censored at the end
#' of the prediction range is drawn at that end and labelled \code{">="} or
#' \code{"<="}.
#'
#' @return A \code{\link[ggplot2]{ggplot}} object.
#'
#' @importFrom ggplot2 ggplot aes geom_point geom_line geom_ribbon facet_wrap
#' @importFrom ggplot2 labs theme_classic vars
#' @importFrom chk chk_lgl
#'
#' @method autoplot bayesnechurdlefit
#'
#' @export
autoplot.bayesnechurdlefit <- function(object, ..., which = "combined",
                                       CI = TRUE, resolution = 1000,
                                       x_range = NA, xform = NULL,
                                       xlab = "Predictor", ylab = NULL,
                                       point_alpha = 0.25,
                                       x_scale = c("recorded", "fitted"),
                                       nec = TRUE, ecx = FALSE, ecx_val = 10) {
  which <- hurdle_check_plot_which(which)
  check_plot_dpar(list(...), object)
  hurdle_check_plot_dots(list(...), "autoplot")
  chk_lgl(CI)
  check_point_alpha(point_alpha)
  chk_lgl(nec)
  chk_lgl(ecx)
  check_xform(xform)
  x_scale <- plot_x_scale(object, x_scale, xform)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  dat <- ggbnec_data(object, which = which, resolution = resolution,
                     x_range = x_range, xform = xform, x_scale = x_scale)
  p <- ggplot(dat$curve, aes(x = .data$x, y = .data$y))
  if (CI) {
    p <- p + geom_ribbon(aes(ymin = .data$lo, ymax = .data$up),
                         fill = "grey70", alpha = 0.4, colour = NA)
  }
  p <- p +
    geom_point(data = dat$raw, aes(x = .data$x, y = .data$y),
               colour = adjustcolor(1, alpha.f = point_alpha), size = 1.6) +
    geom_line(linewidth = 0.7) +
    labs(x = xlab, y = if (is.null(ylab)) NULL else ylab) +
    theme_classic()
  if (nlevels(dat$curve$panel) > 1) {
    p <- p + facet_wrap(vars(.data$panel), scales = "free_y")
  } else if (is.null(ylab)) {
    p <- p + labs(y = levels(dat$curve$panel)[1])
  }
  axis <- attr(dat, "x_axis")
  if (!is.null(axis)) {
    p <- p + scale_x_continuous(breaks = axis$breaks,
                                labels = axis$labels)
  }
  panels <- if (which == "all") c("combined", "growth", "survival") else which
  panel_names <- hurdle_panel_names
  est_xform <- if (x_scale == "fitted") identity else
    hurdle_ne_axis_map(object, xform)
  if (nec) {
    ne_data <- hurdle_estimate_data(object, panels, "nec", est_xform,
                                    ecx_val, panel_names,
                                    levels(dat$curve$panel))
    p <- p + geom_vline(data = ne_data,
                        aes(xintercept = .data$estimate,
                            linetype = factor(.data$line)),
                        colour = "grey50", linewidth = 0.5,
                        show.legend = FALSE)
    ne_bounds <- unique(ne_data[ne_data$bound != "",
                                c("panel", "estimate", "bound")])
    if (nrow(ne_bounds) > 0) {
      p <- p + geom_text(data = ne_bounds,
                         aes(x = .data$estimate, y = Inf,
                             label = .data$bound),
                         colour = "grey50", vjust = 1.2, size = 3,
                         show.legend = FALSE)
    }
  }
  if (ecx) {
    ec_data <- hurdle_estimate_data(object, panels, "ecx", est_xform,
                                    ecx_val, panel_names,
                                    levels(dat$curve$panel))
    p <- p + geom_vline(data = ec_data,
                        aes(xintercept = .data$estimate,
                            linetype = factor(.data$line)),
                        colour = "dodgerblue4", linewidth = 0.5,
                        show.legend = FALSE)
    ec_bounds <- unique(ec_data[ec_data$bound != "",
                                c("panel", "estimate", "bound")])
    if (nrow(ec_bounds) > 0) {
      p <- p + geom_text(data = ec_bounds,
                         aes(x = .data$estimate, y = Inf,
                             label = .data$bound),
                         colour = "dodgerblue4", vjust = 2.5, size = 3,
                         show.legend = FALSE)
    }
  }
  p
}

#' Percent effect at the NSEC of a \code{\link{bayesnechurdlefit}}
#'
#' Calculates the percent effect at each posterior draw's own NSEC for the
#' combined, growth or survival curve of a hurdle fit. The arguments and the
#' method are those of \code{\link{ecnsec}}; this page describes what differs
#' for a hurdle fit.
#'
#' @inheritParams ecnsec
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#' @param which The curve to use: \code{"combined"} (the default),
#' \code{"growth"} or \code{"survival"}.
#' @param posterior Should the full posterior be returned instead of a summary?
#' Defaults to \code{FALSE}.
#'
#' @details \code{type} takes \code{"absolute"} (the default) or
#' \code{"range"}. \code{type = "relative"} is refused, as it is by
#' \code{\link{ecx.bayesnechurdlefit}}, because the asymptote of a hurdle
#' curve is not a single fitted parameter. \code{type = "direct"} is refused
#' because it names a response value, not a percentage.
#'
#' Without \code{x_range}, every curve is searched over the whole concentration
#' series, as in \code{\link{ecx.bayesnechurdlefit}}. The range also sets the
#' lowest predicted response that \code{type = "range"} measures the effect
#' against. With a fitted group term whose levels span concentrations, the
#' growth and survival predictions of each observed level are multiplied
#' before the effect is calculated. \code{pool} and \code{x_control} follow
#' the rules given in \code{\link{nsec}}.
#'
#' @return A percentage summary or, with \code{posterior = TRUE}, one
#' percentage per posterior draw.
#'
#' @method ecnsec bayesnechurdlefit
#'
#' @export
ecnsec.bayesnechurdlefit <- function(object, ..., resolution = 500,
                                     x_range = NA,
                                     type = "absolute", sig_val = NULL,
                                     prob_vals = c(0.5, 0.025, 0.975),
                                     posterior = FALSE, which = "combined",
                                     pool = NULL, x_control = "own",
                                     extrapolate = FALSE) {
  which <- hurdle_check_which(which)
  check_ecnsec_dots(list(...))
  sig_val <- recorded_expand_args(list(object$growth, object$survival),
                                  sig_val = sig_val)$sig_val
  check_sig_val(sig_val)
  check_resolution(resolution)
  chk_flag(posterior)
  if (!is.null(pool)) validate_pool(pool, "ecnsec")
  # "relative" is refused below, so it is not warned about.
  type <- validate_ecx_type(type, match.call(), warn = FALSE)
  if (identical(type, "direct")) {
    stop("type = \"direct\" names a response value rather than a ",
         "percentage, so there is no percent effect for ecnsec to report. ",
         "Use type = \"absolute\" (the default) or \"range\".", call. = FALSE)
  }
  if (identical(type, "relative")) {
    # Refused for the reason ecx.bayesnechurdlefit() gives.
    stop("type = \"relative\" is not defined for a hurdle fit, whose ",
         "asymptote is not a single fitted parameter. Use ",
         "type = \"absolute\" or type = \"range\".", call. = FALSE)
  }
  if (identical(type, "absolute")) {
    result <- nsec(object, sig_val = sig_val, resolution = resolution,
                   x_range = x_range, extrapolate = extrapolate,
                   prob_vals = prob_vals, posterior = TRUE, pool = pool,
                   x_control = x_control, which = which)
    return(ecnsec_from_nsec(result, posterior, prob_vals))
  }
  if (is.null(object$observed_group)) {
    spec <- observed_level_spec(object)
    if (!is.null(spec)) {
      result <- estimate_observed_levels(
        object, spec, "ecnsec",
        function(level, control_value, range_override) {
          ecnsec(level, resolution = resolution,
                 x_range = range_override, extrapolate = extrapolate,
                 type = type, sig_val = sig_val,
                 prob_vals = prob_vals, posterior = TRUE, which = which,
                 pool = "none", x_control = control_value)
        }, pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(sig_val = sig_val, resolution = resolution,
                          extrapolate = extrapolate,
                          type = type, prob_vals = prob_vals,
                          which = which)
      )
      attr(result, "component") <- which
      return(result)
    }
  }
  lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                   "ECNSEC")
  # The grid ecx() and nsec() read, so that all three read one curve.
  preds <- if (is.null(lims)) {
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control)
  } else {
    hurdle_component_preds(object, resolution = resolution,
                           x_range = x_range, x_control = x_control,
                           grid_limits = lims)
  }
  p_samples <- preds[[which]]
  # Use the same control quantile as nsec() for this component.
  control <- preds$control[[which]]
  original <- if (is.null(preds$original)) TRUE else preds$original
  floor_draws <- switch(
    type,
    absolute = 0,
    range = apply(p_samples[, original, drop = FALSE], 1, min, na.rm = TRUE)
  )
  reference <- stats::quantile(control, sig_val)
  search_preds <- preds
  axis <- NULL
  if (!is.null(inline_x_transform(object))) {
    search_preds <- if (is.null(lims)) {
      hurdle_component_preds(object, resolution = resolution,
                             x_range = x_range, x_control = x_control,
                             fitted_grid = TRUE)
    } else {
      hurdle_component_preds(object, resolution = resolution,
                             x_range = x_range, x_control = x_control,
                             grid_limits = lims, fitted_grid = TRUE)
    }
    axis <- inline_curve_axis(object, search_preds$x, NULL)
  }
  x_search <- if (is.null(axis)) search_preds$x else axis$x
  at <- curve_search_start(object, x_control)
  at_search <- if (is.null(axis)) at else axis$at(at)
  crossing <- nsec_from_posterior(search_preds[[which]], reference, x_search,
                                  at_search, control)
  out <- (control - reference) / (control - floor_draws) * 100
  out[attr(crossing, "at_control")] <- 0
  above <- (is.na(crossing) & !attr(crossing, "below_range")) | out > 100
  draws <- ecnsec_range_result(out, above, TRUE, prob_vals)
  estimate <- summarise_censored(draws, prob_vals)
  names(estimate) <- clean_names(estimate)
  attr(estimate, "component") <- which
  if (!posterior) estimate else draws
}

#' The prediction grid a hurdle summary reads its ECx rows over
#'
#' The grid stored with the survival component, the whole concentration series,
#' which a bare \code{\link{ecx}} also reads. A \code{\link{bayesmanecfit}}
#' stores it in \code{w_pred_vals} and a \code{\link{bayesnecfit}} in
#' \code{pred_vals}, so both are read.
#'
#' @param object An object of class \code{\link{bayesnechurdlefit}}.
#'
#' @return A \code{\link[base]{numeric}} vector of length 2, or \code{NULL}
#' where the survival component has no stored grid.
#' @noRd
hurdle_summary_range <- function(object) {
  x <- object$survival$w_pred_vals$data$x
  if (is.null(x)) {
    x <- object$survival$pred_vals$data$x
  }
  if (is.null(x) || !length(x)) {
    return(NULL)
  }
  c(min(x), max(x))
}
