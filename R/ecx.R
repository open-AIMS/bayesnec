#' Extracts the predicted ECx value
#' 
#' Estimates the ECx, the concentration at which the fitted response has
#' declined by \code{ecx_val} per cent of a span chosen by \code{type}, from
#' an object of class \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}},
#' \code{\link{bayesnechurdlefit}}, \code{\link{bayesnecgroupfit}} or
#' \code{\link{bayesnecjointfit}}.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}.
#' @param ecx_val The effect as a percentage of the span chosen by
#' \code{type}, 10 by default. Any value above 0 is accepted for the
#' percentage types. Under \code{type = "absolute"}, whose span ends at 0, a
#' value above 100 is meaningful for a response that can be negative. Under
#' \code{type = "direct"}, \code{ecx_val} is a response value, not a
#' percentage.
#' @param type A \code{\link[base]{character}} vector, taking values of
#' "absolute" (the default), "relative", "range" or "direct". See Details of
#' \code{\link{ecx}}.
#' @param resolution The number of predictor values in the grid on which the
#' curve is evaluated, 500 by default. The crossing is located by linear
#' interpolation between the two grid values either side of it, so the
#' estimate is not restricted to grid values. A finer grid can change it
#' slightly and takes longer to compute. With an inline predictor
#' transformation the grid is evenly spaced on the fitted scale.
#' @param posterior A \code{\link[base]{logical}} value. \code{TRUE} returns
#' the ECx of every posterior draw, and \code{FALSE} (the default) the
#' summary given by \code{prob_vals}.
#' @param xform \code{NULL} or \code{identity} leaves the estimate on
#' \code{x_scale}. Any other function is applied to the estimate on the
#' selected scale. With an inline predictor transformation, a function on
#' the default recorded scale gives a warning; see Details of
#' \code{\link{nsec}}.
#' @param x_scale \code{"recorded"} (the default) returns the predictor on
#' its recorded scale. \code{"fitted"} returns it on the scale fitted by
#' \code{crf()}. The scales differ only where \code{crf()} transforms the
#' predictor inline.
#' @param x_range A pair of predictor values, on the recorded scale, giving
#' the range of the grid. \code{NA}, the default, uses the range from the
#' control concentration to the highest concentration in the data.
#' @param extrapolate \code{FALSE}, the default, uses the prediction range.
#' A finite upper limit, or a pair of finite lower and upper limits, adds
#' points to the grid at its own spacing and censors at the limit any draw
#' whose curve has not fallen to the reference. Limits are on the recorded
#' predictor scale, whatever \code{xform} or \code{x_scale} is given.
#' \code{TRUE}, and limits that narrow the current range, are refused.
#' The search begins at the control, so a lower limit extends it only where
#' the prediction range begins above the control. For \code{type = "range"}
#' the lowest response is taken over the prediction range before it is
#' extended, so a limit beyond the data does not change the estimate where
#' \code{ecx_val} is 100 or less. See the \emph{Extrapolation} section of
#' \code{\link{nsec}}.
#' @param pool How the estimates of observed group levels are combined, as
#' for \code{\link{nsec}}: `"none"`, `"mixture"`, `"mean_estimate"` or
#' `"mean_curve"`. A joint fit defaults to `"none"`, and other fits with a
#' group term whose levels span more than one concentration default to
#' `"mixture"`.
#' @param x_control The control concentration of each level, as for
#' \code{\link{nsec}}: `"own"` (the default), `"shared"`, or a single finite
#' number.
#' @param prob_vals A vector indicating the probability values over which to
#' return the estimated ECx value. Defaults to 0.5 (median) and 0.025 and
#' 0.975 (95 percent credible intervals).
#' @param dpar For a joint two-block fit only, the parameter block to use, as
#' for \code{\link{nsec}}: \code{"mu"} for the response block, \code{"hu"}
#' or \code{"zi"} for survival, or \code{NULL} (the default) for the
#' combined curve. The zero-probability block is converted to survival before
#' the ECx is calculated, so that the ECx is a percentage decline from the
#' fitted control value. Under \code{type = "relative"}, \code{"mu"} is
#' measured towards the response block's asymptote, and \code{"hu"} or
#' \code{"zi"} towards the zero block's own \code{bot}, or 0 where its
#' equation has none. \code{dpar = NULL} is refused under
#' \code{type = "relative"}, because the asymptote of the combined curve is
#' the product of the two blocks' asymptotes and not a fitted parameter. A
#' \code{\link{bayesnechurdlefit}} takes \code{which} instead; see
#' \code{\link{ecx.bayesnechurdlefit}}.
#' @param ... Additional arguments passed to methods. A method refuses any
#' argument it does not use.
#'
#' @details The control is the predicted mean response at the control
#' concentration chosen by \code{x_control}, for each posterior draw: by
#' default the \code{x_control} given to \code{\link{bnec}}, or otherwise the
#' lowest concentration in the data. The
#' reference is the response the curve must fall to: the control minus
#' \code{ecx_val} per cent of the span chosen by \code{type}. Under
#' \code{type = "direct"}, \code{ecx_val} is itself the reference. The spans
#' are:
#'
#' \itemize{
#'   \item \code{"absolute"} (the default) – from the control to 0. The span
#'     ends at 0 for every family, including those whose support is unbounded
#'     below, as in the percent inhibition of OECD TG 201. That guideline
#'     permits an inhibition above 100 per cent, so \code{ecx_val} is not
#'     capped at 100.
#'   \item \code{"relative"} – from the control to the limit of the expected
#'     response curve, on the response scale for each posterior draw. The
#'     limit includes any \code{ogl()} intercept or observed-level deviation
#'     and, for zero-inflated counts, the factor \code{1 - zi}. It is refused
#'     where the declining equation has no \code{bot} parameter and the family
#'     is unbounded below, because the curve then has no finite limit. For the
#'     positive counts of a negative binomial count hurdle, the limit is their
#'     zero-truncated mean at \code{mu = bot}, which requires the shape there,
#'     and the estimate is refused where the shape is modelled by
#'     \code{disp(~x)}; see \code{\link{bnec}}. Writing
#'     \code{type = "relative"} explicitly gives a warning that its definition
#'     has changed; \code{"range"} gives the span to the lowest predicted
#'     response.
#'   \item \code{"range"} – from the control to the lowest response the curve
#'     predicts over the prediction range.
#'   \item \code{"direct"} – no span: \code{ecx_val} is a response value, and
#'     the concentration at which the curve falls to it is returned.
#' }
#'
#' Because the span is measured from the control and not from the maximum of
#' the curve, the reference for a hormesis equation is below the control, and
#' the curve crosses it once, on its declining limb.
#'
#' A draw whose curve has not fallen to the reference by the end of the grid
#' is censored above it, and a draw whose curve has already passed a
#' reference below its control where the grid begins is censored below it. A
#' draw whose reference is at or above its control is censored above wherever
#' its curve at the first grid value is at or below the reference, even if
#' the curve falls to the reference later. This occurs under
#' \code{type = "direct"} with a value at or above the control, which a
#' hormetic curve can reach on its declining limb, and under
#' \code{"absolute"} where the control is negative. Such a draw cannot be
#' distinguished from one whose crossing is beyond the grid. A warning gives
#' the number of draws censored at each end, and the \emph{Censored draws}
#' section of \code{\link{nsec}} describes how they are returned and
#' summarised. Where no draw is censored
#' but, to three significant figures, the median equals the upper credible
#' limit or a credible limit equals the upper end of the grid, a message
#' suggests widening \code{x_range}; for a model set it refers to the estimate
#' of each equation.
#'
#' The handling of an inline predictor transformation, of a group term whose
#' levels span more than one concentration, and of the levels of a
#' \code{\link{bayesnecjointfit}} is described in Details of
#' \code{\link{nsec}}.
#'
#' @seealso \code{\link{bnec}}, \code{\link{factorised_hurdle}},
#' \code{\link{nsec}}, \code{\link{epx}}
#'
#' @return A named vector of the ECx quantiles given by \code{prob_vals}, or
#' with \code{posterior = TRUE} the ECx of every posterior draw, with
#' \code{Inf} for a draw censored above the grid and \code{-Inf} for one
#' censored below it. Attribute \code{"censored"} of the draws records the
#' bounds and which draws are censored, and attribute
#' \code{"censored_summary"} of the summary is described in the
#' \emph{Censored draws} section of \code{\link{nsec}}. Attributes
#' \code{ecx_val}, \code{resolution} and \code{toxicity_estimate}
#' (\code{"ecx"}) are also set. Where group levels are returned separately,
#' the summary is a data frame with one row per level, in which a
#' \code{bound_} column for each quantile contains the marks of
#' \code{"censored_summary"}, and the draws are a list named by level.
#'
#' @examples
#' \donttest{
#' library(brms)
#' library(bayesnec)
#' data(manec_example)
#' ecx(manec_example, ecx_val = 50)
#' ecx(manec_example)
#' }
#'
#' @export
# Keep dpar on the generic, after `...` as in the methods. The methods are
# @noRd, so the generic's usage is the only place it can appear, and R CMD
# check warns about a documented argument missing from the usage.
ecx <- function(object, ecx_val = 10, resolution = 500,
                posterior = FALSE, type = "absolute", x_range = NA,
                xform = NULL,
                x_scale = c("recorded", "fitted"), prob_vals = c(0.5, 0.025, 0.975), ...,
                dpar = NULL, pool = NULL, x_control = "own",
                extrapolate = FALSE) {
  UseMethod("ecx")
}

#' @inheritParams ecx
#'
#' @inherit ecx details return seealso examples
#'
#' @param object An object of class \code{\link{bayesnecfit}} returned by
#' \code{\link{bnec}}.
#' 
#' @importFrom stats quantile
#' @importFrom brms posterior_epred
#' @importFrom chk chk_flag chk_number
#'
#' @noRd
#'
#' @export
ecx.bayesnecfit <- function(object, ecx_val = 10, resolution = 500,
                            posterior = FALSE, type = "absolute",
                            x_range = NA, xform = NULL, x_scale = c("recorded", "fitted"),
                            prob_vals = c(0.5, 0.025, 0.975), ...,
                            dpar = NULL, pool = NULL,
                            x_control = "own", extrapolate = FALSE) {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_unused_dots(list(...), "ecx")
  chk_number(ecx_val)
  check_resolution(resolution)
  chk_flag(posterior)
  type <- validate_ecx_type(type, match.call(), warn = FALSE)
  if (identical(type, "relative") && is.null(dpar)) {
    check_combined_relative(object$fit$family, "ecx")
  }
  warn_relative_rename(type, match.call())
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 || prob_vals[1] < prob_vals[2] ||
      prob_vals[1] > prob_vals[3] || prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order")
  }
  if (!is.null(pool)) validate_pool(pool, "ecx")
  if (is.null(object$observed_group)) {
    level_spec <- observed_level_spec(object)
    if (!is.null(level_spec)) {
      return(estimate_observed_levels(
        object, level_spec, "ecx",
        function(level, control_value, range_override) {
          ecx(level, ecx_val = ecx_val, resolution = resolution,
              posterior = TRUE, type = type, x_range = range_override,
              extrapolate = extrapolate, xform = xform, x_scale = x_scale,
              prob_vals = prob_vals, dpar = dpar,
              pool = "none", x_control = control_value)
        },
        pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(ecx_val = ecx_val, resolution = resolution,
                          type = type, xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                          dpar = dpar, extrapolate = extrapolate)
      ))
    }
  }
  # Allow ecx_val > 100: with a positive control, "absolute" then sets a
  # negative reference, as OECD TG 201 permits. An unreached reference gives NA
  # for that draw, with the warning below.
  if (type != "direct" && ecx_val <= 0) {
    stop("Supplied ecx_val is not in the required range. ",
         "Please supply a percentage value greater than 0.", call. = FALSE)
  }
  # Do not refuse an absolute ECx for a gaussian response without a bot
  # parameter. Absolute measures towards 0 by design, and a gaussian mean that
  # declines towards 0 is consistent: the likelihood never tests the sign of y.
  prepared <- if (is.null(object$batched_prediction)) {
    prepare_estimator_curve(object, "ecx", resolution, x_range, x_control,
                            extrapolate)
  } else {
    object$batched_prediction$prepared
  }
  control_reading <- prepared$control_reading
  newdata_list <- prepared$newdata_list
  # NULL gives a two-block fit's combined mean: positive-part mean times its
  # non-zero probability (1 - hu or 1 - zi). dpar selects one block; invert
  # the zero-probability block so that declines represent decreasing response.

  prediction <- if (is.null(object$batched_prediction)) {
    curve_control_prediction(
      object, newdata_list$newdata, dpar,
      if (is.null(object$re_formula)) NA else object$re_formula,
      control_reading$value
    )
  } else {
    object$batched_prediction$prediction
  }
  p_samples <- prediction$curve
  x_vec <- newdata_list$x_vec
  axis <- if (!is.null(inline_x_transform(object))) {
    inline_curve_axis(object, x_vec, xform)
  }
  if (!is.null(axis)) x_vec <- axis$x
  control <- prediction$control
  asymptote <- ecx_asymptote(object, type, dpar)
  asymptote <- count_positive_asymptote(
    object, dpar, asymptote, newdata_list$newdata
  )
  ecx_out <- ecx_from_posterior(p_samples, x_vec, ecx_val, type, control,
                                asymptote, newdata_list$original)
  below <- attr(ecx_out, "below_range")
  above <- is.na(ecx_out) & !below
  attr(ecx_out, "below_range") <- NULL
  # x_range may change the search grid. Record censoring on that grid, then
  # remap it with the estimates; a decreasing crf() reverses the bounds.
  x_kept <- x_vec[is.finite(x_vec)]
  cens <- censoring_record(max(x_kept), min(x_kept), above, below)
  if (!is.null(axis)) {
    ecx_out <- map_draws(ecx_out, axis$map, cens, "ECx")
    cens <- xform_censoring(cens, axis$map)
  } else if (!returns_recorded(object, xform)) {
    to_fitted <- function(value) {
      sub_x_transformation(value, object$bayesnecformula)
    }
    ecx_out <- to_fitted(ecx_out)
    cens <- xform_censoring(cens, to_fitted)
    # Apply xform to the censoring bounds as well as the estimates, before
    # the warning, so that the bound it reports is on the estimates' scale.
    if (!is.null(xform)) {
      ecx_out <- xform(ecx_out)
      cens <- xform_censoring(cens, xform)
    }
  }
  attr(ecx_out, "censored") <- cens
  if (sum(above) > 0) {
    warning("The ", object$model, " curve does not reach the ", type,
            " ECx", ecx_val, " reference anywhere in the predictor range for ",
            sum(above), " of ", length(ecx_out), " draws. The estimate is ",
            "censored at ", signif(censored_end(cens, "above"), 3),
            ": those draws keep their rank in the summary and are given no ",
            "value.", call. = FALSE)
  }
  if (sum(below) > 0) {
    warning("The ", object$model, " curve has already reached the ", type,
            " ECx", ecx_val, " reference where the predictor range begins, for ",
            sum(below), " of ", length(ecx_out), " draws. The estimate is ",
            "censored at ", signif(censored_end(cens, "below"), 3), ".",
            call. = FALSE)
  }

  ecx_estimate <- summarise_censored(unlist(ecx_out), prob_vals, cens)
  names(ecx_estimate) <- clean_names(ecx_estimate)
  attr(ecx_estimate, "resolution") <- resolution
  attr(ecx_out, "resolution") <- resolution
  attr(ecx_estimate, "ecx_val") <- ecx_val
  attr(ecx_out, "ecx_val") <- ecx_val
  attr(ecx_estimate, "toxicity_estimate") <- "ecx"
  attr(ecx_out, "toxicity_estimate") <-  "ecx"
  # Compare with the top of the grid on the scale of the estimate. A
  # decreasing map sends that end to the lower credible limit.
  grid_top <- censored_end(cens, "above")
  limit_at_top <- ecx_estimate[if (isTRUE(attr(cens, "swapped"))) 2 else 3]
  # Skip both advisory messages when every draw is NA: signif(NA) == signif(NA)
  # is NA, and if() on it is an error. The warning above has reported it.
  if (all(is.na(ecx_estimate))) {
    NULL
  } else if (!is.null(attr(ecx_estimate, "censored_summary"))) {
    # The censored summary already reports the affected entries as bounds,
    # which is what the advisories below ask the caller to do by hand.
    NULL
  } else if (signif(ecx_estimate[1], 3) == signif(ecx_estimate[3], 3)) {
    message("The estimated mean is identical or nearly identical to your",
            " upper credible interval for the ", object$model, " model.",
            " This suggests the ecx estimate lies beyond the upper bound of",
            " your x_range and should be reported as greater than, and used",
            " as a censored value. You could try increasing x_range, although",
            " extrapolation beyond the data range should be done with",
            " caution.")
  } else if (signif(limit_at_top, 3) == signif(grid_top, 3)) {
    message("A limit of the estimated credible interval is identical or",
            " nearly identical to the upper bound of your x_range value for",
            " the ", object$model, " model. This suggests the estimated",
            " uncertainty may be constrained. You could try increasing",
            " x_range to ensure this is not the case.")
  }
  if (!posterior) {
    ecx_estimate
  } else {
    censored_infinite(ecx_out)
  }
}

#' @inheritParams ecx
#'
#' @param object An object of class \code{\link{bayesmanecfit}} returned by
#' \code{\link{bnec}}.
#'
#' @inherit ecx details return seealso examples
#'
#' @importFrom stats quantile
#' @importFrom chk chk_flag chk_number
#'
#' @noRd
#'
#' @export
ecx.bayesmanecfit <- function(object, ecx_val = 10, resolution = 500,
                              posterior = FALSE, type = "absolute",
                              x_range = NA, xform = NULL, x_scale = c("recorded", "fitted"),
                              prob_vals = c(0.5, 0.025, 0.975), ...,
                              dpar = NULL, pool = NULL,
                              x_control = "own", extrapolate = FALSE) {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_unused_dots(list(...), "ecx")
  chk_number(ecx_val)
  check_resolution(resolution)
  chk_flag(posterior)
  type <- validate_ecx_type(type, match.call(), warn = FALSE)
  if (identical(type, "relative") && is.null(dpar)) {
    check_combined_relative(object$mod_fits[[1]]$fit$family, "ecx")
  }
  warn_relative_rename(type, match.call())
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 || prob_vals[1] < prob_vals[2] ||
      prob_vals[1] > prob_vals[3] || prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order")
  }
  if (!is.null(pool)) validate_pool(pool, "ecx")
  x_control <- model_set_control(object, x_control)
  first <- object$mod_fits[[1]]
  finish <- model_set_control_recorder(first, x_control)
  if (identical(pool, "none") &&
      !is.null(observed_level_spec(first))) {
    return(finish(model_set_level_estimates(
      object, "ecx",
      function(f) ecx(f, ecx_val = ecx_val, resolution = resolution,
                      posterior = TRUE, type = type, x_range = x_range,
                      extrapolate = extrapolate, xform = xform, x_scale = x_scale,
                      prob_vals = prob_vals, dpar = dpar,
                      pool = "none", x_control = x_control),
      posterior, prob_vals
    )))
  }
  # Refuse a bad limit once for the set. Each equation reads the limit as
  # given, and once_level_note() below prints its lower-limit message once.
  curve_extrapolate_limits(extrapolate, object, x_range, x_control, "ECx")
  # Warn about the relative rename once for the call. sample_ecx() below calls
  # ecx() for each equation with type passed explicitly, which would otherwise
  # warn again for every equation.
  warned <- options(bayesnec.relative_warned = TRUE)
  on.exit(options(warned), add = TRUE)
  sample_size <- object$sample_size
  # Use the weighted draw index every other quantity on this object uses. A
  # fresh unseeded sample() would give a different estimate on every call.
  draw_index <- pull_draw_index(object, names(object$mod_fits), sample_size)
  # Close over the arguments rather than pass them by position. Positional
  # dispatch through sapply() drops any argument it does not list, dpar among
  # them, and would silently return a two-block fit's combined curve.
  sample_ecx <- function(x) {
    mod <- names(object$mod_fits)[x]
    target <- pull_equation(object, mod)
    out <- ecx(target, ecx_val = ecx_val, resolution = resolution,
               posterior = TRUE, type = type,
               x_range = x_range, extrapolate = extrapolate,
               xform = xform, x_scale = x_scale, prob_vals = prob_vals,
               dpar = dpar, pool = pool, x_control = x_control)
    idx <- draw_index[[mod]]
    sample_out <- out[idx]
    # Subsetting drops the censoring record, so rebuild the part for these
    # draws. Otherwise a single fit and its one-model average would report the
    # same estimate differently.
    attr(sample_out, "censored") <-
      subset_censoring(attr(out, "censored"), idx)
    sample_out
  }
  to_iter <- unname(which(lengths(draw_index[names(object$mod_fits)]) > 0L))
  ecx_parts <- once_level_note(lapply(to_iter, sample_ecx))
  ecx_out <- unlist(lapply(ecx_parts, as.numeric))
  cens <- concat_censoring(lapply(ecx_parts, attr, "censored"),
                           vapply(ecx_parts, length, integer(1)), ecx_out)
  attr(ecx_out, "censored") <- cens
  ecx_estimate <- summarise_censored(ecx_out, prob_vals, cens)
  names(ecx_estimate) <- clean_names(ecx_estimate)
  attr(ecx_estimate, "resolution") <- resolution
  attr(ecx_out, "resolution") <- resolution
  attr(ecx_estimate, "ecx_val") <- ecx_val
  attr(ecx_out, "ecx_val") <- ecx_val
  attr(ecx_estimate, "toxicity_estimate") <- "ecx"
  attr(ecx_out, "toxicity_estimate") <-  "ecx"
  if (!posterior) {
    finish(ecx_estimate)
  } else {
    finish(censored_infinite(ecx_out))
  }
}

#' Validate the type argument, and warn on the relative rename
#'
#' \code{"relative"} measures the control-to-asymptote span, where versions
#' before 3.0.0 measured the control-to-minimum span. A caller who writes it
#' explicitly is warned once in each call, and told to write \code{"range"}
#' for the earlier behaviour.
#'
#' @noRd
validate_ecx_type <- function(type, mc, warn = TRUE) {
  valid <- c("absolute", "relative", "range", "direct")
  if (length(type) != 1 || !is.character(type) || !(type %in% valid)) {
    stop("type must be one of 'absolute' (the default), 'relative', 'range' ",
         "or 'direct'. Please see ?ecx for more details.", call. = FALSE)
  }
  if (warn) {
    warn_relative_rename(type, mc)
  }
  type
}

#' Warn that type = "relative" names a different quantity than in 2.1.3.1
#'
#' Call it after any refusal of \code{"relative"}, so that a refused request
#' is not warned about first.
#'
#' @param type The validated \code{type}.
#' @param mc The caller's \code{match.call()}.
#'
#' @return \code{NULL}, invisibly.
#' @noRd
warn_relative_rename <- function(type, mc) {
  if (identical(type, "relative") && "type" %in% names(mc) &&
      !isTRUE(getOption("bayesnec.relative_warned")) &&
      first_in_call("relative_rename")) {
    warning("type = \"relative\" now measures from the control to the ",
            "limit of the expected response curve, per posterior draw. ",
            "Before bayesnec 3.0.0 it measured from ",
            "the maximum of the predicted curve to its minimum, which is now ",
            "type = \"range\". The two can differ for a hormetic curve, ",
            "an ogl() term or a nonzero curve limit.", call. = FALSE)
  }
  invisible(NULL)
}

#' The theoretical asymptote each draw's curve declines towards
#'
#' Used by \code{type = "relative"} only, and \code{NA} for every other type.
#' A declining equation without \code{bot} is refused under a family not bounded
#' below. The constant \code{ecxflat} equation ends at its \code{top} parameter.
#' The result is on the response scale of the expected curve used for ECx.
#'
#' A \code{\link{bayesmanecfit}} has no single \code{fit}, and its curve is the
#' model-averaged one, so \code{manec_asymptote()} assembles the model-averaged
#' asymptote.
#'
#' With \code{dpar} naming the zero block of a two-block fit, the curve is
#' that block's and so is the asymptote; see \code{zero_block_asymptote()}.
#'
#' @importFrom brms as_draws_df
#' @noRd
ecx_asymptote <- function(object, type, dpar = NULL) {
  if (!identical(type, "relative")) {
    return(NA_real_)
  }
  if (inherits(object, "bayesmanecfit")) {
    return(manec_asymptote(object))
  }
  if (!is.null(dpar) && is_hurdle_family(object$fit$family)) {
    dpar <- match.arg(dpar, c("mu", hurdle_dpar(object$fit$family)))
    if (identical(dpar, hurdle_dpar(object$fit$family))) {
      return(zero_block_asymptote(object, dpar))
    }
  }
  pforms <- names(object$fit$formula$pforms)
  # The constant equation ends at top, even though it has no bot.
  limit_par <- if (object$model %in% constant_equations()) "top" else "bot"
  limit_draws <- offset <- NULL
  if (!is.null(object$observed_group)) {
    fitted_par <- if (paste0("bnec", limit_par) %in% pforms) {
      paste0("bnec", limit_par)
    } else limit_par
    nd <- newdata_eval(object, resolution = 2,
                       x_range = NA)$newdata[1, , drop = FALSE]
    read_par <- function(par) as.numeric(brms::posterior_linpred(
      object$fit, newdata = nd, nlpar = par,
      re_formula = object$re_formula, transform = TRUE
    )[, 1])
    if (fitted_par %in% pforms) limit_draws <- read_par(fitted_par)
    if ("ogl" %in% pforms) offset <- read_par("ogl")
  } else {
    # A joint refit level names bot by its group and level, not Intercept.
    # Reading the population coefficient would miss that level's limit.
    if (inherits(object, "bayesnecjointlevel")) {
      limit_draws <- joint_level_draws(object, limit_par)
    } else {
      limit_draws <- as_draws_df(object$fit)[[paste0("b_", limit_par,
                                                   "_Intercept")]]
    }
    if (!is.null(limit_draws)) limit_draws <- as.numeric(limit_draws)
    if ("ogl" %in% pforms) {
      offset <- as.numeric(as_draws_df(object$fit)[["b_ogl_Intercept"]])
    }
  }
  if (is.null(limit_draws) && !family_has_lower_bound(object$fit$family)) {
    stop("type = \"relative\" needs a finite asymptote to measure towards. ",
         "The ", object$model, " equation has no bot parameter, so it ",
         "declines towards 0, and the ", object$fit$family$family,
         " family is not bounded below, so 0 is not a bound. Use ",
         "type = \"absolute\" to measure towards 0 regardless, or ",
         "type = \"range\" to measure towards the lowest predicted response.",
         call. = FALSE)
  }
  if (is.null(limit_draws)) {
    # An additive identity-link offset remains when a zero-bound curve ends.
    floor <- if (!is.null(offset) &&
                 identical(ogl_transform_kind(object$model, object$fit$family),
                           "none") &&
                 identical(object$fit$family$link, "identity")) {
      mean_scale(object, offset)
    } else 0
  } else if (is.null(offset)) {
    floor <- mean_scale(object, limit_draws)
  } else {
    kind <- ogl_transform_kind(object$model, object$fit$family)
    floor <- switch(kind,
                    log = limit_draws * exp(offset),
                    logit = limit_draws * exp(offset) /
                      (1 - limit_draws + limit_draws * exp(offset)),
                    none = mean_scale(object, limit_draws + offset))
  }
  if (any(object$fit$family$family %in%
          c("zero_inflated_poisson", "zero_inflated_negbinomial"))) {
    # zi is one constant per draw; the ECx curve is (1 - zi) times mu.
    zi <- as.numeric(as_draws_df(object$fit)[["zi"]])
    floor <- (1 - zi) * floor
  }
  floor
}

#' Put draws of the bot parameter on the scale of the fitted mean
#'
#' The curve, \code{bot} included, is on the scale of the mean's link, and the
#' predictions an ECx is read from are on the response scale.
#'
#' @param object A fit, or one level of a joint refit.
#' @param draws Draws of \code{bot} on the link scale.
#'
#' @return \code{draws} with the inverse of the mean's link applied.
#' @noRd
mean_scale <- function(object, draws) {
  family <- object$fit$family
  link <- family$link
  if (is.null(link) || identical(link, "identity")) {
    return(draws)
  }
  linkinv <- if (is.function(family$linkinv)) {
    family$linkinv
  } else {
    stats::make.link(link)$linkinv
  }
  linkinv(draws)
}

#' The asymptote of a two-block fit's zero block
#'
#' @param object A \code{bayesnecfit}, or one level of a joint refit.
#' @param dpar The zero block's name, \code{"hu"} or \code{"zi"}.
#'
#' @details \code{ecx(dpar = "hu")} reads \code{1 - hu}, and the block's
#' \code{bot} parameter is the floor of that curve. An equation without
#' \code{bot} declines towards 0. Only the response block takes level terms on
#' a joint refit, so the plain name is the fallback for a level.
#'
#' @return Draws of the asymptote, or 0.
#'
#' @importFrom brms as_draws_df
#' @noRd
zero_block_asymptote <- function(object, dpar) {
  par <- paste0(dpar, "bot")
  if (!is.null(object$observed_group) &&
      par %in% names(object$fit$formula$pforms)) {
    nd <- newdata_eval(object, resolution = 2,
                       x_range = NA)$newdata[1, , drop = FALSE]
    return(as.numeric(brms::posterior_linpred(
      object$fit, newdata = nd, nlpar = par,
      re_formula = object$re_formula, transform = TRUE
    )[, 1]))
  }
  draws <- NULL
  if (inherits(object, "bayesnecjointlevel")) {
    draws <- joint_level_draws(object, par)
  }
  if (is.null(draws)) {
    draws <- as_draws_df(object$fit)[[paste0("b_", par, "_Intercept")]]
  }
  if (is.null(draws)) 0 else as.numeric(draws)
}

#' Refuse a relative estimate of a two-block fit's combined curve
#'
#' @param family The family of the fit.
#' @param fun \code{"ecx"}, whose message names \code{dpar}, or
#' \code{"ecnsec"}, which has no \code{dpar} argument.
#'
#' @details The combined curve is \code{(1 - hu) * E[Y | Y > 0]}, and its
#' floor is the product of the two blocks' asymptotes, not a fitted parameter.
#'
#' @return \code{invisible(NULL)}, called for its side effect.
#'
#' @noRd
check_combined_relative <- function(family, fun = c("ecx", "ecnsec", "epx")) {
  fun <- match.arg(fun)
  if (!is_hurdle_family(family)) {
    return(invisible(NULL))
  }
  block <- hurdle_dpar(family)
  remedy <- if (fun %in% c("ecx", "epx")) {
    paste0(" Use dpar = \"mu\" or dpar = \"", block, "\" to measure one",
           " block towards its own asymptote, or type = \"absolute\" or",
           " type = \"range\" for the combined curve.")
  } else {
    " Use type = \"absolute\" or type = \"range\"."
  }
  stop("type = \"relative\" is not defined for the combined curve of the ",
       canonical_fam_tag(family), " family, (1 - ", block,
       ") * E[Y | Y > 0], whose asymptote is the product of the two blocks'",
       " asymptotes rather than a fitted parameter.", remedy, call. = FALSE)
}

#' Put a count-hurdle asymptote on the expected-positive scale
#'
#' @param object A \code{bayesnecfit}.
#' @param dpar The requested distributional parameter, if any.
#' @param asymptote Draws of the underlying count-mean asymptote.
#' @param newdata Prediction data used to obtain shape draws.
#'
#' @details The negative binomial zero-truncated mean needs the shape at the
#' asymptote. The function reads a constant shape at the first row of
#' \code{newdata}, and passes any other \code{disp()} term to
#' \code{disp_positive_asymptote()}.
#'
#' @return \code{asymptote}, transformed where the reported curve is
#' \code{E[Y | Y > 0]}.
#'
#' @noRd
count_positive_asymptote <- function(object, dpar, asymptote, newdata) {
  if (all(is.na(asymptote))) {
    return(asymptote)
  }
  if (inherits(object, "bayesmanecfit")) {
    model_set <- names(object$mod_fits)
    sample_size <- min(vapply(
      object$mod_fits, function(x) nrow(as_draws_df(x$fit)), numeric(1)
    ))
    draw_index <- pull_draw_index(object, model_set, sample_size)
    return(unlist(lapply(model_set, function(m) {
      part <- suppressMessages(pull_out(object, model = m))
      part_asymptote <- ecx_asymptote(part, "relative")
      part_asymptote <- count_positive_asymptote(
        part, dpar, part_asymptote, newdata
      )
      idx <- draw_index[[m]]
      if (length(part_asymptote) == 1) {
        rep_len(part_asymptote, length(idx))
      } else {
        part_asymptote[idx]
      }
    })))
  }
  family <- object$fit$family$family
  factorised <- family %in% c("poisson", "negbinomial") &&
    is_factorised_count_formula(object$bayesnecformula, object$fit$family) &&
    is.null(dpar)
  joint <- family %in% c("hurdle_poisson", "hurdle_negbinomial") &&
    !is.null(dpar) &&
    identical(match.arg(dpar, c("mu", hurdle_dpar(object$fit$family))), "mu")
  if (!factorised && !joint) {
    return(asymptote)
  }
  # ecx_asymptote() returns the response scale already; do not apply
  # linkinv() again.
  mean_asymptote <- asymptote
  shape <- NULL
  if (family %in% c("negbinomial", "hurdle_negbinomial")) {
    spec <- parse_disp_term(object$bayesnecformula)
    # disp(~1) fits one shape, so read it at the control, as without disp().
    constant <- is.null(spec) ||
      (spec$route == "A" && length(all.vars(str2lang(spec$value))) == 0)
    if (!constant) {
      return(disp_positive_asymptote(object, spec, mean_asymptote))
    }
    shape <- estimator_epred(
      object, newdata = newdata[1, , drop = FALSE], re_formula = NA,
      dpar = "shape"
    )
  }
  as.numeric(hurdle_positive_mean(mean_asymptote, family, shape))
}

#' A count-hurdle asymptote on the expected-positive scale under disp()
#'
#' @param object A \code{bayesnecfit} with a negative binomial positive block
#' and a \code{disp()} term.
#' @param spec The output of \code{\link{parse_disp_term}}.
#' @param mean_asymptote Draws of the count-mean asymptote on the response
#' scale, or 0 for an equation without \code{bot}.
#'
#' @details Under a variance function of the mean the shape is the sub-model
#' at \code{mu = bot}, draw by draw. Under \code{disp(~x)} the function stops,
#' because the asymptote lies beyond the data and has no single shape.
#'
#' At a mean of 0, for an equation without \code{bot}, the zero-truncated mean
#' is 0/0, and the function returns its limit \code{r / log1p(r)}, where
#' \code{r} is the limit of \code{mu / shape}. \code{r} is 0, giving 1,
#' unless \code{"power"} has \code{c1 >= 1} on a log or softplus shape link.
#'
#' @return A \code{\link[base]{numeric}} vector, one value per draw.
#'
#' @importFrom brms ndraws
#'
#' @noRd
disp_positive_asymptote <- function(object, spec, mean_asymptote) {
  family <- object$fit$family$family
  if (identical(spec$route, "A")) {
    stop("type = \"relative\" measures towards the asymptote of the",
         " positive-count curve, the zero-truncated mean",
         " mu / (1 - (shape / (mu + shape))^shape) at mu = bot, and so needs",
         " the negative binomial shape at the asymptote. The disp(~",
         spec$value, ") term of this ", object$model, " fit models the shape",
         " as a function of ", spec$value, ", and the asymptote, which the",
         " curve reaches only beyond the data, has no single shape. Use",
         " type = \"absolute\" or",
         " type = \"range\", or fit a variance function of the mean, such as",
         " disp(\"power\"), whose shape at the asymptote is the sub-model at",
         " mu = bot.", call. = FALSE)
  }
  n_draws <- ndraws(object$fit)
  mu <- rep_len(mean_asymptote, n_draws)
  shape <- disp_at_mean(object$fit, spec, mu)
  out <- as.numeric(hurdle_positive_mean(mu, family, shape$value))
  zero <- mu == 0
  if (any(zero)) {
    r <- numeric(n_draws)
    if (identical(spec$value, "power") &&
          shape$link %in% c("log", "softplus")) {
      c1 <- shape$pars$c1
      r <- ifelse(c1 < 1, 0, ifelse(c1 > 1, Inf,
                                    exp(shape$centre[["LOGREF"]] -
                                          shape$pars$c0)))
    }
    limit <- ifelse(r == 0, 1, ifelse(is.infinite(r), Inf, r / log1p(r)))
    out[zero] <- limit[zero]
  }
  out
}

#' The model-averaged theoretical asymptote
#'
#' Each equation's curve limit, thinned to the draws the weighting keeps and concatenated in the
#' order the model-averaged posterior concatenates them.
#'
#' The order must match \code{posterior_epred.bayesmanecfit()} exactly, or
#' element \emph{i} of the asymptote and row \emph{i} of the curve belong to
#' different draws. Both take the order from \code{names(mod_fits)} and the
#' draws from \code{pull_draw_index()}.
#'
#' An equation that refuses \code{"relative"} refuses here too.
#'
#' @param object An object of class \code{\link{bayesmanecfit}}.
#'
#' @return A \code{\link[base]{numeric}} vector, one asymptote per draw of the
#' model-averaged posterior.
#'
#' @importFrom brms as_draws_df
#' @noRd
manec_asymptote <- function(object) {
  model_set <- names(object$mod_fits)
  sample_size <- min(vapply(object$mod_fits,
                            function(x) nrow(as_draws_df(x$fit)), numeric(1)))
  draw_index <- pull_draw_index(object, model_set, sample_size)
  unlist(lapply(model_set, function(m) {
    part <- suppressMessages(pull_out(object, model = m))
    a <- ecx_asymptote(part, "relative")
    idx <- draw_index[[m]]
    if (length(a) == 1) rep_len(a, length(idx)) else a[idx]
  }))
}

#' The x value at which each draw reaches its ECx reference
#'
#' Each draw's reference is computed from its control and the span chosen by
#' \code{type}, or taken directly from \code{ecx_val} under \code{"direct"}.
#'
#' @param p_samples A draws by grid \code{\link[base]{matrix}} of predicted
#' means.
#' @param x_vec The grid, the columns of \code{p_samples}.
#' @param ecx_val,type As \code{\link{ecx}} takes them.
#' @param control The control posterior, one value per draw.
#' @param asymptote The asymptote \code{type = "relative"} measures towards.
#' @param original A \code{\link[base]{logical}} vector marking the columns of
#' the grid before \code{extrapolate} extended it, or \code{NULL} for every
#' column. \code{type = "range"} takes its lowest response over them, and
#' \code{crossing_in_segments()} searches them as the unextended grid.
#'
#' @return A \code{\link[base]{numeric}} vector, one value per draw, with a
#' \code{below_range} attribute marking the draws already past the reference
#' where the grid begins.
#' @noRd
ecx_from_posterior <- function(p_samples, x_vec, ecx_val, type, control,
                               asymptote, original = NULL) {
  if (is.null(original)) original <- rep(TRUE, ncol(p_samples))
  n_draws <- nrow(p_samples)
  control <- rep_len(control, n_draws)
  asymptote <- rep_len(asymptote, n_draws)
  # Record which end of the range an NA comes from, as nsec_from_posterior()
  # does: the two ends are opposite statements about the estimate. A curve can
  # already be below the reference where the grid begins when x_range starts above
  # the control concentration, where the control is read.
  below_range <- logical(n_draws)
  out <- vapply(seq_len(n_draws), function(i) {
    y <- p_samples[i, ]
    reference <- switch(
      type,
      absolute = control[i] * (1 - ecx_val / 100),
      relative = control[i] - (control[i] - asymptote[i]) * (ecx_val / 100),
      range = control[i] -
        (control[i] - min(y[original], na.rm = TRUE)) * (ecx_val / 100),
      direct = ecx_val
    )
    val <- crossing_in_segments(y, reference, x_vec, original)
    # With no crossing, mark a draw below range only if its first grid response
    # is at or below a reference below the control. Classify every other missing
    # crossing at the upper end, whether outside the grid or absent altogether.
    if (is.na(val) && !is.na(y[1]) && !is.na(reference) && y[1] <= reference &&
        reference < control[i]) {
      below_range[i] <<- TRUE
    }
    val
  }, numeric(1))
  attr(out, "below_range") <- below_range
  out
}

#' The first crossing of an ECx reference on a grid that may be extended
#'
#' \code{crossing_x()} finds a root numerically over the whole grid it is
#' given, so its result depends slightly on the grid's length. The original
#' grid is therefore searched on its own, between the points added below it
#' and those added above, so that a crossing inside it is the one found
#' without the extension.
#'
#' @param y One predicted curve.
#' @param reference The response the curve is to reach.
#' @param x_vec The grid \code{y} is predicted at.
#' @param original A \code{\link[base]{logical}} vector marking the columns of
#' the unextended grid.
#'
#' @return The crossing, or \code{NA} where the curve has reached the reference
#' at the start of the grid or does not reach it.
#' @noRd
crossing_in_segments <- function(y, reference, x_vec, original) {
  n <- length(y)
  first <- min(which(original))
  last <- max(which(original))
  if (first == 1L && last == n) {
    return(crossing_x(y, reference, x_vec))
  }
  for (s in list(seq_len(first), first:last, last:n)) {
    if (length(s) < 2L) next
    # A segment already at or below the reference where it starts has no crossing
    # of its own, and the search stops, as crossing_x() stops at the start.
    if (!is.na(y[s[1]]) && !is.na(reference) && y[s[1]] <= reference) {
      return(NA_real_)
    }
    val <- crossing_x(y[s], reference, x_vec[s])
    if (!is.na(val)) return(val)
  }
  NA_real_
}
