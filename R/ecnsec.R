#' Extracts the percent effect at the NSEC
#'
#' Calculates the percentage effect at the no-significant-effect concentration
#' (NSEC) of each posterior draw, from an object of class
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}.
#' @param resolution The number of predictor values in the grid on which the
#' curve is evaluated, 500 by default, as in \code{\link{ecx}} and
#' \code{\link{nsec}}. It affects only \code{type = "range"}, where the
#' denominator is the lowest response the curve predicts over the grid.
#' @param type A \code{\link[base]{character}} vector, taking values of
#' "absolute" (the default), "relative" or "range". "direct" is refused. See
#' Details.
#' @param x_range A pair of predictor values, on the recorded scale, giving
#' the range of the grid. \code{NA}, the default, uses the range from the
#' control concentration to the highest concentration in the data.
#' @param sig_val The probability of the quantile of the control posterior
#' used as the NSEC reference. Unless supplied, it is the value recorded in the
#' fitted object, or 0.01 where the object records none, as in
#' \code{\link{nsec}}. Under \code{pool = "mean_curve"} it must be supplied
#' where the levels were fitted with different values.
#' @param extrapolate \code{FALSE}, the default, uses the prediction range.
#' A single finite number extends the upper end, and two finite numbers can
#' extend both ends. The original grid points are kept. Limits are on the
#' recorded predictor scale. \code{TRUE}, and limits that narrow the current
#' range, are refused. For \code{type = "range"} the lowest response is taken
#' over the prediction range before it is extended.
#' @param prob_vals A vector indicating the probability values over which to
#' return the estimated percentage effect. Defaults to 0.5 (median) and 0.025
#' and 0.975 (95 percent credible intervals).
#' @param pool How the estimates of observed group levels are combined, as
#' for \code{\link{nsec}}: `"none"`, `"mixture"`, `"mean_estimate"` or
#' `"mean_curve"`. A joint fit defaults to `"none"`, and other fits with a
#' group term whose levels span more than one concentration default to
#' `"mixture"`.
#' @param x_control The control concentration of each level, as for
#' \code{\link{nsec}}: `"own"` (the default), `"shared"`, or a single finite
#' number.
#' @param ... Further arguments to pass to class specific methods. A method
#' refuses any argument it does not use, and optional arguments must be
#' named. \code{ecnsec} takes no \code{xform} or \code{x_scale}, and no
#' concentration; use \code{\link{epx}} for the effect at a stated
#' concentration.
#' @param posterior A \code{\link[base]{logical}} value. \code{TRUE} returns
#' the percentage effect of every posterior draw, and \code{FALSE} (the
#' default) the summary given by \code{prob_vals}.
#'
#' @details Each posterior draw is evaluated at its own NSEC, where its curve
#' falls below the \code{sig_val} quantile of the control posterior (see
#' \code{\link{nsec}}). The effect is the decline from that draw's control to
#' the reference, as a percentage of the distance from its control to the
#' floor chosen by \code{type}. The floor is zero for \code{"absolute"}, the
#' fitted asymptote for \code{"relative"}, as in \code{\link{ecx}}, and the
#' lowest predicted response over the original range for \code{"range"}. A
#' draw whose NSEC is the control concentration has zero effect. A draw whose
#' control is below the reference and whose NSEC is a later crossing has a
#' negative effect. With \code{type = "range"}, a draw whose NSEC is above the
#' prediction range, or whose effect exceeds its original response span, is
#' censored at 100 per cent, and is \code{Inf} with \code{posterior = TRUE}.
#' The \code{"absolute"} values equal the \code{ecnsec_relativeP} attribute of
#' \code{\link{nsec}} under the same options.
#'
#' The \code{pool}, \code{x_control} and \code{extrapolate} options follow the
#' rules of \code{\link{nsec}}. \code{type = "relative"} is refused for a
#' joint two-block hurdle fit, whose combined curve has no fitted asymptote,
#' and writing it explicitly gives the warning described in \code{\link{ecx}}.
#'
#' @seealso \code{\link{bnec}}, \code{\link{epx}}
#'
#' @return A named vector of the percentage-effect quantiles given by
#' \code{prob_vals} or, with \code{posterior = TRUE}, the percentage effect of
#' every posterior draw. Where group levels are returned separately, the
#' result takes the forms described for \code{\link{nsec}}.
#' @examples
#' \donttest{
#' library(bayesnec)
#' data(manec_example)
#' ecnsec(manec_example)
#' }
#'
#' @export
ecnsec <- function(object, ..., resolution = 500, x_range = NA,
                   type = "absolute", sig_val = NULL,
                   prob_vals = c(0.5, 0.025, 0.975),
                   posterior = FALSE, pool = NULL, x_control = "own",
                   extrapolate = FALSE) {
  UseMethod("ecnsec")
}

#' @inheritParams ecnsec
#'
#' @param object An object of class \code{\link{bayesnecfit}} returned by
#' \code{\link{bnec}}.
#' @param posterior A \code{\link[base]{logical}} value indicating if the full
#' posterior sample of calculated ECNSEC values should be returned instead of
#' just the median and 95 credible intervals.
#'
#' @inherit ecnsec details seealso return examples
#'
#' @importFrom stats quantile
#' @importFrom brms as_draws_df posterior_epred
#' @importFrom chk chk_flag
#'
#' @noRd
#'
#' @export
ecnsec.bnecfit <- function(object, ..., resolution = 500, x_range = NA,
                             type = "absolute", sig_val = NULL,
                             prob_vals = c(0.5, 0.025, 0.975),
                             posterior = FALSE, pool = NULL,
                             x_control = "own", extrapolate = FALSE) {
  chk_flag(posterior)
  check_ecnsec_dots(list(...))
  sig_val <- recorded_expand_args(list(object), sig_val = sig_val)$sig_val
  check_sig_val(sig_val)
  check_resolution(resolution)
  if (!is.null(pool)) validate_pool(pool, "ecnsec")

  type <- validate_ecx_type(type, match.call(), warn = FALSE)
  if (identical(type, "direct")) {
    stop("type = \"direct\" names a response value rather than a ",
         "percentage, so there is no percent effect for ecnsec to report. ",
         "Use type = \"absolute\" (the default), \"relative\" or ",
         "\"range\".", call. = FALSE)
  }
  if (identical(type, "relative")) {
    fit_family <- if (inherits(object, "bayesmanecfit")) {
      object$mod_fits[[1]]$fit$family
    } else {
      object$fit$family
    }
    check_combined_relative(fit_family, "ecnsec")
  }
  warn_relative_rename(type, match.call())
  if (length(prob_vals) < 3 | prob_vals[1] < prob_vals[2] |
      prob_vals[1] > prob_vals[3] | prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.")
  }
  if (identical(type, "absolute")) {
    result <- nsec(object, sig_val = sig_val, resolution = resolution,
                   x_range = x_range, extrapolate = extrapolate,
                   prob_vals = prob_vals, posterior = TRUE, pool = pool,
                   x_control = x_control)
    return(ecnsec_from_nsec(result, posterior, prob_vals))
  }
  if (inherits(object, "bayesmanecfit")) {
    x_control <- model_set_control(object, x_control)
    first <- object$mod_fits[[1]]
    finish <- model_set_control_recorder(first, x_control)
    has_levels <- !is.null(observed_level_spec(first))
    per_model <- function(f) ecnsec(
      f, resolution = resolution, x_range = x_range,
      extrapolate = extrapolate,
      type = type, sig_val = sig_val, prob_vals = prob_vals,
      posterior = TRUE, pool = pool, x_control = x_control
    )
    if (has_levels && identical(pool, "none")) {
      return(finish(model_set_level_estimates(
        object, "ecnsec", per_model, posterior, prob_vals
      )))
    }
    models <- names(object$mod_fits)
    idx <- pull_draw_index(object, models, object$sample_size)
    models <- models[lengths(idx[models]) > 0L]
    parts <- once_level_note(lapply(models, function(m) {
      part <- per_model(pull_equation(object, m))
      list(draws = as.numeric(part)[idx[[m]]],
           above = if (identical(type, "range")) {
             cens <- attr(part, "censored")
             if (is.null(cens)) rep(FALSE, length(idx[[m]])) else
               cens$above[idx[[m]]]
           })
    }))
    out <- unlist(lapply(parts, `[[`, "draws"), use.names = FALSE)
    if (identical(type, "range")) {
      above <- unlist(lapply(parts, `[[`, "above"), use.names = FALSE)
      return(finish(ecnsec_range_result(out, above, posterior, prob_vals)))
    }
    if (posterior) return(finish(out))
    result <- stats::quantile(out, probs = prob_vals, na.rm = TRUE)
    if (has_levels) names(result) <- clean_names(result)
    return(finish(result))
  }
  if (!inherits(object, "bayesmanecfit") &&
      is.null(object$observed_group)) {
    level_spec <- observed_level_spec(object)
    if (!is.null(level_spec)) {
      return(estimate_observed_levels(
        object, level_spec, "ecnsec",
        function(level, control_value, range_override) {
          ecnsec(level, resolution = resolution,
                 x_range = range_override, extrapolate = extrapolate,
                 type = type, sig_val = sig_val,
                 prob_vals = prob_vals, posterior = TRUE, pool = "none",
                 x_control = control_value)
        },
        pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(sig_val = sig_val, resolution = resolution,
                          extrapolate = extrapolate,
                          type = type,
                          prob_vals = prob_vals)
      ))
    }
  }
  lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                   "ECNSEC")
  control_reading <- resolve_x_control(object, x_control, x_range)
  report_curve_read_lower_limit(extrapolate, lims, control_reading$value,
                                curve_start_label(object, x_control))
  newdata_list <- extended_newdata_eval(
    object, resolution = resolution, x_range = control_reading$x_range,
    lims = lims
  )
  p_samples <- estimator_epred(object,
                               newdata = newdata_list$newdata,
                               re_formula = if (is.null(object$re_formula)) NA
                                 else object$re_formula)
  # Keep each prediction call at the full set of draws. A model set pairs
  # rows only because each call uses the stored draw index.
  control_draws <- control_posterior(
    object, newdata_list$newdata,
    function(nd) estimator_epred(
      object, newdata = nd,
      re_formula = if (is.null(object$re_formula)) NA else object$re_formula
    ), x_at = control_reading$value
  )
  floor_draws <- switch(
    type,
    absolute = 0,
    relative = count_positive_asymptote(
      object, NULL, ecx_asymptote(object, "relative"),
      newdata_list$newdata
    ),
    range = apply(p_samples[, newdata_list$original, drop = FALSE], 1, min,
                  na.rm = TRUE)
  )
  reference <- stats::quantile(control_draws, sig_val)
  axis <- if (!is.null(inline_x_transform(object))) {
    inline_curve_axis(object, newdata_list$x_vec, NULL)
  }
  x_vec <- if (is.null(axis)) newdata_list$x_vec else axis$x
  control_axis <- if (is.null(axis)) control_reading$value else
    axis$at(control_reading$value)
  crossing <- nsec_from_posterior(
    p_samples, reference, x_vec, control_axis,
    control_draws
  )
  ecnsecP <- (control_draws - reference) /
    (control_draws - floor_draws) * 100
  ecnsecP[attr(crossing, "at_control")] <- 0
  if (identical(type, "range")) {
    above <- (is.na(crossing) & !attr(crossing, "below_range")) | ecnsecP > 100
    return(ecnsec_range_result(ecnsecP, above, posterior, prob_vals))
  }
  if (posterior) ecnsecP else
    stats::quantile(ecnsecP, probs = prob_vals, na.rm = TRUE)
}




#' Refuse arguments removed when ecnsec became the effect at each draw's NSEC
#' @param dots The arguments in `...`.
#' @noRd
check_ecnsec_dots <- function(dots, forwarded = FALSE) {
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))))) {
    stop("ecnsec() returns the effect at each draw's own NSEC and takes no ",
         "concentration. For the effect at a stated concentration, use ",
         "epx(). Name all optional arguments.", call. = FALSE)
  }
  for (arg in c("nsec", "xform", "x_scale")) {
    if (arg %in% names(dots)) {
      stop("ecnsec() returns the effect at each draw's own NSEC and has no `",
           arg, "` argument.",
           if (identical(arg, "nsec"))
             " For the effect at a stated concentration, use epx()."
           else "", call. = FALSE)
    }
  }
  if (!forwarded) {
    check_removed_args(dots)
    check_unused_dots(dots, "ecnsec")
  }
}

#' Read and summarise the effect attribute returned by nsec()
#' @param result A posterior vector or a named list of level vectors.
#' @param posterior Whether to return draws.
#' @param prob_vals Summary probabilities.
#' @noRd
ecnsec_from_nsec <- function(result, posterior, prob_vals) {
  if (is.list(result) && is.null(attr(result, "ecnsec_relativeP"))) {
    draws <- lapply(result, function(x) attr(x, "ecnsec_relativeP"))
    if (posterior) return(draws)
    summaries <- lapply(draws, function(x) {
      out <- stats::quantile(x, prob_vals, na.rm = TRUE)
      names(out) <- clean_names(out)
      out
    })
    return(estimate_table(summaries, names(result), "ecnsec"))
  }
  draws <- attr(result, "ecnsec_relativeP")
  if (posterior) return(draws)
  stats::quantile(draws, prob_vals, na.rm = TRUE)
}

#' Summarise an effect censored beyond the original response span
#' @param effect The effect at each draw's NSEC.
#' @param above Draws whose NSEC is above the searched range.
#' @param posterior Whether to return draws.
#' @param prob_vals Summary probabilities.
#' @noRd
ecnsec_range_result <- function(effect, above, posterior, prob_vals) {
  cens <- censoring_record(100, 0, above, rep(FALSE, length(effect)))
  effect[above] <- Inf
  attr(effect, "censored") <- cens
  if (posterior) return(censored_infinite(effect))
  summarise_censored(effect, prob_vals, cens)
}
