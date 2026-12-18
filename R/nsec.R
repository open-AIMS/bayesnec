#' Extract the predicted NSEC value
#'
#' Estimates the no-significant-effect concentration (NSEC) of Fisher and Fox
#' (2023): the concentration at which the fitted mean response falls below the
#' \code{sig_val} quantile of the posterior of the mean response at the
#' control.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}.
#' @param sig_val The probability of the quantile of the control posterior
#' used as the NSEC reference. Unless supplied, it is the value recorded in the
#' fitted object, or 0.01 where the object records none. Under
#' \code{pool = "mean_curve"} it must be supplied where the levels were fitted
#' with different values.
#' @param resolution The number of predictor values in the grid on which the
#' curve is evaluated, 500 by default. The crossing is located by linear
#' interpolation between the two grid values either side of it, so the
#' estimate is not restricted to grid values. A finer grid can change it
#' slightly and takes longer to compute. With an inline predictor
#' transformation the grid is evenly spaced on the fitted scale.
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
#' @param pool How the estimates of observed group levels are combined.
#' `"none"` returns an estimate for each level. `"mixture"` gives each
#' posterior draw to one level, in proportion to the levels' numbers of
#' observations, and keeps it at its position, so that draw \emph{i} of the
#' mixture comes from posterior draw \emph{i}. Separate fits with different
#' numbers of draws are instead each sampled over their full posterior.
#' `"mean_estimate"` averages the levels' estimates at each draw, and
#' `"mean_curve"` estimates from their weighted mean curve. A joint fit
#' defaults to `"none"`, and other fits with a group term whose levels span
#' more than one concentration default to `"mixture"`.
#' @param x_control `"own"` uses each level's control concentration recorded
#' at fitting, or its lowest observed concentration where none was recorded.
#' `"shared"` uses the lowest control across levels, and a single finite
#' number sets the control concentration directly. A control below a level's
#' observations extrapolates its curve, and gives a warning unless it is the
#' control recorded at fitting. The result's \code{x_control} attribute
#' records the control of each level.
#' @param prob_vals A vector indicating the probability values over which to
#' return the estimated NSEC value. Defaults to 0.5 (median) and 0.025 and
#' 0.975 (95 percent credible intervals).
#' @param extrapolate The bound beyond which the estimate is treated as
#' censored. \code{FALSE}, the default, censors at the ends of the prediction
#' grid. A single number is an upper limit, and a pair of numbers is a lower
#' and an upper limit, in that order; points are added to the grid at its own
#' spacing out to the limit. \code{TRUE} is refused. See the
#' \emph{Extrapolation} section of \code{\link{nsec}}.
#' @param dpar For a joint two-block fit only (\code{family = "hurdle_gamma"},
#' \code{"zero_inflated_beta"}, \code{"hurdle_poisson"} or
#' \code{"hurdle_negbinomial"}), the parameter block to use: \code{"mu"} for
#' the response block, or \code{"hu"} (\code{"zi"} for the zero-inflated
#' families) for survival. \code{NULL}, the default, uses the expected
#' positive response multiplied by \code{1 - hu} (or \code{1 - zi}). The
#' positive response is
#' \code{mu} for the continuous families and \code{E[Y | Y > 0]} for the
#' count families, and \code{"mu"} is converted to \code{E[Y | Y > 0]} for
#' the count families so that it matches the growth component of
#' \code{\link{bnec_hurdle}}. The zero-probability block is converted to
#' survival before the NSEC is calculated, so that its curve declines. A
#' \code{\link{bayesnechurdlefit}} from \code{\link{bnec_hurdle}} takes
#' \code{which} instead, and supplying \code{dpar} to it is an error, as is
#' supplying \code{which} to any other class.
#' @param ... Further arguments to pass to class specific methods. A method
#' refuses any argument it does not use.
#' @param posterior A \code{\link[base]{logical}} value. \code{TRUE} returns
#' the NSEC of every posterior draw, and \code{FALSE} (the default) the
#' summary given by \code{prob_vals}.
#'
#' @details The control is the predicted mean response at the control
#' concentration chosen by \code{x_control}: by default the \code{x_control}
#' given to \code{\link{bnec}}, or otherwise the lowest concentration in the
#' data. The reference is the
#' \code{sig_val} quantile of the posterior of the control. The NSEC of a
#' posterior draw is the first concentration at or above the control at which
#' its curve falls below the reference, interpolated between grid values. The
#' same reference applies to a hormetic curve, which falls below it on its
#' declining limb. For a hormesis threshold equation, \code{\link{nec}}
#' returns this NSEC as its no-effect estimate, and the equation's \code{nec}
#' parameter, the concentration at which its decline term starts, is
#' available from \code{\link{curve_params}}.
#'
#' Because the reference is a quantile of the control posterior, some draws
#' start at or below it. Such a draw takes its first later crossing, if it has
#' one. Otherwise its NSEC is the control concentration, unless its curve
#' first rises and later exceeds the reference; that curve has no decline
#' within the grid, and the draw is censored above it. Where this rule gives
#' the control concentration, Fisher and Fox (2023) give zero, by
#' extrapolating the curve below the data, so the two agree where the control
#' concentration is 0 and the predictor is not transformed. The search starts
#' at the control, so an \code{x_range}
#' extending below the data does not give an estimate below the control.
#' Where \code{x_range} begins above the control, a draw whose control is
#' above the reference but whose curve is at or below it at the first grid
#' value is censored below the grid. A draw whose control is at or below the
#' reference and that has no later crossing takes the control concentration,
#' below \code{x_range}, and is not censored.
#'
#' A draw whose curve does not fall below the reference within the grid is
#' censored above it. A warning gives the number of draws censored at each
#' end, and the \emph{Censored draws} section describes how they are returned
#' and summarised. A wider \code{x_range}, or \code{extrapolate}, estimates a
#' censored draw from the curve beyond the data.
#'
#' Attribute \code{ecnsec_relativeP} is the percentage effect at the NSEC: the
#' decline from the control towards zero, as \code{\link{ecx}} measures it
#' under \code{type = "absolute"}, and the quantity \code{\link{ecnsec}}
#' returns under the same options. It is zero where the NSEC is the control
#' concentration, and negative where a draw's control is below the reference
#' and its NSEC is a later crossing, at which the response is above that
#' draw's control.
#'
#' Where \code{crf()} transforms the predictor inline, as in
#' \code{crf(log(concentration))}, the curve is evaluated on a grid evenly
#' spaced on the fitted scale. The crossing is interpolated there and returned
#' on the recorded scale through the inverse of the transformation, or on the
#' fitted scale with \code{x_scale = "fitted"}. A supplied \code{xform} is
#' applied after \code{x_scale} selects the scale; on the default recorded
#' scale it gives a warning naming the inverse already applied. Where a
#' transformed end of the range is infinite, as at \code{log(0)}, the grid is
#' evenly spaced on the recorded scale instead.
#'
#' Where the fit has a group term whose levels span more than one
#' concentration, the control and the curve are predicted for each observed
#' level, including its group deviations. Group terms whose levels each occur
#' at a single concentration are set to zero. A level of a spanning term
#' observed at only one concentration is excluded from the estimate, with a
#' message naming it. By default the remaining levels are combined as a
#' mixture weighted by their numbers of observations, and
#' \code{pool = "none"} returns them separately. A grouped or joint fit
#' already separates its levels and defaults to \code{pool = "none"}.
#'
#' On a \code{\link{bayesnecjointfit}}, the estimate for each level of the
#' refit is mixed over that level's own observed group levels. A group term
#' whose values occur in the data of more than one level, such as a batch in
#' which two levels were both tested, takes the same value for every level at
#' each posterior draw, as often as their numbers of observations on that term
#' allow. Terms they do not share are chosen for each level independently. The
#' levels can therefore be compared draw by draw, as
#' \code{\link{compare_posterior}} does.
#'
#' @seealso \code{\link{epx}}, \code{\link{bnec}}, \code{\link{bnec_hurdle}}, \code{\link{ecx}}
#'
#' @return A named vector of the NSEC quantiles given by \code{prob_vals}, or
#' with \code{posterior = TRUE} the NSEC of every posterior draw, with
#' \code{Inf} for a draw censored above the grid and \code{-Inf} for one
#' censored below it. Attribute \code{"censored"} of the draws records the
#' bounds and which draws are censored, and attribute
#' \code{"censored_summary"} of the summary is described under
#' \emph{Censored draws}. Attribute \code{ecnsec_relativeP} gives the
#' percentage effect at the NSEC, summarised in the same way or for every
#' draw, and attributes \code{sig_val}, \code{resolution} and
#' \code{toxicity_estimate} (\code{"nsec"}) are also set. Where group levels
#' are returned separately, the summary is a data frame with one row per
#' level, in which a \code{bound_} column for each quantile contains the marks
#' of \code{"censored_summary"}, and the draws are a list named by level.
#'
#' @section Censored draws:
#' A draw whose curve does not cross the reference within the grid has no
#' NSEC there, and may have none at any concentration. It is not set to the
#' end of the grid, which would treat that value as its estimate. It is
#' censored instead: with \code{posterior = TRUE} it is \code{Inf} above the
#' grid and \code{-Inf} below it, so that \code{sort()} and \code{quantile()}
#' keep it in its rank order. In the summary it keeps its rank and is given
#' no value, so an entry that falls among censored draws is given as the end
#' of the grid. Attribute \code{"censored_summary"} marks such an entry
#' with \code{">="} or \code{"<="}, and gives the number of draws beyond each
#' end and the ends themselves.
#'
#' Without censored draws, the summary is \code{\link[stats]{quantile}} with
#' its default type 7, which interpolates between two adjacent draws. Once any
#' draw is censored, every entry is an order statistic (type 1), because an
#' interpolation that uses a censored draw has no value. Every entry therefore
#' changes slightly when the first draw is censored, including entries at the
#' other end of the interval. \code{\link{ecx}} and \code{\link{nec}} summarise
#' censored draws in the same way.
#'
#' @section Extrapolation:
#' \code{extrapolate} is on the recorded predictor scale, the scale of
#' \code{x_range} and of the data, whatever \code{xform} or \code{x_scale} is
#' given. It is not the scale \code{crf()} fits on.
#'
#' \code{TRUE} would remove the bound at both ends, and is refused here for
#' every fit: an NSEC is found by evaluating a curve on a grid, and a grid
#' cannot extend to infinity. A finite limit adds points to the grid at the
#' grid's own spacing and censors at the limit. The points of the original
#' grid are kept, so an estimate within the data is calculated from the same
#' points as without \code{extrapolate}. Widening \code{x_range} to the same
#' limit instead spreads \code{resolution} points over the wider range, so
#' its grid is coarser and its estimates can differ slightly. A limit inside
#' the current range is an error; use \code{x_range} to narrow the range.
#'
#' The current range is \code{x_range} where it is given, at both ends.
#' Otherwise it is the wider of the observed range of the predictor and the
#' prediction grid stored with the fit, and a limit must be beyond both;
#' \code{\link{nec}}, which has no \code{x_range}, uses the stored grid
#' alone. For each observed level of a group term the range is that level's
#' own, from its control to its highest concentration.
#'
#' A lower limit below the control does not extend the search, which begins at
#' the control: a draw already below the reference there has no crossing at a
#' lower concentration. Such a limit is accepted, with a message that the
#' search begins at the control.
#'
#' @references
#' Fisher R, Fox DR (2023). Introducing the no significant effect concentration
#' (NSEC). Environmental Toxicology and Chemistry, 42(9), 2019–2028.
#' doi: 10.1002/etc.5610.
#'
#' @examples
#' \donttest{
#' library(bayesnec)
#'
#' data(manec_example)
#' nsec(manec_example)
#' }
#'
#' @export
# posterior and dpar follow `...` to match the methods and appear in \usage.
nsec <- function(object, sig_val = NULL, resolution = 500,
                 x_range = NA,
                 xform = NULL,
                 x_scale = c("recorded", "fitted"), prob_vals = c(0.5, 0.025, 0.975),
                 extrapolate = FALSE, ...,
                 posterior = FALSE, dpar = NULL, pool = NULL,
                 x_control = "own") {
  UseMethod("nsec")
}

#' @inheritParams nsec
#'
#' @param object An object of class \code{\link{bayesnecfit}} returned by
#' \code{\link{bnec}}.
#' @param posterior A \code{\link[base]{logical}} value indicating if the full
#' posterior sample of calculated NSEC values should be returned instead of
#' just the median and 95 credible intervals.
#'
#' @inherit nsec details seealso return examples
#' 
#' @importFrom stats quantile
#' @importFrom brms as_draws_df posterior_epred
#' @importFrom chk chk_flag
#' 
#' @noRd
#'
#' @export
nsec.bayesnecfit <- function(object, sig_val = NULL, resolution = 500,
                             x_range = NA,
                             xform = NULL,
                             x_scale = c("recorded", "fitted"),
                             prob_vals = c(0.5, 0.025, 0.975),
                             extrapolate = FALSE, ...,
                             posterior = FALSE, dpar = NULL, pool = NULL,
                             x_control = "own") {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_nsec_no_type(list(...))
  check_unused_dots(list(...), "nsec")
  sig_val <- recorded_expand_args(list(object), sig_val = sig_val)$sig_val
  check_sig_val(sig_val)
  check_resolution(resolution)
  chk_flag(posterior)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 | prob_vals[1] < prob_vals[2] |
      prob_vals[1] > prob_vals[3] | prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.")
  }
  if (!is.null(pool)) validate_pool(pool, "nsec")
  if (is.null(object$observed_group)) {
    level_spec <- observed_level_spec(object)
    if (!is.null(level_spec)) {
      return(estimate_observed_levels(
        object, level_spec, "nsec",
        function(level, control_value, range_override) {
          nsec(level, sig_val = sig_val, resolution = resolution,
               x_range = range_override, xform = xform, x_scale = x_scale,
               prob_vals = prob_vals, extrapolate = extrapolate,
               posterior = TRUE, dpar = dpar, pool = "none",
               x_control = control_value)
        },
        pool, posterior, prob_vals, x_control, x_range,
        curve_args = list(sig_val = sig_val, resolution = resolution,
                          xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                          dpar = dpar, extrapolate = extrapolate)
      ))
    }
  }
  prepared <- if (is.null(object$batched_prediction)) {
    prepare_estimator_curve(object, "nsec", resolution, x_range, x_control,
                            extrapolate)
  } else {
    object$batched_prediction$prepared
  }
  control_reading <- prepared$control_reading
  newdata_list <- prepared$newdata_list
  # dpar selects one block of a two-block fit, as in ecx(). NULL gives the
  # positive-part mean times (1 - hu) for a two-block family, and the mean
  # curve otherwise. The zero-probability block is inverted to survival first,
  # so that the NSEC is read off a declining curve.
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
  # Read the control at the control concentration, not the first grid column,
  # so that x_range does not change the reference.
  control <- prediction$control
  reference <- quantile(control, sig_val)
  control_axis <- if (is.null(axis)) control_reading$value else
    axis$at(control_reading$value)
  nsec_out <- nsec_from_posterior(p_samples, reference, x_vec,
                                  control_axis,
                                  control)
  at_control <- attr(nsec_out, "at_control")
  ecnsecP <- as.numeric((control - reference) / control * 100)
  ecnsecP[at_control] <- 0
  ecnsec <- quantile(ecnsecP, probs = prob_vals, na.rm = TRUE)
  # Draws above and below the range return NA for opposite reasons, so each
  # class has its own warning. Count them before the transformations below,
  # which need not keep the attributes.
  below <- attr(nsec_out, "below_range")
  n_below <- sum(below)
  searched_from <- attr(nsec_out, "x_searched_from")
  above <- is.na(nsec_out) & !below
  n_above <- sum(above)
  # Build the censoring record here, since x_range may differ from the fit's
  # grid. Its lower bound is where the search started, not min(x_vec): they
  # differ wherever the grid reaches below the control. It is built on the
  # recorded scale and remapped, which swaps the ends under a decreasing crf().
  cens <- censoring_record(max(x_vec), searched_from, above, below)
  if (!is.null(axis)) {
    nsec_out <- map_draws(nsec_out, axis$map, cens, "NSEC")
    if (is.null(xform)) nsec_out[at_control] <- control_reading$value
    cens <- xform_censoring(cens, axis$map)
  } else if (!returns_recorded(object, xform)) {
    to_fitted <- function(value) {
      sub_x_transformation(value, object$bayesnecformula)
    }
    nsec_out <- to_fitted(nsec_out)
    cens <- xform_censoring(cens, to_fitted)
    # Apply xform to the censoring bounds as well, so that the warnings report
    # them on the caller's scale.
    if (!is.null(xform)) {
      nsec_out <- xform(nsec_out)
      cens <- xform_censoring(cens, xform)
    }
  }
  # Take each end from the record's own flag, so that a decreasing crf() or
  # xform names the end each set of draws actually lies beyond.
  if (n_above > 0) {
    warning("The ", object$model, " curve does not fall below the control's ",
            sig_val, " quantile anywhere in the predictor range for ",
            n_above, " of ", length(nsec_out), " draws. The NSEC is censored ",
            "at ", signif(censored_end(cens, "above"), 3),
            ": those draws keep their rank in the summary and are given no ",
            "value.", call. = FALSE)
  }
  if (n_below > 0) {
    below_at <- signif(censored_end(cens, "below"), 3)
    warning("The ", object$model, " curve falls below the control's ", sig_val,
            " quantile before ", below_at, ", the lowest concentration in the ",
            "prediction range, for ", n_below, " of ", length(nsec_out),
            " draws. The NSEC is censored at ", below_at,
            ", which this x_range does not cover.", call. = FALSE)
  }
  # Drop the attributes nsec_from_posterior() left for the warnings, which the
  # transformation keeps. The censoring record replaces them.
  attr(nsec_out, "n_below_range") <- NULL
  attr(nsec_out, "below_range") <- NULL
  attr(nsec_out, "at_control") <- NULL
  attr(nsec_out, "x_searched_from") <- NULL
  attr(nsec_out, "censored") <- cens
  nsec_estimate <- summarise_censored(unlist(nsec_out), prob_vals, cens)
  names(nsec_estimate) <- clean_names(nsec_estimate)
  attr(nsec_estimate, "resolution") <- resolution
  attr(nsec_out, "resolution") <- resolution
  attr(nsec_estimate, "sig_val") <- sig_val
  attr(nsec_out, "sig_val") <- sig_val
  attr(nsec_estimate, "toxicity_estimate") <- "nsec"
  attr(nsec_out, "toxicity_estimate") <-  "nsec"
  attr(nsec_estimate, "ecnsec_relativeP") <- ecnsec
  attr(nsec_out, "ecnsec_relativeP") <-  ecnsecP
  if (!posterior) {
    nsec_estimate
  } else {
    censored_infinite(nsec_out)
  }
}

#' @inheritParams nsec
#'
#' @param object An object of class \code{\link{bayesmanecfit}} returned by
#' \code{\link{bnec}}.
#' @param posterior A \code{\link[base]{logical}} value indicating if the full
#' posterior sample of calculated NSEC values should be returned instead of
#' just the median and 95 credible intervals.
#'
#' @inherit nsec details seealso return examples
#' 
#' @importFrom stats quantile
#'
#' @noRd
#'
#' @export
nsec.bayesmanecfit <- function(object, sig_val = NULL, resolution = 500,
                               x_range = NA,
                               xform = NULL,
                               x_scale = c("recorded", "fitted"),
                               prob_vals = c(0.5, 0.025, 0.975),
                               extrapolate = FALSE, ...,
                               posterior = FALSE, dpar = NULL, pool = NULL,
                               x_control = "own") {
  check_component_arg(list(...), object)
  check_removed_args(list(...))
  check_nsec_no_type(list(...))
  check_unused_dots(list(...), "nsec")
  sig_val <- recorded_expand_args(list(object), sig_val = sig_val)$sig_val
  check_sig_val(sig_val)
  check_resolution(resolution)
  chk_flag(posterior)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (!is.null(pool)) validate_pool(pool, "nsec")
  x_control <- model_set_control(object, x_control)
  first <- object$mod_fits[[1]]
  finish <- model_set_control_recorder(first, x_control)
  if (identical(pool, "none") &&
      !is.null(observed_level_spec(first))) {
    return(finish(model_set_level_estimates(
      object, "nsec",
      function(f) nsec(f, sig_val = sig_val, resolution = resolution,
                       x_range = x_range, xform = xform, x_scale = x_scale,
                       prob_vals = prob_vals, extrapolate = extrapolate,
                       posterior = TRUE, dpar = dpar, pool = "none",
                       x_control = x_control),
      posterior, prob_vals
    )))
  }
  # Refuse a bad limit once for the set. Each equation reads the limit as
  # given, and once_level_note() below prints its lower-limit message once.
  curve_extrapolate_limits(extrapolate, object, x_range, x_control, "NSEC")
  sample_size <- object$sample_size
  # Use the weighted draw index the rest of the object uses, not a fresh
  # sample(): the estimate is then the same on every call, and each NSEC and
  # its ecnsec come from the same draw.
  draw_index <- pull_draw_index(object, names(object$mod_fits), sample_size)
  # A closure passes every argument by name. Positional dispatch through
  # sapply() would drop any argument it did not list, dpar included.
  sample_nsec <- function(x) {
    mod <- names(object$mod_fits)[x]
    target <- pull_equation(object, mod)
    out <- nsec(target, sig_val = sig_val, resolution = resolution,
                x_range = x_range, xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                extrapolate = extrapolate,
                posterior = TRUE, dpar = dpar, pool = pool,
                x_control = x_control)
    idx <- draw_index[[mod]]
    sample_out <- out[idx]
    attr(sample_out, "ecnsec_relativeP") <-
      attributes(out)$ecnsec_relativeP[idx]
    # Subsetting drops the censoring record, so rebuild it for these draws.
    # Otherwise a fit and its one-equation average would report differently.
    attr(sample_out, "censored") <-
      subset_censoring(attr(out, "censored"), idx)
    sample_out
  }
  to_iter <- unname(which(lengths(draw_index[names(object$mod_fits)]) > 0L))
  nsec_out <- once_level_note(lapply(to_iter, sample_nsec))
  ecnsecP <- unlist(lapply(nsec_out, 
                    FUN = function(p){attributes(p)$ecnsec_relativeP}))
  ecnsec <- quantile(ecnsecP, probs = prob_vals, na.rm = TRUE)
  cens <- concat_censoring(lapply(nsec_out, attr, "censored"),
                           vapply(nsec_out, length, integer(1)),
                           unlist(lapply(nsec_out, as.numeric)))
  nsec_out <- unlist(lapply(nsec_out, as.numeric))
  attr(nsec_out, "censored") <- cens
  nsec_estimate <- summarise_censored(nsec_out, prob_vals, cens)
  names(nsec_estimate) <- clean_names(nsec_estimate)
  attr(nsec_estimate, "resolution") <- resolution
  attr(nsec_out, "resolution") <- resolution
  attr(nsec_estimate, "sig_val") <- sig_val
  attr(nsec_out, "sig_val") <- sig_val
  attr(nsec_estimate, "toxicity_estimate") <- "nsec"
  attr(nsec_out, "toxicity_estimate") <-  "nsec"
  attr(nsec_estimate, "ecnsec_relativeP") <- ecnsec
  attr(nsec_out, "ecnsec_relativeP") <-  ecnsecP
  if (!posterior) {
    finish(nsec_estimate)
  } else {
    finish(censored_infinite(nsec_out))
  }
}
