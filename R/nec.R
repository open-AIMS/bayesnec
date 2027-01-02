#' Extract the predicted NEC value
#'
#' Returns the no-effect estimate of a fitted model. For a monotone threshold
#' equation (\code{nec3param}, \code{nec4param}, \code{neclin} or
#' \code{necsigm}) this is the no-effect concentration (NEC), the posterior of
#' its \code{nec} parameter. For a hormesis threshold equation
#' (\code{nechorme}, \code{nechorme4}, \code{neclinhorme}, \code{nechormepwr},
#' \code{nechorme4pwr} or \code{nechormepwr01}) it is the
#' no-significant-effect concentration (NSEC) estimated from the fitted curve.
#' A model set returns the mixture of its equations' estimates in proportion
#' to their model weights, with the NSEC for a smooth equation, and a single
#' fit of a smooth equation is refused.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}.
#' @param posterior A \code{\link[base]{logical}} value. \code{TRUE} returns
#' the estimate of every posterior draw, and \code{FALSE} (the default) the
#' summary given by \code{prob_vals}.
#' @param xform \code{NULL} or \code{identity} leaves the estimate on
#' \code{x_scale}. Any other function is applied to the estimate on the
#' selected scale. With an inline predictor transformation, a function on
#' the default recorded scale gives a warning; see Details of
#' \code{\link{nec}}.
#' @param x_scale \code{"recorded"} (the default) returns the predictor on
#' its recorded scale. \code{"fitted"} returns it on the scale fitted by
#' \code{crf()}. The scales differ only where \code{crf()} transforms the
#' predictor inline.
#' @param prob_vals A vector indicating the probability values over which to
#' return the estimated NEC value. Defaults to 0.5 (median) and 0.025 and
#' 0.975 (95 percent credible intervals).
#' @param pool How the estimates of observed group levels are combined, as
#' for \code{\link{nsec}}: `"none"`, `"mixture"` or `"mean_estimate"`.
#' `"mean_curve"` is refused, because a sampled \code{nec} parameter has no
#' curve to average. A joint fit defaults to `"none"`, and other fits with a
#' group term whose levels span more than one concentration default to
#' `"mixture"`.
#' @param extrapolate The bound beyond which the estimate is treated as
#' censored. \code{FALSE}, the default, censors at the prediction grid stored
#' with the fit. \code{TRUE} removes the bound at both ends. A single number
#' is an upper limit, and a pair of numbers is a lower and an upper limit, in
#' that order. See the \emph{Extrapolation} section of \code{\link{nec}}.
#' @param ... Further arguments. \code{sig_val}, \code{resolution} and
#' \code{x_range} are passed to \code{\link{nsec}} where the estimate of an
#' observed group level is calculated from its curve. Unless supplied,
#' \code{sig_val} and \code{resolution} are those recorded at fitting,
#' including for the equations of a model set and for hurdle components.
#' A single fit or model set also uses its recorded \code{x_range} by
#' default. In a factorised hurdle fit each level uses its own tested range
#' unless the caller supplies \code{x_range}.
#' When a finite \code{extrapolate} limit requires a curve to be evaluated
#' again, \code{sig_val} and \code{resolution} are also passed to
#' \code{\link{nsec}}. Otherwise \code{nec} returns the estimate stored
#' when the model was fitted, and a message names the arguments it did not
#' use. Where the levels of an observed group term are estimated from the
#' sampled \code{nec} parameter, they are not used and no message names them.
#' Any other argument is refused.
#' @param no_effect For a \code{\link{bayesnecjointfit}} only, a
#' \code{\link[base]{logical}} value. \code{FALSE}, the default, returns
#' \code{NA} for a level fitted with a smooth equation, which has no
#' \code{nec} parameter, and \code{TRUE} returns the NSEC of its fitted curve.
#' A level fitted with a monotone threshold equation returns its sampled NEC,
#' and one fitted with a hormesis threshold equation the NSEC of its curve,
#' under either value. The \code{ne_type} column labels every estimate. The
#' other classes refuse this argument.
#'
#' @seealso \code{\link{bnec}}, \code{\link{nsec}}, \code{\link{summary}}
#'
#' @details In a monotone threshold equation, the \code{nec} parameter is the
#' highest concentration at which the fitted response is still at its control
#' level (Fox 2010).
#'
#' In a hormesis threshold equation, the \code{nec} parameter is the
#' concentration at which the decline term starts. The fitted response there
#' can be above the control, and the curve can continue to rise beyond it, so
#' the parameter is not a no-effect concentration. The NSEC that \code{nec}
#' returns instead (see \code{\link{nsec}}) extends the NSEC of Fisher and Fox
#' (2023) to a hormetic curve. The \code{nec} parameter is available from
#' \code{\link{curve_params}}.
#'
#' The type of estimate therefore depends on the class of the fit and on its
#' equations, following Fisher et al. (2023):
#'
#' \itemize{
#'   \item For a \code{\link{bayesnecfit}} with a monotone threshold equation,
#'     the NEC: the posterior of the \code{nec} parameter.
#'   \item For a \code{\link{bayesnecfit}} with a hormesis threshold equation,
#'     the NSEC. It is calculated when the model is fitted, with the
#'     \code{sig_val} given to \code{\link{bnec}}, on the grid of
#'     \code{resolution} points stored with the fit, 500 by default, which is
#'     also the default of \code{\link{nsec}}. A fit given another
#'     \code{resolution}, including one saved by an earlier version of
#'     \pkg{bayesnec} on 1000 points, contains draws calculated on that grid,
#'     and \code{\link{nsec}} at its default can then differ from them in the
#'     last digits.
#'   \item For a \code{\link{bayesnecfit}} with a smooth (ECx-type) equation,
#'     which has no \code{nec} parameter, an error. Use \code{\link{nsec}} for
#'     its no-effect estimate.
#'   \item For a \code{\link{bayesmanecfit}}, a mixture of the NEC draws of
#'     its monotone threshold equations and the NSEC draws of its other
#'     equations, in proportion to the model weights, with a message where the
#'     set includes any of those other equations. A set that mixes the two is
#'     labelled N(S)EC, and is not an NEC.
#'   \item For a \code{\link{bayesnecjointfit}}, a
#'     \code{\link[base]{data.frame}} with one row per level of the grouping
#'     factor, the equation fitted at that level in a \code{model} column and
#'     the type of the estimate (see \code{no_effect}) in an \code{ne_type}
#'     column. Where every level has a smooth equation and
#'     \code{no_effect = FALSE}, \code{nec} stops, and pooling levels of which
#'     any has a smooth equation requires \code{no_effect = TRUE}.
#'   \item For a \code{\link{bayesnecgroupfit}}, a
#'     \code{\link[base]{data.frame}} with one row per level, each estimated
#'     as for the fit of that level. A level fitted with a single smooth
#'     equation has no \code{nec} parameter, and its row is \code{NA}; a
#'     message names those levels. Where every level is of that kind, or with
#'     \code{pool} other than \code{"none"} where any is, \code{nec} stops. A
#'     level fitted with a model set always has an estimate.
#' }
#'
#' For a joint two-block fit, such as \code{family = "hurdle_gamma"},
#' \code{nec} returns one estimate combining the two blocks and refuses
#' \code{dpar}. Use \code{\link{nsec}} or \code{\link{ecx}} with \code{dpar}
#' for a single block.
#'
#' Attribute \code{"toxicity_estimate"} is \code{"nec"}, \code{"nsec"} or
#' \code{"n(s)ec"}, and is printed with the estimate. For observed levels
#' of a model set, the attribute describes the draws that contribute to
#' the estimate. The label in \code{\link{summary}} describes all fitted
#' equations and both blocks of a two-block fit. The labels can differ
#' when an equation contributes no draws or a smooth survival block
#' requires the NSEC of the combined curve. Use \code{\link{nsec}} for an
#' NSEC from every equation.
#'
#' Under a fitted group term whose levels span more than one concentration,
#' the estimate is calculated for each observed level, including its
#' deviation on the \code{nec} parameter. The levels are selected and
#' combined as described in Details of \code{\link{nsec}}, which also
#' describes how the levels of a \code{\link{bayesnecjointfit}} are combined.
#'
#' Where \code{crf()} transforms the predictor inline, as in
#' \code{crf(log(concentration))}, a sampled \code{nec} parameter is on the
#' transformed scale, and by default it is returned on the recorded scale
#' through the inverse of the transformation. The inverse is exact for
#' \code{log}, \code{log10}, \code{log2}, \code{log1p}, \code{sqrt} and
#' \code{exp} of the predictor, alone or shifted by a constant, as in
#' \code{log(concentration + 1)}. For any other transformation it is
#' calculated by linear interpolation on the prediction grid, and a draw
#' beyond that grid that is not censored is an error naming the remedy.
#' \code{xform = identity} leaves the estimate on the recorded scale. Another
#' function is applied after the inverse, with a warning naming the
#' transformation. Pass \code{x_scale = "fitted"} to apply a function to the
#' fitted-scale estimate.
#'
#' @return A named vector of the quantiles given by \code{prob_vals}, or with
#' \code{posterior = TRUE} the estimate of every posterior draw. A draw beyond
#' the prediction range is censored: it keeps its rank in the summary and is
#' given no value, although a sampled NEC draw has one (see
#' \emph{Extrapolation}). Attribute \code{"censored_summary"} marks the
#' entries of the summary that are bounds and gives the number of draws beyond
#' each end. With
#' \code{posterior = TRUE} a censored draw is \code{Inf} above the range and
#' \code{-Inf} below it, and attribute \code{"censored"} records the bounds.
#' The \emph{Censored draws} section of \code{\link{nsec}} describes the
#' summary of censored draws.
#'
#' Under the default \code{asymptote_observed = TRUE} of \code{\link{bnec}},
#' the \code{nec} prior is bounded at the lowest and highest concentrations
#' tested. Where the data do not place the threshold inside that range, much
#' of the posterior can be near a bound, and a credible limit there is
#' determined by the prior. Where more than 7.5% of the finite draws of a
#' sampled NEC are within the outer 5% of its prior range at either end, a
#' message says so, and attribute \code{"prior_bound_summary"} is a
#' \code{\link[base]{data.frame}} with one row per bounded end. Its columns
#' are the equation (\code{model}), its model weight (\code{wi}),
#' \code{parameter}, \code{side}, the bound on the scale of the returned
#' estimate (\code{bound}) and on the fitted scale (\code{fitted_bound}), and
#' the number (\code{n_near}) and share (\code{share}) of \code{n_draws}
#' finite draws within that 5%. The 5% is of the prior range on the fitted
#' scale, or of the prediction range where only one end is bounded. For a
#' model set there is a row for each equation with a sampled NEC, calculated
#' from that equation's own draws, and \code{attr(, "weighted_share")} gives
#' the share at each end weighted by model weight, to which the 7.5% applies.
#' For a \code{\link{bayesnecgroupfit}} the records of all levels are kept in
#' one table with a \code{level} column, and \code{attr(, "weighted_share")}
#' is a list of those shares named by level, for the levels fitted as a model
#' set. The estimate and its quantiles are unchanged. There is no record for
#' an estimate that is not a sampled NEC, such as the combined estimate of a
#' \code{\link{bayesnechurdlefit}}, for an estimate calculated for each
#' observed level, or with \code{posterior = TRUE} or \code{extrapolate}.
#' \code{\link{curve_params}}
#' gives the same record for every sampled \code{nec} and \code{ec50}
#' parameter, whatever the share.
#'
#' @section Extrapolation:
#' \code{extrapolate} is on the recorded predictor scale, the scale of the
#' data and of \code{x_range} in \code{\link{bnec}} and \code{\link{nsec}},
#' whatever \code{xform} or \code{x_scale} is given. Under
#' \code{crf(log(concentration))} the limit is therefore a concentration and
#' not a log concentration.
#'
#' \code{TRUE} is accepted only where every component of the estimate is a
#' sampled NEC. An NSEC is calculated from a fitted curve, and a curve cannot
#' be evaluated on an infinite grid, so \code{TRUE} is an error naming the
#' finite form wherever any component is an NSEC. This includes a fit or set
#' with a hormesis threshold equation, and the default \code{\link{bnec}}
#' model set, which includes equations of both types. The type of each
#' component is the type recorded with the fit, from which
#' \code{\link{summary}} also takes its label.
#'
#' A finite limit applies to both types. Sampled NEC draws are compared with
#' it directly, because every draw has a value. The components calculated from
#' a curve are evaluated again by \code{\link{nsec}}, with its
#' \code{extrapolate} argument, on the stored prediction grid with points added
#' at the same spacing out to the limit. This uses the stored fit, without
#' refitting, and its run time increases with the number of grid points. It
#' uses the \code{sig_val} the fit was built with unless \code{sig_val} is
#' given, and the number of grid points the fit stored unless
#' \code{resolution} is given, and its results can differ in the last digits
#' from the stored summary.
#'
#' A limit equal to the current bounds, and any limit on a fit with no draw
#' beyond either end, return what \code{extrapolate = FALSE} returns. A fit
#' saved by an earlier release of \pkg{bayesnec} records no draws beyond the
#' range, so \code{extrapolate} has no effect on it; refit it, or rebuild the
#' set with \code{\link{amend}}. A limit inside the prediction range is an
#' error; narrow the range with \code{x_range} where the fit or the estimate
#' is built instead.
#'
#' Where the \code{nec} prior stored with the fit is bounded at the prediction
#' range, the posterior has no draw beyond the bound, and a wider limit
#' returns the same truncated posterior; where the call evaluates a curve
#' again, a message gives the bound. The default prior is bounded at the
#' highest concentration tested under the default
#' \code{asymptote_observed = TRUE} of \code{\link{bnec}}, so for a sampled
#' NEC a limit above that concentration has an effect only for a fit made with
#' \code{asymptote_observed = FALSE} or with a user prior with a wider bound.
#' The lower bound, at the lowest concentration tested, applies under both
#' settings. A component calculated from a curve is measured from the control,
#' so a lower limit below the control concentration does not extend its
#' search, and a message says that the search begins at the control.
#'
#' @references
#' Fisher R, Fox DR (2023). Introducing the no significant effect concentration
#' (NSEC). Environmental Toxicology and Chemistry, 42(9), 2019–2028.
#' doi: 10.1002/etc.5610.
#'
#' Fisher R, Fox DR, Negri AP, van Dam J, Flores F, Koppel D (2023). Methods for
#' estimating no-effect toxicity concentrations in ecotoxicology. Integrated
#' Environmental Assessment and Management. doi: 10.1002/ieam.4809.
#'
#' Fox DR (2010). A Bayesian Approach for Determining the No Effect
#' Concentration and Hazardous Concentration in Ecotoxicology. Ecotoxicology
#' and Environmental Safety, 73(2), 123–131. doi: 10.1016/j.ecoenv.2009.09.012.
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' nec(manec_example)
#'
#' @export
# no_effect follows `...` so that it appears in \usage, although only one class
# uses it. The other methods take it through `...` and refuse it.
nec <- function(object, posterior = FALSE, xform = NULL, x_scale = c("recorded", "fitted"),
                prob_vals = c(0.5, 0.025, 0.975), extrapolate = FALSE, ...,
                no_effect = FALSE, pool = NULL) {
  UseMethod("nec")
}


#' @inheritParams nec
#'
#' @param object An object of class \code{\link{bayesnecfit}} returned by
#' \code{\link{bnec}}.
#'
#' @inherit nec seealso return examples
#' 
#' @importFrom stats quantile
#' @importFrom chk chk_flag
#'
#' @noRd
#'
#' @export
nec.bayesnecfit <- function(object, posterior = FALSE, xform = NULL,
                            x_scale = c("recorded", "fitted"),
                            prob_vals = c(0.5, 0.025, 0.975),
                            extrapolate = FALSE, ..., pool = NULL) {
  check_component_arg(list(...), object)
  check_nec_no_dpar(list(...))
  check_no_effect_arg(list(...), object)
  check_removed_args(list(...))
  check_unused_dots(list(...), "nec", nec_curve_args)
  chk_flag(posterior)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 | prob_vals[1] < prob_vals[2] |
      prob_vals[1] > prob_vals[3] | prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.")
  }
  if (!is.null(pool)) validate_pool(pool, "nec")
  # Test for a nec parameter, not for "ecx" in the equation name: an equation
  # named without that prefix would otherwise return an NSEC as a NEC.
  if (!has_nec_parameter(object$model, object$fit)) {
    stop("nec() is not defined for ", object$model, ", which has no nec ",
         "parameter. Use nsec() for its no-effect estimate, read off the ",
         "fitted curve.", call. = FALSE)
  }
  if (is.null(object$observed_group)) {
    level_spec <- observed_level_spec(object)
    if (!is.null(level_spec)) {
      args <- level_curve_args(object, list(...))
      return(estimate_observed_levels(
        object, level_spec, "nec",
        function(level, control_value, range_override) {
          if (!level_samples_nec(object)) {
            nsec(level, sig_val = args$sig_val,
                 resolution = args$resolution, x_range = args$x_range,
                 posterior = TRUE, xform = xform, x_scale = x_scale, prob_vals = prob_vals,
                 extrapolate = extrapolate, pool = "none")
          } else {
            nec(level, posterior = TRUE, xform = xform, x_scale = x_scale,
                prob_vals = prob_vals, extrapolate = extrapolate,
                pool = "none")
          }
        },
        pool, posterior, prob_vals
      ))
    }
  }
  warn_stale_ne_type(object)
  necfit_ne(object, posterior = posterior, xform = xform,
            prob_vals = prob_vals, extrapolate = extrapolate, ...)
}

#' The no-effect estimate of one fit, whatever its equation
#'
#' The body of \code{nec.bayesnecfit()} after its argument checks. It does not
#' refuse an equation that has no \code{nec} parameter, and returns that
#' equation's stored NSEC draws instead. A hurdle component fitted to one
#' smooth equation is read through here; \code{nec()} on such a fit alone
#' still refuses.
#'
#' @inheritParams nec
#' @param object A \code{\link{bayesnecfit}}.
#'
#' @return As \code{\link{nec}}.
#' @noRd
necfit_ne <- function(object, posterior = FALSE, xform = NULL,
                      prob_vals = c(0.5, 0.025, 0.975), extrapolate = FALSE,
                      ...) {
  nec_out <- object$ne_posterior
  # The default returns the stored posterior and record untouched. The bounds
  # are the stored prediction grid, the value the record and ecx() censor at.
  # ne_grid_bounds() is passed unevaluated: under the default,
  # extrapolate_limits() returns before evaluating it, so a fit with no stored
  # grid raises nothing.
  lims <- extrapolate_limits(extrapolate, ne_grid_bounds(object),
                             necfit_ne_type(object), object$model)
  report_unused_curve_args(list(...), re_evaluated = !is.null(lims))
  if (!is.null(lims)) {
    dots <- list(...)
    bounds <- ne_grid_bounds(object)
    nec_out <- extrapolated_necfit_ne(
      object, lims, bounds,
      sig_val = if (is.null(dots$sig_val)) {
        recorded_expand_args(list(object))$sig_val
      } else {
        dots$sig_val
      },
      resolution = if (is.null(dots$resolution)) {
        stored_resolution(object)
      } else {
        dots$resolution
      }
    )
  }
  # Read the label before xform, which need not keep attributes. It says
  # whether the bounds are the prediction range or limits the caller named.
  range_label <- censoring_range_label(nec_out)
  attr(nec_out, "extrapolated") <- NULL
  # Read the record expand_nec() wrote rather than derive one, so that this
  # reports the same censoring as summary().
  cens <- attr(nec_out, "censored")
  map <- recorded_xform(object, xform, extrapolate)
  nec_out <- map_draws(nec_out, map, cens, ne_label(object))
  cens <- xform_censoring(cens, map)
  attr(nec_out, "censored") <- cens
  # The stored posterior can hold draws beyond the prediction range: a
  # b_nec_Intercept draw the prior does not confine, or an infinite NSEC draw
  # for a joint fit with a smooth survival block. Such a draw keeps its rank
  # and is given no value, not max(x_vec).
  warn_censored_draws(nec_out, ne_label(object), cens = cens,
                      range_label = range_label)
  nec_estimate <- summarise_censored(unlist(nec_out), prob_vals, cens)
  names(nec_estimate) <- clean_names(nec_estimate)
  label <- ne_estimate_label(fit_ne_types(object))
  attr(nec_estimate, "toxicity_estimate") <- label
  if (!posterior && isFALSE(extrapolate)) {
    # Kept only where the note is given, as censored_summary is kept only where
    # a draw is censored.
    prior_boundary <- flagged_prior_boundary(nec_prior_boundary(object, map))
    attr(nec_estimate, "prior_bound_summary") <- prior_boundary
    report_nec_prior_boundary(prior_boundary, object$model)
  }
  attr(nec_out, "toxicity_estimate") <- label
  if (!posterior) {
    nec_estimate
  } else {
    censored_infinite(nec_out)
  }
}

#' The arguments nec() passes on to nsec() where it reads a curve
#' @noRd
nec_curve_args <- c("sig_val", "resolution", "x_range")

#' Whether an observed level has a sampled no-effect threshold
#'
#' @param object A single fit, including one extracted from a model set.
#' @return A logical value.
#' @noRd
level_samples_nec <- function(object) {
  # Older fits can label a hormesis breakpoint as a NEC. A two-block fit
  # also needs a sampled NEC in the survival block.
  sampled_nec_is_no_effect(object$model, object$fit) &&
    (is.null(object$hurdle) || identical(object$hurdle$ne_type, "NEC"))
}

#' The curve arguments of an NSEC read at an observed level
#'
#' @param object The fitted object whose record supplies the defaults.
#' @param dots The caller's \code{...}, as a \code{\link[base]{list}}.
#'
#' @return A named \code{\link[base]{list}} of \code{sig_val},
#' \code{resolution} and \code{x_range} for \code{\link{nsec}}.
#' @noRd
level_curve_args <- function(object, dots) {
  x_range <- dots$x_range
  if (is.null(x_range) || (length(x_range) == 1L && is.na(x_range))) {
    # A hurdle component arrives as one observed level. Its recorded range
    # can span all plates, so let nsec() use the level's own range.
    x_range <- if (is.null(object$observed_group)) NULL else NA
  }
  recorded_expand_args(list(object), x_range = x_range,
                       resolution = dots$resolution,
                       sig_val = dots$sig_val)[nec_curve_args]
}

#' Say which curve arguments a call to nec() did not use
#'
#' \code{nec()} returns the estimate stored at fitting unless it re-evaluates a
#' curve for a finite \code{extrapolate} limit, which uses \code{sig_val} and
#' \code{resolution} but never \code{x_range}.
#'
#' @param dots \code{list(...)} from the calling method.
#' @param re_evaluated Whether a curve is re-evaluated in this call.
#'
#' @return \code{NULL}, invisibly. Called for the message.
#' @noRd
report_unused_curve_args <- function(dots, re_evaluated) {
  used <- if (re_evaluated) c("sig_val", "resolution") else character()
  unused <- setdiff(intersect(names(dots), nec_curve_args), used)
  if (length(unused) && first_in_call("nec_unused_curve_args")) {
    message("nec() returns the no-effect estimate stored when the model was ",
            "fitted, and did not use ",
            paste0("`", unused, "`", collapse = ", "), ". nsec() reads the ",
            "NSEC of the fitted curve with them.")
  }
  invisible(NULL)
}

#' The no-effect estimate types a fit records
#'
#' @param object A \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}.
#'
#' @return The recorded \code{ne_type}, or for an object saved before that
#' slot existed, the type of each equation's stored draws.
#' @noRd
fit_ne_types <- function(object) {
  label <- object$ne_type
  if (is.character(label) && length(label) == 1) return(label)
  if (inherits(object, "bayesmanecfit")) {
    manec_component_types(object)
  } else {
    necfit_ne_type(object)
  }
}

#' The "toxicity_estimate" attribute of a nec() result
#'
#' @param types The types of the fits or blocks whose draws make up the
#' result: "NEC", "NSEC" or "N(S)EC", or the lower-case labels this returns.
#'
#' @return \code{"nec"} where every draw is a sampled NEC, \code{"nsec"} where
#' every draw is an NSEC, and \code{"n(s)ec"} where the draws mix the two.
#' @noRd
ne_estimate_label <- function(types) {
  types <- unique(toupper(types))
  if (identical(types, "NEC")) return("nec")
  if (identical(types, "NSEC")) return("nsec")
  "n(s)ec"
}

#' @inheritParams nec
#'
#' @param object An object of class \code{\link{bayesmanecfit}} returned by
#' \code{\link{bnec}}.
#'
#' @inherit nec seealso return examples
#' 
#' @importFrom stats quantile
#' @importFrom chk chk_flag
#'
#' @noRd
#'
#' @export
nec.bayesmanecfit <- function(object, posterior = FALSE, xform = NULL,
                              x_scale = c("recorded", "fitted"),
                              prob_vals = c(0.5, 0.025, 0.975),
                              extrapolate = FALSE, ..., pool = NULL) {
  check_component_arg(list(...), object)
  check_nec_no_dpar(list(...))
  check_no_effect_arg(list(...), object)
  check_removed_args(list(...))
  check_unused_dots(list(...), "nec", nec_curve_args)
  chk_flag(posterior)
  xform <- resolve_estimator_xform(object, xform, x_scale)
  if (length(prob_vals) < 3 | prob_vals[1] < prob_vals[2] |
      prob_vals[1] > prob_vals[3] | prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.")
  }
  if (!is.null(pool)) validate_pool(pool, "nec")
  first <- object$mod_fits[[1]]
  if (!is.null(object$observed_group) ||
      (!is.null(first$fit) && !is.null(observed_level_spec(first)))) {
    if (is.null(pool)) pool <- "mixture"
    pool <- validate_pool(pool, "nec")
    args <- level_curve_args(object, list(...))
    # Only the extracted fit identifies both blocks on older model sets.
    kinds <- character()
    per_model <- function(f) {
      if (level_samples_nec(f)) {
        kinds[f$model] <<- "NEC"
        nec(f, posterior = TRUE, xform = xform, x_scale = x_scale, prob_vals = prob_vals,
            extrapolate = extrapolate, pool = pool)
      } else {
        kinds[f$model] <<- "NSEC"
        nsec(f, sig_val = args$sig_val, resolution = args$resolution,
             x_range = args$x_range, posterior = TRUE, xform = xform,
             x_scale = x_scale, prob_vals = prob_vals,
             extrapolate = extrapolate, pool = pool)
      }
    }
    if (identical(pool, "none") && is.null(object$observed_group)) {
      result <- model_set_level_estimates(object, "nec", per_model,
                                          posterior, prob_vals)
      report_manec_ne_type(kinds)
      attr(result, "toxicity_estimate") <- ne_estimate_label(kinds)
      return(result)
    }
    models <- names(object$mod_fits)
    idx <- pull_draw_index(object, models, object$sample_size)
    models <- models[lengths(idx[models]) > 0L]
    parts <- once_level_note(lapply(models, function(m) {
      out <- per_model(pull_equation(object, m))
      subset_draws(out, idx[[m]])
    }))
    draws <- unlist(lapply(parts, as.numeric), use.names = FALSE)
    attr(draws, "censored") <- concat_censoring(
      lapply(parts, attr, "censored"), vapply(parts, length, integer(1)),
      draws
    )
    report_manec_ne_type(kinds)
    label <- ne_estimate_label(kinds)
    attr(draws, "toxicity_estimate") <- label
    if (posterior) return(censored_infinite(draws))
    estimate <- summarise_censored(draws, prob_vals)
    names(estimate) <- clean_names(estimate)
    attr(estimate, "toxicity_estimate") <- label
    return(estimate)
  }
  warn_stale_ne_type(object)
  report_manec_ne_type(manec_component_types(object))
  nec_out <- object$w_ne_posterior
  # Check the limits against every equation, not the set's label: an infinite
  # limit depends on whether each component samples a NEC. As in
  # nec.bayesnecfit(), ne_grid_bounds() is passed unevaluated.
  lims <- extrapolate_limits(extrapolate, ne_grid_bounds(object),
                             manec_ne_types(object), object$success_models)
  report_unused_curve_args(list(...), re_evaluated = !is.null(lims))
  if (!is.null(lims)) {
    dots <- list(...)
    bounds <- ne_grid_bounds(object)
    nec_out <- extrapolated_manec_ne(
      object, lims, bounds,
      sig_val = if (is.null(dots$sig_val)) {
        recorded_expand_args(list(object))$sig_val
      } else {
        dots$sig_val
      },
      resolution = if (is.null(dots$resolution)) {
        stored_resolution(object)
      } else {
        dots$resolution
      }
    )
  }
  range_label <- censoring_range_label(nec_out)
  attr(nec_out, "extrapolated") <- NULL
  # As above. expand_manec() built this record under the mixture's draw index,
  # so its fraction is the censored share of the averaged posterior.
  cens <- attr(nec_out, "censored")
  map <- recorded_xform(object, xform, extrapolate)
  nec_out <- map_draws(nec_out, map, cens, "no-effect estimate")
  cens <- xform_censoring(cens, map)
  attr(nec_out, "censored") <- cens
  # Smooth equations add a second route to censoring: their NSEC draws can be
  # censored even where every threshold equation is inside the range.
  warn_censored_draws(nec_out, ne_label(object), cens = cens,
                      range_label = range_label)
  nec_estimate <- summarise_censored(unlist(nec_out), prob_vals, cens)
  names(nec_estimate) <- clean_names(nec_estimate)
  label <- ne_estimate_label(fit_ne_types(object))
  attr(nec_estimate, "toxicity_estimate") <- label
  if (!posterior && isFALSE(extrapolate)) {
    prior_boundary <- flagged_prior_boundary(nec_prior_boundary(object, map))
    attr(nec_estimate, "prior_bound_summary") <- prior_boundary
    report_nec_prior_boundary(prior_boundary, "model-averaged")
  }
  attr(nec_out, "toxicity_estimate") <- label
  if (!posterior) {
    nec_estimate
  } else {
    censored_infinite(nec_out)
  }
}

#' Whether an equation has a nec parameter
#'
#' Read from the equation's own formula through
#' \code{\link{equation_par_names}}, which needs no fitted
#' \code{\link[brms]{brmsfit}} and so also answers for an object assembled
#' without one, as several tests build. Where the name is no equation, the fit
#' is read as \code{\link{expand_nec}} reads it. Only where neither is
#' available does the \code{"ecx"} substring in the name decide; no fit made by
#' \code{\link{bnec}} reaches that branch. For a two-block fit both readings
#' describe the response block.
#'
#' @param model A \code{\link[base]{character}} naming the equation.
#' @param fit The \code{\link[brms]{brmsfit}}, or \code{NULL}.
#'
#' @return A \code{\link[base]{logical}} of length 1.
#' @noRd
has_nec_parameter <- function(model, fit = NULL) {
  if (is.character(model) && length(model) == 1 && !is.na(model) &&
        model %in% equation_names()) {
    return("nec" %in% equation_par_names(model))
  }
  if (inherits(fit, "brmsfit")) {
    return(!all(is.na(extract_pars("nec", fit))))
  }
  !isTRUE(any(grepl("ecx", model, fixed = TRUE)))
}

#' The hormesis threshold equations
#'
#' @return The names of the equations in both the \code{nec} and the
#' \code{hormesis} groups.
#' @noRd
hormesis_threshold_models <- function() {
  intersect(mod_groups$nec, mod_groups$hormesis)
}

#' Whether the sampled breakpoint is a no-effect concentration
#'
#' A hormesis threshold equation samples a nec parameter where its decline
#' term starts, and the response there can be above the control. Its
#' no-effect estimate is the NSEC instead. Keep this distinct from
#' has_nec_parameter(), which describes the equation.
#'
#' @param model The equation name.
#' @param fit A fitted model, used for an unrecognised equation name.
#'
#' @return TRUE when the no-effect estimate is the sampled nec parameter.
#' @noRd
sampled_nec_is_no_effect <- function(model, fit = NULL) {
  has_nec_parameter(model, fit) &&
    !model %in% hormesis_threshold_models()
}

#' The equations whose stored no-effect estimate is a hormesis breakpoint
#'
#' A fit saved before hormesis threshold equations took the NSEC stores their
#' sampled nec parameter as the no-effect estimate. Such a single fit records
#' \code{ne_type} \code{"NEC"} or none, and such a set records no type for
#' each equation. \code{amend()} rebuilds the estimate.
#'
#' @param object A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}},
#' \code{\link{bayesnechurdlefit}} or \code{\link{bayesnecgroupfit}}.
#'
#' @return A \code{\link[base]{character}} vector of equation names, empty
#' where the object is current.
#' @noRd
stale_ne_models <- function(object) {
  # A level view is built from its parent, which is checked instead.
  if (!is.null(object$observed_group)) return(character())
  if (is_bayesnechurdlefit(object)) {
    return(unique(c(stale_ne_models(object$growth),
                    stale_ne_models(object$survival))))
  }
  if (is_bayesnecgroupfit(object)) {
    return(as.character(unique(unlist(lapply(object$fits, stale_ne_models)))))
  }
  hormesis <- hormesis_threshold_models()
  # The survival block of a two-block fit can hold a hormesis equation too.
  hu_model <- function(part) {
    if (is.null(part$fit) || !is_hurdle_family(part$fit$family)) {
      return(NA_character_)
    }
    identify_dpar_model(part, hurdle_dpar(part$fit$family))
  }
  if (inherits(object, "bayesmanecfit")) {
    models <- names(object$mod_fits)
    stale <- vapply(models, function(m) {
      part <- object$mod_fits[[m]]
      is.null(part$ne_type) &&
        (m %in% hormesis || isTRUE(hu_model(part) %in% hormesis))
    }, logical(1))
    return(models[stale])
  }
  if (!inherits(object, "bayesnecfit") || is.null(object$model)) {
    return(character())
  }
  # The current rule never labels a hormesis response block "NEC", nor a
  # hormesis survival block "nec".
  stale_mu <- isTRUE(object$model %in% hormesis) &&
    (is.null(object$ne_type) || identical(object$ne_type, "NEC"))
  stale_hu <- identical(object$hurdle$hu_ne_type, "nec") &&
    isTRUE(hu_model(object) %in% hormesis)
  if (stale_mu || stale_hu) object$model else character()
}

#' Whether a saved fit needs its no-effect estimate rebuilt
#'
#' @inheritParams stale_ne_models
#' @return A logical value.
#' @noRd
needs_ne_rebuild <- function(object) {
  length(stale_ne_models(object)) > 0
}

#' Warn when a saved fit stores a hormesis breakpoint as its no-effect estimate
#'
#' The warning has class \code{bayesnec_stale_ne}, so that a method which
#' warns once can muffle the same warning from the methods it calls.
#'
#' @inheritParams stale_ne_models
#' @return Invisible NULL.
#' @noRd
warn_stale_ne_type <- function(object) {
  models <- stale_ne_models(object)
  if (!length(models)) return(invisible(NULL))
  warning(warningCondition(
    paste0("This fit was saved before bayesnec reported the NSEC of a ",
           "hormesis threshold equation as its no-effect estimate. The ",
           "stored estimate for ", paste(models, collapse = ", "), " is the ",
           "nec parameter, where the decline term starts, and the response ",
           "there can be above the control. Rebuild the estimate with ",
           "amend(x)."),
    class = "bayesnec_stale_ne"
  ))
  invisible(NULL)
}

#' Evaluate an expression without the stale no-effect warning
#'
#' @param expr An expression.
#' @return The value of \code{expr}.
#' @noRd
without_stale_ne_warning <- function(expr) {
  withCallingHandlers(
    expr,
    bayesnec_stale_ne = function(w) invokeRestart("muffleWarning")
  )
}

#' Raise the stale no-effect warning once for a call over several fits
#'
#' Muffles the warning from each fit \code{expr} reads and, where any was
#' raised, warns once for \code{object} after \code{expr} returns.
#'
#' @param object The object the call was made on.
#' @param expr An expression.
#' @return The value of \code{expr}.
#' @noRd
once_stale_ne_warning <- function(object, expr) {
  seen <- FALSE
  out <- withCallingHandlers(
    expr,
    bayesnec_stale_ne = function(w) {
      seen <<- TRUE
      invokeRestart("muffleWarning")
    }
  )
  if (seen) warn_stale_ne_type(object)
  out
}

#' Name the no-effect mixture returned by nec()
#'
#' @param kinds The no-effect type of each equation: \code{"NEC"},
#' \code{"NSEC"} or \code{"N(S)EC"}.
#'
#' @return NULL, invisibly.
#' @noRd
report_manec_ne_type <- function(kinds) {
  if (all(kinds == "NEC")) return(invisible(NULL))
  if (all(kinds == "NSEC")) {
    message("All draws in this model average are curve-read NSEC estimates.",
            " See ?nec.")
  } else {
    message("This bayesmanecfit combines sampled NEC and curve-read NSEC",
            " draws, so the returned estimate is the model-averaged N(S)EC.",
            " See ?nec.")
  }
  invisible(NULL)
}
