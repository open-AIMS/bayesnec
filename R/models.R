#' List the available or fitted equations
#'
#' Lists the concentration–response equations of a fitted object, of a group of
#' equations, or of those suitable for a response range, with the formula and
#' parameters of each.
#'
#' @param object A \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}
#' returned by \code{\link{bnec}}; the name of a group of equations; or a
#' \code{\link[base]{numeric}} vector giving the range of the response (see
#' Details). Where \code{object} and \code{max_pars} are both missing, every
#' group and its equations are listed. Where \code{object} is missing and
#' \code{max_pars} is supplied, the limit is applied to the \code{"all"}
#' group.
#' @param max_pars An optional positive whole number giving the largest number
#' of curve parameters an equation may have.
#'
#' @details The equations are \code{"nec3param"}, \code{"nec4param"},
#' \code{"nechorme"}, \code{"nechorme4"}, \code{"necsigm"}, \code{"neclin"},
#' \code{"neclinhorme"}, \code{"nechormepwr"}, \code{"nechorme4pwr"},
#' \code{"nechormepwr01"}, \code{"ecxlin"}, \code{"ecxexp"},
#' \code{"ecxsigm"}, \code{"ecx4param"}, \code{"ecxwb1"}, \code{"ecxwb2"},
#' \code{"ecxwb1p3"}, \code{"ecxwb2p3"}, \code{"ecxll5"}, \code{"ecxll4"},
#' \code{"ecxll3"}, \code{"ecxhormebc4"}, \code{"ecxhormebc5"} and
#' \code{"ecxflat"}. \code{\link{show_params}} gives the formula and
#' parameters of one equation, and the article
#' \href{https://open-aims.github.io/bayesnec/articles/example2b.html}{\emph{Model
#' details}} describes each.
#'
#' The groups of equations are:
#'
#' - \code{"all"}: every equation;
#' - \code{"nec"}: the equations with an \code{nec} parameter, whose names
#'   begin \code{nec};
#' - \code{"ecx"}: the equations without an \code{nec} parameter, whose
#'   names begin \code{ecx};
#' - \code{"hormesis"}: the equations with a hormesis term, which allow the
#'   response to rise before it declines;
#' - \code{"decline"}: the equations without a hormesis term, other than
#'   \code{"necsigm"}, which is in neither this group nor
#'   \code{"hormesis"};
#' - \code{"zero_bounded"}: the equations whose fitted mean falls to zero;
#' - \code{"bot_free"}: the equations without a \code{bot} parameter whose
#'   mean changes with concentration, which are the \code{"zero_bounded"}
#'   equations and the linear-decay equations \code{"neclin"},
#'   \code{"neclinhorme"} and \code{"ecxlin"}, whose fitted mean has no lower
#'   bound.
#'
#' A group is a set of curve shapes, not the set of equations suitable for a
#' response. For example, \code{"decline"} includes \code{"neclin"} and
#' \code{"ecxlin"}, which are not suitable for a response bounded at zero.
#' \code{\link{bnec}} drops the unsuitable equations of any set it is given,
#' with a message. To list the equations suitable for a response, pass its
#' range as \code{object}: \code{c(-Inf, Inf)} for a response that can take
#' any value, \code{c(0, 1)} for one bounded on the unit interval, and
#' \code{c(0, Inf)} for one bounded below at zero. A range with a negative
#' lower end is taken as \code{c(-Inf, Inf)}, and any other range with an
#' upper end above 1 and below \code{Inf} is refused. The list is produced by
#' the check that \code{\link{bnec}} applies when it fits, which excludes:
#'
#' - the \code{"zero_bounded"} equations under a \code{log} or \code{logit}
#'   link;
#' - \code{"neclin"}, \code{"neclinhorme"} and \code{"ecxlin"}, which decay
#'   by subtraction, for a response bounded at zero (\code{Gamma},
#'   \code{poisson}, \code{negbinomial} and the zero-inflated count
#'   families) or on the unit interval
#'   (\code{bernoulli}, \code{binomial}, \code{Beta},
#'   \code{beta_binomial}) under the identity link, and from the second block
#'   of a two-block family;
#' - \code{"nechormepwr"} and \code{"nechorme4pwr"} for a response on the
#'   unit interval under the identity link, and from the second block of a
#'   two-block family. Their hormesis term, \code{x^(1 / (1 + exp(slope)))},
#'   has no coefficient and approaches 1 at every positive concentration as
#'   \code{slope} increases, so for any \code{top} above 0 the mean can exceed
#'   1, whatever the range of the predictor. \code{"nechormepwr01"} is the
#'   bounded form for such a response;
#' - \code{"nechormepwr01"}, which is bounded on (0, 1), for a response
#'   bounded at zero under the identity link;
#' - \code{"ecxsigm"}, \code{"necsigm"}, \code{"nechormepwr"} and
#'   \code{"nechorme4pwr"}, which raise the predictor to a fractional power,
#'   where the predictor has a negative value on the scale it is fitted on;
#' - \code{"ecxhormebc5"} where the predictor has a negative value and the
#'   family requires a positive mean under the identity link, because a
#'   valid starting point cannot be found reliably.
#'
#' The last two exclusions depend on the data, so \code{models()} does not
#' apply them to a numeric \code{object}.
#'
#' \code{"ecxflat"} is the constant equation: its mean is its one parameter,
#' \code{top}, at every concentration, and its formula is written
#' \code{top + 0 * atan(x)} so that the fit keeps the predictor. It has no
#' \code{nec} parameter, so its no-effect estimate is an NSEC. No draw of its
#' curve declines to an ECx reference, so every ECx it gives is censored above
#' the upper end of the prediction range, and so is its NSEC in every draw
#' whose level is above the reference. It belongs to the \code{"all"},
#' \code{"ecx"} and \code{"decline"} groups, so a set built from one of them
#' includes it, and in a model average its censored draws are included in the ECx and NSEC
#' in proportion to its weight. \code{\link{bnec}} fits it alone to a
#' bounded response with every observation at one bound.
#'
#' Set \code{max_pars} to keep only the equations with no more than that number
#' of curve parameters. It can be used alone or with a group, a response range
#' or a fitted object, and the result can be passed as the \code{model} of
#' \code{crf()}, as in \code{crf(x, models("decline", max_pars = 3))}.
#'
#' \code{"nec4param"} and \code{"nec3param"} are the models fitted by
#' \code{NEC.4()} and \code{NEC.3()} of the \pkg{drc} package, with the
#' decay rate \code{b} of \pkg{drc} equal to \code{exp(beta)}. The article
#' \emph{Model details} compares the two packages.
#'
#' @return With neither argument, a named \code{\link[base]{list}} of the
#' groups, each a \code{\link[base]{character}} vector of equation names.
#' Otherwise, a \code{\link[base]{list}} named by equation, with the formula
#' of each equation as \code{\link{show_params}} returns it.
#' @examples
#' library(bayesnec)
#' # every group and its equations
#' models()
#' # one equation
#' show_params("nec3param")
#' # a group of equations
#' models("all")
#' # equations suitable for a response on the unit interval
#' models(c(0,1))
#' # equations with at most three curve parameters
#' models(max_pars = 3)
#'
#' @export
models <- function(object, max_pars = NULL) {
  if (!is.null(max_pars) &&
      (!is.numeric(max_pars) || length(max_pars) != 1 || is.na(max_pars) ||
       !is.finite(max_pars) || max_pars < 1 || max_pars != floor(max_pars))) {
    stop("Argument `max_pars` must be a single positive whole number.",
         call. = FALSE)
  }
  if (missing(object) && is.null(max_pars)) {
    return(mod_groups)
  }
  if (missing(object)) {
    use_mods <- mod_groups$all
  } else if (is_bayesnecfit(object)) {
    use_mods <- object$model
  } else if (is_bayesmanecfit(object)) {
    use_mods <- names(object$mod_fits)
  } else if (object[1] %in% names(mod_groups)) {
    # Read names(mod_groups), not a fixed subset, so that every set bnec()
    # accepts is listed.
    use_mods <- mod_groups[[object[1]]]
  } else if (is.numeric(object)) {
    # Ask check_models(), as bnec() does, rather than restate its lists, which
    # drift apart.
    use_mods <- suppressMessages(
      check_models(mod_groups$all, range_to_family(object))
    )
  } else {
    stop("Argument `object` must be a bayesnecfit or bayesmanecfit, one of the",
         " model group names (", paste0("\"", names(mod_groups), "\"",
                                        collapse = ", "),
         "), or a numeric range. See ?models.", call. = FALSE)
  }
  mod_params <- show_params(use_mods)
  names(mod_params) <- use_mods
  if (!is.null(max_pars)) {
    n_pars <- vapply(
      mod_params, function(x) length(names(x$pforms)), integer(1)
    )
    mod_params <- mod_params[n_pars <= max_pars]
    if (!length(mod_params)) {
      stop("No selected model equations have ", max_pars,
           " or fewer curve parameters.", call. = FALSE)
    }
  }
  mod_params
}

#' Representative family for a response range
#'
#' Maps the numeric range accepted by \code{\link{models}} onto a family, so
#' that the available models can be looked up with the same
#' \code{check_models()} call \code{\link{bnec}} makes. Any family sharing a
#' range gives the same answer, so one representative per range is enough:
#' \code{bernoulli}, \code{binomial}, \code{beta} and \code{beta_binomial} all
#' behave as \code{Beta} does, and \code{poisson} and \code{negbinomial} as
#' \code{Gamma} does.
#'
#' @param object A \code{\link[base]{numeric}} vector giving the range of the
#' response.
#'
#' @return An object of class \code{\link[stats]{family}}.
#'
#' @importFrom brms Beta
#' @importFrom stats gaussian Gamma
#'
#' @noRd
range_to_family <- function(object) {
  lo <- min(object)
  hi <- max(object)
  if (lo < 0) {
    gaussian(link = "identity")
  } else if (hi <= 1) {
    Beta(link = "identity")
  } else if (is.infinite(hi)) {
    Gamma(link = "identity")
  } else {
    stop("A numeric `object` must be one of the response ranges bayesnec",
         " distinguishes: c(-Inf, Inf) for an unbounded response, c(0, 1) for a",
         " 0-1 bounded one, or c(0, Inf) for a zero-bounded one. You supplied a",
         " range of ", lo, " to ", hi, ". See ?models.", call. = FALSE)
  }
}
