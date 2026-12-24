#' Probability that a toxicity estimate exceeds a threshold
#'
#' Computes the posterior probability that a no-effect or effect-concentration
#' estimate is above a threshold concentration, such as a guideline or
#' trigger value. Posterior draws beyond the prediction range are counted from
#' the censoring record and are not deleted.
#'
#' @param object An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}}, \code{\link{bayesnechurdlefit}},
#' \code{\link{bayesnecgroupfit}} or \code{\link{bayesnecjointfit}}.
#' @param threshold A single finite number, the concentration the estimate is
#' compared with, on the scale the estimate is returned on; see Details.
#' @param estimate The estimate to compare: \code{"nec"} (the default),
#' \code{"nsec"} or \code{"ecx"}, computed by \code{\link{nec}},
#' \code{\link{nsec}} or \code{\link{ecx}} respectively.
#' @param ecx_val The effect level of the ECx, as in \code{\link{ecx}}. Used
#' only where \code{estimate = "ecx"}, and refused for the other two.
#' @param xform \code{NULL} or \code{identity} leaves the estimate on
#' \code{x_scale}. Any other function is applied to the estimate on the
#' selected scale. An inline predictor transformation gives a warning when
#' the selected scale is the default recorded scale; see \code{\link{nec}}.
#' @param x_scale \code{"recorded"} (the default) compares \code{threshold}
#' on the recorded predictor scale. \code{"fitted"} compares it on the scale
#' fitted by \code{crf()}.
#' @param ... Further arguments passed to \code{\link{nec}}, \code{\link{nsec}}
#' or \code{\link{ecx}}, such as \code{x_range}, \code{resolution},
#' \code{type}, \code{sig_val} or \code{extrapolate}, \code{pool} for a fit
#' with a group-level term, \code{which} for a
#' \code{\link{bayesnechurdlefit}}, and \code{no_effect} for a
#' \code{\link{bayesnecjointfit}}. \code{posterior} is refused, because the
#' full posterior is always used.
#'
#' @details The probability is the proportion of the posterior draws of the
#' estimate that are above \code{threshold}; a draw equal to \code{threshold}
#' does not exceed it. The draws are those the estimator returns with
#' \code{posterior = TRUE} for the same object and arguments. For a
#' \code{\link{bayesmanecfit}} they are the model-averaged posterior, which
#' under \code{"nec"} mixes NEC and NSEC draws where the set contains smooth or
#' hormesis threshold equations. For a \code{\link{bayesnechurdlefit}} they
#' are the combined endpoint unless \code{which} names a component (see
#' \code{\link{nec.bayesnechurdlefit}}). For a \code{\link{bayesnecgroupfit}}
#' or a \code{\link{bayesnecjointfit}}, each level is compared in turn, and so
#' is each level of a group-level term read with \code{pool = "none"}. Under
#' \code{"nec"}, a level whose equation has no \code{nec} parameter has
#' \code{NA} probabilities and an \code{n_draws} of 0, with a message, and
#' \code{exceedance()} stops where every level lacks one. For a
#' \code{\link{bayesnecjointfit}}, \code{no_effect = TRUE} compares the NSEC
#' of such a level instead, as \code{nec(x, no_effect = TRUE)} returns it.
#'
#' \code{threshold} is on the scale the estimator returns the estimate on.
#' By default that is the recorded scale of the predictor, so under
#' \code{crf(log(concentration))} the threshold is a concentration; with
#' \code{x_scale = "fitted"} it is a log concentration. With \code{xform}, the
#' threshold is on the scale of the transformed estimate. A decreasing
#' \code{xform} reverses the order of that scale, and a draw beyond the upper
#' end of the untransformed scale is counted at the lower end of the
#' transformed one.
#'
#' @section Censored draws:
#' A draw beyond an end of the prediction range has no value, including a
#' sampled \code{nec} draw beyond the range, which \code{\link{nec}} returns
#' as a bound. The censoring record states that the draw is at or above the
#' upper bound of the range, or at or below its lower bound.
#'
#' For a threshold inside the prediction range, every censored draw is known
#' to be on one side of it, so \code{prob_lower} and \code{prob_upper} are
#' equal and \code{prob} is that value. For a threshold at or above the upper
#' bound, a draw censored above can be on either side: \code{prob_lower}
#' counts it as not exceeding the threshold and \code{prob_upper} as
#' exceeding it, and \code{prob} is \code{NA}. A threshold below the lower
#' bound is treated in the same way with the draws censored below, and one
#' equal to the lower bound gives an exact probability. Widening the
#' prediction range leaves fewer draws censored but extrapolates the curve
#' beyond the data: \code{x_range} widens it for \code{\link{ecx}} and
#' \code{\link{nsec}}, and \code{extrapolate} for all three estimators.
#'
#' Where the bound is back-transformed, as for \code{"nec"} on a fit to
#' \code{crf(log(concentration))}, it can differ in the last digits from the
#' concentration it was computed from: \code{exp(log(100))} is slightly above
#' 100. A threshold given as that concentration can then be just inside or
#' just outside the range, so that its probability is either exact or an
#' interval.
#'
#' A draw that is \code{NA} without the record accounting for it is left out
#' of both probabilities and of \code{n_draws}. An object whose no-effect
#' posterior has no censoring record, such as one saved from an earlier version
#' of \pkg{bayesnec}, has every \code{nec} draw compared by its value.
#'
#' @return A \code{\link[base]{data.frame}} with one row, and for a
#' \code{\link{bayesnecgroupfit}}, a \code{\link{bayesnecjointfit}} or a fit
#' read with \code{pool = "none"} one row per level preceded by a column
#' \code{level}. The columns are:
#' \describe{
#'   \item{\code{threshold}}{The threshold supplied.}
#'   \item{\code{prob}}{The posterior probability that the estimate exceeds
#'     \code{threshold}, or \code{NA} where the censoring record leaves it
#'     between \code{prob_lower} and \code{prob_upper}.}
#'   \item{\code{prob_lower}, \code{prob_upper}}{The lowest and highest values
#'     of that probability consistent with the censoring record.}
#'   \item{\code{n_above}, \code{n_below}}{The number of draws censored above
#'     the upper bound and below the lower bound of the prediction range, on
#'     the scale of \code{threshold}.}
#'   \item{\code{n_draws}}{The number of draws the probabilities are computed
#'     over.}
#' }
#'
#' @seealso \code{\link{nec}}, \code{\link{nsec}}, \code{\link{ecx}},
#' \code{\link{compare_estimates}}
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' exceedance(manec_example, threshold = 1.5)
#' \donttest{
#' exceedance(manec_example, threshold = 1.5, estimate = "ecx", ecx_val = 50)
#' }
#'
#' @export
exceedance <- function(object, threshold, estimate = c("nec", "nsec", "ecx"),
                       ecx_val = 10, xform = NULL, x_scale = c("recorded", "fitted"), ...) {
  UseMethod("exceedance")
}

#' @inheritParams exceedance
#'
#' @noRd
#'
#' @export
exceedance.bnecfit <- function(object, threshold,
                               estimate = c("nec", "nsec", "ecx"),
                               ecx_val = 10, xform = NULL,
                               x_scale = c("recorded", "fitted"), ...) {
  # Read each fitted class through the estimator generics, so exceedance()
  # compares the same draws that nec(), nsec() and ecx() report.
  estimate <- match.arg(estimate)
  check_exceedance_args(threshold, estimate, ecx_val, !missing(ecx_val),
                        list(...))
  xform <- resolve_estimator_xform(object, xform, x_scale)
  exceedance_fit(object, threshold, estimate, ecx_val, xform, x_scale, ...)
}

#' @inheritParams exceedance
#'
#' @noRd
#'
#' @export
exceedance.bayesnecgroupfit <- function(object, threshold,
                                        estimate = c("nec", "nsec", "ecx"),
                                        ecx_val = 10, xform = NULL,
                                        x_scale = c("recorded", "fitted"), ...) {
  estimate <- match.arg(estimate)
  # Validated once, before the first level, so that an argument error is
  # raised before any level's curve is evaluated.
  check_exceedance_args(threshold, estimate, ecx_val, !missing(ecx_val),
                        list(...))
  xform <- resolve_estimator_xform(object, xform, x_scale)
  # Under "nec" a level with no nec parameter has no draws to compare, so its
  # row is NA, as nec() returns NA for it.
  lacking <- if (estimate == "nec") {
    vapply(object$fits, level_lacks_nec, logical(1))
  } else {
    rep(FALSE, length(object$fits))
  }
  if (any(lacking)) {
    models <- vapply(object$fits, group_model_label, character(1))
    if (all(lacking)) {
      refuse_every_level_lacks_nec(object$levels, models)
    }
    message_levels_lack_nec(object$levels[lacking], models[lacking])
  }
  rows <- lapply(seq_along(object$fits), function(i) {
    if (lacking[i]) {
      return(exceedance_from_draws(NA_real_, threshold))
    }
    with_level_error(object$levels[i], exceedance_fit(
      object$fits[[i]], threshold = threshold, estimate = estimate,
      ecx_val = ecx_val, xform = xform, x_scale = x_scale, ...
    ))
  })
  out <- do.call(rbind, lapply(seq_along(rows), function(i) {
    row <- rows[[i]]
    # A level fitted with a group-level term of its own, read under
    # pool = "none", returns one row per level of that term. Name each row by
    # both levels rather than giving the table two level columns.
    if ("level" %in% names(row)) {
      row$level <- paste(object$levels[i], row$level, sep = ", ")
      return(row)
    }
    cbind(data.frame(level = object$levels[i], stringsAsFactors = FALSE), row)
  }))
  rownames(out) <- NULL
  out
}

#' @inheritParams exceedance
#'
#' @noRd
#'
#' @export
exceedance.bayesnecjointfit <- function(object, threshold,
                                        estimate = c("nec", "nsec", "ecx"),
                                        ecx_val = 10, xform = NULL,
                                        x_scale = c("recorded", "fitted"), ...) {
  estimate <- match.arg(estimate)
  # Validated once, before any level is read, as for a bayesnecgroupfit.
  check_exceedance_args(threshold, estimate, ecx_val, !missing(ecx_val),
                        list(...))
  xform <- resolve_estimator_xform(object, xform, x_scale)
  # A joint refit has no per-level fits to map over, but its estimators return
  # one element of draws per level, so read them once. Under estimate = "nec",
  # a level whose equation has no nec parameter returns NA draws, which
  # exceedance_from_draws() leaves out, so that level's row is NA.
  post <- exceedance_posterior(object, estimate, ecx_val, xform, x_scale, ...)
  # Read the levels from the object, not the posterior, so the rows follow the
  # refit's own level order.
  exceedance_by_level(post, threshold, object$levels)
}

#' Validate the arguments of exceedance()
#'
#' @param threshold,estimate,ecx_val As in \code{exceedance()}.
#' @param ecx_val_given A \code{\link[base]{logical}} value, whether the
#' caller supplied \code{ecx_val}.
#' @param dots The \code{...} of the calling method, as a list.
#'
#' @return Invisibly \code{TRUE}, or an error.
#'
#' @importFrom chk chk_number
#'
#' @noRd
check_exceedance_args <- function(threshold, estimate, ecx_val, ecx_val_given,
                                  dots) {
  chk_number(threshold)
  if (!is.finite(threshold)) {
    stop("threshold must be a finite number.", call. = FALSE)
  }
  if (estimate == "ecx") {
    chk_number(ecx_val)
  } else if (ecx_val_given) {
    # Refused rather than ignored: a caller who names an effect level and
    # leaves estimate at its default would otherwise receive the probability
    # for a no-effect estimate under a call that reads as an ECx one.
    stop("ecx_val applies only to estimate = \"ecx\"; this call compares ",
         "estimate = \"", estimate, "\".", call. = FALSE)
  }
  # Refuse no_effect = TRUE for the same reason: nsec() and ecx() would accept
  # and ignore it. FALSE asks for nothing, so it passes.
  if (estimate != "nec" && isTRUE(dots[["no_effect"]])) {
    stop("no_effect applies only to estimate = \"nec\"; this call compares ",
         "estimate = \"", estimate, "\".", call. = FALSE)
  }
  if ("posterior" %in% names(dots)) {
    stop("exceedance() always reads the full posterior of the estimate, so ",
         "posterior is not an argument to it.", call. = FALSE)
  }
  invisible(TRUE)
}

#' The exceedance probability for one fit
#'
#' @param object A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnechurdlefit}}.
#' @param threshold,estimate,ecx_val As in \code{exceedance()}.
#' @param xform A function, or \code{NULL}.
#' @param ... Passed to the estimator.
#'
#' @return A one-row \code{\link[base]{data.frame}}; see \code{exceedance()}.
#'
#' @noRd
exceedance_fit <- function(object, threshold, estimate, ecx_val,
                           xform, x_scale, ...) {
  post <- exceedance_posterior(object, estimate, ecx_val, xform, x_scale, ...)
  # Under pool = "none" the estimators return one element of draws per group
  # level, named by level, as a joint refit's estimators always do. Any other
  # pool returns one vector.
  if (is.list(post)) {
    return(exceedance_by_level(post, threshold))
  }
  exceedance_from_draws(post, threshold)
}

#' One row of exceedance probabilities per group level
#'
#' Each element carries its own censoring record, so a level whose draws are
#' all censored keeps the bounds its record implies.
#'
#' @param post A named \code{\link[base]{list}} of posterior vectors, one per
#' level.
#' @param threshold As in \code{exceedance()}.
#' @param levels The levels to read, in the order of the rows returned.
#'
#' @return A \code{\link[base]{data.frame}} with one row per level, preceded
#' by a column \code{level}; see \code{exceedance()}.
#'
#' @noRd
exceedance_by_level <- function(post, threshold, levels = names(post)) {
  if (is.null(levels)) {
    stop("The per-level posterior is not named, so its levels cannot be ",
         "labelled. This should not happen; please report it.", call. = FALSE)
  }
  out <- do.call(rbind, lapply(levels, function(lev) {
    cbind(data.frame(level = lev, stringsAsFactors = FALSE),
          exceedance_from_draws(post[[lev]], threshold))
  }))
  rownames(out) <- NULL
  out
}

#' The posterior of the estimate exceedance() compares
#'
#' Kept apart from \code{exceedance_fit()} so that the method for a
#' \code{\link{bayesnecjointfit}}, whose estimators return one element of
#' draws per level, reads its posterior through the same call.
#'
#' @param object A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}},
#' \code{\link{bayesnechurdlefit}} or \code{\link{bayesnecjointfit}}.
#' @param estimate,ecx_val As in \code{exceedance()}.
#' @param xform A function, or \code{NULL}.
#' @param ... Passed to the estimator.
#'
#' @return What the estimator returns under \code{posterior = TRUE}: a vector
#' of draws, or for a \code{\link{bayesnecjointfit}} a named
#' \code{\link[base]{list}} of them, one per level.
#'
#' @noRd
exceedance_posterior <- function(object, estimate, ecx_val,
                                  xform, x_scale, ...) {
  read_posterior <- switch(
    estimate,
    nec = function(...) nec(object, posterior = TRUE, ...),
    nsec = function(...) nsec(object, posterior = TRUE, ...),
    ecx = function(...) ecx(object, ecx_val = ecx_val, posterior = TRUE, ...)
  )
  tryCatch(read_posterior(xform = xform, x_scale = x_scale, ...),
           bayesnec_unused_args = function(e) {
             stop("exceedance() does not use ",
                  paste(e$args, collapse = ", "), ". See ?exceedance for ",
                  "its arguments.", call. = FALSE)
           })
}

#' The probability that posterior draws exceed a threshold, with the bounds the
#' censoring record places on it
#'
#' @param post A posterior vector, optionally carrying attribute
#' \code{"censored"}.
#' @param threshold A \code{\link[base]{numeric}} value on the scale of
#' \code{post}.
#'
#' @return A one-row \code{\link[base]{data.frame}}; see \code{exceedance()}.
#'
#' @noRd
exceedance_from_draws <- function(post, threshold) {
  # draw_limits() gives the interval compare_estimates() reads each draw in:
  # an identified draw is its own value, a draw censored above lies in
  # [upper, Inf) and one censored below in (-Inf, lower]. No draws are paired,
  # so the record is read whole.
  lims <- draw_limits(post)
  kept <- !lims$missing
  # A draw certainly exceeds the threshold where its lowest possible value
  # does, and certainly does not where its highest does not. Any other draw is
  # left open: it counts as not exceeding for prob_lower and as exceeding for
  # prob_upper. The limits are closed at the bound, so a threshold equal to the
  # upper bound leaves the draws censored above open.
  exceeds <- lims$lo[kept] > threshold
  may_exceed <- lims$hi[kept] > threshold
  n_draws <- sum(kept)
  if (n_draws == 0) {
    prob_lower <- NA_real_
    prob_upper <- NA_real_
  } else {
    prob_lower <- mean(exceeds)
    prob_upper <- mean(may_exceed)
  }
  # prob is NA wherever the two differ, as in compare_estimates(): one number
  # would present one end of the interval as the whole. Both means are over the
  # same draws, so an exact comparison is the right test.
  prob <- if (isTRUE(prob_lower == prob_upper)) prob_lower else NA_real_
  cens <- attr(post, "censored")
  n_above <- if (is.null(cens)) 0L else sum(cens$above)
  n_below <- if (is.null(cens)) 0L else sum(cens$below)
  data.frame(threshold = threshold, prob = prob, prob_lower = prob_lower,
             prob_upper = prob_upper, n_above = n_above, n_below = n_below,
             n_draws = n_draws)
}
