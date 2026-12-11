#' compare_estimates
#'
#' Extracts posterior predicted values from a list of class
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}} model fits and
#' compares these by randomly pairing their posterior draws.
#'
#' @inheritParams compare_posterior
#' @param sig_val The control posterior quantile used for NSEC comparisons.
#' Unless supplied, an agreed recorded value is used. If the fits record
#' different values, 0.01 is used and a message is given.
#' @param x A named \code{\link[base]{list}} of
#' \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnechurdlefit}} objects. A hurdle fit is compared on
#' its combined estimate.
#' @param resolution The number of grid points each curve is read over.
#' Defaults to 500, as in \code{\link{ecx}} and \code{\link{nsec}}.
#' 
#' @importFrom chk chk_numeric chk_number
#'
#' @seealso \code{\link{bnec}}
#'
#' @return A named \code{\link[base]{list}} containing paired differences
#' in posterior predictions of the \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}} fits
#' contained in \code{x}, with elements:
#' \describe{
#'   \item{\code{posterior_list}}{The posterior of the estimate for each fit,
#'     as the estimator returns it with \code{posterior = TRUE}, including the
#'     \code{"censored"} attribute that records which draws lie beyond the
#'     prediction range.}
#'   \item{\code{posterior_data}}{The paired draws of each posterior, in long
#'     format, with columns \code{model} and \code{value}. It carries no
#'     censoring mark; see the \emph{Censored estimates} section.}
#'   \item{\code{diff_list}}{The paired differences for each pair of fits,
#'     named \code{"a-b"} for the first fit minus the second. A difference
#'     involving a censored draw has no value and is \code{NA}.}
#'   \item{\code{diff_data}}{The same differences in long format, with columns
#'     \code{comparison} and \code{diff}, and two columns that mark each
#'     difference: \code{positive}, \code{TRUE} where the difference is known
#'     to be above zero, \code{FALSE} where it is known to be at or below zero,
#'     and \code{NA} where it is not known; and \code{indeterminate},
#'     \code{TRUE} where censoring leaves the sign unknown.}
#'   \item{\code{prob_diff}}{One row per pair of fits, with columns
#'     \code{comparison}; \code{prob}, the probability that the difference is
#'     above zero; \code{prob_lower} and \code{prob_upper}, the lowest and
#'     highest values of that probability consistent with the censoring
#'     record; and \code{censored_first} and \code{censored_second}, the
#'     fraction of each fit's paired draws that lie beyond the prediction
#'     range. See the \emph{Censored estimates} section.}
#' }
#'
#' @section Censored estimates:
#' In the differences and the probabilities, a draw that lies beyond the
#' prediction range is treated as the estimator reports it: it is given no
#' value, and it is known only to lie at or beyond the end of the range. This
#' applies to every comparison type. An ECx or NSEC draw whose curve does not
#' reach the reference is such a draw, and so is a threshold equation's
#' \code{nec} draw above the prediction range, which is sampled and has a
#' number but is reported by \code{\link{nec}} as a bound. In
#' \code{posterior_list} and \code{posterior_data} such a draw is \code{Inf}
#' above the range and \code{-Inf} below it, as the estimator returns it with
#' \code{posterior = TRUE}. The \code{"censored"} attribute of
#' \code{posterior_list} records the bounds, and \code{posterior_data} holds
#' only the infinite value.
#'
#' The comparison does not delete these draws. For many pairs the censoring
#' record fixes the sign of the difference whatever the censored value is: a
#' draw at or above the upper end of the range, paired with a draw identified
#' below it, gives a positive difference. The sign is unknown in three cases:
#' where both draws are censored at the same end; where an identified draw
#' lies at or above the upper bound of a draw censored above it, or below the
#' lower bound of a draw censored below it; and where a draw censored above
#' one bound is paired with a draw censored below another and the two
#' prediction ranges do not overlap. The second case arises from an identified
#' draw exactly at the bound, since the record states "at or above", or from
#' components predicted over different ranges, as does the third. Such a pair
#' is indeterminate: it is counted as not positive in \code{prob_lower} and as
#' positive in \code{prob_upper}, and it is marked in the \code{indeterminate}
#' column of \code{diff_data}. Where no pair is indeterminate the two
#' probabilities are equal, and \code{prob} is that value. Where any pair is
#' indeterminate \code{prob} is \code{NA}, because the comparison does not
#' identify a single probability. \code{censored_first} and
#' \code{censored_second} state how much of each posterior was censored.
#'
#' A draw that is \code{NA} without the censoring record accounting for it
#' could not be computed at all, and a pair containing one is left out of both
#' probabilities. So is a pair of identified draws whose difference is not a
#' number, such as two infinite draws of the same sign.
#'
#' @importFrom dplyr bind_rows arrange
#' @importFrom tidyr pivot_longer
#' @importFrom tidyselect everything
#' @importFrom utils combn
#' @importFrom rlang .data
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' ecx4param <- pull_out(manec_example, model = "ecx4param")
#' compare_estimates(list("nec4param" = nec4param, "ecx4param" = ecx4param),
#'                   ecx_val = 50, comparison = "ecx")
#' }
#'
#' @section Reproducibility:
#' The draws of each posterior are put in a random order, a longer posterior
#' being randomly subsampled to the length of the shortest, and are then paired
#' by position. \code{prob_diff} and the difference intervals are therefore a
#' Monte Carlo approximation that uses \emph{n} of the \emph{n}^2 available
#' pairs. The permutation is drawn under
#' \code{seed}, so two calls on the same fits return the same comparison and a
#' \code{\link[base]{set.seed}} in the session has no effect on it. A different
#' \code{seed} gives another realisation of the same approximation;
#' where the approximation matters, compare a few and report the spread. The
#' caller's random number state is restored afterwards.
#'
#' @section What the comparison estimates:
#' Where the posteriors being compared are independent, the paired differences
#' approximate the posterior of the difference between the estimates. Fits to
#' separate data that share no parameter, such as the levels of a
#' \code{\link{bayesnecgroupfit}}, have independent posteriors. For such
#' posteriors, pairing the draws by their index would approximate the same
#' distribution, so the random permutation is one Monte Carlo pairing and is
#' not required.
#'
#' Whether two estimates are independent depends on their joint posterior, not
#' on the number of calls that fitted them. Two quantities that are dependent in
#' one posterior, for example two levels of one fit that share a group-level
#' term or a dispersion parameter, are contrasted by subtracting aligned draws
#' (draw \emph{i} of each), which keeps their covariance. Pairing their draws
#' at random removes that covariance. Depending on its sign, the difference
#' posterior can then be wider or narrower, and \code{prob_diff} can move
#' towards or away from 0.5. Conversely, the levels of a
#' \code{\link{bnec_joint}} refit that share no parameter, as under its
#' defaults, have independent posteriors although they are estimated in one fit.
#'
#' Where the fits share data or fitted components, the comparison is of a
#' different kind. Two equations pulled from one \code{\link{bayesmanecfit}}
#' with \code{\link{pull_out}}, as in the examples, are fitted to the same
#' observations, and a model-averaged fit includes the draws of its own
#' equations. The comparison then contrasts two estimates of one quantity from
#' one dataset, pairing their draws as if they were independent, and
#' \code{prob_diff} describes how far the two posteriors overlap, that is, how much
#' the estimate depends on the equation fitted. How far it can be read as a
#' posterior probability is uncertain, because no joint posterior of the two
#' estimates is defined.
#'
#' @export
compare_estimates <- function(x, comparison = "n(s)ec", ecx_val = 10,
                              type = "absolute",
                              sig_val = NULL, resolution = 500, x_range = NA,
                              seed = 10) {
  check_comparison_list(x)
  check_comparison_choice(comparison, c("nec", "n(s)ec", "ecx", "nsec"))
  chk_numeric(ecx_val)
  # Use ecx()'s validator rather than a copy of the type vocabulary, which
  # would fall out of step with it.
  type <- validate_ecx_type(type, match.call())
  # Warn once for the call: the ecx() calls below name `type`, so each would
  # otherwise repeat the message.
  warned <- options(bayesnec.relative_warned = TRUE)
  on.exit(options(warned), add = TRUE)
  if (comparison == "nsec") {
    sig_val <- comparison_sig_val(x, sig_val)
  }
  chk_numeric(resolution)
  chk_number(seed)
  if (is.na(x_range[1])) {
    x_range <- return_x_range(x)
  } else {
    chk_numeric(x_range)    
  }
  # Every comparison type takes the estimators' default, the recorded scale,
  # so that fits with different crf() transformations are compared on one.
  if (comparison == "nec") {
    smooth <- vapply(x, function(fit) {
      inherits(fit, "bayesnecfit") && !has_nec_parameter(fit$model, fit$fit)
    }, logical(1))
    if (any(smooth)) {
      stop("comparison = \"nec\" needs a nec parameter in every fit, and ",
           paste0("\"", names(x)[smooth], "\"", collapse = ", "),
           " fit(s) a smooth equation. Use comparison = \"n(s)ec\" to",
           " compare the no-effect estimate each fit's equation supports.",
           call. = FALSE)
    }
    posterior_list <- lapply(x, nec, posterior = TRUE)
  }
  if (comparison == "n(s)ec") {
    posterior_list <- lapply(x, return_nec_post)
  }
  if (comparison == "ecx") {
    posterior_list <- lapply(x, ecx, ecx_val = ecx_val, resolution = resolution,
                             posterior = TRUE, type = type,
                             x_range = x_range)
  }
  if (comparison == "nsec") {
    posterior_list <- lapply(x, nsec, sig_val = sig_val, resolution = resolution,
                             posterior = TRUE,
                             x_range = x_range)
  }
  names(posterior_list) <- names(x)
  n_samples <- min(sapply(posterior_list, length))
  # Random pairing affects the reported estimates. Seed it locally so that
  # calls repeat without changing the caller's random number stream.
  with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    r_posterior_list <- lapply(posterior_list, function(m, n_samples) {
      # Take a random subset of a longer posterior, not its first n_samples
      # draws. Use subset_draws(), not `[`, which drops the censoring record.
      subset_draws(m, sample(seq_along(m), n_samples, replace = FALSE))
    }, n_samples = n_samples)
  })
  compare_estimate_draws(posterior_list, r_posterior_list)
}

#' Resolve the control posterior quantile shared by compared fits
#' @param objects Fits whose NSEC estimates are compared.
#' @param sig_val The value supplied by the caller, or \code{NULL}.
#' @return The supplied or recorded value, or the fitting default.
#' @noRd
comparison_sig_val <- function(objects, sig_val) {
  args <- recorded_expand_args(objects, sig_val = sig_val)
  if ("sig_val" %in% attr(args, "disagree")) {
    message("The fits record different sig_val values; using the bnec() ",
            "default of 0.01. Supply sig_val to choose another reference.")
  }
  check_sig_val(args$sig_val)
  args$sig_val
}

#' Compare posterior estimates after their draws have been paired
#' @param posterior_list Named estimator output, including censoring records.
#' @param paired_draws Draws in the order used for each comparison.
#' @return The comparison output of \code{compare_estimates()}.
#' @noRd
compare_estimate_draws <- function(posterior_list, paired_draws) {
  # Keep names such as "2018" as given; data.frame() would return "X2018".
  posterior_data <- do.call("cbind", paired_draws) |>
    data.frame(check.names = FALSE) |>
    pivot_longer(cols = everything(), names_to = "model") |>
    arrange(.data$model) |>
    data.frame()
  all_combn <- combn(names(posterior_list), 2, simplify = FALSE)
  pair_signs <- lapply(all_combn, function(a, r_list) {
    difference_sign(r_list[[a[1]]], r_list[[a[2]]])
  }, r_list = paired_draws)
  diff_list <- lapply(pair_signs, `[[`, "diff")
  names(diff_list) <- sapply(all_combn, function(m) paste0(m[1], "-", m[2]))
  diff_data_out <- bind_rows(diff_list, .id = "comparison") |>
    pivot_longer(everything(), names_to = "comparison", values_to = "diff") |>
    data.frame()
  # pivot_longer() above lays the draws out draw by draw, every comparison for
  # the first draw and then every comparison for the second, so the marks are
  # laid out the same way: one column per comparison, read across rows.
  diff_data_out$positive <- as.vector(t(
    do.call("cbind", lapply(pair_signs, `[[`, "positive"))
  ))
  diff_data_out$indeterminate <- as.vector(t(
    do.call("cbind", lapply(pair_signs, `[[`, "indeterminate"))
  ))
  # Indexed by position rather than by the "a-b" label, which two different
  # pairs of names can share.
  prob_diff <- lapply(seq_along(all_combn), function(i, r_list) {
    a <- all_combn[[i]]
    s <- pair_signs[[i]]
    # Read the sign from the censoring record. A draw beyond the prediction
    # range has no value, but against a draw on the near side of the bound the
    # sign of the difference is known. A pair whose sign the record leaves
    # open is indeterminate: it counts as not positive for prob_lower and as
    # positive for prob_upper. A pair missing without being censored is left
    # out of both, as summarise_censored() leaves it out of a quantile.
    sign01 <- as.numeric(s$positive)
    prob_lower <- mean(replace(sign01, s$indeterminate, 0), na.rm = TRUE)
    prob_upper <- mean(replace(sign01, s$indeterminate, 1), na.rm = TRUE)
    # Where no pair is indeterminate, prob is computed as it always was. Where
    # the two probabilities differ, no single value is identified, so NA.
    prob <- if (any(s$indeterminate)) {
      NA_real_
    } else {
      mean(sign01, na.rm = TRUE)
    }
    data.frame(prob = prob, prob_lower = prob_lower, prob_upper = prob_upper,
               censored_first = censored_fraction(r_list[[a[1]]]),
               censored_second = censored_fraction(r_list[[a[2]]]))
  }, r_list = paired_draws)
  names(prob_diff) <- names(diff_list)
  prob_diff_out <- bind_rows(prob_diff, .id = "comparison") |>
    data.frame()
  list(posterior_list = posterior_list, posterior_data = posterior_data,
       diff_list = diff_list, diff_data = diff_data_out,
       prob_diff = prob_diff_out)
}

#' The values a posterior draw is known to lie between
#'
#' A draw the censoring record marks beyond an end is read as the interval the
#' record places it in, even where it has a sampled value: \code{\link{nec}}
#' reports a threshold draw above the range as a bound. Every comparison type
#' then treats such a draw as its estimator reports it.
#'
#' @param m A posterior vector, optionally carrying attribute
#' \code{"censored"}.
#'
#' @return A \code{\link[base]{list}} with elements \code{lo} and \code{hi},
#' the limits of each draw, \code{censored}, and \code{missing}, which marks a
#' draw that is \code{NA} without the record accounting for it.
#' @noRd
draw_limits <- function(m) {
  value <- as.numeric(m)
  lo <- value
  hi <- value
  censored <- logical(length(value))
  cens <- attr(m, "censored")
  if (!is.null(cens)) {
    # "At or above" and "at or below", which is how warn_censored_draws()
    # states the record, so the limits are closed at the bound.
    lo[cens$above] <- cens$upper
    hi[cens$above] <- Inf
    lo[cens$below] <- -Inf
    hi[cens$below] <- cens$lower
    censored <- cens$above | cens$below
  }
  list(lo = lo, hi = hi, censored = censored,
       missing = is.na(value) & !censored)
}

#' The paired differences of two posteriors, with the sign each is known to
#' have
#'
#' @param first,second Posterior vectors of equal length, paired by position,
#' each optionally carrying attribute \code{"censored"}.
#'
#' @return A \code{\link[base]{list}}: \code{diff}, the difference where both
#' draws have a value and neither is censored, and \code{NA} otherwise;
#' \code{positive}, \code{TRUE} where the difference is known to be above zero,
#' \code{FALSE} where it is known to be at or below zero, and \code{NA} where
#' neither is known; and \code{indeterminate}, \code{TRUE} where the sign is
#' unknown because of censoring rather than because a draw is missing or the
#' difference of two identified draws is not a number.
#' @noRd
difference_sign <- function(first, second) {
  a <- draw_limits(first)
  b <- draw_limits(second)
  # Arithmetic copies the record from the operands, but a difference is not on
  # the scale it describes, so remove it.
  diff <- first - second
  attr(diff, "censored") <- NULL
  diff[a$censored | b$censored] <- NA
  smallest <- a$lo - b$hi
  largest <- a$hi - b$lo
  positive <- rep(NA, length(smallest))
  # prob counts a difference above zero, so one known to be exactly zero is
  # not positive.
  positive[which(smallest > 0)] <- TRUE
  positive[which(largest <= 0)] <- FALSE
  # Two identified draws whose difference is NaN (Inf against Inf) have no
  # sign and are dropped as missing, not counted as indeterminate. A NaN on a
  # pair with a censored draw stays indeterminate.
  undefined <- !a$censored & !b$censored & is.nan(smallest)
  missing <- a$missing | b$missing | undefined
  positive[missing] <- NA
  list(diff = diff, positive = positive,
       indeterminate = is.na(positive) & !missing)
}

#' The share of a posterior's draws that lie beyond the prediction range
#'
#' Over the draws the record accounts for, which is the denominator
#' \code{summarise_censored()} states a censored fraction over.
#'
#' @param m A posterior vector, optionally carrying attribute
#' \code{"censored"}.
#'
#' @return A \code{\link[base]{numeric}} value.
#' @noRd
censored_fraction <- function(m) {
  lims <- draw_limits(m)
  sum(lims$censored) / sum(!lims$missing)
}
