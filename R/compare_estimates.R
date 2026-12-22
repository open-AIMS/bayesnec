#' Compare toxicity estimates between fits
#'
#' Compares a no-effect or ECx estimate between fits by pairing the posterior
#' draws of the fits at random, and returns the paired differences and the
#' probability that each difference is above zero.
#'
#' @inheritParams compare_posterior
#' @param comparison The estimate to compare: \code{"n(s)ec"} (the default),
#' the no-effect estimate stored on each fit, which is the NEC of a monotone
#' threshold equation, the NSEC of any other equation, and their model average
#' for a model set (see \code{\link{nec}}); \code{"nec"}, the same estimate,
#' refused for a single equation with no \code{nec} parameter;
#' \code{"nsec"}; or \code{"ecx"}.
#' @param x_range A \code{\link[base]{numeric}} vector of length 2 giving the
#' range of predictor values over which ECx and NSEC estimates are calculated.
#' Where it is \code{NA}, the default, one range covering every fit is used.
#' It is not used for \code{"nec"} or \code{"n(s)ec"}.
#' @param sig_val The control posterior quantile used for NSEC comparisons.
#' Unless supplied, an agreed recorded value is used. If the fits record
#' different values, 0.01 is used and a message is given.
#' @param x A named \code{\link[base]{list}} of
#' \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnechurdlefit}} objects. A hurdle fit is compared on
#' its combined estimate.
#' @param resolution The number of grid points over which each curve is
#' evaluated. Defaults to 500, as in \code{\link{ecx}} and \code{\link{nsec}}.
#' 
#' @importFrom chk chk_numeric chk_number
#'
#' @seealso \code{\link{bnec}}, \code{\link{compare_posterior}}
#'
#' @return A named \code{\link[base]{list}} with elements:
#' \describe{
#'   \item{\code{posterior_list}}{The posterior of the estimate for each fit,
#'     as the estimator returns it with \code{posterior = TRUE}, including the
#'     \code{"censored"} attribute that records which draws are beyond the
#'     prediction range.}
#'   \item{\code{posterior_data}}{The paired draws of each posterior, in long
#'     format, with columns \code{model} and \code{value}, and without the
#'     censoring record.}
#'   \item{\code{diff_list}}{The paired differences for each pair of fits,
#'     named \code{"a-b"} for the first fit minus the second. A difference
#'     involving a censored draw is \code{NA}.}
#'   \item{\code{diff_data}}{The same differences in long format, with columns
#'     \code{comparison} and \code{diff}; \code{positive}, \code{TRUE} where the
#'     difference is known to be above zero, \code{FALSE} where it is known to
#'     be at or below zero, and \code{NA} where it is not known; and
#'     \code{indeterminate}, \code{TRUE} where censoring leaves the sign
#'     unknown.}
#'   \item{\code{prob_diff}}{One row per pair of fits, with columns
#'     \code{comparison}; \code{prob}, the probability that the difference is
#'     above zero; \code{prob_lower} and \code{prob_upper}, the lowest and
#'     highest values of that probability consistent with the censoring
#'     record; and \code{censored_first} and \code{censored_second}, the
#'     fraction of each fit's paired draws that are beyond the prediction
#'     range.}
#' }
#'
#' @section Censored estimates:
#' A draw beyond the prediction range is \code{Inf} above the range and
#' \code{-Inf} below it in \code{posterior_list} and \code{posterior_data}, as
#' the estimator returns it with \code{posterior = TRUE}, and the
#' \code{"censored"} attribute of \code{posterior_list} records the bounds. An
#' ECx or NSEC draw whose curve does not reach the reference is such a draw,
#' and so is a \code{nec} draw above the prediction range, which
#' \code{\link{nec}} returns as a bound.
#'
#' These draws are kept. Where the censoring record fixes the sign of a
#' difference, as for a draw at or above the upper end of the range paired with
#' a draw identified below it, the pair counts towards the probabilities. The
#' sign is unknown where both draws are censored at the same end; where an
#' identified draw is at or beyond the bound of a censored draw it is paired
#' with; and where the two draws are censored at opposite ends of prediction
#' ranges that do not overlap. Such a pair is indeterminate: it is counted as
#' not positive in \code{prob_lower} and as positive in \code{prob_upper}. Where
#' no pair is indeterminate the two are equal and \code{prob} is that value;
#' otherwise \code{prob} is \code{NA}.
#'
#' A draw that is \code{NA} without the censoring record accounting for it,
#' and a pair of identified draws whose difference is not a number, such as
#' two infinite draws of the same sign, are left out of both probabilities.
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
#' The draws of each posterior are put in a random order, a longer posterior is
#' subsampled at random to the length of the shortest, and the draws are then
#' paired by position. \code{prob_diff} and the differences are therefore a
#' Monte Carlo approximation that uses \emph{n} of the \emph{n}^2 possible
#' pairs, and the permutation is drawn under \code{seed}.
#'
#' @section What the comparison estimates:
#' Random pairing treats the posteriors as independent. Fits to separate data
#' that share no parameter, such as separate \code{\link{bnec}} fits or the
#' levels of a \code{\link{bayesnecgroupfit}}, have independent posteriors, and
#' the paired differences approximate the posterior of the difference. Two
#' quantities from one fit that share a parameter, such as two levels of a
#' \code{\link{refit_joint}} refit that share a group-level term or a
#' dispersion parameter, are dependent. \code{\link{compare_posterior}} on
#' such a fit subtracts draw \emph{i} of one from draw \emph{i} of the other,
#' which keeps their covariance. Random pairing removes the covariance, and the
#' difference posterior is then wider or narrower, depending on the sign of
#' the covariance. The levels of a \code{\link{refit_joint}} refit that share
#' no parameter, as under its defaults, have independent posteriors.
#'
#' Two equations taken from one \code{\link{bayesmanecfit}} with
#' \code{\link{pull_out}} are fitted to the same observations, and a model-averaged fit includes the draws of its own
#' equations. \code{prob_diff} then measures how far two posteriors of one
#' quantity overlap, that is, how much the estimate depends on the equation
#' fitted. It is not a posterior probability of a difference, because no
#' joint posterior of the two estimates is defined.
#'
#' The article
#' \href{https://open-aims.github.io/bayesnec/articles/example4.html}{\emph{Comparisons
#' and exceedance probabilities}} gives worked examples.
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
