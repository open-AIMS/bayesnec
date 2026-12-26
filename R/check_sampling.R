#' Sampler diagnostics for every candidate model
#'
#' Returns, for each fitted equation, the largest Rhat, the smallest effective
#' sample size (ESS), and the number and proportion of divergent transitions,
#' and marks the equations that fail any of the three cutoffs.
#' \code{\link{screen_models}} removes those equations from a model set.
#' \code{\link{check_chains}} plots the chains, \code{\link{check_priors}}
#' compares the priors with the posteriors, and \code{\link{check_fit}}
#' compares the fit with the data.
#'
#' @section Thresholds:
#'
#' An equation fails where its largest Rhat exceeds \code{rhat_cutoff}, its
#' smallest ESS is below \code{ess_cutoff}, or the proportion of its retained
#' draws that are divergent transitions exceeds \code{divergence_cutoff}.
#'
#' The Rhat cutoff of 1.01 follows Vehtari et al. (2021), and
#' \code{\link{rhat}} and \code{\link{summary}} use the same default. The ESS
#' cutoff of 400 follows their recommendation that bulk and tail ESS both
#' exceed 100 per chain, at the four chains \code{\link{bnec}} fits by
#' default. \code{min_ess} is the minimum over parameters of the smaller of the
#' bulk and tail ESS.
#'
#' The default \code{divergence_cutoff} of 0.00125 is 10 of the 8,000 draws
#' \code{\link{bnec}} retains by default, so at the defaults an equation with
#' 11 or more divergent transitions fails. Stan's documentation gives no
#' acceptable proportion; Fuglstad et al. (2020) used a tolerance of 0.1% of
#' post-warm-up iterations. The equations are evaluated in forms that do not
#' overflow, and \code{prior_type = "regularizing"} bounds the steepness of the
#' curve, so a failure points to an equation whose shape the data do not
#' support rather than to the arithmetic of its right-hand side. Stan records
#' divergent transitions only at the iterations it saves, so thinning reduces
#' their number but not, in expectation, their proportion of the retained
#' draws.
#'
#' \code{min_ess} is a count, so it depends on the number of retained draws. A
#' fit thinned to about 1,000 draws needs an ESS ratio of 0.40 to reach 400,
#' whereas the 8,000 draws retained by default need 0.05. Where such a fit
#' fails, retain more draws; lowering \code{ess_cutoff} accepts fewer
#' effective draws. \code{min_ess_ratio}, the ESS divided by the number of
#' retained draws, measures sampling efficiency independently of that number.
#'
#' @section Parameters included:
#'
#' Rhat and ESS are computed over the parameters \code{\link{rhat}} uses. The
#' \code{prior_*} draws that \code{sample_prior = "yes"} adds are excluded, as
#' is a parameter with no variance, such as one given a \code{constant()}
#' prior, for which both are undefined. Where Rhat or ESS cannot be computed
#' it is \code{NA} and does not fail the equation, so \code{failed} is never
#' \code{NA}.
#'
#' @section Grouped fits:
#'
#' For a \code{\link{bayesnecgroupfit}}, each level is checked separately and
#' the result is one table with a \code{level} column, so that an equation can
#' be compared across levels. A \code{\link{bayesnecjointfit}} gives the same
#' table, with one row per level. The Rhat and ESS of a row are computed over
#' that level's own coefficients and the parameters the levels share, such as
#' \code{lp__}. \code{n_divergent} is the count for the whole fit, because a
#' divergent transition cannot be attributed to one level, and
#' \code{divergent_ratio} divides it by the draws of the whole fit.
#'
#' @param x An object of class \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}}, \code{\link{bayesnechurdlefit}},
#' \code{\link{bayesnecgroupfit}} or \code{\link{bayesnecjointfit}}.
#' @param rhat_cutoff A \code{\link[base]{numeric}} vector of length 1, the
#' largest Rhat an equation can have without failing. Defaults to 1.01.
#' @param ess_cutoff A \code{\link[base]{numeric}} vector of length 1, the
#' smallest ESS an equation can have without failing. Defaults to 400.
#' @param divergence_cutoff A \code{\link[base]{numeric}} vector of length 1.
#' The proportion of retained draws, from 0 to less than 1, above which the
#' divergent transitions fail an equation. Defaults to 0.00125, which is 10 of
#' 8,000 draws. \code{Inf} turns the divergence criterion off, and a value of
#' 1 or more is refused.
#' @param ... Unused. The default method refuses an object of any other class.
#'
#' @return A \code{\link[base]{data.frame}} with one row per candidate model and
#' columns \code{model}, \code{max_rhat}, \code{min_ess}, \code{min_ess_ratio},
#' \code{n_divergent}, \code{divergent_ratio} and \code{failed}.
#' \code{divergent_ratio} is \code{n_divergent} divided by the number of
#' retained draws, and is \code{NA} where there are none. For a
#' \code{\link{bayesnecgroupfit}} or a \code{\link{bayesnecjointfit}}, the
#' same table includes a leading \code{level} column. For a
#' \code{\link{bayesnechurdlefit}}, a named \code{\link[base]{list}} of two
#' such tables – \code{growth} and \code{survival} – as
#' \code{\link{rhat}} also returns for that class.
#'
#' @references
#' Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., & Burkner, P.-C. (2021).
#' Rank-normalization, folding, and localization: An improved Rhat for assessing
#' convergence of MCMC (with discussion). \emph{Bayesian Analysis}, 16(2),
#' 667–718. doi:10.1214/20-BA1221
#'
#' Fuglstad, G.-A., Hem, I. G., Knight, A., Rue, H., & Riebler, A. (2020).
#' Intuitive joint priors for variance parameters. \emph{Bayesian Analysis},
#' 15(4), 1109–1137. doi:10.1214/19-BA1185
#'
#' @seealso \code{\link{screen_models}}, \code{\link{check_fit}},
#' \code{\link{check_chains}}, \code{\link{rhat}}
#'
#' @importFrom brms nuts_params neff_ratio ndraws rhat
#' @importFrom chk chk_number
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' check_sampling(manec_example)
#' }
#'
#' @export
check_sampling <- function(x, rhat_cutoff = 1.01, ess_cutoff = 400,
                           divergence_cutoff = 0.00125) {
  # chk_number, not chk_numeric: chk_numeric admits a vector of any length, and
  # each cutoff is a single number.
  chk_number(rhat_cutoff)
  chk_number(ess_cutoff)
  check_divergence_cutoff(divergence_cutoff)
  UseMethod("check_sampling")
}

#' @rdname check_sampling
#' @export
check_sampling.bayesnecfit <- function(x, rhat_cutoff = 1.01,
                                      ess_cutoff = 400,
                                      divergence_cutoff = 0.00125) {
  check_sampling_rows(x, rhat_cutoff, ess_cutoff, divergence_cutoff)
}

#' @rdname check_sampling
#' @export
check_sampling.bayesmanecfit <- check_sampling.bayesnecfit

#' Assemble sampler rows for ordinary fits
#'
#' @param x An ordinary fit or model set.
#' @param rhat_cutoff,ess_cutoff,divergence_cutoff Diagnostic thresholds.
#' @return One row per candidate model.
#' @noRd
check_sampling_rows <- function(x, rhat_cutoff, ess_cutoff,
                                divergence_cutoff) {
  fits <- sampling_fits(x)
  rows <- lapply(names(fits), function(m) {
    sampling_row(fits[[m]], m, rhat_cutoff, ess_cutoff, divergence_cutoff)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' @rdname check_sampling
#' @export
check_sampling.bayesnechurdlefit <- function(x, rhat_cutoff = 1.01,
                                            ess_cutoff = 400,
                                            divergence_cutoff = 0.00125) {
  hurdle_delegate(x, check_sampling, rhat_cutoff = rhat_cutoff,
                  ess_cutoff = ess_cutoff,
                  divergence_cutoff = divergence_cutoff)
}

#' @rdname check_sampling
#' @export
check_sampling.bayesnecgroupfit <- function(x, rhat_cutoff = 1.01,
                                           ess_cutoff = 400,
                                           divergence_cutoff = 0.00125) {
  tabs <- group_lapply(x, check_sampling, rhat_cutoff = rhat_cutoff,
                       ess_cutoff = ess_cutoff,
                       divergence_cutoff = divergence_cutoff)
  rows <- Map(function(tab, level) {
    cbind(data.frame(level = level, stringsAsFactors = FALSE), tab)
  }, tabs, x$levels)
  # A level named "deparse.level" would otherwise match an argument of rbind().
  out <- do.call(rbind, unname(rows))
  rownames(out) <- NULL
  out
}

#' @rdname check_sampling
#' @export
check_sampling.bayesnecjointfit <- function(x, rhat_cutoff = 1.01,
                                           ess_cutoff = 400,
                                           divergence_cutoff = 0.00125) {
  joint_sampling_table(x, rhat_cutoff, ess_cutoff, divergence_cutoff)
}

#' @rdname check_sampling
#' @export
check_sampling.default <- function(x, ...) {
  stop("check_sampling requires a bayesnecfit, a bayesmanecfit, a",
       " bayesnechurdlefit, a bayesnecgroupfit or a bayesnecjointfit; got ",
       class(x)[1], ".", call. = FALSE)
}

#' The candidate brmsfits of a fit, named by model
#'
#' @param x A \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}.
#'
#' @return A named \code{\link[base]{list}} of \code{\link[brms]{brmsfit}}.
#'
#' @noRd
sampling_fits <- function(x) {
  if (is_bayesmanecfit(x)) {
    # Read each brmsfit directly. pull_out() returns the same one, but rebuilds
    # predictions and posteriors to reach it.
    out <- lapply(x$success_models, function(m) x$mod_fits[[m]]$fit)
    names(out) <- x$success_models
    out
  } else if (is_bayesnecfit(x)) {
    out <- list(pull_brmsfit(x))
    names(out) <- x$model
    out
  } else {
    stop("check_sampling requires a bayesnecfit, a bayesmanecfit, a",
         " bayesnechurdlefit or a bayesnecgroupfit.", call. = FALSE)
  }
}

#' One diagnostic row for one brmsfit
#'
#' @param fit A \code{\link[brms]{brmsfit}}.
#' @param model A \code{\link[base]{character}} string.
#' @param rhat_cutoff,ess_cutoff,divergence_cutoff Thresholds.
#' @param pars The variables to reduce Rhat and ESS over, or \code{NULL} for
#' every variable of \code{fit}.
#'
#' @return A one-row \code{\link[base]{data.frame}}.
#'
#' @noRd
sampling_row <- function(fit, model, rhat_cutoff, ess_cutoff,
                         divergence_cutoff, pars = NULL) {
  keep <- function(x) if (is.null(pars)) x else x[names(x) %in% pars]
  n_div <- count_divergent(fit)
  # Reduce both diagnostics through screenable_pars(), as rhat() does, so that
  # the screen and rhat() agree on what counts as a parameter. Over the raw
  # vectors a prior_* draw could fail a model, and a constant() parameter gives
  # NA, which screen_models() would report as a drop it did not make.
  # neff_ratio() is min(ess_bulk, ess_tail) / ndraws, so multiplying back gives
  # the absolute minimum without a dependency on `posterior`.
  ratio <- min_or_na(screenable_pars(keep(neff_ratio(fit))))
  n_draws <- ndraws(fit)
  min_ess <- ratio * n_draws
  max_rhat <- max_or_na(screenable_pars(keep(rhat(fit))))
  div_ratio <- divergent_ratio(n_div, n_draws)
  data.frame(
    model = model,
    max_rhat = max_rhat,
    min_ess = min_ess,
    min_ess_ratio = ratio,
    n_divergent = n_div,
    divergent_ratio = div_ratio,
    # isTRUE, so that a model with nothing assessable reports FALSE rather than
    # NA. "Not assessable" is visible in the NA of max_rhat and min_ess, which
    # is where it belongs; `failed` is read as a logical downstream.
    failed = isTRUE(max_rhat > rhat_cutoff) || isTRUE(min_ess < ess_cutoff) ||
      divergence_failed(div_ratio, divergence_cutoff),
    stringsAsFactors = FALSE
  )
}

#' The sampler diagnostics of each level of a joint refit
#'
#' @param x An object of class \code{\link{bayesnecjointfit}}.
#' @param rhat_cutoff,ess_cutoff,divergence_cutoff Thresholds.
#'
#' @return The table \code{check_sampling()} returns for a
#' \code{\link{bayesnecgroupfit}}, one row per level.
#'
#' @importFrom brms variables
#' @noRd
joint_sampling_table <- function(x, rhat_cutoff, ess_cutoff,
                                 divergence_cutoff) {
  vars <- variables(x$fit)
  own <- lapply(x$levels, joint_level_vars, object = x, vars = vars)
  shared <- setdiff(vars, unlist(own))
  out <- do.call(rbind, Map(function(level, level_vars) {
    cbind(data.frame(level = level, stringsAsFactors = FALSE),
          sampling_row(x$fit, joint_level_model(x, level), rhat_cutoff,
                       ess_cutoff, divergence_cutoff,
                       pars = c(level_vars, shared)))
  }, x$levels, own))
  rownames(out) <- NULL
  out
}

#' The number of divergent transitions after warmup in one brmsfit
#'
#' Used by \code{check_sampling()} and \code{summary()}, so that the two report
#' the same count. It reads the count through brms's \code{nuts_params()}, so
#' that bayesnec's own code calls nothing from rstan, which it lists only in
#' Suggests.
#'
#' @param fit A \code{\link[brms]{brmsfit}} sampled by NUTS.
#'
#' @return A \code{\link[base]{numeric}} vector of length 1.
#'
#' @noRd
count_divergent <- function(fit) {
  # Read through brms, a required dependency; bayesnec lists rstan only
  # in Suggests.
  sum(nuts_params(fit, pars = "divergent__")$Value)
}

#' The proportion of retained draws that are divergent transitions
#'
#' @param n_div The number of divergent transitions after warmup.
#' @param n_draws The number of retained draws they were counted over.
#'
#' @return A \code{\link[base]{numeric}} vector, \code{NA} where
#' \code{n_draws} is \code{NA} or 0.
#'
#' @noRd
divergent_ratio <- function(n_div, n_draws) {
  out <- n_div / n_draws
  out[is.na(n_draws) | n_draws <= 0] <- NA_real_
  out
}

#' Whether a proportion of divergent draws fails the cutoff
#'
#' Every function that screens or warns on divergences decides through this
#' one, so that they agree at the boundary.
#'
#' @param ratio A proportion from \code{divergent_ratio()}.
#' @param cutoff The proportion above which a fit fails.
#'
#' @return A \code{\link[base]{logical}} vector, \code{FALSE} where
#' \code{ratio} is \code{NA}.
#'
#' @noRd
divergence_failed <- function(ratio, cutoff) {
  !is.na(ratio) & ratio > cutoff
}

#' Refuse a divergence cutoff that is not a proportion of draws
#'
#' @param divergence_cutoff The value supplied by the caller.
#'
#' @return \code{divergence_cutoff}, invisibly, or an error.
#'
#' @noRd
check_divergence_cutoff <- function(divergence_cutoff) {
  chk_number(divergence_cutoff)
  if (divergence_cutoff < 0) {
    stop("divergence_cutoff must not be negative; got ", divergence_cutoff,
         ".", call. = FALSE)
  }
  if (is.finite(divergence_cutoff) && divergence_cutoff >= 1) {
    stop("divergence_cutoff is now a proportion of the retained draws, not a",
         " count, so it must be less than 1, or Inf to turn the divergence",
         " criterion off; got ", divergence_cutoff, ". For example, 10",
         " divergent transitions of 8,000 draws is 0.00125.", call. = FALSE)
  }
  invisible(divergence_cutoff)
}

#' A proportion written as a percentage
#'
#' @param x A proportion.
#' @param digits The number of significant digits.
#'
#' @return A \code{\link[base]{character}} vector such as \code{"0.125\%"}.
#'
#' @noRd
format_percent <- function(x, digits = 2) {
  paste0(format(signif(100 * x, digits), scientific = FALSE, trim = TRUE), "%")
}

#' The divergence rule in the message that every model passed
#'
#' @param cutoff The divergence cutoff.
#'
#' @return A \code{\link[base]{character}} string.
#'
#' @noRd
divergence_rule_label <- function(cutoff) {
  if (is.infinite(cutoff)) {
    return("divergences not screened")
  }
  paste0("divergent draws <= ", format_percent(cutoff, 3))
}

#' max() and min() that return NA rather than -Inf/Inf on an empty vector
#'
#' Reachable only if every parameter of a fit is fixed by a \code{constant()}
#' prior, which Stan would not sample, but \code{max(numeric(0))} warns and
#' returns \code{-Inf}, and an \code{-Inf} max_rhat reads as a pass.
#'
#' @param x A \code{\link[base]{numeric}} vector.
#'
#' @return A \code{\link[base]{numeric}} vector of length 1.
#'
#' @noRd
max_or_na <- function(x) {
  if (length(x) == 0) NA_real_ else max(x)
}

#' @noRd
min_or_na <- function(x) {
  if (length(x) == 0) NA_real_ else min(x)
}
