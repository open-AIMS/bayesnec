#' Rhat convergence diagnostic
#'
#' Returns the Rhat of each parameter of each equation of a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, and whether any
#' Rhat exceeds \code{rhat_cutoff}.
#'
#' @name rhat
#' @order 1
#'
#' @param x An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#' @param rhat_cutoff A \code{\link[base]{numeric}} vector of length 1 giving
#' the Rhat above which an equation is taken not to have converged. Defaults
#' to 1.01, following Vehtari et al. (2021).
#' @param ... Unused.
#'
#' @return A \code{\link[base]{list}} with one element per equation, named by
#' equation. Each element is a list of \code{rhat_vals}, the Rhat of each
#' parameter, and \code{failed}, \code{TRUE} where any of them exceeds
#' \code{rhat_cutoff}. For a model set, a message is printed where every
#' equation fails.
#'
#' @section Parameters included:
#'
#' The \code{prior_*} variables are excluded. \code{\link{bnec}} sets
#' \code{sample_prior = "yes"}, so every fit includes independent draws from
#' the prior, and their Rhat does not measure the convergence of the sampler.
#' Parameters with no variance, such as one fixed by a \code{constant()}
#' prior, are excluded because their Rhat is undefined. \code{lp__} and
#' \code{lprior} are included, because they are calculated from the posterior
#' draws.
#'
#' @references
#' Vehtari, A., Gelman, A., Simpson, D., Carpenter, B., & Burkner, P.-C. (2021).
#' Rank-normalization, folding, and localization: An improved Rhat for assessing
#' convergence of MCMC (with discussion). \emph{Bayesian Analysis}, 16(2),
#' 667–718. doi:10.1214/20-BA1221
#'
#' @seealso \code{\link{check_sampling}}, \code{\link{screen_models}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' rhat(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' rhat(nec4param)
#' }
NULL

#' @rdname rhat
#' @order 2
#'
#' @method rhat bayesnecfit
#'
#' @inherit rhat description return examples
#'
#' @importFrom brms rhat
#' @importFrom chk chk_number
#'
#' @export
rhat.bayesnecfit <- function(x, rhat_cutoff = 1.01, ...) {
  chk_number(rhat_cutoff)
  out <- list(rhat_one(pull_brmsfit(x), rhat_cutoff))
  names(out) <- x$model
  out
}

#' @rdname rhat
#' @order 3
#'
#' @method rhat bayesmanecfit
#'
#' @inherit rhat description return examples
#'
#' @importFrom brms rhat
#' @importFrom chk chk_number
#'
#' @export
rhat.bayesmanecfit <- function(x, rhat_cutoff = 1.01, ...) {
  chk_number(rhat_cutoff)
  # Read $fit directly: pull_out() would rebuild a whole bayesnecfit to reach
  # it, and summary() calls this for every equation.
  out <- lapply(x$success_models, function(m) {
    rhat_one(x$mod_fits[[m]]$fit, rhat_cutoff)
  })
  names(out) <- x$success_models
  failed <- vapply(out, "[[", logical(1), "failed")
  if (length(failed) > 0 && all(failed)) {
    message("All models failed the rhat_cutoff of ", rhat_cutoff)
  }
  out
}

#' Rhat values and the convergence verdict for one brmsfit
#'
#' @param fit A \code{\link[brms]{brmsfit}}.
#' @param rhat_cutoff A \code{\link[base]{numeric}} vector of length 1.
#'
#' @return A \code{\link[base]{list}} of \code{rhat_vals} and \code{failed}.
#'
#' @noRd
rhat_one <- function(fit, rhat_cutoff) {
  rhat_vals <- rhat(fit) |>
    screenable_pars() |>
    clean_rhat_names()
  # Keep na.rm although screenable_pars() removes NA: an NA `failed` would
  # make the convergence check in summary() and screen_models() a silent
  # no-op.
  list(rhat_vals = rhat_vals,
       failed = any(rhat_vals > rhat_cutoff, na.rm = TRUE))
}

#' The parameters a convergence screen should reduce over
#'
#' Drops two kinds of entry from a named vector of per-parameter diagnostics.
#' \code{prior_*} entries are draws from the prior, which \code{\link{bnec}}
#' adds to every fit with \code{sample_prior = "yes"}; their Rhat is noise and
#' can fail a model on a variable that is not part of it. \code{NA} entries
#' come from zero-variance columns, such as a parameter fixed by a
#' \code{constant()} prior, which has nothing to converge to.
#'
#' \code{lp__} and \code{lprior} are kept on purpose: they are functions of the
#' posterior draws and carry a convergence signal.
#'
#' @param x A named \code{\link[base]{numeric}} vector.
#'
#' @return \code{x}, with the non-posterior and non-assessable entries removed.
#'
#' @noRd
screenable_pars <- function(x) {
  x[!grepl("^prior_", names(x)) & !is.na(x)]
}

#' @noRd
clean_rhat_names <- function(x) {
  y <- names(x)
  names(x) <- gsub("^b\\_", "", y) |>
    (\(.)gsub("\\_b\\_", "_", .))() |>
    (\(.)gsub("\\_Intercept$", "", .))()
  x
}
