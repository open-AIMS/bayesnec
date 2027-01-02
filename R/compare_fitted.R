#' Compare fitted curves between fits
#'
#' Compares the posterior fitted curves of two or more fits at each
#' concentration of a common grid, by pairing their posterior draws at random,
#' and returns the paired differences and the probability that each difference
#' is above zero.
#'
#' @inheritParams compare_posterior
#' @param x A named \code{\link[base]{list}} of \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}} or \code{\link{bayesnechurdlefit}} objects. A
#' hurdle fit is compared on its combined curve.
#' @param make_newdata A \code{\link[base]{logical}} vector of length 1.
#' \code{TRUE} (the default) predicts over a grid built by
#' \code{\link{bnec_newdata}} from \code{resolution} and \code{x_range}.
#' \code{FALSE} predicts at the observed data, or at a data frame passed as
#' \code{newdata} through \code{...}. Passing \code{newdata} with
#' \code{make_newdata = TRUE} is refused.
#' @param ... Further arguments passed to \code{\link[brms]{posterior_epred}},
#' such as \code{newdata}. With \code{make_newdata = TRUE},
#' \code{re_formula} is set to \code{NA}, with a message if one was supplied.
#' @param resolution The number of grid points over which each curve is
#' predicted. Defaults to 50.
#' @param x_range The range of predictor values over which to predict, used
#' where \code{make_newdata = TRUE}. Defaults to the range spanned by the
#' prediction grids of all the fits.
#'
#' @seealso \code{\link{bnec}}, \code{\link{compare_posterior}}
#'
#' @return A named \code{\link[base]{list}} with elements:
#' \describe{
#'   \item{\code{posterior_list}}{The draws-by-concentration matrix of fitted
#'     values for each fit.}
#'   \item{\code{posterior_data}}{A data frame of the posterior median
#'     (\code{Estimate}) and 95% interval (\code{Q2.5}, \code{Q97.5}) of each
#'     fit at each concentration \code{x}, identified by \code{model}.}
#'   \item{\code{diff_list}}{The matrix of paired differences for each pair of
#'     fits, named \code{"a-b"} for the first fit minus the second.}
#'   \item{\code{diff_data}}{A data frame with columns \code{comparison},
#'     \code{diff.Estimate}, \code{diff.Q2.5}, \code{diff.Q97.5} and \code{x}:
#'     the median and 95% interval of each difference at each concentration.}
#'   \item{\code{prob_diff}}{A data frame with columns \code{comparison},
#'     \code{x} and \code{prob}, the probability that the difference is above
#'     zero at each concentration.}
#' }
#'
#' @importFrom stats quantile
#' @importFrom dplyr mutate bind_rows
#' @importFrom utils combn
#' @importFrom brms posterior_epred
#' @importFrom chk chk_number
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' ecx4param <- pull_out(manec_example, model = "ecx4param")
#' compare_fitted(list("nec4param" = nec4param, "ecx4param" = ecx4param))
#' }
#'
#' @section Reproducibility:
#' The draws of each posterior are put in a random order, a longer posterior is
#' subsampled at random to the length of the shortest, and the draws are then
#' paired by position. \code{prob_diff} and the differences are therefore a
#' Monte Carlo approximation that uses \emph{n} of the \emph{n}^2 possible
#' pairs, and the permutation is drawn under \code{seed}.
#'
#' @inheritSection compare_estimates What the comparison estimates
#'
#' @export
compare_fitted <- function(x, resolution = 50, x_range = NA,
                           make_newdata = TRUE, seed = 10, ...) {
  check_comparison_list(x)
  if (is.na(x_range[1])) {
    x_range <- return_x_range(x)
  }
  chk_number(seed)
  dot_list <- list(...)
  posterior_list <- vector(mode = "list", length = length(x))
  names(posterior_list) <- names(x)
  # Random pairing affects the reported estimates. Seed it locally so that
  # calls repeat without changing the caller's random number stream.
  # Prediction also samples when ndraws or new group levels are requested.
  with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    for (i in seq_along(posterior_list)) {
      newdata_list <- newdata_eval_fitted(
        x[[i]], resolution = resolution, x_range = x_range,
        make_newdata = make_newdata, fct_eval = "compare_fitted", ...
      )
      x_vec <- newdata_list$x_vec
      resolution <- newdata_list$resolution
      dot_list$newdata <- newdata_list$newdata
      dot_list$re_formula <- newdata_list$re_formula
      dot_list$object <- x[[i]]
      if (i == 1L) {
        check_draw_selection(dot_list$ndraws, dot_list$draw_ids,
                             min(vapply(x, fit_ndraws, numeric(1))))
      }
      posterior_list[[i]] <- do.call(posterior_epred, dot_list)
    }
    n_samples <- min(sapply(posterior_list, nrow))
    r_posterior_list <- lapply(posterior_list, function(m, n_samples) {
      # A random subset of a longer posterior, not its first n_samples rows.
      m[sample(seq_len(nrow(m)), n_samples, replace = FALSE), , drop = FALSE]
    }, n_samples = n_samples)
  })
  compare_fitted_draws(posterior_list, r_posterior_list, x_vec)
}

#' Compare fitted curves after their posterior rows have been paired
#' @param posterior_list Named posterior matrices.
#' @param paired_draws Matrices in the order used for each comparison.
#' @param x_vec The common prediction concentrations.
#' @return The comparison output of \code{compare_fitted()}.
#' @noRd
compare_fitted_draws <- function(posterior_list, paired_draws, x_vec) {
  posterior_data <- posterior_list |>
      lapply(summarise_posterior, x_vec = x_vec) |>
      bind_rows(.id = "model") |>
      data.frame()
  all_combn <- combn(names(posterior_list), 2, simplify = FALSE)
  diff_list <- lapply(all_combn, function(a, r_list) {
    r_list[[a[1]]] - r_list[[a[2]]]
  }, r_list = paired_draws)
  names(diff_list) <- sapply(all_combn, function(m) paste0(m[1], "-", m[2]))
  diff_data <- lapply(diff_list, function(m, x_vec) {
   out_diffs <- apply(m, 2, quantile, probs = c(0.5, 0.025, 0.975)) |>
     t() |>
     data.frame() |>
     mutate(x = x_vec)
  }, x_vec)
  diff_data_out <- bind_rows(diff_data, .id = "comparison")
  colnames(diff_data_out) <- c("comparison", "diff.Estimate",
                               "diff.Q2.5", "diff.Q97.5", "x")
  prob_diff <- lapply(diff_list, function(m, x_vec) {
    m[m > 0] <- 1
    m[m <= 0] <- 0
    cbind(x = x_vec, prob = colMeans(m)) |>
      data.frame()
  }, x_vec)
  prob_diff_out <- bind_rows(prob_diff, .id = "comparison")
  list(posterior_list = posterior_list, posterior_data = posterior_data,
       diff_list = diff_list, diff_data = diff_data_out,
       prob_diff = prob_diff_out)
}
