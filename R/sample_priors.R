#' Draws from a set of priors
#'
#' Draws samples from the population-level priors (class \code{"b"}) in a
#' \code{\link[brms]{brmsprior}}, and returns them or plots their histograms.
#' A prior with bounds is sampled within its bounds, and a \code{constant()}
#' prior returns its fixed value.
#'
#' @param priors An object of class \code{\link[brms]{brmsprior}} from package
#' \pkg{brms}.
#' @param n_samples The number of draws per prior. Defaults to 10000.
#' @param plot \code{NA} returns a \code{\link[base]{list}} of the draws,
#' \code{"ggplot"} (the default) returns a \code{\link[ggplot2]{ggplot}}, and
#' \code{"base"} draws a histogram of each prior with base graphics.
#' @param seed A \code{\link[base]{numeric}} vector of length 1, passed to
#' \code{\link[base]{set.seed}} before the priors are sampled, so that two
#' calls on the same priors return the same draws. Defaults to 10. The
#' random number state of the session is restored afterwards, so a
#' \code{\link[base]{set.seed}} in the session does not change the result.
#' \code{NULL} is refused. The draws use \code{sample.kind = "Rejection"} and
#' are reproducible under the same random number generator. The cached normal
#' variate of \code{normal.kind = "Box-Muller"} is not part of the restored
#' state, so with Box-Muller the next normal draw of the session can change;
#' R's default, \code{normal.kind = "Inversion"}, does not have this effect.
#'
#' @importFrom graphics hist
#' @importFrom ggplot2 ggplot aes geom_histogram facet_wrap theme_bw labs
#' @importFrom tidyr pivot_longer
#' @importFrom tidyselect starts_with
#' @importFrom dplyr filter mutate
#' @importFrom chk chk_number
#' @importFrom rlang .data
#'
#' @seealso \code{\link{bnec}}
#' @return For \code{plot = NA}, a \code{\link[base]{list}} of numeric
#' vectors of draws, one per distribution, named \code{b_<parameter>}.
#' For a joint fit, a level coefficient has the name
#' \code{b_<parameter>_<coefficient>}, for example \code{b_beta_sitea} or
#' \code{b_sigma_sitea}. For
#' \code{plot = "ggplot"}, a \code{\link[ggplot2]{ggplot}}. For
#' \code{plot = "base"}, \code{NULL}, called for the histograms it draws.
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' exmp <- pull_brmsfit(manec_example, model = "nec4param")
#' sample_priors(exmp$prior)
#'
#' @export
sample_priors <- function(priors, n_samples = 10000, plot = "ggplot",
                          seed = 10) {
  chk_numeric(n_samples)
  chk_number(seed)
  # Test is.na() explicitly: NA is the documented "return the draws" value,
  # and `NA %in% c(...)` is FALSE. Check the length first, so that NULL or a
  # length-2 `plot` gets this message rather than an R internals one.
  if (!(length(plot) == 1 &&
          (is.na(plot) || plot %in% c("ggplot", "base")))) {
    stop("plot must be NA, or a character string of either ",
         "\"ggplot\" or \"base\"")
  }
  priors <- as.data.frame(priors) |>
    filter(class == "b")
  priors <- shared_prior_bounds(priors)
  priors <- priors[priors$prior != "", ]
  # A dispersion coefficient has dpar set and an empty nlpar.
  par_names <- priors$nlpar
  if ("dpar" %in% names(priors)) {
    empty <- !nzchar(par_names)
    par_names[empty] <- priors$dpar[empty]
  }
  par_names <- paste0("b_", par_names, recycle0 = TRUE)
  level <- which(nzchar(priors$coef) & priors$coef != "Intercept")
  par_names[level] <- paste0(par_names[level], "_", priors$coef[level])
  out <- vector(mode = "list", length = nrow(priors))
  # Prior inspection should repeat without affecting later simulation.
  # Fix the sampling algorithm as well as the seed, and restore both on exit.
  with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    for (j in seq_len(nrow(priors))) {
      # A constant() prior is a point mass: every draw is the fixed value, and
      # there is nothing for the bound filter below to reject.
      if (is_constant_prior(priors$prior[j])) {
        out[[j]] <- rep(constant_prior_value(priors$prior[j]), n_samples)
        next
      }
      bits <- gsub("\\(|\\)", ",", priors$prior[j])
      bits <- strsplit(bits, ",", fixed = TRUE)[[1]]
      dist <- trimws(bits[1])
      v1 <- as.numeric(bits[2])
      v2 <- as.numeric(bits[3])
      bounds <- as.numeric(priors[j, c("lb", "ub")])
      if (all(is.na(bounds)) && !dist %in% c("student_t", "inv_gamma")) {
        out[[j]] <- prior_sampler(dist)(n_samples, v1, v2)
      } else {
        out[[j]] <- draw_truncated(dist, n_samples, v1, v2, bounds,
                                   priors[j, ], scale = as.numeric(bits[4]))
      }
    }
  })
  names(out) <- par_names
  if (is.na(plot)) {
    out
  } else if (plot == "base") {
    oldpar <- par(no.readonly = TRUE)
    on.exit(par(oldpar))      
    par(mfrow = c(ceiling(nrow(priors) / 2), 2))
    for (j in seq_along(out)) {
      hist(out[[j]], main = names(out)[j])
    }
  } else if (plot == "ggplot") {
    do.call("cbind", out) |>
      data.frame() |>
      pivot_longer(names_to = "param", values_to = "value",
                   cols = starts_with("b_")) |>
      mutate(param = gsub("^b\\_", "", .data$param)) |>
      ggplot(mapping = aes(x = .data$value)) +
        geom_histogram() +
        labs(x = "Value", y = "Count") +
        facet_wrap(~.data$param, scales = "free_x") +
        theme_bw()
  }
}

#' Draw from a prior truncated to its bounds
#'
#' Inverts the distribution function over the part of the prior that lies
#' inside the bounds, so every draw is new and inside them.
#'
#' @param dist A \code{\link[base]{character}} string naming the distribution.
#' @param n_samples The number of draws to return.
#' @param v1,v2 The two parameters of the distribution, in the order the
#' matching generator in \code{prior_samplers()} takes them.
#' @param bounds A \code{\link[base]{numeric}} vector of length 2, the lower
#' and upper bound, \code{NA} where absent.
#' @param scale The third parameter of a Student t prior.
#' @param prior_row The one-row \code{\link[base]{data.frame}} of the prior,
#' read for the message.
#'
#' @details The prior is refused when its distribution function takes the same
#' value at both bounds, as when the bounds lie more than about eight standard
#' deviations into a tail. Every distribution \code{prior_samplers()} offers has
#' a distribution and a quantile function, so no rejection step is needed.
#'
#' @return A \code{\link[base]{numeric}} vector of length \code{n_samples}.
#'
#' @importFrom stats pbeta pgamma plnorm punif qbeta qlnorm qunif
#' @noRd
draw_truncated <- function(dist, n_samples, v1, v2, bounds, prior_row,
                           scale = NA_real_) {
  dist <- trimws(dist)
  # brms uses these priors for the level dispersions of joint Gaussian
  # and negative-binomial fits. Neither enters the curve's init search.
  if (dist == "student_t") {
    if (!is.finite(scale) || scale <= 0) {
      stop("A student_t prior requires a positive scale.", call. = FALSE)
    }
    p_fun <- function(x, v1, v2) stats::pt((x - v2) / scale, df = v1)
    q_fun <- function(p, v1, v2) v2 + scale * stats::qt(p, df = v1)
  } else if (dist == "inv_gamma") {
    # If X has an inverse gamma prior, 1/X has a gamma distribution.
    p_fun <- function(x, v1, v2) {
      if (x <= 0) 0 else pgamma(1 / x, shape = v1, rate = v2, lower.tail = FALSE)
    }
    q_fun <- function(p, v1, v2) {
      1 / qgamma(p, shape = v1, rate = v2, lower.tail = FALSE)
    }
  } else {
    prior_sampler(dist)
    p_fun <- switch(dist, gamma = pgamma, normal = pnorm, beta = pbeta,
                    uniform = punif, lognormal = plnorm)
    q_fun <- switch(dist, gamma = qgamma, normal = qnorm, beta = qbeta,
                    uniform = qunif, lognormal = qlnorm)
  }
  lower <- if (is.na(bounds[1])) -Inf else min(bounds, na.rm = TRUE)
  upper <- if (is.na(bounds[2])) Inf else max(bounds, na.rm = TRUE)
  if (dist == "normal" && lower == -Inf && is.finite(upper)) {
    return(rnorm_upper(n_samples, v1, v2, upper))
  }
  p_lower <- p_fun(lower, v1, v2)
  p_upper <- p_fun(upper, v1, v2)
  if (!(p_upper > p_lower)) {
    bound <- function(b) if (is.na(b)) "none" else b
    stop("No draw from the prior on ", prior_row$nlpar, ", ",
         prior_row$prior, ", fell inside its bounds",
         " (lb = ", bound(prior_row$lb), ", ub = ", bound(prior_row$ub),
         "). The bounds hold none of the prior's probability; check them",
         " against the prior.", call. = FALSE)
  }
  draws <- q_fun(runif(n_samples, p_lower, p_upper), v1, v2)
  # Rounding in the quantile function can place a draw on the wrong side of a
  # bound by one unit in the last place.
  pmin(pmax(draws, lower), upper)
}

# At a sufficiently negative steepness bound, pnorm() rounds to zero
# even though the truncated normal has finite quantiles.
rnorm_upper <- function(n, mean, sd, upper) {
  log_p <- pnorm(upper, mean, sd, log.p = TRUE) + log(runif(n))
  pmin(qnorm(log_p, mean, sd, log.p = TRUE), upper)
}

# Expand the bounds for drawing and checking priors. brms itself requires
# the bounds on the vector and the distributions on its coefficients.
shared_prior_bounds <- function(priors) {
  priors <- blank_bounds_to_na(priors)
  # A level can override a shared distribution without changing its bounds.
  if (!any(nzchar(priors$coef))) return(priors)
  for (i in which(!nzchar(priors$coef))) {
    rows <- nzchar(priors$coef)
    for (key in intersect(c("nlpar", "dpar", "resp", "group"), names(priors))) {
      rows <- rows & priors[[key]] == priors[[key]][i]
    }
    # A curve parameter with only an Intercept uses its distribution in
    # place of the general one. The general row still supplies the bounds.
    if (nzchar(priors$nlpar[i]) && any(rows & nzchar(priors$prior)) &&
        all(priors$coef[rows] == "Intercept")) {
      priors$prior[i] <- ""
    }
    for (side in c("lb", "ub")) {
      priors[[side]][rows & is.na(priors[[side]])] <- priors[[side]][i]
    }
  }
  priors
}
