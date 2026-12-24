#' The share of the smallest tested gap that a change in the curve must span
#'
#' Under \code{prior_type = "regularizing"} the steepness of each equation is
#' bounded so that its curve falls from 90\% to 10\% of its range over no less
#' than \code{steepness_rho} times the smallest gap between adjacent tested
#' predictor values. The bound on \code{slope} applies the same share to the
#' rise or fall that \code{slope} sets. See \code{steepness_bounds()}.
#'
#' @noRd
steepness_rho <- 0.1

#' The upper bound on \code{f} of \code{ecxll5} in the "regularizing" set
#'
#' The 90-to-10\% span of \code{ecxll5} falls as \code{f} grows, so the bound
#' on \code{beta} uses the span constant at this value. See
#' \code{ecxll5_span_constant()}.
#'
#' @noRd
ecxll5_f_max <- 2

#' The span constant of \code{ecxll5}
#'
#' @param f The asymmetry parameter \code{f}.
#'
#' @details The curve falls from 90\% to 10\% of its range over
#' \code{K(f) / exp(beta)}, where
#' \code{K(f) = log(0.1^(-1/F) - 1) - log(0.9^(-1/F) - 1)} and
#' \code{F = exp(f)}. \code{K(f)} decreases with \code{f} towards the
#' \code{ecxwb1} constant, \code{log(log(10) / log(10/9))}.
#'
#' @return A \code{\link[base]{numeric}} value.
#'
#' @noRd
ecxll5_span_constant <- function(f) {
  # log(exp(t) - 1) overflows at small f and loses precision at large f.
  at <- function(p) {
    t <- -log(p) * exp(-f)
    t + log(-expm1(-t))
  }
  at(0.1) - at(0.9)
}

#' The span constant of \code{ecxhormebc4} and \code{ecxhormebc5}
#'
#' @details Above \code{bot}, both curves are \code{(k + u) / (1 + exp(u))}
#' up to a scale, with \code{u = exp(beta) * (x - ec50)} and \code{k} set by
#' \code{top}, \code{bot}, \code{slope} and \code{ec50}. Their 90-to-10\% span
#' times \code{exp(beta)} rises with \code{k} from this constant, the span of
#' \code{v * exp(-v)} past its peak, to the logistic \code{log(81)}.
#'
#' @return A \code{\link[base]{numeric}} value, about 3.358.
#'
#' @importFrom stats uniroot
#'
#' @noRd
hormesis_span_constant <- function() {
  # log(v * exp(-v)) - log(exp(-1)) = log(p), solved past the peak at v = 1.
  past_peak <- function(p) {
    uniroot(function(v) log(v) - v + 1 - log(p), c(1, 50),
            tol = .Machine$double.eps^0.5)$root
  }
  past_peak(0.1) - past_peak(0.9)
}

#' The parameter an equation's steepness bound applies to, and its constant
#'
#' @param model The name of one equation.
#'
#' @details For each equation listed, the curve falls from 90\% to 10\% of
#' its range over at least \code{constant / exp(par)}, on the fitted predictor
#' scale where \code{axis = "fitted"} and on its log where
#' \code{axis = "log"}. A hormesis term widens the span, so the hormesis
#' equations take the smallest span over their \code{slope}.
#'
#' \code{necsigm} and \code{neclinhorme} have no bound: no constant bound on
#' one parameter gives the span of \code{necsigm}, and the line of
#' \code{neclinhorme} has no lower asymptote.
#'
#' @return A \code{\link[base]{list}} with elements \code{par},
#' \code{constant} and \code{axis}, or \code{NULL} for an equation with no
#' steepness bound.
#'
#' @noRd
steepness_rule <- function(model) {
  weibull <- log(log(10) / log(10 / 9))
  rule <- function(constant, par = "beta", axis = "fitted") {
    list(par = par, constant = constant, axis = axis)
  }
  switch(
    model,
    nec3param = , nec4param = , ecxexp = , nechorme = , nechorme4 = ,
    nechormepwr = , nechorme4pwr = , nechormepwr01 = rule(log(9)),
    ecx4param = , ecxll3 = , ecxll4 = rule(log(81)),
    ecxwb1 = , ecxwb2 = , ecxwb1p3 = , ecxwb2p3 = rule(weibull),
    ecxll5 = rule(ecxll5_span_constant(ecxll5_f_max)),
    ecxhormebc4 = , ecxhormebc5 = rule(hormesis_span_constant()),
    ecxsigm = rule(weibull, par = "d", axis = "log"),
    NULL
  )
}

#' The constant in the bound on \code{slope}, and what it measures
#'
#' @param model The name of one equation.
#' @param response_range The observed range of the response on the link scale.
#'
#' @details \code{slope} sets a rate of change of the response with the
#' predictor in most of the equations that have it: \code{exp(slope)} is the
#' fall per predictor unit of \code{neclin} and \code{ecxlin}, and the rise per
#' predictor unit of \code{nechorme}, \code{nechorme4}, \code{neclinhorme},
#' \code{ecxhormebc4} and \code{ecxhormebc5}. The constant is then
#' \code{response_range}, so that the rate is bounded at
#' \code{response_range / (steepness_rho * g)}. Under that bound the response
#' changes by its whole observed range over no less than \code{steepness_rho}
#' times the smallest tested gap, the distance an equation at the decline bound
#' takes to fall from 90\% to 10\% of its range.
#'
#' In \code{nechormepwr01} the rise is the logistic
#' \code{1 / (1 + (1 / top - 1) * exp(-exp(slope) * x))}, which climbs from
#' 10\% to 90\% of its range over \code{log(81) / exp(slope)} at most. That
#' widest span is approached as \code{top} approaches zero and is the constant,
#' so the bound is derived from the predictor alone and does not depend on
#' \code{top}.
#'
#' \code{nechormepwr} and \code{nechorme4pwr} take no bound. Their rise,
#' \code{x^(1 / (1 + exp(slope)))}, tends to 1 at every positive predictor
#' value as \code{slope} grows, so a larger \code{slope} flattens the rise
#' instead of steepening it.
#'
#' @return A \code{\link[base]{list}} with elements \code{par},
#' \code{constant} and \code{axis}, or \code{NULL} for an equation whose
#' \code{slope} takes no bound.
#'
#' @noRd
slope_rule <- function(model, response_range) {
  rule <- function(constant) {
    list(par = "slope", constant = constant, axis = "fitted")
  }
  switch(
    model,
    neclin = , ecxlin = , nechorme = , nechorme4 = , neclinhorme = ,
    ecxhormebc4 = , ecxhormebc5 = rule(response_range),
    nechormepwr01 = rule(log(81)),
    NULL
  )
}

#' The smallest gap between adjacent tested predictor values
#'
#' @param levels A \code{\link[base]{numeric}} vector of predictor values, or
#' a \code{\link[base]{list}} of them, one per level of a joint fit.
#'
#' @param log_scale Whether to measure the gaps on the log scale of the
#' positive values.
#'
#' @details Ignore non-finite values and differences within rounding error
#' of adjacent concentrations. For a list, take the smallest gap over levels.
#'
#' @return A \code{\link[base]{numeric}} value, or \code{NA} where no series
#' has two distinct values.
#'
#' @noRd
smallest_tested_gap <- function(levels, log_scale = FALSE) {
  if (!is.list(levels)) {
    levels <- list(levels)
  }
  gaps <- vapply(levels, function(x) {
    x <- sort(unique(as.numeric(x[is.finite(x)])))
    if (log_scale) x <- x[x > 0]
    if (length(x) < 2) {
      return(NA_real_)
    }
    # A tolerance based on the whole range can merge a low dose with zero.
    # Compare each pair before taking logs so a change of units has no effect.
    lower <- x[-length(x)]
    d <- diff(x)
    tolerance <- 4 * .Machine$double.eps * pmax(abs(lower), abs(x[-1]))
    distinct <- d > tolerance
    if (log_scale) {
      # Use log1p for close pairs and avoid an overflowing ratio for wide ones.
      d <- ifelse(d < lower, log1p(d / lower), diff(log(x)))
    }
    d <- d[distinct]
    if (length(d)) min(d) else NA_real_
  }, numeric(1))
  if (all(is.na(gaps))) NA_real_ else min(gaps, na.rm = TRUE)
}

#' Upper bounds on the shape parameters in the "regularizing" set
#'
#' @param model The name of one equation.
#' @param tested_levels The tested predictor values on the fitted scale, as
#' \code{smallest_tested_gap()} takes them.
#' @param response_range The observed range of the response on the link scale,
#' which \code{slope_rule()} reads for the equations whose \code{slope} is a
#' rate. \code{NA} leaves those equations unbounded.
#'
#' @details Each bound is \code{log(constant / (steepness_rho * g))}, with the
#' constant from \code{steepness_rule()} for the decline and from
#' \code{slope_rule()} for \code{slope}, and \code{g} the smallest gap between
#' tested values on the rule's axis. The two differ in what the constant
#' measures: a distance along the predictor for the decline, and a response
#' range or a logistic span for \code{slope}. The control is included on the
#' fitted axis and dropped on the log axis, where only positive values have a
#' position. Where no gap exists the bound is \code{NA}. \code{f} of
#' \code{ecxll5} is bounded at \code{ecxll5_f_max} whatever the gap.
#'
#' @return A named \code{\link[base]{numeric}} vector with elements
#' \code{beta}, \code{slope}, \code{d} and \code{f}, \code{NA} where a
#' parameter is unbounded.
#'
#' @noRd
steepness_bounds <- function(model, tested_levels, response_range = NA_real_) {
  out <- c(beta = NA_real_, slope = NA_real_, d = NA_real_, f = NA_real_)
  if (model == "ecxll5") {
    out[["f"]] <- ecxll5_f_max
  }
  rules <- list(steepness_rule(model), slope_rule(model, response_range))
  for (rule in rules) {
    # A response of one value gives a constant of zero, and no bound.
    if (is.null(rule) || !is.finite(rule$constant) || rule$constant <= 0) {
      next
    }
    g <- smallest_tested_gap(tested_levels, log_scale = rule$axis == "log")
    if (is.finite(g)) {
      out[[rule$par]] <- log(rule$constant / steepness_rho) - log(g)
    }
  }
  out
}

# brms generates independent prior draws by rejection, with no retry limit.
# Check the applied bound, which may be shared by several level coefficients.
rare_beta_prior <- function(priors, level_spec = NULL) {
  p <- as.data.frame(priors)
  beta <- p$class == "b" & grepl("^(hu|zi)?beta", p$nlpar)
  p <- shared_prior_bounds(p[beta, , drop = FALSE])
  upper <- suppressWarnings(as.numeric(p$ub))
  dist <- gsub("[[:space:]]", "", p$prior)
  normal <- which(is.finite(upper) & grepl("^normal[(][^,]+,[^,]+[)]$", dist))
  for (i in normal) {
    args <- strsplit(substring(dist[i], 8, nchar(dist[i]) - 1), ",", fixed = TRUE)
    pars <- suppressWarnings(as.numeric(args[[1]]))
    if (!all(is.finite(pars)) || pars[2] <= 0 ||
        upper[i] >= qnorm(1e-6, pars[1], pars[2])) next
    # A vector bound still applies when every level overrides the shared
    # distribution. Only the individual distributions generate draws.
    if (!nzchar(p$coef[i]) && !is.null(level_spec) &&
        !isTRUE(level_spec$composed)) {
      overrides <- p$coef[p$nlpar == p$nlpar[i] & nzchar(dist)]
      if (all(level_coef_names(level_spec) %in% overrides)) next
    }
    return(TRUE)
  }
  FALSE
}
