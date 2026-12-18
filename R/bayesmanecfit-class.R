#' Class \code{bayesmanecfit} of model sets fitted by \code{bnec()}
#'
#' A \code{bayesmanecfit} is returned by \code{\link{bnec}} where more than
#' one equation fits. It contains the fit of each equation, the model
#' statistics and weights, and the model-averaged predictions, residuals and
#' no-effect estimate (an NEC, NSEC or N(S)EC).
#'
#' @name bayesmanecfit-class
#' @aliases bayesmanecfit
#' @docType class
#'
#' @details See \code{methods(class = "bayesmanecfit")} for the available
#' methods. The draws of the model average are taken from the posterior of
#' each equation in proportion to its model weight, which is a pseudo-BMA weight unless another
#' method is named in \code{loo_controls} (see \code{\link{bnec}}).
#'
#' @slot mod_fits A named \code{\link[base]{list}} of
#' \code{\link{prebayesnecfit}} objects, one per fitted equation.
#' @slot retained_data A \code{\link[base]{data.frame}} of the columns of the
#' data supplied to \code{\link{bnec}} that \code{brm()} omitted from its
#' stored model frame, stored once for the set in the order of the fitted
#' rows. Absent where every supplied column was used.
#' @slot success_models A \code{\link[base]{character}} vector naming the
#' equations that fitted successfully.
#' @slot mod_stats A \code{\link[base]{data.frame}} with one row per
#' equation: \code{model}; \code{waic}; \code{elpd}, the expected log
#' predictive density from which the weights are calculated; \code{wi}, the
#' model weight; and the dispersion summary of each equation
#' (\code{dispersion_Estimate}, \code{dispersion_Q2.5},
#' \code{dispersion_Q97.5} and \code{dispersion_P_over_1}; see
#' \code{\link{dispersion}}). The attributes \code{"method"} and
#' \code{"leave_out"} of \code{wi} name the weighting method and what was left
#' out when \code{elpd} was calculated: the grouping variable whose levels were
#' left out, \code{"observation"} or \code{"kfold"}. See the
#' \code{loo_controls} argument of \code{\link{bnec}}.
#' @slot sample_size The number of draws in the model average, the smallest
#' number of posterior draws among the equations.
#' @slot w_draw_index A \code{\link[base]{list}} of the row indices of the
#' posterior draws of each equation that form the model average. Every call
#' on the object uses this subset, so \code{fitted}, \code{posterior_epred},
#' \code{ecx} and \code{nsec} return the same result on each call and agree
#' with \code{w_ne_posterior} and \code{w_pred_vals}. \code{predict} and
#' \code{posterior_predict} simulate new observations, so they vary between
#' calls unless a seed is set, as for a \code{\link[brms]{brmsfit}}.
#' @slot w_draw_seed The seed that generated \code{w_draw_index}, used where a
#' caller requests a different number of draws. An object saved by an earlier
#' version of \pkg{bayesnec} has neither element, and a fixed seed is used.
#' @slot w_ne_posterior The model-averaged posterior of the no-effect
#' estimate. Draws beyond the prediction range are recorded and stored as
#' described for \code{ne_posterior} in \code{\link{bayesnecfit}}.
#' @slot w_predicted_y The model-averaged fitted values for the observed data.
#' @slot w_residuals The model-averaged residuals: the observed response minus
#' \code{w_predicted_y}.
#' @slot w_pred_vals A \code{\link[base]{list}} with \code{data}, a
#' \code{\link[base]{data.frame}} of the model-averaged posterior predictions
#' summarised over a grid of predictor values set by \code{resolution} and
#' \code{x_range}, and the \code{observed_levels} and \code{band} flags
#' described for \code{pred_vals} in \code{\link{bayesnecfit}}. The draws are
#' not stored; \code{posterior_epred(x, newdata = bnec_newdata(x, resolution =
#' 1000), re_formula = NA)} returns them, drawn from the equations in the same
#' weighted proportions where no group term spans concentrations. Where a fit
#' saved by an earlier version of \pkg{bayesnec} has a group term that spans
#' concentrations and lacks either flag, a warning is given when these values
#' are displayed, naming the \code{\link{amend}} call that rebuilds them.
#' @slot w_ne The median and 95% credible interval of \code{w_ne_posterior}.
#' @slot ne_type A \code{\link[base]{character}} string giving the type of the
#' model-averaged no-effect estimate: \code{"NEC"} where every equation has
#' a sampled no-effect concentration (\code{nec3param}, \code{nec4param},
#' \code{neclin} or \code{necsigm}; Fox 2010), \code{"NSEC"} where every
#' equation is an ECx or hormesis equation, whose no-significant-effect
#' concentration is estimated from its curve (Fisher and Fox 2023), and
#' \code{"N(S)EC"} for the model-averaged mixture of the two (Fisher et al.
#' 2023).
#' @slot failed_models Present only where equations requested from
#' \code{\link{bnec}} failed to fit; see \code{\link{failed_models}}.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecfit}}
#'
#' @references
#' Fisher R, Barneche DR, Ricardo GF, Fox, DR (2024) An R Package for
#' Concentration-Response Modeling and Estimation of Toxicity Metrics
#' doi:10.18637/jss.v110.i05.
#' 
#' Fisher R, Fox DR (2023). Introducing the no significant effect concentration 
#' (NSEC). Environmental Toxicology and Chemistry, 42(9), 2019–2028.
#' doi: 10.1002/etc.5610.
#'
#' Fisher R, Fox DR, Negri AP, van Dam J, Flores F, Koppel D (2023). Methods for
#' estimating no-effect toxicity concentrations in ecotoxicology. Integrated 
#' Environmental Assessment and Management. doi:10.1002/ieam.4809.
#' 
#' Fox DR (2010). A Bayesian Approach for Determining the No Effect
#' Concentration and Hazardous Concentration in Ecotoxicology. Ecotoxicology
#' and Environmental Safety, 73(2), 123–131. doi: 10.1016/j.ecoenv.2009.09.012.
#'
NULL

#' Checks if argument is a \code{\link{bayesmanecfit}} object
#'
#' @param x An \R object
#'
#' @noRd
is_bayesmanecfit <- function(x) {
  inherits(x, "bayesmanecfit")
}
