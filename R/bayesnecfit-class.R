#' Class \code{bayesnecfit} of single equations fitted by \code{bnec()}
#'
#' A \code{bayesnecfit} is returned by \code{\link{bnec}} where one equation
#' is fitted. It contains the \code{\link[brms]{brmsfit}}, the name of the
#' equation, the initial values, the validated \code{\link{bayesnecformula}},
#' the posterior parameter estimates, the predictions over a grid of predictor
#' values, the no-effect estimate and its posterior, and fit statistics.
#'
#' @name bayesnecfit-class
#' @aliases bayesnecfit
#' @docType class
#'
#' @details See \code{methods(class = "bayesnecfit")} for the available
#' methods. Each parameter estimate, and \code{ne}, is the posterior median and
#' 95% credible interval on the scale the equation was fitted on. With a log
#' or logit link, \code{top} and \code{bot} are on the linear-predictor scale.
#' Where \code{crf()} transforms the predictor inline, \code{ec50}, \code{ne}
#' and \code{ne_posterior} are on the transformed scale, whereas
#' \code{\link{nec}} returns the no-effect estimate on the recorded scale by
#' default.
#'
#' @slot fit The fitted Bayesian model of class \code{\link[brms]{brmsfit}}.
#' @slot model A \code{\link[base]{character}} string naming the fitted
#' equation.
#' @slot init A \code{\link[base]{list}} of the initial values used to fit the
#' model.
#' @slot bayesnecformula An object of class \code{\link{bayesnecformula}} and
#' \code{\link[stats]{formula}}.
#' @slot call_args A \code{\link[base]{list}} of the settings of the fitting
#' call that \code{\link{amend}} reuses; see \code{\link{prebayesnecfit}}.
#' @slot retained_data A \code{\link[base]{data.frame}} of the columns of the
#' data supplied to \code{\link{bnec}} that \code{brm()} omitted from its
#' stored model frame, in the order of the fitted rows. Absent where every
#' supplied column was used.
#' @slot pred_vals A \code{\link[base]{list}} with \code{data}, a
#' \code{\link[base]{data.frame}} of the posterior predictions summarised over
#' a grid of predictor values set by \code{resolution} and \code{x_range}.
#' Where a group term spans concentrations, the summaries describe the
#' population curve, with every group deviation set to zero. The flags
#' \code{observed_levels = TRUE} and \code{band = "population"} are then set,
#' because the no-effect estimate is calculated from the observed levels while
#' the band is that of the population curve. The draws are not stored;
#' \code{posterior_epred(x, newdata = bnec_newdata(x, resolution = 1000),
#' re_formula = NA)} returns them. Where a fit saved by an earlier version of
#' \pkg{bayesnec} has a group term that spans concentrations and lacks either
#' flag, a warning is given when these values are displayed, naming the
#' \code{\link{amend}} call that rebuilds them.
#' @slot top The estimate of the parameter \code{top}.
#' @slot beta The estimate of the parameter \code{beta}.
#' @slot ne The no-effect estimate: the NEC for \code{nec3param},
#' \code{nec4param}, \code{neclin} and \code{necsigm}, and the NSEC for an ECx
#' or hormesis equation.
#' @slot f The estimate of the parameter \code{f}, \code{NA} where the
#' equation has none.
#' @slot bot The estimate of the parameter \code{bot}, \code{NA} where the
#' equation has none.
#' @slot d The estimate of the parameter \code{d}, \code{NA} where the
#' equation has none.
#' @slot slope The estimate of the parameter \code{slope}, \code{NA} where the
#' equation has none.
#' @slot ec50 The estimate of the parameter \code{ec50}, \code{NA} where the
#' equation has none.
#' @slot dispersion The summary of the dispersion statistic that
#' \code{\link{dispersion}} returns with \code{summary = TRUE}, or a vector of
#' \code{NA} values for a family for which it is not calculated.
#' @slot predicted_y The posterior summary of the fitted values for the
#' observed data, with every group deviation set to zero.
#' @slot residuals The residuals of the observed data, averaged over the
#' posterior draws.
#' @slot ne_posterior The posterior of the no-effect estimate, one value per
#' draw. The attribute \code{"censored"} marks the draws beyond either end
#' of the prediction range, which are ranked in a summary without being
#' assigned a value. An NSEC draw beyond the range is stored as \code{Inf} above it and
#' \code{-Inf} below it, the form in which \code{\link{nec}} and
#' \code{\link{nsec}} return a censored draw with \code{posterior = TRUE}.
#' @slot ne_type A \code{\link[base]{character}} string giving the type of the
#' no-effect estimate. \code{"NEC"} is the sampled no-effect concentration of
#' \code{nec3param}, \code{nec4param}, \code{neclin} or \code{necsigm} (Fox
#' 2010). \code{"NSEC"} is the no-significant-effect concentration of an ECx or
#' hormesis equation, estimated from its curve (Fisher and Fox 2023). For a
#' two-block family, \code{"N(S)EC"} combines an NEC from one block and an
#' NSEC from the other (Fisher et al. 2023). A hormesis threshold equation
#' still has a sampled \code{nec} parameter, the concentration at which its
#' decline term starts; \code{\link{curve_params}} returns it.
#' @slot hurdle For a two-block family only, a \code{\link[base]{list}} of
#' \code{mu_ne_posterior}, the no-effect draws before the blocks are combined;
#' \code{hu_ne_posterior}, the draws of the \code{nec} parameter of the second
#' block, or \code{NULL} where its equation has none; the parameter estimates
#' of the second block (\code{hu_params}); its type (\code{hu_ne_type}); and
#' the type of the combined estimate (\code{ne_type}).
#' @slot failed_models Present only where equations requested from
#' \code{\link{bnec}} failed to fit; see \code{\link{failed_models}}.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesmanecfit}},
#'   \code{\link{bayesnecformula}}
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

#' Checks if argument is a \code{\link{bayesnecfit}} object
#'
#' @param x An \R object
#'
#' @noRd
is_bayesnecfit <- function(x) {
  inherits(x, "bayesnecfit")
}
