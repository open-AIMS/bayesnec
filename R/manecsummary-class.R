#' Class \code{manecsummary} of model set summaries
#'
#' \code{\link{summary}} returns a \code{manecsummary} for a
#' \code{\link{bayesmanecfit}}. It contains the equations, family and model
#' weights of the set, the model-averaged no-effect estimate, any ECx
#' estimates, the Bayesian R2 of each equation, and the results of the
#' convergence, divergence and control checks, which are printed as warnings.
#'
#' @name manecsummary-class
#' @aliases manecsummary
#' @docType class
#'
#' @details
#' See \code{methods(class = "manecsummary")} for the available methods.
#'
#' @slot models A \code{\link[base]{character}} vector naming the fitted
#' equations.
#' @slot family A \code{\link[base]{list}} of the family and link lines of the
#' \pkg{brms} summary, which apply to every equation.
#' @slot sample_size The number of draws in the model average, the smallest
#' number of posterior draws among the equations.
#' @slot mod_weights A matrix with one row per equation of the model
#' statistics in \code{mod_stats} of the \code{\link{bayesmanecfit}},
#' including the model weight \code{wi}, without the columns that are
#' \code{NA} for every equation.
#' @slot mod_weights_method The weighting method, as the class of the weights
#' that \pkg{loo} returns, such as \code{"pseudobma_bb_weights"}.
#' @slot mod_weights_leave_out What was left out when the scores behind the
#' weights were calculated: the grouping variable whose levels were left out
#' whole, \code{"observation"} or \code{"kfold"}.
#' @slot ecx_mods A \code{\link[base]{character}} vector naming the equations
#' that have no \code{nec} parameter, or \code{NULL} where every equation has
#' one.
#' @slot nec_vals The model-averaged no-effect estimate (median and 95%
#' credible interval), labelled NEC, NSEC or N(S)EC as described for
#' \code{ne_type} in \code{\link{bayesmanecfit}}. Where any model-averaged
#' draw is beyond the prediction range, the attribute
#' \code{"censored_summary"} marks the entries that are an end of that range
#' instead of a quantile, and gives the number of model-averaged draws beyond
#' each end. Where more than 7.5% of the model-weighted draws of the equations
#' with a sampled NEC are within the outer 5% of their prior range, the
#' attribute \code{"prior_bound_summary"} gives the record for each equation
#' described in \code{\link{nec}}, and the printed summary includes a note.
#' @slot ecs Where \code{ecx = TRUE}, a \code{\link[base]{list}} of the
#' model-averaged ECx estimates, one element per value of \code{ecx_vals}; see
#' \code{\link{summary}}.
#' @slot bayesr2 A data frame of the Bayesian R2 of each equation, from
#' \code{\link[brms]{bayes_R2}}.
#' @slot rhat_issues A named \code{\link[base]{list}} with one logical value
#' per equation, \code{TRUE} where the equation fails \code{rhat_cutoff}; see
#' \code{\link{rhat}}.
#' @slot rhat_cutoff The Rhat threshold used.
#' @slot divergences A named \code{\link[base]{numeric}} vector giving the
#' number of divergent transitions after warmup for each equation, \code{NA}
#' for an equation not sampled by NUTS.
#' @slot divergence_draws A named \code{\link[base]{numeric}} vector giving
#' the number of retained draws of each equation, over which its divergent
#' transitions were counted. Absent from a summary saved by an earlier version
#' of \pkg{bayesnec}, in which case \code{divergence_cutoff} is a count.
#' @slot divergence_cutoff The proportion of retained draws above which the
#' divergent transitions of an equation are reported in a printed warning.
#' @slot fit_issues A named \code{\link[base]{list}} with one logical value
#' per equation, \code{TRUE} where the control check fails
#' \code{fit_ratio_cutoff}, or \code{NULL} where \code{check_fit = FALSE} or
#' the check could not be run.
#' @slot fit_ratio_cutoff The threshold of the control check.
#' @slot failed_models Any equations of the requested set that could not be
#' fitted, with the priors and initial values used. See
#' \code{\link{failed_models}}.
#' @slot bnec_version The installation of \pkg{bayesnec} used to fit each
#' equation, as \code{\link{bnec_version}} returns it.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecfit}},
#'   \code{\link{bayesmanecfit}},
#'   \code{\link{necsummary}}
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

#' Test whether an object is a \code{manecsummary}
#'
#' @param x An \R object.
#'
#' @return \code{TRUE} where \code{x} inherits from \code{manecsummary},
#' otherwise \code{FALSE}.
#'
#' @examples
#' library(bayesnec)
#' data(manec_example)
#' is_manecsummary(manec_example)
#' \donttest{
#' is_manecsummary(summary(manec_example))
#' }
#'
#' @export
is_manecsummary <- function(x) {
  inherits(x, "manecsummary")
}
