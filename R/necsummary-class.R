#' Class \code{necsummary} of single-equation summaries
#'
#' \code{\link{summary}} returns a \code{necsummary} for a
#' \code{\link{bayesnecfit}}. It contains the \pkg{brms} summary of the fit,
#' the name of the equation, its no-effect estimate, any ECx estimates, its
#' Bayesian R2 and its divergent transitions.
#'
#' @name necsummary-class
#' @aliases necsummary
#' @docType class
#'
#' @details
#' See \code{methods(class = "necsummary")} for the available methods.
#'
#' @slot brmssummary The summary of the \code{\link[brms]{brmsfit}}, with
#' posterior medians, and with the suffix \code{_Intercept} removed from the
#' names of the population-level parameters.
#' @slot model A \code{\link[base]{character}} string naming the fitted
#' equation.
#' @slot is_ecx A \code{\link[base]{logical}} value, \code{TRUE} where the
#' equation has no \code{nec} parameter.
#' @slot ne_type A \code{\link[base]{character}} string giving the type of the
#' no-effect estimate: \code{"NEC"}, \code{"NSEC"}, or \code{"N(S)EC"} where
#' the two blocks of a two-block family give an NEC and an NSEC.
#' @slot nec_vals The no-effect estimate (median and 95% credible interval):
#' the NSEC for an ECx or hormesis equation, otherwise the NEC. Where any
#' posterior draw is beyond the prediction range, the attribute
#' \code{"censored_summary"} marks the entries that are an end of that range
#' instead of a quantile, and gives the number of draws beyond each end. Where
#' more than 7.5% of the draws of a sampled NEC are within the outer 5% of its
#' prior range, the attribute \code{"prior_bound_summary"} gives the record
#' described in \code{\link{nec}}, and the printed summary includes a note.
#' @slot ecs Where \code{ecx = TRUE}, a \code{\link[base]{list}} of the ECx
#' estimates, one element per value of \code{ecx_vals}; see
#' \code{\link{summary}}.
#' @slot bayesr2 The Bayesian R2 of the fit, from
#' \code{\link[brms]{bayes_R2}}.
#' @slot divergences A named \code{\link[base]{numeric}} vector of length 1
#' giving the number of divergent transitions after warmup, \code{NA} for a
#' model not sampled by NUTS.
#' @slot divergence_draws A named \code{\link[base]{numeric}} vector of
#' length 1 giving the number of retained draws over which the divergent
#' transitions were counted. Absent from a summary saved by an earlier version
#' of \pkg{bayesnec}, in which case \code{divergence_cutoff} is a count.
#' @slot divergence_cutoff The proportion of retained draws above which the
#' divergent transitions are reported in a printed warning.
#' @slot failed_models Any equations of the requested set that could not be
#' fitted, with the priors and initial values used. See
#' \code{\link{failed_models}}.
#' @slot bnec_version The installation of \pkg{bayesnec} used to fit the
#' equation, as \code{\link{bnec_version}} returns it.
#'
#' @seealso
#'   \code{\link{bayesnec}},
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecfit}},
#'   \code{\link{bayesmanecfit}},
#'   \code{\link{manecsummary}}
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

#' Test whether an object is a \code{necsummary}
#'
#' @param x An \R object.
#'
#' @return \code{TRUE} where \code{x} inherits from \code{necsummary},
#' otherwise \code{FALSE}.
is_necsummary <- function(x) {
  inherits(x, "necsummary")
}
