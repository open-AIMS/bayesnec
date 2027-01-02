#' The 'bayesnec' package
#'
#' @description Fits concentration–response (dose–response) models with
#' Bayesian methods, using \pkg{brms} (Burkner 2018), to estimate effect
#' concentrations (ECx) and no-effect toxicity values: the NEC (Fox 2010), the
#' NSEC (Fisher and Fox 2023) and the N(S)EC (Fisher et al. 2023). Fisher et
#' al. (2024) describe the package, and \code{\link{bnec}} is the main fitting
#' function. The package supersedes jagsNEC (Fisher et al. 2020), which was
#' implemented with R2jags (Su and Yajima 2024).
#' @name bayesnec-package
#' @aliases bayesnec
#' @importFrom ggplot2 autoplot
#' @importFrom brms bernoulli Beta negbinomial beta_binomial
#'
#' @references
#' Burkner P-C (2018) Advanced Bayesian Multilevel Modeling with the R Package
#' brms. The R Journal, 10: 395–411. doi:10.32614/RJ-2018-017.
#' 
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
#' Fisher R, Ricardo GF, Fox, DR (2020) jagsNEC: A Bayesian No Effect
#' Concentration (NEC) package. doi:10.5281/ZENODO.3966864.
#' 
#' Su Y, Yajima M (2024). R2jags: Using R to Run 'JAGS'. R package version
#' 0.8-9, <https://CRAN.R-project.org/package=R2jags>.
#' 
#' Fox DR (2010). A Bayesian Approach for Determining the No Effect
#' Concentration and Hazardous Concentration in Ecotoxicology. Ecotoxicology
#' and Environmental Safety, 73(2), 123–131. doi: 10.1016/j.ecoenv.2009.09.012.
"_PACKAGE"
