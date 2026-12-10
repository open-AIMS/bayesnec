#' Whether \code{...} names \code{model_survival} or an abbreviation of it
#'
#' @param args The names of \code{...}, or \code{NULL}.
#' @return \code{TRUE} or \code{FALSE}.
#' @noRd
has_removed_survival_arg <- function(args) {
  # ...names() is NULL when no argument is passed, and startsWith() refuses it.
  args <- as.character(args)
  any(nchar(args) > nchar("model") & startsWith("model_survival", args))
}

#' bnec
#'
#' Fits a variety of NEC models using Bayesian analysis and provides a model
#' averaged predictions based on WAIC model weights
#' 
#' @param formula Either a \code{\link[base]{character}} string defining an
#' R formula or an actual \code{\link[stats]{formula}} object. See
#' \code{\link{bayesnecformula}} and \code{\link{check_formula}}.
#' @param data A \code{\link[base]{data.frame}} containing the data to use with
#' the \code{formula}. Every variable the \code{formula} names must be
#' complete: a row with an \code{NA} or \code{NaN} in any of them is refused
#' rather than removed, so that the fit is never run on a smaller sample than
#' was supplied without the user having chosen that. An \code{Inf} in the
#' predictor or the response is refused as well. Apply
#' \code{\link[stats]{na.omit}} before calling \code{bnec} where those rows
#' are to be discarded.
#' @param x_range A range of predictor values over which to consider extracting
#' ECx.
#' @param resolution The length of the predictor vector used for posterior
#' predictions, and over which to extract ECx values. Large values will be
#' slower but more precise.
#' @param sig_val Probability value to use as the lower quantile to test
#' significance of the predicted posterior values against the control
#' concentration, to estimate NEC as an
#' interpolated NOEC value from smooth ECx curves.
#' @param x_control \code{NULL} uses the lowest observed predictor value as
#' the control. One finite number states the control concentration on the
#' recorded predictor scale. It sets the lower bound of the default
#' \code{nec} and \code{ec50} priors, the prediction grid, the stored
#' no-effect estimate, and the defaults of \code{ecx()}, \code{nsec()}
#' and \code{ecnsec()}. It must lie below the highest observed value, and
#' cannot be negative, after any \code{crf()} transformation, where the
#' predictor is treated as a concentration (see \code{predictor_scale}). If
#' \code{x_range} is supplied, its lower end must equal the control.
#' A control below the observed range extrapolates the curve. With
#' \code{prior_type = "regularizing"}, the mean for the \code{top} prior is
#' taken over the lowest concentrations tested from the control upwards, and
#' an unobserved control requires a supplied \code{top} prior.
#' @param loo_controls A named \code{\link[base]{list}} of up to five
#' elements. "fitting" and "weights" are each a named \code{\link[base]{list}}
#' containing the desired arguments to be passed on to \code{\link[brms]{loo}}
#' (via "fitting") or to the weighting function (via "weights"). "weights"
#' names a \code{method}, "pseudobma" or "stacking", and the arguments of
#' \code{\link[loo]{pseudobma_weights}} (\code{BB}, \code{BB_n} and
#' \code{alpha}) or of \code{\link[loo]{stacking_weights}}
#' (\code{optim_method} and \code{optim_control}); any other argument is
#' refused. If no \code{method} is named, \pkg{bayesnec} uses "pseudobma",
#' whichever function assembles the model set. "leave_out" is "group" (the
#' default), "observation" or "kfold", and sets what is left out when the
#' score behind the weights is computed. Under "group", where each level of a
#' group-level term is observed at a single concentration, each level is left
#' out whole; otherwise, and always under "observation", each observation is
#' left out. "kfold" selects the exact K-fold scores that
#' \code{\link{kfold_weights}} stores with each equation. \code{bnec()} refuses
#' it, as do \code{update()} and an \code{amend()} that adds an equation,
#' because a new fit has no such score. "refit" is \code{FALSE} (the default)
#' or \code{TRUE}, and applies
#' under "group" only: where \code{TRUE}, each equation is refitted without
#' each level whose Pareto k is at or above 0.7. The "fitting" arguments
#' apply to the score computed by leaving out each observation.
#' "report_k" is \code{TRUE} (the default) or \code{FALSE}. For a model set,
#' it reports Pareto k at or above 0.7 for equations with at least 0.01 model
#' weight, using the LOO scores selected for weighting. Set it to \code{FALSE}
#' after assessing the diagnostic to silence the message. This does not change
#' the scores or weights. With fewer than about 2200 posterior draws, values
#' below 0.7 can exceed the draw-dependent reliability threshold used by
#' \pkg{loo}; these are reported separately and are not selected for refitting
#' by \code{refit = TRUE}. Every equation's observation-wise LOO criterion is
#' retained in
#' \code{fit$mod_fits[[model]]$fit$criteria$loo}; where groups were left out,
#' the selected criterion, including its Pareto k values, is in
#' \code{fit$mod_fits[[model]]$fit$criteria$logo}, even for equations with less
#' than 0.01 weight. Exact K-fold scores are stored in \code{criteria$kfold}.
#' See Details, under model averaging.
#' \code{\link{amend}}, \code{update} and \code{\link{pull_out}} operate on an
#' existing set. They keep the "fitting" arguments it was built with unless
#' the caller names "fitting", and the method it was weighted by unless the
#' caller names another. \code{\link{pull_out}} keeps the set's scores and
#' weights: it reports and ignores "weights", "leave_out" and "refit".
#' \code{\link[base]{c}} and \code{+} take no \code{loo_controls} argument;
#' see \code{\link{c.bnecfit}} for how they decide the method. See
#' ?\code{\link[loo]{pseudobma_weights}} for further info.
#' @param x_var Removed in version 2.0. Use formula instead. Used to be a
#' \code{\link[base]{character}} indicating the column heading
#' containing the predictor (concentration) variable.
#' @param y_var  Removed in version 2.0. Use formula instead. Used to be a
#' \code{\link[base]{character}} indicating the column heading
#' containing the response variable.
#' @param model Removed in version 2.0. Use formula instead. Used to be a
#' \code{\link[base]{character}} vector indicating the model(s)
#' to fit. See Details for more information.
#' @param trials_var Removed in version 2.0. Use formula instead. Used to be a
#' \code{\link[base]{character}} indicating the column
#' heading for the number of "trials" for binomial or "beta_binomial" response
#' data, as it appears in "data" (if data is supplied).
#' @param random Removed in version 2.0. Use formula instead. Used to be a
#' named \code{\link[base]{list}} containing the random model
#' formula to apply to model parameters.
#' @param random_vars Removed in version 2.0. Use formula instead. Used to be a
#' \code{\link[base]{character}} vector containing the
#' names of the columns containing the variables used in the random model
#' formula.
#' @param prior An optional \code{\link[brms]{brmsprior}} object (or, when
#' multiple models are fitted, a named \code{\link[base]{list}} of such objects)
#' specifying the priors to use, passed to \code{\link[brms]{brm}}. Each model
#' name can occur only once in the list. When omitted,
#' \code{\link{bnec}} builds default priors according to \code{prior_type}. This
#' is an explicit argument (rather than being passed through \code{...}) so that
#' it is matched exactly and not confused with \code{prior_type}.
#' @param prior_type A \code{\link[base]{character}} string selecting the set of
#' default priors to build when the user does not supply their own. Either
#' \code{"uninformative"} (the default; the weakly-informative priors described
#' in Fisher et al. 2024) or \code{"regularizing"} (narrower priors, with the
#' no-effect \code{top} parameter placed at the mean response over the lowest
#' concentrations tested and \code{bot} at the mean over the highest). The
#' regularizing set narrows the response-scaled and group-level priors to 0.4 of
#' the width of the uninformative set. The \code{nec} and \code{ec50} prior is
#' not derived from that width at all: its spread is the one whose central 98%
#' interval reaches the farthest concentration tested. Under
#' \code{"uninformative"} that prior is the one Fisher et al. (2024) describe,
#' which is a coverage width at the 95% level where concentrations are supplied
#' as recorded and the constant \code{10 sd(x)} where the predictor is supplied
#' already logged, so how much narrower the regularizing entry is depends on
#' which of the two the data are on. See \code{vignette("example3")} for why the
#' two rules differ. The curve-shape parameters \code{d} and \code{f} use
#' \code{normal(0, 1)} under \code{"regularizing"} and \code{normal(0, 5)} under
#' \code{"uninformative"}. The \code{beta} and \code{slope} parameters keep
#' \code{normal(0, 5)} in both sets. Each named parameter receives the same
#' entry across equations. Applies only to the entries \code{bnec} builds: a
#' prior supplied through \code{prior} is used as written, and any parameter
#' or equation it omits takes its default from the selected set. Both default
#' sets assume that the tested concentrations reach the lower asymptote of
#' the curve. Where the mean
#' response at the highest concentration is below the mean at the second
#' highest by more than the contrast's standard error admits, tested one-sided
#' at the 5% level under the mean-variance relationship of the fitted family,
#' \code{\link{bnec}} reports the contrast before fitting, with the highest
#' mean relative to the control mean. With \code{asymptote_observed = TRUE},
#' where it advises that the lower asymptote may be unobserved, an equation
#' estimating \code{bot} can have a default prior describing the observed
#' endpoint rather than the asymptote, and the default \code{nec} and \code{ec50}
#' priors exclude a threshold above the tested range.
#' Inspect the generated entries with \code{\link{get_priors}} and pass a
#' scientifically justified prior through \code{prior} where information
#' beyond the design is available. The \code{asymptote_observed} section gives
#' the control-relative rule for that advice.
#' Neither value of \code{prior_type} corrects a design that stopped before the
#' asymptote; \code{asymptote_observed} is the argument for that. With a
#' \code{disp("power")} term on a \code{Gamma}, \code{gaussian} or
#' \code{negbinomial} response, \code{"regularizing"} also centres the prior on
#' the exponent \code{c1} on the slope the replicates show. Each predictor value
#' with two or more observations gives the family's dispersion parameter from
#' their mean and variance: \code{1 / CV^2} for \code{Gamma}, the standard
#' deviation for \code{gaussian}, and \code{mean^2 / (variance - mean)} for
#' \code{negbinomial}. The centre is the slope of its log on the log of the
#' mean, weighted by degrees of freedom and clamped into the range of \code{c1}
#' given in \code{?\link{bayesnecformula}}. This data-derived centre makes the
#' prior empirical: the same observations also enter the likelihood. Its width
#' stays at that of the \code{"uninformative"} entry to limit the influence of
#' this noisy centre. The centre is zero,
#' as under \code{"uninformative"}, where fewer than three predictor values are
#' replicated or the slope cannot be computed, and for a \code{negbinomial}
#' response with a \code{rate()} denominator or the zero-truncated growth
#' component of \code{bnec_hurdle()}. The replicates are grouped by
#' predictor value alone, so under a group-level term their spread includes the
#' variation between groups.
#' @param asymptote_observed A \code{\link[base]{logical}} declaring whether the
#' highest predictor level reached the lower asymptote of the curve. The default
#' \code{TRUE} is the assumption both default prior sets are built on. Under it
#' the \code{nec} and \code{ec50} priors are bounded to the tested range, from
#' the control concentration (the lowest predictor value unless
#' \code{x_control} states another) to the highest, because on a design that
#' reached the asymptote the decline begins, and passes its midpoint, inside
#' that range.
#' \code{FALSE} states that the series stopped short of the asymptote, which
#' changes the \code{bot} prior, removes the upper bound of the \code{nec} and
#' \code{ec50} priors, and widens the initial-value search. The \code{bot}
#' prior's central 95% then spans from the floor of the response --- zero for
#' every family but gaussian, and zero for a gaussian response that is
#' non-negative throughout --- to the mean response at the end of the predictor
#' series, so that mean is read as an upper bound on \code{bot} rather than as
#' an estimate of it. That is the anchor the \code{"regularizing"} set already
#' locates \code{bot} at: the highest predictor value alone on a replicated
#' design, and as many of the highest values as it takes to reach three
#' observations, or a twentieth of them, on a sparsely replicated one, never
#' reaching past the top fifth of the distinct values. The
#' initial-value band is extended to the same floor, because a band built from
#' the observed response rejects the very draws the new prior produces and the
#' fit then falls back to \pkg{Stan}'s own initialisation.
#'
#' Without the upper bound, a threshold above the highest concentration lies in
#' the tail of the \code{nec} or \code{ec50} prior rather than outside its
#' support. The lower bound stays at the control concentration. How far into the
#' tail is a property of the branch and of \code{prior_type} together rather
#' than of either alone. Three of the four combinations set the spread by a
#' coverage rule that reaches the farthest concentration tested, at the 95%
#' level for \code{"uninformative"} on a predictor supplied as a recorded
#' concentration and at the 98% level for \code{"regularizing"} on either. The
#' fourth, \code{"uninformative"} on a predictor supplied already logged, sets
#' the spread to 10 times the standard deviation of the distinct predictor
#' values, which is the constant Fisher et al. (2024) state rather than a
#' coverage width, and is much the widest of the four. The share of each
#' entry's mass between the lowest and the highest value tested, and the share
#' above the highest, under \code{FALSE}, on \code{\link{nec_data}} for the
#' recorded-concentration branch and on \code{log(herbicide$concentration)} for
#' the already-logged one:
#'
#' \tabular{llll}{
#'   \strong{predictor} \tab \strong{prior_type} \tab \strong{inside} \tab
#'   \strong{above} \cr
#'   recorded \tab uninformative \tab 0.775 \tab 0.225 \cr
#'   recorded \tab regularizing  \tab 0.819 \tab 0.181 \cr
#'   logged   \tab uninformative \tab 0.208 \tab 0.792 \cr
#'   logged   \tab regularizing  \tab 0.990 \tab 0.010
#' }
#'
#' So the entry does correspondingly little to locate a threshold in the logged,
#' \code{"uninformative"} case and rather more in the other three. A
#' threshold the posterior places above the prediction range is reported as
#' censored there; see the \code{extrapolate} argument of \code{\link{nec}}.
#'
#' The declaration is the user's because the data cannot make it: a flat
#' response at the top of the series is what a complete design and a truncated
#' one both look like. \code{\link{bnec}} reports a significant decline between
#' the two highest predictor levels before fitting. For each declining response
#' block it states the highest mean as a percentage of the mean at the stated
#' control, or at the lowest predictor level when no control is stated. When
#' no control response was observed, that percentage is unavailable. Under
#' \code{TRUE}, the report advises considering
#' an unobserved asymptote when the absolute ratio to a finite, positive
#' control mean exceeds 5%, or when that ratio cannot be calculated. A smaller
#' mean near zero can still decline significantly, so the contrast is reported
#' without that advice. The 5% threshold governs the message; it does not
#' establish whether the lower asymptote was observed.
#'
#' A gaussian response spanning negative values, and any response fitted on a
#' link other than the identity, has no floor that can be derived from the data,
#' and \code{FALSE} is refused for it rather than a floor being invented, unless
#' \code{prior} supplies \code{bot}. The supplied entry then takes the place of
#' the one built from the floor, and the declaration still removes the upper
#' bound of the \code{nec} and \code{ec50} priors.
#'
#' Fifteen of the 24 equations of the "all" group have no \code{bot}
#' parameter. One is the constant equation "ecxflat". The other fourteen
#' change with concentration and have no lower asymptote to estimate. Eleven of
#' them fall to
#' zero, and \code{neclin}, \code{neclinhorme} and \code{ecxlin} decay by
#' subtraction and are unbounded below. On a design that did not reach the
#' asymptote the data cannot distinguish those fourteen from the equations that
#' estimate \code{bot},
#' so a model set holding both is reported. Whether the response can reach the
#' floor is a property of the endpoint rather than of the data --- zero is
#' attainable for a lethality endpoint and usually not for a growth or
#' photosynthetic yield endpoint --- so the set is left as requested and the
#' choice is the user's. \code{models()$bot_free} returns the fourteen, and
#' \code{models()$zero_bounded} returns the eleven that fall to zero.
#' @param predictor_scale A \code{\link[base]{character}} string declaring the
#' scale of the predictor for the default \code{nec} and \code{ec50} prior.
#' \code{"concentration"} treats the supplied values as recorded concentrations,
#' omits zero controls and builds a lognormal prior. \code{"log"} treats every
#' supplied value as an already logged concentration and builds a normal prior,
#' including when all values are non-negative and when one is \code{log(1) = 0}.
#' The default, \code{"auto"}, preserves the existing rule: a predictor spanning
#' negative values is treated as logged and any other predictor as recorded
#' concentrations. Values alone cannot identify a logged predictor whose minimum
#' is non-negative, so use \code{"log"} whenever the predictor has already been
#' logged. The argument affects only defaults generated by \pkg{bayesnec}; a
#' complete prior supplied through \code{prior} is unchanged.
#' @param timeout A positive \code{\link[base]{numeric}} giving the maximum
#' number of seconds allowed for fitting any single model, passed to
#' \code{\link[R.utils]{withTimeout}}. This is useful when fitting multiple
#' models, as it allows a model that is taking excessively long (for example
#' because of highly divergent chains) to be abandoned so that the remaining
#' models can still be fitted. A model that exceeds \code{timeout} is treated
#' as a failed fit and dropped from the returned set. The default \code{Inf}
#' imposes no limit. Requires the \pkg{R.utils} package to be installed when a
#' finite value is supplied.
#' @param ... Further arguments to \code{\link[brms]{brm}}.
#'
#' @details
#'
#' \bold{Overview}
#'
#' \code{\link{bnec}} serves as a wrapper for (currently) 24 (mostly) non-linear
#' equations that are classically applied to concentration(dose)-response
#' problems. The primary goal of these equations is to provide the user with
#' estimates of No-Effect-Concentration (NEC),
#' No-Significant-Effect-Concentration (NSEC), and Effect-Concentration
#' (of specified percentage 'x', *ECx*) thresholds.
#' These in turn are fitted through the \code{\link[brms]{brm}} function from
#' package \pkg{brms} and therefore further arguments to \code{\link[brms]{brm}}
#' are allowed. In the absence of those arguments, \code{\link{bnec}} makes
#' its best attempt to calculate distribution family, priors and initialisation
#' values for the user based on the characteristics of the data. Moreover, in
#' the absence of user-specified values, \code{\link{bnec}} sets the number of
#' iterations to 1e4 and warmup period to \code{floor(iterations / 5) * 4}.
#' The chosen models can be extended by the addition of \pkg{brms} special
#' "aterms" as well as group-level effects. See \code{?\link{bayesnecformula}}
#' for details.
#' 
#' \bold{The available models/equations/formulas}
#'
#' The available equations (or models) can be found via the \code{\link{models}}
#' function. Since version 2.0, \code{\link{bnec}} requires a specific formula
#' structure
#' which is fully explained in the help file of \code{\link{bayesnecformula}}.
#' This formula incorporates the information regarding the chosen model(s). If
#' one single model is specified, \code{\link{bnec}} will return an object of
#' class \code{\link{bayesnecfit}}; otherwise if model is either a concatenation
#' of multiple models and/or a string indicating a family of models,
#' \code{\link{bnec}} will return an object of class
#' \code{\link{bayesmanecfit}}, providing they were successfully fitted. The
#' major difference being that the output of the latter includes Bayesian model
#' averaging statistics. These classes come with multiple associated
#' methods such as \code{\link[base]{plot}}, \code{\link[ggplot2]{autoplot}},
#' \code{\link[base]{summary}}, \code{\link[base]{print}},
#' \code{\link[stats]{model.frame}} and \code{\link[stats]{formula}}.
#'
#' \code{model} may also be one of "all", meaning all of the available models
#' will be fit; "ecx" meaning only models excluding a specific NEC step
#' parameter will be fit; "nec" meaning only models with a specific NEC step
#' parameter will be fit; "bot_free" meaning only models without a "bot"
#' parameter (without a bottom plateau) will be fit; "zero_bounded" are models
#' that are bounded to be zero; or "decline" excludes all hormesis models, i.e.,
#' only allows a strict decline in response across the whole predictor range,
#' or no change, for the constant equation "ecxflat".
#' Each group names a shape rather than a set of equations admissible for a
#' given response --- "decline" includes the linear-decay models, which are
#' dropped for a zero-bounded or 0, 1 bounded response --- so a group string is
#' filtered by the same family check that \code{model = "all"} is. See
#' \code{\link{models}}.
#' The constant equation "ecxflat", whose mean does not change with
#' concentration, belongs to "all", "ecx" and "decline", so the default set
#' includes it. It is also fitted alone where the response does not vary, as
#' described below.
#' Notice that if one of these group strings is provided together with a
#' user-specified named list for the \code{\link[brms]{brm}}'s argument
#' \code{prior}, the list names need to contain
#' the actual model names, and not the group string , e.g. if
#' \code{model = "ecx"} and \code{prior = my_priors} then
#' \code{names(my_priors)} must contain \code{models("ecx")}. To check
#' available models and associated parameters for each group,
#' use the function \code{\link{models}} or to check the parameters of a
#' specific model use the function \code{\link{show_params}}.
#' 
#' \bold{No-effect toxicity estimates}
#' 
#' Regardless of the model(s) fitted, the resulting object will contain a
#' no-effect toxicity estimate. For the four monotone threshold equations,
#' \code{nec3param}, \code{nec4param}, \code{neclin} and \code{necsigm}, it
#' is the sampled \code{nec} parameter, a no-effect concentration (NEC, see
#' Fox 2010). For the smooth equations, which have no \code{nec} parameter,
#' and for the six hormesis threshold equations, whose \code{nec} parameter
#' marks where the decline term starts and can lie on a rising limb, it is the
#' no-significant-effect concentration read off the fitted curve (NSEC, see
#' Fisher and Fox 2023). The constant equation "ecxflat" has no "nec"
#' parameter, so its no-effect estimate is an NSEC. In the case of a
#' \code{\link{bayesmanecfit}} that combines equations of both kinds, the
#' no-effect estimate is a model averaged combination of the NEC and NSEC
#' estimates, and is reported as the N(S)EC (see Fisher et al. 2023). See
#' \code{\link{nec}}.
#'
#' \bold{A response that does not vary}
#'
#' A bernoulli, binomial, beta_binomial, beta or zero_inflated_beta response
#' whose every observation is at one bound of its family --- every value 0 or
#' every value 1, or for a counted response every count 0 or every count equal
#' to its trials --- identifies no concentration-response curve. \code{bnec} fits
#' "ecxflat" alone to such a response, whatever model set was requested, and a
#' message says so. The equations requested and not fitted are recorded, with
#' the reason, by \code{\link{bnec_record}}. The fit states that the response
#' did not change over the concentrations tested. No draw of its curve reaches
#' an ECx reference, so every draw of its ECx is reported as censored above the
#' upper end of the prediction range. The same holds for every draw of its NSEC
#' except those whose level lies at or below the reference, the \code{sig_val}
#' quantile of the control posterior. Those draws, about a share \code{sig_val}
#' of the whole, take the control concentration, as they do for every equation.
#'
#' A beta response of 0 in every observation is refused instead. A beta
#' distribution cannot represent a zero, and \code{bnec} shifts a zero off the
#' boundary by a tenth of the smallest positive value, which such a response
#' does not have. A zero_inflated_beta response of 0 in every observation is
#' refused as well. Its zeros are fitted by the zero-inflation block and its
#' other values by the beta block, which for such a response has no data. A
#' beta or zero_inflated_beta response of 1 in every observation is fitted, its
#' ones shifted to 0.999 as they are for any response of those families.
#'
#' \code{\link{bnec_group}} applies the same rule to each level, so that a
#' level whose response does not vary is fitted with "ecxflat" alone and the
#' other levels with the set requested. \code{\link{get_priors}},
#' \code{\link{amend}}, \code{update()} and \code{\link{bnec_hurdle}} do not
#' substitute "ecxflat" for the set requested: they refuse such a response for
#' a set holding any other equation, and accept "ecxflat" named alone.
#'
#' \bold{Further argument to \code{\link[brms]{brm}}}
#'
#' If not supplied via the \code{\link[brms]{brm}} argument \code{family}, the
#' appropriate distribution will be guessed based on the characteristics of the
#' input data. Guesses include: "bernoulli" / bernoulli / bernoulli(), "Beta" /
#' Beta / Beta(), "binomial" / binomial / binomial(), "beta_binomial" /
#' "beta_binomial", "Gamma" / Gamma / Gamma(), "gaussian" / gaussian /
#' gaussian(), "negbinomial" / negbinomial / negbinomial(), or "poisson" /
#' poisson / poisson(). Note, however, that "negbinomial" and "beta_binomial"
#' require knowledge on whether the data is over-dispersed. As
#' explained below in the Return section, the user can extract the dispersion
#' parameter from a \code{\link{bnec}} call, and if they so wish, can refit the
#' model using the "negbinomial" family.
#'
#' Other families can be considered as required, please raise an
#' \href{https://github.com/open-AIMS/bayesnec/issues}{issue} on the GitHub
#' development site if your required family is not currently available.
#'
#' @section The link:
#'
#' \code{\link{bnec}} fits on the \strong{identity} link, which is what keeps
#' \code{top}, \code{bot} and \code{nec} on the scale of the response and
#' directly interpretable, and is what the JSS article describes.
#'
#' \strong{The link is assigned by bayesnec unless you choose one.} Naming a
#' family and nothing more leaves it to bayesnec, so all of the following fit on
#' the identity link:
#'
#' \preformatted{
#' bnec(..., family = "Beta")
#' bnec(..., family = Beta)
#' bnec(..., family = Beta())
#' bnec(..., family = hurdle_gamma())
#' }
#'
#' Writing a link argument is what makes it yours, and it is then honoured.
#' A link written positionally counts, since \code{link} is the first argument
#' of every family constructor:
#'
#' \preformatted{
#' bnec(..., family = Beta(link = "logit"))
#' bnec(..., family = Beta("logit"))
#' }
#'
#' This is read one link at a time. A two-block family has a link on each
#' block, and writing one says nothing about the other, so the block you leave
#' alone is still bayesnec's to assign:
#'
#' \preformatted{
#' bnec(..., family = hurdle_gamma(link = "log"))
#'   # log on the mean, identity on hu
#' bnec(..., family = hurdle_gamma(link_hu = "logit"))
#'   # identity on the mean, and refused: hu must be fitted on identity
#' }
#'
#' The dispersion links --- \code{link_phi}, \code{link_shape},
#' \code{link_sigma} --- are outside this altogether. No curve is fitted on
#' them and writing one says nothing about the scale \code{top}, \code{bot}
#' and \code{nec} are reported on, so whatever you write there is carried
#' through unchanged and whatever you do not keeps the family's own default.
#' The one exception is \code{Gamma}, whose dispersion link \code{bayesnec}
#' cannot carry; write \code{disp(~x)} in the formula instead, which is valid
#' under any link.
#'
#' A family that does not reach \code{\link{bnec}} written as a constructor
#' call --- one held in a variable, one read back off a fitted object with
#' \code{fit$family}, or one passed through \code{do.call} --- is a case
#' intent cannot be read from at all. The object's own links are honoured, and
#' where the mean link is not the identity a message says which one was taken.
#'
#' Only \code{identity}, \code{log} and \code{logit} are fitted on; any other
#' link is refused with an error naming the family. Note that \code{log} and
#' \code{logit} exclude the zero-bounded equations, since a mean decaying onto
#' zero cannot produce the negative values those link scales require --- see
#' \code{\link{models}}.
#'
#' Code written for versions before 3.0.0 that passes a constructed family
#' such as \code{Beta()} or \code{Gamma()} and relies on that family's own
#' default link (logit and inverse) now fits the identity link. Name the link
#' explicitly to keep the earlier model.
#'
#' @details
#'
#' \bold{Supply the raw response, not one normalised to the control}
#'
#' \code{\link{bnec}} expects the response as measured. Do not convert it to
#' percent inhibition, percent of control, or percent of the observed maximum
#' beforehand. Dividing every observation by the same estimated quantity
#' correlates them, discards the uncertainty in the divisor and biases
#' effective doses upwards (Ritz et al. 2026). Nothing is gained by doing so,
#' because \code{ecx(type = "absolute")} -- the default -- already measures the
#' decline relative to the fitted control value, one posterior draw at a time,
#' which is the estimand that paper recommends. Dividing by the maximum
#' observed response is worse again than dividing by the control mean: an
#' extreme order statistic is more variable, the divisor then depends on every
#' treatment rather than on the controls alone, and it forces one observation
#' to exactly 1, outside the open support of the Beta family.
#'
#' The "Beta" and "zero_inflated_beta" families are the case where a divisor
#' may genuinely be needed, since both require a response on the open interval
#' (0, 1). Where one is needed it must be a constant fixed in advance of the
#' analysis -- a physiological or design ceiling, or a value from accumulated
#' historical controls -- and never a quantity computed from the dataset being
#' analysed. Dividing by a constant is harmless; dividing by a random quantity
#' is the problem. Responses that are already proportions on their own terms,
#' such as the maximum quantum yield in \code{\link{herbicide}} or a survival
#' fraction, need no divisor at all.
#'
#' \bold{Two-block (hurdle and zero-inflated) families}
#'
#' The families "hurdle_gamma", "zero_inflated_beta", "hurdle_poisson" and
#' "hurdle_negbinomial" fit data where exposure
#' both produces zero responses -- individuals that died, colonies that failed
#' -- and suppresses the response of those that did not. Zeros in the response
#' denote the former, and the fit gains a second parameter block giving the
#' probability of a zero its own concentration-response curve.
#' \code{\link{show_params}} lists the response-block parameters; the second
#' block carries the same names with a prefix (\code{hutop}, \code{hunec} for
#' "hurdle_gamma"; \code{zitop}, \code{zinec} for "zero_inflated_beta" --
#' \pkg{brms} names the block \code{hu} in one case and \code{zi} in the
#' other).
#'
#' Use "hurdle_gamma" where the non-zero response is positive and unbounded
#' above (growth increments, biomass) and "zero_inflated_beta" where it is a
#' proportion on (0, 1). The distinction between "hurdle" and "zero-inflated"
#' is nominal here: zero-inflation differs from a hurdle only when the base
#' distribution can itself produce zeros, which neither the Gamma nor the Beta
#' can, so the two are the same model and \pkg{bayesnec} treats them alike.
#' Under either family, a left-censored row on the total response includes the
#' possibility that an observation is a structural zero. Where the
#' individual is known to have survived, use \code{\link{bnec_hurdle}};
#' \code{\link{bnec_joint}} preserves that known survival on a Gamma joint
#' refit and refuses the zero-inflated Beta joint refit.
#'
#' Use "hurdle_poisson" or "hurdle_negbinomial" where the non-zero response is
#' a count and the zeros are observed to be structural. The joint families and
#' \code{\link{bnec_hurdle}} both use a zero-truncated likelihood for the
#' positive counts. The joint route writes it as one hurdle distribution;
#' \code{bnec_hurdle} applies \code{trunc(lb = 1)} internally to its growth
#' fit, so the two likelihoods agree when the blocks share no parameters.
#'
#' Where a "zero_inflated_beta" response has been obtained by dividing through
#' by some maximum, the divisor rule above applies: it must be a constant fixed
#' in advance, not one computed from the dataset being analysed. Where no such
#' constant is available, prefer modelling the raw response with
#' "hurdle_gamma" and reading effective concentrations off the fitted curve via
#' \code{\link{ecx}}.
#'
#' Three toxicity estimates follow from one fit: the response of survivors,
#' survival itself (\code{1 - hu}), and their product, the expected response per
#' individual *exposed*.
#' \code{\link[brms]{posterior_epred}} returns the combined endpoint, so
#' \code{\link{ecx}}, \code{\link{nsec}} and \code{\link{plot}} describe it by
#' default; pass \code{dpar = "mu"} or \code{dpar = "hu"} to \code{\link{ecx}}
#' for a component. \code{\link{nec}} returns the combined threshold, which for
#' threshold models on both blocks is the smaller of the two on the scale the
#' model was fitted on.
#' For the count hurdles, \pkg{brms} calls the untruncated count mean
#' \code{mu}; \code{ecx(dpar = "mu")} and \code{nsec(dpar = "mu")} convert it
#' to \code{E[Y | Y > 0]} so that "response of survivors" has the same meaning
#' in the joint and factorised routes. The fitted \code{top} and \code{bot}
#' parameters remain on the underlying \code{mu} scale.
#'
#' Naming these families is enough --- \code{family = "hurdle_gamma"},
#' \code{hurdle_gamma()}, \code{family = "zero_inflated_beta"} --- since
#' bayesnec assigns the link on both blocks; see \strong{The link} and
#' \code{zero_inflated_beta(link = "identity", link_zi = "identity")}
#' respectively. bayesnec keeps
#' every parameter on the natural response scale, and the hurdle block is
#' written as \code{1 - <non-zero probability>}, which is only meaningful under
#' an identity link there.
#'
#' That inversion is worth knowing about when reading output. \pkg{brms} defines
#' \code{hu} (or \code{zi}) as the probability of a \emph{zero}, which rises
#' with the predictor, whereas every bayesnec equation declines. Writing the
#' block as \code{1 - <equation>} puts the declining curve on \emph{survival},
#' so the equation set, its priors and the \code{\link{ecx}}/\code{\link{nsec}}
#' definition of "decline from control" all carry over unchanged. The practical
#' consequence is that \code{hutop} and \code{hunec} describe surviving rather
#' than dying; \code{hunec} is the same concentration either way. See the
#' article \emph{Hurdle and zero-inflated concentration-response models}
#' (\url{https://open-aims.github.io/bayesnec/articles/example6.html}).
#'
#' None of the joint families is selected automatically: a response
#' containing zeros is still treated as Gamma, with a message, so that existing
#' analyses do not silently change.
#'
#' The two blocks need not use the same equation. \code{crf} in the formula
#' names the response block's, and \code{crf(..., survival = )} the survival block's,
#' so a threshold response can be paired with a smooth survival curve or the
#' reverse. Where \code{crf} names a model set, that set is averaged over with
#' the survival block held fixed.
#'
#' The alternative is \code{\link{bnec_hurdle}}, which fits the same two
#' components as two separate \code{\link{bnec}} calls. The hurdle likelihood
#' factorises, so the two give equivalent inference where the components are
#' independent, but they differ in what else they allow: the joint fit here can
#' couple the blocks through shared group-level effects, while the factorised
#' route makes the full crossed model comparison tractable, since all
#' \code{n_response * n_survival} combinations follow from two fits (see
#' \code{\link{crossed_weights}}). The two are meant to be used in sequence:
#' select a combination with \code{\link{bnec_hurdle}}, then refit it here with
#' \code{\link{bnec_joint}} when structure spanning both blocks is needed.
#'
#' \bold{Zero-inflated counts are not two-block families}
#'
#' \code{"zero_inflated_poisson"} and \code{"zero_inflated_negbinomial"} are
#' also available, and they take the ordinary single-block path: the
#' concentration-response curve is fitted to \code{mu}, and \pkg{brms} estimates
#' a single constant \code{zi} alongside it. They get no second bayesnec
#' equation, no \code{crf(..., survival = )}, and no \code{zi} curve.
#'
#' That looks inconsistent with \code{"zero_inflated_beta"}, which is a
#' two-block family here, and the reason is worth stating because the family
#' names suggest otherwise. Zero-inflation differs from a hurdle only when the
#' base distribution can itself produce a zero. Neither Gamma nor Beta can, so
#' for those the two coincide: every zero must have come from the inflation
#' component, the likelihood separates exactly into a Bernoulli term over all
#' observations and a positive-response term over the rest, and the Stan density
#' \pkg{brms} generates for \code{zero_inflated_beta} is the hurdle form with no
#' mixture at zero. Two blocks are then an accurate description of the model.
#'
#' Poisson and negative binomial \emph{can} produce a zero, so the equivalence
#' fails. An observed zero is evidence about both components at once: the
#' likelihood carries a \code{log_sum_exp} over them and does not factorise into
#' a term for each block. That rules out \code{\link{bnec_hurdle}}, which is
#' precisely that factorisation performed as two separate fits, and it refuses
#' these families accordingly.
#'
#' It does not, on its own, rule out a \emph{joint} fit carrying a second curve.
#' \pkg{brms} treats \code{zi} as a distributional parameter like any other and
#' will model it on a predictor; the \code{log_sum_exp} is internal to the
#' density and is indifferent to what drives \code{zi}. bayesnec nonetheless
#' holds \code{zi} constant, for two reasons that outlast the factorisation
#' argument:
#'
#' \itemize{
#'   \item \code{zi} and \code{mu} trade off against one another -- a low count
#'   rate is either a small \code{mu} or a large \code{zi} -- and the data
#'   separate them only through the shape of the positive counts. In a
#'   concentration-response design \code{mu} runs from large at the control to
#'   near zero at the top concentration, so a \code{zi} curve would be well
#'   informed at the low concentrations and almost unidentified at the high ones
#'   that set the threshold. A hurdle has no such problem: every zero belongs to
#'   the second block by construction, so that block is informed at every
#'   concentration.
#'   \item \code{zi} is a latent class rather than an observable. Nothing in the
#'   data records which zeros are structural, so a threshold estimated from a
#'   \code{zi} curve would describe something that was never measured. In the
#'   survival case the deaths were observed, and that is what makes the second
#'   block interpretable.
#' }
#'
#' Which gives the rule for choosing between the two. If you can tell which
#' zeros are structural -- the individual died, the replicate failed -- you have
#' a hurdle, and a two-block family or \code{\link{bnec_hurdle}} is the right
#' model. Zero-inflation is for when you cannot. For a count hurdle use
#' \code{"hurdle_poisson"} or \code{"hurdle_negbinomial"} jointly, or pass the
#' corresponding base count family to \code{\link{bnec_hurdle}} for crossed
#' model comparison.
#'
#' Two consequences are worth noting. \code{zi} is a nuisance parameter here,
#' not part of the concentration-response description, and \code{disp()} is
#' refused for both families because the dispersion parameter describes the
#' count component while the response is the mixture. Second, predictions are on
#' the scale of the mixture rather than of \code{mu}:
#' \code{\link[brms]{posterior_epred}} returns \code{mu * (1 - zi)}, so
#' \code{predict}, \code{fitted}, \code{autoplot} and the stored
#' \code{pred_vals} all sit a factor \code{1 - zi} below the \code{top} and
#' \code{bot} that \code{summary} reports, which are on the \code{mu} scale.
#' \code{\link{ecx}} is unaffected, because its \code{"relative"} and
#' \code{"absolute"} types are ratios in which that constant factor cancels, and
#' so is the no-effect threshold, because a constant \code{zi} does not move the
#' concentration at which the curve leaves its plateau.
#'
#' \bold{Non-constant dispersion}
#'
#' Every fit holds the family's dispersion parameter constant across the curve
#' unless told otherwise. The \code{disp} term in the formula relaxes that,
#' either as a function of the predictor (\code{disp(~x)}) or as a variance
#' function of the fitted mean (\code{disp("power")}). See
#' \code{?\link{bayesnecformula}} for the forms available, which families can
#' carry one, and what the exponent implies for each.
#'
#' A variance function of the fitted mean requires the mean to be modelled on
#' its natural scale, which is the identity link \code{\link{bnec}} fits on.
#'
#' On \code{"hurdle_gamma"}, \code{"zero_inflated_beta"} and
#' \code{"hurdle_negbinomial"} the term models the dispersion parameter of the
#' positive block, \code{shape}, \code{phi} and \code{shape} respectively, and
#' leaves the \code{hu} or \code{zi} block as it is. A variance function is
#' written in the component mean \code{mu} of the positive block rather than
#' in the mean of the response, and its reference value is computed from the
#' positive responses alone. That is the variance function
#' \code{\link{bnec_hurdle}} fits on its growth component, so the joint and
#' factorised routes model the same dispersion. On \code{"hurdle_negbinomial"}
#' \code{mu} is the negative binomial mean before zero-truncation.
#' \code{"hurdle_poisson"} has no dispersion parameter to model.
#'
#' On \code{"hurdle_negbinomial"} the curve of the positive counts is their
#' zero-truncated mean, \code{mu / (1 - (shape / (mu + shape))^shape)}, which
#' depends on the shape. A \code{disp(~z)} term naming a column other than the
#' predictor is therefore refused, because the curve would depend on the value
#' given to \code{z}. \code{\link{ecx}} with \code{type = "relative"} and
#' \code{dpar = "mu"} measures towards that curve's asymptote, the
#' zero-truncated mean at \code{mu = bot}, and needs the shape there. Under a
#' variance function of the mean the shape at the asymptote is the sub-model
#' evaluated at \code{mu = bot}. Under \code{disp(~x)} the asymptote has no
#' single shape and the request is refused; \code{type = "absolute"},
#' \code{"range"} and \code{"direct"}, \code{\link{nec}} and
#' \code{\link{nsec}} do not read it.
#'
#' Because \code{\link{ecx}} and \code{\link{nsec}} are defined on \code{mu}, a
#' dispersion sub-model changes the credible intervals of the toxicity
#' estimates, and may also shift the point estimates, since the two models
#' weight the observations differently. Guidance on establishing whether a
#' dispersion sub-model is warranted is given in \code{vignette("example1")}.
#'
#' \bold{Prior sampling and model averaging}
#'
#' As a default, \code{\link{bnec}} sets the \code{\link[brms]{brm}} argument
#' \code{sample_prior} to "yes" in order to sample draws from the priors in
#' addition to the posterior distributions. Among others, these samples can be
#' used to calculate Bayes factors for point hypotheses via
#' \code{\link[brms]{hypothesis}}.
#'
#' Model averaging is achieved through a weighted sample of each fitted
#' model's posterior predictions. The weights are computed by
#' \code{\link[loo]{loo_model_weights}} from each model's expected log
#' predictive density (elpd), estimated by Pareto-smoothed importance sampling
#' and stored in column \code{elpd} of \code{mod_stats}. Arguments to
#' \code{\link[brms]{loo}} and \code{\link[loo]{loo_model_weights}} can be
#' passed via the \code{loo_controls} argument. Individual model fits can be
#' pulled out for examination using function \code{\link{pull_out}}.
#'
#' The elpd is estimated by leaving out one observation at a time, except
#' where each level of a group-level term is observed at a single
#' concentration, such as \code{ogl(chamber)} with several fragments in each
#' chamber. Leaving
#' out one observation of such a group leaves the group's deviation to be
#' estimated from its other observations. The estimated deviation then
#' includes any misfit of the curve at that concentration, and the score of a
#' curve of the wrong shape is reduced only slightly. For such a term each level
#' is instead left out whole. For each posterior draw, the level's deviation is integrated
#' out of the joint likelihood of its observations by Gauss--Legendre
#' quadrature on each side of its mode, with the other group-level deviations
#' held at their drawn values, so that the curve has to predict the level. This
#' is supported for one such grouping with up to two independent normal
#' intercepts per level, as in an \code{ogl()} term together with one
#' \code{(par | group)} term. For any other structure, such as \code{pgl()} on
#' the grouping, each observation is left out, with a warning. The score of a
#' level whose Pareto k is at or above 0.7 is approximate, and a message lists the
#' equations given at least 0.01 of the weight that have such levels. Where many
#' levels have such a k, the approximate scores of equations that fit about
#' equally well may be ordered wrongly. With
#' \code{loo_controls = list(refit = TRUE)}, each equation is refitted without
#' each such level, under the same priors, sampler settings and seed, and the
#' level is scored from the refit with its deviation integrated out in the same
#' way. Its k is then set to 0. Every such level of every equation needs its own
#' refit, so the refits can take many times as long as the set did to fit.
#' Equations whose \code{elpd} in \code{mod_stats} is far below the best can be
#' removed first with \code{\link{amend}}. Their weight is a poorer guide,
#' because it is close to zero at a difference in elpd of a few units.
#' \code{amend(x, loo_controls = list(refit = TRUE))} refits an existing set.
#' The refits themselves are not kept. The score is computed once for each
#' equation and stored with it, with the scores of any refitted levels, so
#' \code{\link{amend}}, \code{\link{pull_out}} and \code{\link[base]{c}}
#' reuse it. A model set built before this score was introduced has no record
#' of \code{leave_out}, so it is taken to have been scored by leaving out each
#' observation, and is scored that way again when rebuilt;
#' \code{amend(x, loo_controls = list(leave_out = "group"))} recomputes its
#' weights.
#'
#' \code{\link{kfold_groups}} computes exact scores instead, for a single
#' equation or a set. It refits each equation once without each of K folds of
#' the levels, and scores each held-out level from that refit with all its
#' deviations integrated out. Its \code{fold} argument computes one fold in
#' each R process, and \code{\link{kfold_combine}} joins the folds.
#' \code{\link{kfold_weights}} weights a set by these scores, which replace
#' the score of every level, not only of those whose Pareto k is high.
#'
#' \bold{Reproducing a fit}
#'
#' A fit is a random procedure twice over: initial values are drawn from the
#' priors, and the sampler is seeded. Both draws come from R's random number
#' stream, so \code{\link[base]{set.seed}} in your session before the call
#' fixes the fit, and two calls made after the same \code{set.seed()} return
#' the same estimates. Passing \code{seed} through to \code{\link[brms]{brm}}
#' fixes it too, and does so independently of the session's stream.
#'
#' Two qualifications. The estimates are fixed only for a given version of
#' \pkg{bayesnec}, \pkg{brms}, Stan and the compiler: a Stan program rebuilt
#' by a different toolchain can differ in the last figures. And within-chain
#' threading is adaptive by default, which \code{\link[brms]{threading}}
#' records as preventing exact reproducibility even under a fixed seed; pass
#' \code{threads = threading(n, static = TRUE)} where a threaded run has to
#' repeat.
#'
#' A \pkg{future} plan raises two separate questions, and only the second
#' needs anything of you. A run under a plan repeats itself under a session
#' \code{\link[base]{set.seed}} exactly as a sequential run does, measured on
#' one backend and one R version. But a parallel run does not give the same
#' answer as a sequential run of the same call unless you pass \code{seed}:
#' each model is fitted in a worker whose random number stream is its own, so
#' the initial values differ. Measured under
#' \code{plan(multicore, workers = 3)} on three equations, sequential and
#' parallel agreed with a \code{seed} and disagreed without one. Pass one if
#' you intend to compare the two.
#'
#' \bold{Fitting a model set in parallel}
#'
#' A model set is fitted one model at a time by default. Setting a \pkg{future}
#' plan before the call fits them at the same time instead, and
#' \code{\link{bnec}} uses whatever plan it finds:
#'
#' \preformatted{
#' library(future)
#' plan(multisession, workers = 8)
#' fit <- bnec(y ~ crf(x, model = "decline"), data = my_data, seed = 17)
#' plan(sequential)
#' }
#'
#' No argument turns this on or off: the plan already holds that state.
#' \code{cores} is a different matter -- it reaches \code{\link[brms]{brm}}
#' through \code{...} as it always has, and under a plan it is honoured rather
#' than overridden. \pkg{future} and \pkg{future.apply} are Suggests, so with
#' either absent, or no plan set, the models are fitted in sequence exactly as
#' before. \code{\link{amend}} uses the plan the same way, over the models it
#' has to fit.
#'
#' Some things to know before setting one.
#'
#' Chains and models compete for the same cores. Unless you pass \code{cores}
#' yourself, each model in a parallel plan samples its chains one after another,
#' so \code{workers = 4} uses four cores in total -- the same four
#' \code{\link[brms]{brm}} already uses for the chains of one model. Only
#' above that is a plan asking for anything more.
#'
#' Which run you are timing decides whether that matters. A first fit builds a
#' Stan program for every model, and building them divides across workers
#' cleanly: measured on the \code{"decline"} set of
#' \code{vignette("example2")}, a first run took 300 s with no plan and 150 s
#' over eight workers. Run again with the programs already built, the same
#' comparison is 99 s against 101 s -- nothing, because what a plan was
#' overlapping has already been done.
#'
#' Supply a \code{seed} if the run has to match a sequential one; see
#' \emph{Reproducing a fit} above for what a plan does and does not repeat.
#'
#' The model-averaged quantities -- the averaged
#' \code{nec}, its interval, the stored prediction grid -- are not reproduced
#' between a sequential and a parallel run even with a \code{seed}, because
#' \code{expand_manec()} draws from the session's RNG stream, which a
#' sequential run advances and a parallel one leaves alone;
#' \code{set.seed()} in your session fixes that draw under a plan, so a
#' parallel run repeats itself.
#'
#' The worked treatment -- measured run times, which backend a forked plan
#' needs, how to tell a plan that has stalled, and what memory does -- is in
#' \code{vignette("example2")}.
#'
#' \bold{Additional technical notes}
#'
#' A zero concentration is fitted as recorded. No family constrains the values
#' a predictor may take, so a control needs no offset, and earlier versions of
#' \pkg{bayesnec} substituted one tenth of the smallest positive concentration
#' for it. That substitution is removed: it was applied without notice, it was
#' never reversed in the estimates it changed, and its size depended on the
#' lowest non-zero concentration tested rather than on the data. A fit whose
#' predictor includes an exact zero gives different estimates than it did under
#' earlier versions.
#'
#' A zero concentration does still restrict what may be written inside
#' \code{crf()} and \code{disp()}, because both are evaluated from the recorded
#' column. With \code{crf(log(x))}, the data check is given \code{-Inf} and
#' stops with an error naming the predictor. A \code{disp(~log(x))} formula is
#' passed to \code{brm()} unchanged, although \code{bnec()} first evaluates each
#' of its terms on the data and stops with an error naming the term
#' \code{log(x)}. In both cases, add the offset of your choice to the data and
#' name that column in the formula.
#'
#' \bold{Missing values}
#'
#' A row with an \code{NA} or \code{NaN} in any variable the \code{formula}
#' names is refused rather than removed, and so is an \code{Inf} in the
#' predictor or the response. The error for a missing value reports how many
#' rows held one and which they were, by row name; the error for a non-finite
#' value names the column.
#'
#' Both are refused, rather than dropped as \code{\link[stats]{model.frame}}
#' drops incomplete cases, so that the sample the estimates are derived from
#' is the user's decision and is visible in the script.
#'
#' Apply \code{\link[stats]{na.omit}} to the data frame before calling
#' \code{bnec} where those rows are to be discarded. The frame that results is
#' the one the fit is derived from, so predictions align with it row for row:
#' \pkg{brms} excludes NAs prior to fitting and does not pad the predictions
#' back out, as \code{stats::lm} does with \code{na.action = na.exclude}.
#'
#' @return If argument model is a single string, then an object of class
#' \code{\link{bayesnecfit}}; if many strings or a set,
#' an object of class \code{\link{bayesmanecfit}}.
#'
#' @seealso
#'   \code{\link{bayesnecformula}},
#'   \code{\link{check_formula}},
#'   \code{\link{models}},
#'   \code{\link{show_params}}
#'   
#' @references
#' Fisher R, Barneche DR, Ricardo GF, Fox, DR (2024) An {R} Package for
#' Concentration-Response Modeling and Estimation of Toxicity Metrics
#' doi:10.18637/jss.v110.i05.
#'
#' Fisher R, Fox DR (2023). Introducing the no significant effect concentration 
#' (NSEC).Environmental Toxicology and Chemistry, 42(9), 2019--2028. 
#' doi: 10.1002/etc.5610.
#'
#' Fisher R, Fox DR, Negri AP, van Dam J, Flores F, Koppel D (2023). Methods for
#' estimating no-effect toxicity concentrations in ecotoxicology. Integrated 
#' Environmental Assessment and Management. doi:10.1002/ieam.4809.
#'
#' Ritz C, Gerhard D, Streibig JC (2026). Better alternatives than normalizing
#' to control: case studies with algae toxicity and dose-response analysis.
#' Environmental and Ecological Statistics, 33, 35-55.
#' doi:10.1007/s10651-025-00698-y.
#' 
#' Fox DR (2010). A Bayesian Approach for Determining the No Effect
#' Concentration and Hazardous Concentration in Ecotoxicology. Ecotoxicology
#' and Environmental Safety, 73(2), 123--131. doi: 10.1016/j.ecoenv.2009.09.012.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#'
#' # A single model
#' exmp_a <- bnec(y ~ crf(x, model = "nec4param"), data = nec_data, chains = 2)
#' # Two models model
#' exmp_b <- bnec(y ~ crf(x, model = c("nec4param", "ecx4param")),
#'                data = nec_data, chains = 2)
#' }
#'
#' @importFrom stats model.frame
#' @importFrom chk chk_number chk_flag
#'
#' @export
bnec <- function(formula, data, x_range = NA, resolution = 1000, sig_val = 0.01,
                 loo_controls, x_var = NULL, y_var = NULL, trials_var = NULL,
                 model = NULL, random = NULL, random_vars = NULL,
                 prior = NULL, prior_type = "uninformative",
                 asymptote_observed = TRUE,
                 timeout = Inf,
                 predictor_scale = "auto", x_control = NULL, ...) {
  if (has_removed_survival_arg(...names())) {
    stop("Name the survival equation in crf(..., survival = ) instead.",
         call. = FALSE)
  }
  chk_number(resolution)
  # Refuse a bad resolution here. Left to expand_nec(), which reads a smooth
  # equation's no-effect estimate off the grid, it would arrive only after
  # every model had compiled and sampled.
  check_resolution(resolution)
  check_sig_val(sig_val)
  check_x_range(x_range)
  prior_type <- match.arg(prior_type, c("uninformative", "regularizing"))
  chk_flag(asymptote_observed)
  predictor_scale <- validate_predictor_scale(predictor_scale)
  check_timeout(timeout)
  check_prior_input(prior)

  # Refuse rather than ignore: a `model` that differs from the formula's
  # equations would otherwise fit the formula's.
  mf <- match.call(expand.dots = FALSE)
  removed <- c("x_var", "y_var", "trials_var", "model", "random",
               "random_vars")
  supplied <- removed[!vapply(removed, function(x) is.null(mf[[x]]),
                              logical(1))]
  if (length(supplied) > 0) {
    stop("Argument(s) ", paste0("`", supplied, "`", collapse = ", "),
         " of bnec() were removed in version 2.0. Name the variables, the",
         " equations and any group-level terms in the formula instead, as in",
         " y ~ crf(x, \"nec3param\"). See ?bayesnecformula.", call. = FALSE)
  }
  # parent.frame() resolves a character formula's symbols where the user called
  # bnec(). A formula object keeps its own environment and ignores `env`.
  formula <- bayesnecformula(formula, env = parent.frame())
  # Narrow the formula's environment before the model frame is built, so that
  # the frame, the brms formula and the stored fit all hold the narrowed one. A
  # formula serialises its whole environment, which a parallel plan sends to
  # every worker and every saved fit keeps.
  formula <- narrow_formula_environment(formula, data)
  bdat <- model.frame(formula, data = data, run_par_checks = TRUE)
  # The checks from here to the model loop run once, on the whole call. Left
  # to check_data() or wrangle_model_formula(), which run once per model inside
  # try(), a refusal would print once per model and the call would end on
  # "None of the models fit successfully", which names neither the cause nor
  # the remedy. Those functions keep each check for routes that bypass bnec().
  # Check missing values first, so that nothing below, the family choice
  # included, is decided from fewer rows than were supplied.
  check_complete_cases(bdat)
  check_finite_cases(bdat)
  check_rate_denominator(bdat)
  check_concentration_count(bdat)
  validate_predictor_scale(
    predictor_scale, retrieve_var(bdat, "x_var", error = TRUE)
  )
  control_checked <- isTRUE(list(...)[[".bayesnec_control_checked"]])
  check_fit_x_control(x_control, formula,
                      retrieve_var(bdat, "x_var", error = TRUE), x_range,
                      predictor_scale, report = !control_checked)
  # Check `data`, not `bdat`: a disp(~...) term's variables are kept out of the
  # model frame, because brm() reads them from the user's data frame.
  check_disp_finite(formula, data)
  check_reserved_names(data)
  model <- get_model_from_formula(formula)
  brm_args <- list(...)
  joint_source <- brm_args[[".bayesnec_joint_source"]]
  brm_args[[".bayesnec_joint_source"]] <- NULL
  # bnec_group() passes private .bayesnec_* arguments through `...`. Remove
  # each one here, before anything reaches brms. The seed fixes a level's
  # model-averaging draw.
  group_seed <- brm_args[[".bayesnec_group_seed"]]
  brm_args[[".bayesnec_group_seed"]] <- NULL
  brm_args[[".bayesnec_control_checked"]] <- NULL
  # Each flag below says that bnec_group() has already made that check or
  # report once over every level, so this level's call does not repeat it.
  flatness_checked <- isTRUE(brm_args[[".bayesnec_flatness_checked"]])
  brm_args[[".bayesnec_flatness_checked"]] <- NULL
  bound_reported <- isTRUE(brm_args[[".bayesnec_bound_reported"]])
  brm_args[[".bayesnec_bound_reported"]] <- NULL
  asymptote_checked <- isTRUE(brm_args[[".bayesnec_asymptote_checked"]])
  brm_args[[".bayesnec_asymptote_checked"]] <- NULL
  # Each level's call still makes and records the exclusion of equations with
  # no group-level term; this flag silences only its report.
  group_terms_reported <- isTRUE(brm_args[[".bayesnec_group_terms_reported"]])
  brm_args[[".bayesnec_group_terms_reported"]] <- NULL
  # `prior` is a named argument so that `prior =` is matched exactly, not
  # captured by partial matching against `prior_type`. Add it to brm_args only
  # when supplied, so the default priors are still built when it is not.
  if (!is.null(prior)) {
    brm_args$prior <- prior
  }
  # Read the family argument unevaluated: Beta() and Beta(link = "logit") give
  # identical objects, and bayesnec assigns the link unless the caller wrote
  # one. Use substitute(), not mf, because match.call() records a `...`
  # forwarded from a wrapper as `..1`. Resolve it on its own line so that
  # parent.frame() is the caller's frame.
  link_source <- family_link_source(substitute(list(...))[-1]$family,
                                    env = parent.frame())
  brm_args$family <- retrieve_valid_family(brm_args, bdat,
                                           link_source = link_source)
  # Drop the private marker validate_family() adds, which brms would otherwise
  # save in the family object of every fit.
  brm_args$family <- unmark_family(brm_args$family)
  # Refuse a binomial or beta_binomial formula with no trials() term as soon as
  # the family is known. constant_fallback() and the flatness report below
  # cannot read the response without the trials.
  check_trials_term(bdat, brm_args$family)
  check_trials_values(bdat, brm_args$family)
  # A bounded response with every observation at one bound identifies no curve,
  # so ecxflat is fitted alone in place of the requested set.
  # constant_fallback() refuses a response ecxflat cannot fit either, beta or
  # zero_inflated_beta at 0 throughout. It must follow check_complete_cases()
  # and precede every check that reads the response or the model set, so that
  # the reports below describe the set that will be fitted.
  requested_models <- model
  flat_fallback <- constant_fallback(bdat, brm_args$family, model,
                                     report = !bound_reported)
  if (!is.null(flat_fallback)) {
    model <- flat_fallback$model
  }
  # Report a normalised response here, once per call.
  check_normalisation(bdat)
  # Raise the transformation conflict here, once. This places it before
  # check_cens_support() in check_data(), so a response both transformed onto a
  # boundary and censored there reports the second conflict from get_priors().
  check_inline_boundary(bdat, brm_args$family)
  model <- check_models(model, brm_args$family, bdat, record = TRUE)
  # The equations set aside for a response with no variation come first in the
  # record, since that decision was taken first. The family exclusions then
  # apply to ecxflat alone, which none of them drops.
  excluded_models <- rbind(flat_fallback$excluded, attr(model, "excluded"))
  # Strip the record attribute as soon as it is read. The single-model branch
  # stores `model` as out$model and passes it to brms, so the attribute would be
  # printed with the fit and make identical(fit$model, "nec3param") FALSE.
  model <- as.character(model)
  # Exclude here an equation that keeps no group-level term on a grouping
  # variable the formula names. Record it after the family exclusions, since it
  # applies to the set they leave. This must precede the flatness report and
  # the asymptote declaration, which read the set that will be fitted.
  group_check <- check_group_terms(model, formula,
                                   report = !group_terms_reported)
  model <- group_check$model
  excluded_models <- rbind(excluded_models, group_check$excluded)
  # This must precede the flatness report, which checks the survival block of a
  # two-block fit against the equation that block will use.
  model_survival <- check_model_survival(
    get_survival_from_formula(formula), brm_args$family, bdat
  )
  check_control_top_prior(bdat, brm_args$family, model, brm_args$prior,
                          prior_type, x_control, formula,
                          model_survival = model_survival)
  # Report a response still declining at the top of the series. A partial prior
  # does not silence the report, because fill_missing_priors() fills the omitted
  # bot, nec and ec50 rows from the same defaults.
  # pool_dispersion matches the fit: without a disp() term bnec() fits one sigma
  # for a gaussian response. Other families' variance depends on the mean, so
  # the contrast estimates it from the two levels it compares.
  sensitive_blocks <- uses_response_range_defaults(
    brm_args$prior, model, brm_args$family, model_survival
  )
  if (!flatness_checked && any(sensitive_blocks)) {
    check_response_flattened(
      bdat, brm_args$family,
      blocks = names(sensitive_blocks)[sensitive_blocks],
      pool_dispersion = is.null(parse_disp_term(formula)),
      asymptote_observed = asymptote_observed,
      x_control = fitted_x_control(x_control, formula)
    )
  }
  # Make the asymptote declaration after the report it answers and before the
  # model loop; check_asymptote_declaration() gives the reason. It reads the
  # realised set, so an equation check_models() dropped is not counted.
  if (!asymptote_checked) {
    check_asymptote_declaration(bdat, brm_args$family, model,
                                asymptote_observed = asymptote_observed,
                                prior = brm_args$prior,
                                model_survival = model_survival)
  }
  # Report the response substitutions from the model frame and family the loop
  # will use. Read the censoring column with retrieve_cens(): it is often
  # character ("none", "left", "right"), which retrieve_var() refuses.
  substitutions <- substitution_record(
    retrieve_var(bdat, "y_var", error = TRUE), retrieve_cens(bdat),
    brm_args$family
  )
  report_substitutions(substitutions)
  loo_controls <- define_loo_controls(loo_controls, brm_args$family$family)
  # Refuse before the model loop: an equation has no K-fold score until
  # kfold_groups() is run on its finished fit.
  if (identical(loo_controls$leave_out, "kfold")) {
    stop("loo_controls$leave_out = \"kfold\" selects exact K-fold scores,",
         " which are computed from a fitted set. Fit the set, then pass the",
         " result of kfold_groups() to kfold_weights(). See ?kfold_groups.",
         call. = FALSE)
  }
  if (length(model) == 0) {
    stop("No valid models have been supplied for this data type.")
  }
  # Check the disp() term against the response the loop would pass, from
  # disp_response(), so that this raises the refusal the loop would have
  # raised. It follows every check and report above, so those still print
  # before a refusal.
  disp_spec <- parse_disp_term(formula)
  if (!is.null(disp_spec)) {
    check_disp_spec(disp_spec, brm_args$family,
                    response = disp_response(bdat, brm_args$family))
    # Like check_disp_spec(), refuse here, before the model loop, so that a
    # model set prints the refusal once.
    if (shape_in_reported_mean(formula, brm_args$family)) {
      check_disp_count_truncation(formula, brm_args$family)
    }
  }
  if (length(model) > 1) {
    mod_fits <- vector(mode = "list", length = length(model))
    names(mod_fits) <- model
    failed <- list()
    version_records <- NULL
    set_plan <- plan_model_set(brm_args, length(model))
    brm_args <- set_plan$brm_args
    # Keep try() inside the applied function, not around the call to it.
    # Downstream functions read NA for a failed model, and under a parallel
    # plan an error escaping a worker aborts the whole batch. A worker's
    # printed failure reaches the parent only if the backend relays stderr, so
    # the failure is also recorded in the returned object.
    # Use narrow_environment(), not a plain closure: future exports a closure
    # with its enclosing environment, which here holds everything bnec() built.
    description_reader <- bayesnec_description
    fit_one <- narrow_environment(
      function(m) {
        fit <- try(
          fit_bayesnec(formula = formula, data = data, model = model[m],
                       brm_args = brm_args, prior_type = prior_type,
                       asymptote_observed = asymptote_observed,
                       predictor_scale = predictor_scale,
                       x_control = x_control,
                       timeout = timeout, model_survival = model_survival),
          silent = FALSE
        )
        # Workers can load an installation that predates the version helpers.
        attr(fit, "bnec_installation") <- list(
          description = description_reader(),
          R = as.character(getRversion())
        )
        fit
      },
      list(formula = formula, data = data, model = model,
           brm_args = brm_args, prior_type = prior_type, timeout = timeout,
           asymptote_observed = asymptote_observed,
           predictor_scale = predictor_scale,
           x_control = x_control,
           model_survival = model_survival,
           description_reader = description_reader)
    )
    attempts <- bnec_parallel_lapply(seq_along(model), fit_one,
                                  parallel = set_plan$parallel)
    # Build the records in the parent, so that a worker returns exactly what
    # the sequential path returns and failure_record() reads the same object.
    for (m in seq_along(model)) {
      fit_m <- attempts[[m]]
      if (!inherits(fit_m, "try-error")) {
        version_records <- rbind(version_records,
                                  attempt_version(model[m], fit_m))
        attr(fit_m, "bnec_installation") <- NULL
        mod_fits[[m]] <- fit_m
      } else {
        mod_fits[[m]] <- NA
        failed[[model[m]]] <- failure_record(model[m],
                                             attr(fit_m, "condition"))
      }
    }
    formulas <- lapply(mod_fits, extract_formula)
    mod_fits <- with_group_seed(group_seed, expand_manec(
      mod_fits, formula = formulas, x_range = x_range,
      resolution = resolution, sig_val = sig_val,
      loo_controls = loo_controls
    ))
    if (length(mod_fits) > 1) {
      out <- allot_class(mod_fits, c("bayesmanecfit", "bnecfit"))
    } else {
      mod_fits <- expand_nec(mod_fits[[1]], formula = formula,
                             x_range = x_range, resolution = resolution,
                             sig_val = sig_val, loo_controls = loo_controls,
                             model = names(mod_fits))
      out <- allot_class(mod_fits, c("bayesnecfit", "bnecfit"))
    }
    # Attach in both branches: where all but one model failed the return is a
    # bayesnecfit, and the record of the other failures matters most there.
    out <- attach_failed_models(out, failed)
    out <- attach_bnec_record(out, requested_models, model,
                              excluded_models, substitutions)
    out <- attach_version(out, version_records)
    out <- attach_expand_args(out, list(
      x_range = x_range, resolution = resolution, sig_val = sig_val,
      loo_controls = loo_controls
    ))
    out <- retain_unused_data(out, data)
    message_control_fit(out)
    out
  } else {
    mod_fit <- fit_bayesnec(formula = formula, data = data, model = model,
                            brm_args = brm_args, prior_type = prior_type,
                            joint_source = joint_source,
                            asymptote_observed = asymptote_observed,
                            predictor_scale = predictor_scale,
                            x_control = x_control,
                            timeout = timeout,
                            model_survival = model_survival)
    mod_fit <- expand_nec(mod_fit, formula = formula, x_range = x_range,
                          resolution = resolution, sig_val = sig_val,
                          loo_controls = loo_controls, model = model)
    out <- allot_class(mod_fit, c("bayesnecfit", "bnecfit"))
    out <- attach_bnec_record(out, requested_models, model,
                              excluded_models, substitutions)
    out <- attach_version(out)
    out <- attach_expand_args(out, list(
      x_range = x_range, resolution = resolution, sig_val = sig_val,
      loo_controls = loo_controls
    ))
    out <- retain_unused_data(out, data)
    message_control_fit(out)
    out
  }
}

#' Say at the end of a fit if the control is not reproduced
#'
#' Prints one message after a fit where a model's observed/simulated control
#' mean or standard deviation ratio lies outside \code{1/cutoff} to
#' \code{cutoff}. It thresholds the ratios rather than the posterior predictive
#' p-values, which can fail to flag a large control overshoot. It is a message,
#' not a warning, and is wrapped in \code{try()} so that it cannot fail a fit
#' that succeeded.
#'
#' @param x A fitted \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}.
#' @param cutoff A \code{\link[base]{numeric}} vector of length 1.
#'
#' @return Called for the side effect. Returns \code{NULL} invisibly.
#'
#' @noRd
message_control_fit <- function(x, cutoff = 1.15) {
  stated <- recorded_x_control(x)
  if (!is.null(stated)) {
    one <- if (inherits(x, "bayesmanecfit")) grid_equation(x) else x
    frame <- model.frame(one$bayesnecformula, data = one$fit$data)
    x_var <- attr(frame, "bnec_pop")[["x_var"]]
    if (!any(one$fit$data[[x_var]] == stated)) {
      message("No observation is at the stated control concentration, ",
              signif(stated, 3), ". check_fit() has no control group to",
              " assess; the control response is predicted from the curve.")
      return(invisible(NULL))
    }
  }
  flagged <- try(control_fit_issues(x, cutoff), silent = TRUE)
  if (inherits(flagged, "try-error") || is.null(flagged)) {
    return(invisible(NULL))
  }
  bad <- names(flagged[unlist(flagged)])
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  message("The control group's observed and simulated response differ by more",
          " than ", round((cutoff - 1) * 100), "% for: ",
          paste0(bad, collapse = ", "), ".\n",
          "nsec() reads its reference from the control, so this is the region",
          " most likely to move a reported no-effect concentration.\n",
          "See check_fit() for the per-group table. This is a modelling",
          " result, not a fault.")
  invisible(NULL)
}
