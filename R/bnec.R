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

#' Refuse the arguments of the removed functions passed to bnec()
#'
#' @param args The names of \code{...}, or \code{NULL}.
#'
#' @details Refuses \code{group_var} and \code{family_growth}, and an
#' abbreviation of either, which \code{brm()} would otherwise receive and
#' might ignore.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @noRd
refuse_removed_factorise_args <- function(args) {
  args <- as.character(args)
  if (any(nchar(args) >= nchar("group") & startsWith("group_var", args))) {
    stop("bnec() has no `group_var` argument. Name the grouping column in",
         " crf() and fit each level separately with factorise = TRUE, as in",
         " bnec(y ~ crf(x, \"nec3param\", by = site), data = data,",
         " factorise = TRUE). See ?factorised_levels.", call. = FALSE)
  }
  if (any(nchar(args) > nchar("family") &
            startsWith("family_growth", args))) {
    stop("bnec() has no `family_growth` argument. `family` is the",
         " distribution of the whole response, so give the two-block family",
         " with factorise = TRUE, as in bnec(y ~ crf(x, \"nec3param\"),",
         " data = data, family = hurdle_gamma(), factorise = TRUE) for a",
         " Gamma growth component. See ?factorised_hurdle.", call. = FALSE)
  }
  invisible(NULL)
}

#' Fit concentration–response models
#'
#' Fits one or more of the concentration–response equations of \pkg{bayesnec}
#' with \code{\link[brms]{brm}}. Where more than one equation is fitted, the
#' result also contains their model average, weighted by model weights,
#' pseudo-BMA by default.
#'
#' @param formula A \code{\link{bayesnecformula}}, a \code{\link[stats]{formula}}
#' or a \code{\link[base]{character}} string that can be coerced to one. Its
#' \code{crf()} term names the predictor and the equation, equations or group
#' of equations to fit. See \code{\link{bayesnecformula}} for the syntax, and
#' \code{\link{check_formula}} to check a formula against the data before
#' fitting.
#' @param data A \code{\link[base]{data.frame}} containing the variables that
#' \code{formula} names. The predictor must be stored as numeric; an integer
#' predictor is refused. A row with an \code{NA} or \code{NaN} in any variable
#' the formula names is refused, with an error listing the rows by row name, and
#' so is an \code{Inf} in the predictor or the response, with an error naming
#' the column. Such rows are not removed: apply \code{\link[stats]{na.omit}} to
#' the data frame first where they are to be discarded. The predictions of the
#' fit then align row for row with the data frame \code{na.omit()} returned.
#' @param x_range \code{NA} (the default), or two finite numbers in increasing
#' order giving the range of the prediction grid, on the recorded predictor
#' scale. The predictions stored on the fit and its stored NSEC are calculated
#' over this range, and a sampled \code{nec} is reported as censored beyond
#' it. \code{NA} uses the range from the control
#' concentration, set by the \code{x_control} argument of \code{\link{bnec}},
#' to the highest observed value.
#' @param resolution The number of points in the prediction grid, a whole
#' number of at least 2. The default is 500. A larger value gives a finer
#' grid and takes longer.
#' @param sig_val The lower quantile of the posterior of the control response
#' that defines the NSEC, which is the concentration at which the fitted curve
#' falls below that quantile. A number strictly between 0 and 1; the default is
#' 0.01. See \code{\link{nsec}}.
#' @param loo_controls A named \code{\link[base]{list}} that controls how the
#' model weights of a set are computed, with up to five elements:
#'
#' - \code{fitting}: a named list of arguments passed to
#'   \code{\link[brms]{loo}} for the score computed by leaving out each
#'   observation.
#' - \code{weights}: a named list giving \code{method}, \code{"pseudobma"}
#'   (the default) or \code{"stacking"}, and the arguments of
#'   \code{\link[loo]{pseudobma_weights}} (\code{BB}, \code{BB_n} and
#'   \code{alpha}) or of \code{\link[loo]{stacking_weights}}
#'   (\code{optim_method} and \code{optim_control}). Any other argument is
#'   refused.
#' - \code{leave_out}: \code{"group"} (the default), \code{"observation"} or
#'   \code{"kfold"}, which sets what is left out when each equation's score is
#'   computed. Under \code{"group"}, each level of a group-level term that is
#'   observed at a single concentration is left out whole; otherwise, and
#'   always under \code{"observation"}, each observation is left out.
#'   \code{"kfold"} selects the exact K-fold scores that
#'   \code{\link{kfold_weights}} stores with each equation. \code{bnec()},
#'   \code{update()} and an \code{\link{amend}} call that adds an equation
#'   refuse it, because a new fit has no such score.
#' - \code{refit}: \code{FALSE} (the default) or \code{TRUE}. \code{TRUE}
#'   refits each equation without each level whose Pareto k is at or above
#'   0.7, and scores that level from the refit. It is refused unless
#'   \code{leave_out} is \code{"group"}.
#' - \code{report_k}: \code{TRUE} (the default) or \code{FALSE}. For a model
#'   set, \code{TRUE} gives a message naming the equations with at least 0.01
#'   of the weight whose scores have a Pareto k at or above 0.7. With fewer than
#'   about 2200 posterior draws, values below 0.7 that exceed the
#'   draw-dependent threshold of \pkg{loo} are named in a second message, and
#'   \code{refit = TRUE} does not refit them. \code{FALSE} suppresses both
#'   messages and changes no score or weight.
#'
#' \code{\link{amend}}, \code{update} and \code{\link{pull_out}} keep the
#' \code{fitting} arguments and the weighting method a set was built with,
#' unless the call names others. \code{\link{pull_out}} keeps the set's scores
#' and weighting method, calculates the weights again for the equations it
#' keeps, and ignores \code{weights}, \code{leave_out} and \code{refit} with a
#' message. \code{\link[base]{c}} and \code{+} take no
#' \code{loo_controls}; see \code{\link{c.bnecfit}}.
#' @param x_var Not used. Supplying it is an error: name the predictor in
#' \code{formula} instead.
#' @param y_var Not used. Supplying it is an error: name the response in
#' \code{formula} instead.
#' @param model Not used. Supplying it is an error: name the equations in the
#' \code{crf()} term of \code{formula} instead.
#' @param trials_var Not used. Supplying it is an error: name the number of
#' trials in a \code{trials()} term of \code{formula} instead.
#' @param random Not used. Supplying it is an error: write the group-level
#' terms in \code{formula} instead.
#' @param random_vars Not used. Supplying it is an error: write the group-level
#' terms in \code{formula} instead.
#' @param prior A \code{\link[brms]{brmsprior}} or a \code{\link[base]{list}}
#' of them named by equation, each name at most once. With \code{by} and
#' \code{factorise = TRUE}, these priors apply at all levels where the
#' equation is fitted. To supply different priors for the same equation,
#' name the list by level, for example \code{prior = list(Cu = p_cu, Zn = p_zn)}.
#' Each entry can be a \code{brmsprior} or a list named by equation.
#' Omitted levels use their own defaults, with a message.
#' Supply finite, increasing numeric limits for uniform priors.
#' Use a decimal such as \code{0.5}. To keep an expression such as
#' \code{1.0/2.0}, write the prior with \code{\link[brms]{prior_string}}.
#' See \code{\link{factorised_levels}} for the naming rules.
#' A supplied prior replaces the default for each
#' parameter it sets. A prior on a standard deviation for one grouping
#' factor leaves the default in place for other grouping factors on the
#' same parameter. Bounds alone on a standard deviation restrict its
#' default distribution. A warning names the parameters completed from the
#' defaults. A message names any equation omitted from the list. Both give
#' the values of \code{prior_type} and \code{asymptote_observed} used to
#' build the defaults. A joint fit identifies the level or component
#' that uses each default curve prior. If the defaults cannot be built,
#' a warning names the coefficients that would have flat priors, including
#' those of the survival equation, a variance function or \code{ogl()}.
#' The search for initial values requires a prior for each curve parameter.
#' For a single curve or a hurdle component, a curve coefficient with
#' bounds and no distribution has a flat prior within those bounds.
#' In a joint fit with \code{by},
#' a bound on a coefficient vector applies to the distributions of its levels.
#' Where \code{crf()} names a group, use the individual equation names
#' in a list by equation, for example \code{names(models("ecx"))}.
#' The default \code{NULL} builds every prior from
#' \code{prior_type}. \code{\link{get_priors}} returns the default priors,
#' without fitting, in the form this argument accepts.
#' @param prior_type The set of default priors: \code{"uninformative"} (the
#' default) or \code{"regularizing"}. \code{"uninformative"} gives the weakly
#' informative priors described by Fisher et al. (2024), except that the
#' \code{nec} and \code{ec50} prior for a predictor on the concentration scale
#' is a lognormal. \code{"regularizing"} gives narrower priors: \code{top} and
#' \code{bot} are centred on the mean response over the lowest and the highest
#' concentrations tested, the other
#' response-scaled and group-level priors are narrower, the \code{nec} and
#' \code{ec50} priors are set so that their central 98% covers the tested
#' concentrations, and \code{d} and \code{f} take \code{normal(0, 1)} in place
#' of \code{normal(0, 5)}. \code{"regularizing"} also bounds \code{beta}
#' above by truncating its \code{normal(0, 5)} prior. The bound is based
#' on a decline from 90% to 10% of the range of the curve on the link scale
#' over one tenth of the smallest gap between adjacent tested concentrations
#' (on the fitted scale, including a tested control). For \code{ecxll5},
#' \code{f} is also bounded above at 2. For \code{ecxsigm} the bound is on
#' \code{d}, with the gap measured between the logs of positive concentrations.
#' No steepness bound applies to \code{necsigm} or \code{neclinhorme}.
#' The bounds apply to population coefficients. Group-level deviations can
#' give steeper curves. With a \code{disp("power")} term on a \code{Gamma},
#' \code{gaussian} or \code{negbinomial} response, \code{"regularizing"} also
#' centres the prior on \code{c1} on the slope of the log dispersion on the log
#' mean, estimated from the predictor values with two or more observations.
#' The same observations are used in the likelihood, and they are grouped by
#' predictor value alone, whatever group-level terms the formula has. The
#' centre is zero where fewer than three predictor values are replicated or
#' the slope cannot be computed, and for a \code{negbinomial} response with a
#' \code{rate()} term or as the growth component of a \code{hurdle_negbinomial}
#' fit with \code{factorise = TRUE}.
#' When the response is constant on the link scale, the usual normal
#' priors for \code{top} and \code{bot} would have zero standard deviation.
#' Both sets then use one tenth of the absolute value of that constant
#' as the standard deviation, or 1 if the constant is zero.
#' For identical Gaussian observations, the posterior of \code{ecxflat}
#' can still be improper as \code{sigma} approaches zero. Consider a
#' positive lower bound on \code{sigma} if the measurement precision
#' justifies one.
#' Both sets assume that the
#' highest concentrations tested reached the lower asymptote of the curve (see
#' \code{asymptote_observed}). The rules for each prior are given in the
#' article
#' \href{https://open-aims.github.io/bayesnec/articles/example3.html}{\emph{Priors}}.
#' @param asymptote_observed A \code{\link[base]{logical}} declaring whether
#' the highest concentrations tested reached the lower asymptote of the curve.
#' Under the default \code{TRUE}, the default \code{nec} and \code{ec50} priors
#' are bounded to the tested range, from the control concentration to the
#' highest. \code{FALSE} removes the upper bound, replaces the default
#' \code{bot} prior with one whose central 95% spans from the floor of the
#' response to the mean response at the highest concentrations, and widens the
#' search for initial values. The floor is zero. A \code{gaussian} response
#' with negative values, and any response fitted on a link other than the
#' identity, has no floor. If the equation estimates \code{bot} and
#' there is no floor or no observation above it, supply a prior for
#' \code{bot} to use \code{FALSE}. Under
#' \code{FALSE}, a message is given where the set includes equations with a
#' \code{bot} parameter and equations in \code{models()$bot_free}, because the
#' data cannot distinguish them.
#'
#' Before fitting, \code{bnec()} gives a message where the mean response at the
#' highest concentration is lower than at the second highest, in a one-sided
#' test at the 5% level under the variance function of the family, unless
#' \code{prior} supplies every \code{bot}, \code{nec} and \code{ec50}
#' parameter of every equation. The message
#' gives the mean at the highest concentration as a percentage of the control
#' mean. Under \code{TRUE}, it also advises that the asymptote may not have
#' been observed where that percentage exceeds 5% or cannot be calculated. The
#' message does not establish whether the asymptote was observed. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example3.html}{\emph{Priors}}
#' describes the effect of \code{FALSE} on each prior set.
#' @param predictor_scale The scale of the predictor, which sets the form of the
#' default \code{nec} and \code{ec50} priors. \code{"concentration"} treats the
#' values as concentrations, omits zero controls and builds a lognormal prior.
#' \code{"log"} treats every value as an already logged concentration and
#' builds a normal prior. The default, \code{"auto"}, treats a predictor with a
#' negative value as logged and any other as concentrations, so a logged
#' predictor with no negative value needs \code{"log"}. A prior supplied
#' through \code{prior} is not changed.
#' @param timeout The maximum number of seconds allowed for fitting any one
#' equation, a positive number passed to \code{\link[R.utils]{withTimeout}}.
#' An equation that exceeds it is recorded as a failed fit and left out of the
#' returned set, and the remaining equations are still fitted. The default
#' \code{Inf} sets no limit. A finite value requires the \pkg{R.utils}
#' package.
#' @param x_control The control concentration, on the recorded predictor scale.
#' The default \code{NULL} uses the lowest observed predictor value. A single
#' finite number sets the lower bound of the default \code{nec} and
#' \code{ec50} priors, the start of the prediction grid, the control of the
#' stored no-effect estimate, and the default control of \code{\link{ecx}},
#' \code{\link{nsec}} and \code{\link{ecnsec}}. After any \code{crf()}
#' transformation it must be finite and below the highest observed value, and
#' it cannot be negative where the predictor is treated as a concentration
#' (see \code{predictor_scale}). Where \code{x_range} is supplied, its lower
#' end must equal \code{x_control}. \code{bnec()} gives a message where the
#' control is below the lowest observed value, because the curve is
#' extrapolated to it. With
#' \code{prior_type = "regularizing"}, the \code{top} prior is centred on the
#' mean response over the lowest concentrations from the control upwards, and
#' a control with no observation requires \code{prior} to supply \code{top}.
#' @param factorise A \code{\link[base]{logical}}. \code{FALSE}, the default,
#' fits the formula as one model. \code{TRUE} splits the data into parts and
#' fits the formula to each part separately. Where \code{crf()} has a
#' \code{by} column, the parts are its levels, and the result is a
#' \code{\link{bayesnecgroupfit}}; see \code{\link{factorised_levels}}.
#' Otherwise the family must be a two-block family, or be left to
#' \code{bnec()} to choose one, and the parts are its two blocks, the growth of
#' survivors and survival, fitted as a \code{\link{bayesnechurdlefit}}; see
#' \code{\link{factorised_hurdle}}.
#'
#' With \code{by} and \code{factorise = FALSE}, specify one equation per
#' level, either a common equation or a named list (see
#' \code{\link{bayesnecformula}}). The direct joint fit uses each level's
#' data for its curve priors and initial values. For each non-constant
#' curve, the search adds 128 prior draws per chain to the usual starting
#' values, checks them against the same limits and keeps the curves closest
#' to that level's observations. It uses Gamma deviance for a Gamma family
#' with an identity link and squared errors on the link scale otherwise.
#' This choice affects only the initial values. Check that the chains agree,
#' particularly where group-level terms and dispersion are shared. The joint
#' model has no model weights, so \code{loo_controls} is refused.
#' Use \code{factorise = TRUE} to average equations within levels or to fit
#' a two-block family by level.
#' For a single-block family, \code{\link{refit_joint}} can then use posterior
#' draws from the separate fits to initialise the joint model.
#' @param ... Further arguments to \code{\link[brms]{brm}}, such as
#' \code{family}, \code{iter} and \code{seed}. \code{family} is the
#' distribution of the whole response.
#'
#' @details
#' \code{bnec()} fits each equation named in \code{crf()} with
#' \code{\link[brms]{brm}}. Unless they are supplied through \code{...}, it
#' chooses the family from the response, builds the priors (see
#' \code{prior_type}) and the initial values, and sets \code{chains = 4},
#' \code{iter = 1e4}, \code{warmup = floor(iter / 5) * 4} and
#' \code{sample_prior = "yes"}. The prior draws can be used, for example, to
#' calculate Bayes factors with \code{\link[brms]{hypothesis}}.
#' If the upper bound on \code{beta} admits fewer than one in a million
#' draws from its normal prior, rejection
#' sampling in Stan can take an impractical time. For that equation the
#' default changes to \code{sample_prior = "no"} with a message, and an
#' explicit \code{sample_prior = "yes"} is refused. The prior used to fit
#' the model is unchanged. Use \code{\link{sample_priors}} to draw from it.
#' The formula
#' can include \pkg{brms} addition terms, group-level terms and a dispersion
#' sub-model; see \code{\link{bayesnecformula}}.
#'
#' The 24 equations, their parameters and the groups they belong to are listed
#' by \code{\link{models}} and \code{\link{show_params}}. The equations
#' named in \code{crf()}, singly or as a group, are checked against the
#' family, and an equation that cannot be fitted with it is dropped with a
#' message (see \code{\link{models}}). A call that leaves no equation is
#' refused. The equations requested but not attempted, with the reason for
#' each, are recorded by \code{\link{bnec_record}}.
#'
#' ## No-effect estimates
#'
#' Every fit stores a no-effect estimate. For \code{nec3param},
#' \code{nec4param}, \code{neclin} and \code{necsigm} it is the sampled
#' \code{nec} parameter, a no-effect concentration (NEC; Fox 2010). For every
#' other equation it is the no-significant-effect concentration (NSEC; Fisher
#' and Fox 2023) calculated from the fitted curve. This includes
#' \code{ecxflat} and the hormesis equations \code{nechorme},
#' \code{nechorme4}, \code{neclinhorme}, \code{nechormepwr},
#' \code{nechorme4pwr} and \code{nechormepwr01}, whose \code{nec} parameter
#' marks where the decline term starts and can be on a rising part of the
#' curve. A model set that combines the two kinds averages them into
#' an N(S)EC (Fisher et al. 2023). See \code{\link{nec}}.
#'
#' ## Families and links
#'
#' Where \code{family} is not supplied, it is chosen from the response:
#' \code{binomial} for an integer response with a \code{trials()} term,
#' \code{poisson} for any other non-negative integer response, \code{Beta} for
#' a numeric response between 0 and 1, \code{Gamma} for a non-negative numeric
#' response with a value above 1, and \code{gaussian} for a response with a
#' negative value. A numeric response of whole numbers above 1 is modelled as
#' \code{Gamma}, with a message; store counts as integers to model them as
#' counts. Over-dispersed counts or proportions need \code{negbinomial} or
#' \code{beta_binomial} to be named, and \code{\link{dispersion}} tests a
#' \code{poisson} or \code{binomial} fit for over-dispersion. The families
#' accepted are \code{gaussian}, \code{Gamma}, \code{poisson},
#' \code{negbinomial}, \code{bernoulli}, \code{binomial},
#' \code{beta_binomial}, \code{Beta}, \code{hurdle_gamma},
#' \code{zero_inflated_beta}, \code{hurdle_poisson},
#' \code{hurdle_negbinomial}, \code{zero_inflated_poisson} and
#' \code{zero_inflated_negbinomial}. Any other is refused; a family can be
#' requested on the
#' \href{https://github.com/open-AIMS/bayesnec/issues}{GitHub issue tracker}.
#'
#' \code{bnec()} fits on the identity link unless a link is written in the
#' family call, so that \code{top} and \code{bot} are on the scale of the
#' response; \code{nec} is on the scale of the fitted predictor under any
#' link. A family named without a link argument, as in
#' \code{family = "Beta"}, \code{Beta} or \code{Beta()}, fits on the identity
#' link whatever that family's own default. A link written by name or by
#' position, as in \code{Beta(link = "logit")} or \code{Beta("logit")}, is
#' used. Each link of a two-block family is taken separately, so
#' \code{hurdle_gamma(link = "log")} fits the log link on the mean and the
#' identity link on \code{hu}; a link other than the identity on \code{hu} or
#' \code{zi} is refused. A dispersion link (\code{link_phi},
#' \code{link_shape}, \code{link_sigma}) is passed to \pkg{brms} as written,
#' except on \code{Gamma}, where it is refused; model the dispersion with
#' \code{disp()} in the formula instead. A family object passed in a variable,
#' taken from a fitted object or passed through \code{do.call()} keeps its own
#' links, with a message where the mean link is not the identity. The mean
#' links accepted are \code{identity}, \code{log} and \code{logit}, and any
#' other is refused. Under \code{log} and \code{logit} the zero-bounded
#' equations are excluded; see \code{\link{models}}.
#'
#' ## The response
#'
#' \code{bnec()} does not rescale the response. Zeros in a \code{Gamma} or
#' \code{Beta} response are shifted to a tenth of the smallest positive value,
#' and ones in a \code{Beta} or \code{zero_inflated_beta} response to 0.999,
#' with a message; \code{\link{bnec_record}} records each substitution. A
#' censored value is not shifted (see \code{\link{bayesnecformula}}). Where the
#' zeros are deaths or failed replicates, a two-block family models them
#' (below), but none is chosen automatically. \code{bnec()} gives a message
#' where the response appears to have been divided by its observed maximum or
#' by the control mean, because a divisor estimated from the same data biases
#' ECx estimates (Ritz et al. 2026). \code{ecx(type = "absolute")}, the
#' default, already expresses an effect relative to the fitted control. The
#' article
#' \href{https://open-aims.github.io/bayesnec/articles/example1.html}{\emph{Single
#' model usage}} describes when to divide by a fixed value to fit a Beta family.
#'
#' A \code{bernoulli}, \code{binomial}, \code{beta_binomial}, \code{Beta} or
#' \code{zero_inflated_beta} response with every observation at one bound of
#' its family (every value 0 or every value 1, or every count 0 or equal to its
#' trials) identifies no curve. \code{bnec()} then fits \code{ecxflat} alone,
#' whatever was requested, with a message. A \code{Beta} or
#' \code{zero_inflated_beta} response of 0 in every observation is refused.
#' A fit with \code{by} and \code{factorise = TRUE} applies the same rule to
#' each level. \code{\link{get_priors}}, \code{\link{amend}}, \code{update()}
#' and the growth component of a factorised hurdle fit refuse such a response
#' unless \code{ecxflat} is named alone. A joint fit with \code{by} and
#' \code{factorise = FALSE} refuses a level whose response is entirely at
#' one bound unless \code{ecxflat} is named for that level. \code{\link{models}} describes the
#' estimates \code{ecxflat} gives.
#'
#' A zero concentration is fitted as recorded. A transformation in
#' \code{crf()} or \code{disp()} that is not finite at zero, such as
#' \code{log(x)}, is refused with an error naming the predictor or the term.
#' Add an offset to a column of the data and name that column in the formula.
#'
#' ## Two-block families
#'
#' \code{hurdle_gamma}, \code{zero_inflated_beta}, \code{hurdle_poisson} and
#' \code{hurdle_negbinomial} fit a response whose zeros are structural, such
#' as individuals that died or colonies that failed. A second parameter block
#' gives the probability of a non-zero response its own concentration–response
#' curve. Its parameters have the names \code{\link{show_params}} lists for its
#' equation, with the prefix \code{hu} or \code{zi}: \code{hutop} and
#' \code{hunec} for \code{hurdle_gamma}, and \code{zitop} and \code{zinec}
#' for \code{zero_inflated_beta}. \pkg{brms} defines \code{hu} and \code{zi}
#' as the probability of a zero, and \code{bnec()} writes that block as 1
#' minus a declining equation, so \code{hutop} and \code{hunec} describe
#' survival. For \code{hurdle_poisson} and \code{hurdle_negbinomial},
#' \code{top} and \code{bot} are on the scale of the count mean before
#' zero-truncation.
#'
#' \code{crf(..., survival = )} names one equation for the survival block.
#' Without it, the survival block uses the response block's equation, and where
#' \code{crf()} names a set, the set is averaged with the survival block held
#' fixed. \code{\link{ecx}}, \code{\link{nsec}} and the plots describe the
#' expected response per individual exposed by default; the \code{dpar}
#' argument of \code{\link{ecx}} and \code{\link{nsec}} selects one component.
#' Where each block uses \code{nec3param}, \code{nec4param}, \code{neclin} or
#' \code{necsigm}, \code{\link{nec}} returns the lower of the two sampled
#' thresholds; otherwise the no-effect estimate is calculated from the
#' combined curve. With \code{factorise = TRUE}, \code{bnec()} fits the two
#' components separately (see \code{\link{factorised_hurdle}}), which allows the
#' crossed comparison of \code{\link{crossed_weights}}, and
#' \code{\link{refit_joint}} refits a selected pair jointly. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example6.html}{\emph{Hurdle
#' and zero-inflated concentration–response models}} compares the two routes.
#'
#' \code{zero_inflated_poisson} and \code{zero_inflated_negbinomial} are
#' single-block families: the curve is fitted to \code{mu}, and \pkg{brms}
#' estimates one constant \code{zi}. They take no survival equation,
#' \code{disp()} is refused for them, and so is \code{factorise = TRUE}
#' without \code{by}. Their predictions, from \code{predict}, \code{fitted},
#' \code{autoplot} and the stored \code{pred_vals}, are of the mean of the
#' mixture, \code{mu * (1 - zi)}, which is lower than the \code{top} and
#' \code{bot} that \code{summary} prints on the scale of \code{mu}. The factor
#' cancels from \code{\link{ecx}} of type \code{"absolute"}, \code{"relative"}
#' and \code{"range"} and from the \code{nec} parameter;
#' \code{ecx(type = "direct")} and the NSEC are calculated on the scale of the
#' mixture mean.
#' Where it is known which zeros are structural, use a hurdle family.
#'
#' A \code{disp()} term models the dispersion parameter as a function of the
#' predictor or of the fitted mean; see \code{\link{bayesnecformula}}. On a
#' two-block family it applies to the positive block, and
#' \code{hurdle_poisson} has no dispersion parameter to model.
#'
#' ## Model weights
#'
#' The model average of a set is a sample of each equation's posterior draws in
#' proportion to its model weight. The weights are computed by
#' \code{\link[loo]{pseudobma_weights}}, or by
#' \code{\link[loo]{stacking_weights}} where \code{loo_controls} names
#' \code{"stacking"}, from each equation's expected log predictive density
#' (elpd), stored in the \code{elpd} column of \code{mod_stats}. The elpd is
#' estimated by Pareto-smoothed importance sampling, leaving out one
#' observation at a time, except where each level of a group-level term is
#' observed at a single concentration, such as \code{ogl(chamber)} with
#' several fragments in each chamber. Each such level is then left out whole,
#' and its deviation is integrated out by numerical quadrature, so that the
#' population curve must predict the level. This is supported for one such
#' grouping with up to two independent normal intercepts per level, as in an
#' \code{ogl()} term with one \code{(par | group)} term. For any other
#' structure, such as \code{pgl()} on the grouping, each observation is left
#' out, with a warning. The articles
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}} and
#' \href{https://open-aims.github.io/bayesnec/articles/example9.html}{\emph{A complete
#' analysis workflow}} apply this score.
#'
#' The score of a level with a Pareto k at or above 0.7 is approximate. With
#' \code{loo_controls = list(refit = TRUE)}, each equation is refitted without
#' each such level, under the same priors, sampler settings and seed, and the
#' level is scored from the refit; its k is then set to 0. Each such level of
#' each equation needs its own refit, which can take many times as long as
#' fitting the set, so remove equations whose \code{elpd} is far below the best
#' with \code{\link{amend}} first. \code{amend(x, loo_controls = list(refit =
#' TRUE))} refits an existing set. The refits are not kept.
#'
#' Each equation's leave-one-out criterion is stored in
#' \code{fit$mod_fits[[model]]$fit$criteria$loo}, the criterion that leaves
#' out levels, with its Pareto k values, in \code{criteria$logo}, and exact
#' K-fold scores in \code{criteria$kfold}. \code{\link{amend}},
#' \code{\link{pull_out}} and \code{\link[base]{c}} reuse them. A set that
#' records no \code{leave_out} value is treated as scored by leaving out each
#' observation; \code{amend(x, loo_controls = list(leave_out = "group"))}
#' recomputes its weights. \code{\link{kfold_groups}} computes exact scores
#' for every level, and \code{\link{kfold_weights}} weights a set by them.
#'
#' ## Reproducibility
#'
#' The initial values and the seed of the sampler are drawn from the session's
#' random number stream, so \code{\link[base]{set.seed}} before the call fixes
#' the fit of each equation, and so does a \code{seed} passed to
#' \code{\link[brms]{brm}} through \code{...}. Under a parallel plan with a
#' \code{seed}, each equation is identical to the same equation fitted in
#' sequence.
#'
#' The model weights (under the default Bayesian bootstrap) and the draws each
#' equation contributes to the model average are drawn after fitting. With a
#' \code{seed}, they are drawn under that seed, so the weights and
#' model-averaged estimates are the same under any plan, whatever the state of
#' the session's stream before the call. Drawing them under the seed leaves
#' the session's stream where fitting left it. Without a \code{seed}, they are
#' drawn from the session's stream, which a parallel run leaves in a different
#' state from a sequential run. \code{set.seed()} before the call then makes
#' either run repeat, but the two runs give different weights.
#' \code{\link{amend}} and \code{\link{pull_out}} draw them under the seed
#' recorded with the set, and \code{\link[=update.bnecfit]{update}} under a
#' \code{seed} passed to it. \code{\link{refit_failing}} draws them under a
#' \code{seed} passed to it, or under one derived from the seed recorded with
#' the set.
#' \code{\link[=c.bnecfit]{c}}, which can combine sets fitted with different
#' seeds, draws them from the session's stream.
#'
#' A fit repeats only under the same versions of \pkg{bayesnec},
#' \pkg{brms}, Stan and the compiler. Within-chain threading is adaptive by
#' default and does not repeat under a seed; pass \code{threads = threading(n,
#' static = TRUE)} where a threaded fit must repeat (see
#' \code{\link[brms]{threading}}).
#'
#' ## Parallel fitting
#'
#' A model set is fitted one equation at a time unless a \pkg{future} plan is
#' set before the call, in which case the equations are fitted in parallel
#' workers:
#'
#' \preformatted{
#' library(future)
#' plan(multisession, workers = 8)
#' fit <- bnec(y ~ crf(x, model = "decline"), data = my_data, seed = 17)
#' plan(sequential)
#' }
#'
#' This requires the \pkg{future} and \pkg{future.apply} packages. Under a
#' plan with more than one worker, the chains of each equation are sampled one
#' after another unless \code{cores} is supplied. \code{\link{amend}} and
#' \code{\link{refit_failing}} use a plan in the same way. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example2.html}{\emph{Multi
#' model usage}}
#' describes the choice of plan and Stan backend, run times and memory.
#'
#' @return With \code{by} and \code{factorise = FALSE}, a
#' \code{\link{bayesnecjointfit}}. Without \code{by} or factorisation,
#' a \code{\link{bayesnecfit}} where one equation is fitted, or where
#' only one equation of a set fits; otherwise a \code{\link{bayesmanecfit}},
#' which also contains the model-averaged predictions and estimates. Equations
#' that failed are listed by \code{\link{failed_models}}. With
#' \code{factorise = TRUE}, a \code{\link{bayesnecgroupfit}} where
#' \code{crf()} has \code{by}, and otherwise a
#' \code{\link{bayesnechurdlefit}}.
#'
#' @seealso
#'   \code{\link{bayesnecformula}},
#'   \code{\link{check_formula}},
#'   \code{\link{models}},
#'   \code{\link{show_params}},
#'   \code{\link{get_priors}},
#'   \code{\link{nec}},
#'   \code{\link{factorised_levels}},
#'   \code{\link{factorised_hurdle}},
#'   \code{\link{refit_joint}}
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
#' Ritz C, Gerhard D, Streibig JC (2026). Better alternatives than normalizing
#' to control: case studies with algae toxicity and dose-response analysis.
#' Environmental and Ecological Statistics, 33, 35–55.
#' doi:10.1007/s10651-025-00698-y.
#'
#' Fox DR (2010). A Bayesian Approach for Determining the No Effect
#' Concentration and Hazardous Concentration in Ecotoxicology. Ecotoxicology
#' and Environmental Safety, 73(2), 123–131. doi: 10.1016/j.ecoenv.2009.09.012.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#'
#' # A single equation
#' exmp_a <- bnec(y ~ crf(x, model = "nec4param"), data = nec_data, chains = 2)
#' # Two equations
#' exmp_b <- bnec(y ~ crf(x, model = c("nec4param", "ecx4param")),
#'                data = nec_data, chains = 2)
#'
#' # Each level of a factor fitted separately
#' nec_data$site <- rep(c("a", "b"), length.out = nrow(nec_data))
#' exmp_c <- bnec(y ~ crf(x, "nec3param", by = site), data = nec_data,
#'                factorise = TRUE, chains = 2)
#' # The two blocks of a two-block family fitted separately
#' hurdle_data <- nec_data
#' hurdle_data$y[hurdle_data$x > 2.5] <- 0
#' exmp_d <- bnec(y ~ crf(x, "nec3param"), data = hurdle_data,
#'                family = zero_inflated_beta(), factorise = TRUE,
#'                chains = 2)
#' }
#'
#' @importFrom stats model.frame
#' @importFrom chk chk_number chk_flag
#'
#' @export
bnec <- function(formula, data, x_range = NA, resolution = 500, sig_val = 0.01,
                 loo_controls, x_var = NULL, y_var = NULL, trials_var = NULL,
                 model = NULL, random = NULL, random_vars = NULL,
                 prior = NULL, prior_type = "uninformative",
                 asymptote_observed = TRUE,
                 timeout = Inf,
                 predictor_scale = "auto", x_control = NULL,
                 factorise = FALSE, ...) {
  if (has_removed_survival_arg(...names())) {
    stop("Name the survival equation in crf(..., survival = ) instead.",
         call. = FALSE)
  }
  refuse_removed_factorise_args(...names())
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
  chk_flag(factorise, x_name = "`factorise`")
  # parent.frame() resolves a character formula's symbols where the user called
  # bnec(). A formula object keeps its own environment and ignores `env`.
  formula <- bayesnecformula(formula, env = parent.frame())
  by <- get_by_from_formula(formula)
  if (factorise) {
    # Read the family argument unevaluated here: substitute() in the function
    # called below would see that function's argument, not the user's call.
    link_source <- family_link_source(substitute(list(...))[-1]$family,
                                      env = parent.frame())
    # Pass on only the arguments the caller supplied, unvalidated, so that
    # each part's bnec() call receives what a direct call would.
    called <- names(match.call())
    forwarded <- list()
    for (arg in c("x_range", "resolution", "sig_val", "loo_controls", "prior",
                  "prior_type", "asymptote_observed", "timeout",
                  "x_control")) {
      if (arg %in% called) {
        forwarded[arg] <- list(get(arg))
      }
    }
    dots <- list(...)
    family <- dots[["family"]]
    dots[["family"]] <- NULL
    route <- if (is.null(by)) "fit_factorised_hurdle" else "fit_factorised_levels"
    lead <- list(formula = formula, data = data, family = family,
                 predictor_scale = predictor_scale, link_source = link_source)
    if (!is.null(by)) {
      lead$group_var <- by
    }
    # Pass the function by name: given the function itself, do.call() prints
    # its source in every error.
    return(do.call(route, c(lead, forwarded, dots)))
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
  if (!is.null(by)) {
    if (!missing(loo_controls)) {
      stop("`loo_controls` sets how the model weights of a set are computed,",
           " and a formula with `by` fits one joint model, which has no",
           " weights. Drop it, or add `factorise = TRUE` to fit and weight a",
           " set at each level.", call. = FALSE)
    }
    link_source <- family_link_source(substitute(list(...))[-1]$family,
                                      env = parent.frame())
    args <- list(...)
    if (!is.null(prior)) args$prior <- prior
    out <- direct_joint(formula, data, args, link_source, prior_type,
                        asymptote_observed, predictor_scale, x_control,
                        timeout = timeout, x_range = x_range)
    return(attach_expand_args(out, list(
      x_range = x_range, resolution = resolution, sig_val = sig_val,
      loo_controls = NULL
    )))
  }
  check_prior_input(prior)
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
  # fit_factorised_levels() passes private .bayesnec_* arguments through
  # `...`. Remove each one here, before anything reaches brms. A level's seed
  # fixes its weights and model-averaging draw; otherwise the call's seed does.
  averaging_seed <- brm_args[[".bayesnec_group_seed"]]
  brm_args[[".bayesnec_group_seed"]] <- NULL
  if (is.null(averaging_seed)) averaging_seed <- brm_args[["seed"]]
  brm_args[[".bayesnec_control_checked"]] <- NULL
  # Each flag below says that fit_factorised_levels() has already made that
  # check or report once over every level, so this level's call does not
  # repeat it.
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
  inherited <- hurdle_inherited_pars(joint_source, brm_args$family)
  check_control_top_prior(bdat, brm_args$family, model, brm_args$prior,
                          prior_type, x_control, formula,
                          model_survival = model_survival,
                          inherited = inherited)
  # Report a response still declining at the top of the series. A partial prior
  # does not silence the report, because fill_missing_priors() fills the omitted
  # bot, nec and ec50 rows from the same defaults.
  # pool_dispersion matches the fit: without a disp() term bnec() fits one sigma
  # for a gaussian response. Other families' variance depends on the mean, so
  # the contrast estimates it from the two levels it compares.
  sensitive_blocks <- uses_response_range_defaults(
    brm_args$prior, model, brm_args$family, model_survival, inherited = inherited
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
                                model_survival = model_survival,
                                inherited = inherited)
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
    mod_fits <- with_averaging_seed(averaging_seed, expand_manec(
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
