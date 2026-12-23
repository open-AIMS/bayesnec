#' Set up a model formula for use in
#' \code{\link[bayesnec:bayesnec-package]{bayesnec}}
#'
#' Sets up a model formula for \code{\link{bnec}} and the other fitting
#' functions of \code{\link[bayesnec:bayesnec-package]{bayesnec}}, which
#' define linear and non-linear concentration–response models, with or without
#' group-level terms.
#'
#' @aliases bnf crf
#'
#' @param formula A \code{\link[stats]{formula}}, or a
#' \code{\link[base]{character}} string that can be coerced to one, written in
#' the syntax described in Details.
#' @param ... Unused.
#' @param env An \code{\link[base]{environment}} in which to resolve symbols
#' that \code{formula} names and that are not columns of the data, such as a
#' variable holding the set of equations or an R function that transforms the
#' predictor. It is used only where \code{formula} is a character string,
#' because a formula object has an environment of its own. The default is the
#' calling environment, so a character formula passed down through a wrapper
#' function is resolved where the last call was made, not where the string was
#' written. Where that matters, convert it with \code{bnf(string, env = ...)}
#' and pass the result on.
#'
#' @importFrom stats as.formula
#'
#' @details
#' \code{bnf()} is an alias of \code{bayesnecformula()}. The function checks
#' only that \code{formula} is a formula or a character string, and adds a
#' class. \code{\link{check_formula}} checks a formula against the data.
#' \code{methods(class = "bayesnecformula")} lists the methods available.
#'
#' A formula has the form
#'
#' \code{response | aterms ~ crf(x, model, survival = NULL, by = NULL) + glterms + disp()}
#'
#' where the addition terms \code{aterms}, the group-level terms
#' \code{glterms} and the dispersion term \code{disp()} are optional. Any other
#' term on the right-hand side is refused.
#'
#' ## The concentration–response term
#'
#' \code{crf()} names the predictor \code{x} and, in \code{model}, the
#' equations to fit: one equation, a vector of equations, the name of a group
#' of equations, or a named list of equations returned by \code{\link{models}},
#' which lists the equations and the groups. \pkg{bayesnec} replaces the term
#' with the \code{\link[brms]{brmsformula}} of each equation (see
#' \code{\link{make_brmsformula}}).
#'
#' \code{model} may be a variable, as in
#' \code{eqs <- c("nec3param", "ecxll3"); bnf(y ~ crf(x, eqs))}. It is
#' resolved in the environment in which the formula was written, or in
#' \code{env} for a character formula. A function that transforms the
#' predictor inside \code{crf()} is resolved in the same way. It must also be
#' valid Stan syntax, either because Stan provides it or because the
#' corresponding Stan function is supplied through \code{stanvars}; otherwise,
#' transform the predictor in the data first.
#'
#' \code{survival} names the equation of the survival block of a two-block
#' family. It takes one equation. With \code{factorise = TRUE} and no
#' \code{by}, it can also take a set or a group of equations (see
#' \code{\link{factorised_hurdle}}). If omitted, the survival block uses
#' the response block's equation or set.
#'
#' \code{by} names a factor column of the data, as a bare name, as in
#' \code{crf(x, "nec3param", by = toxicant)}. It declares a curve for each
#' level of that column, with its own value of every curve parameter, in one
#' model: the meaning of \code{by} in \code{gr()} of \pkg{brms}.
#' For a joint fit, name one equation for all levels or supply a list with
#' one equation per observed level, as in
#' \code{crf(x, list(Cu = "nec4param", Zn = "ecxll5"), by = toxicant)}.
#' List entries are matched by name. With \code{factorise = TRUE}, an entry
#' can also name a group of equations or a vector of equation names (see
#' \code{\link{factorised_levels}}). The named list of formulas returned by
#' \code{\link{models}} specifies a common candidate set.
#'
#' In a joint model, \code{hgl(batch)} adds one deviation per batch to the
#' concentration parameter of each equation (\code{nec} or \code{ec50}).
#' With \code{log(x)} this multiplies the concentrations by a common factor.
#' An \code{ogl(batch)} offset can be shared if it applies on a common scale.
#' A named deviation such as \code{(ec50 | batch)} requires a compatible
#' \code{ec50} at all levels. Use \code{pgl()} only when the levels share an
#' equation. A \code{disp()} term fits one dispersion model across levels.
#' Otherwise each level has its own dispersion parameter where applicable.
#'
#' The grouping column must be a factor or character vector. To group by a
#' combination of factors, add a column containing the combination.
#' A group-level or \code{disp()} term on the \code{by} column itself is
#' refused. For separate fits and a subsequent joint refit see
#' \code{\link{factorised_levels}} and \code{\link{refit_joint}}.
#'
#' The predictor is parsed as a model formula parses it. Parentheses around it
#' and a unary plus are dropped, so \code{crf((log(x)))} is
#' \code{crf(log(x))}. A formula operator (\code{+}, \code{-}, \code{*},
#' \code{/}, \code{:}, \code{^} or \code{%in%}) at the top level of the
#' predictor, as in \code{crf(-x)}, \code{crf(x - 1)},
#' \code{crf(log(x) + 1)} or \code{crf(x^2)}, is refused, because a model
#' formula would treat it as formula syntax and fit the model on \code{x} or
#' \code{log(x)}. Write arithmetic inside \code{I()}, as in
#' \code{crf(I(x - 1))} or \code{crf(I(-x))}, or compute it into a column of
#' the data. An operator inside a function call is arithmetic and is accepted,
#' as in \code{crf(log(x + 1))}. Stan has no \code{I()}, so the formula
#' passed to \pkg{brms} has the expression inside \code{I()} in parentheses.
#'
#' ## Group-level terms
#'
#' Four kinds of group-level term are available. Each grouping variable must
#' be a column of the data, and must not be numeric.
#'
#' - \code{ogl(group)} adds a vertical offset to the whole curve for each
#'   level of \code{group}, through a population-level parameter \code{ogl},
#'   as an intercept-only group-level term does in a linear model.
#' - \code{pgl(group)} gives every parameter of the equation a deviation for
#'   each level, without the parameters being named.
#' - \code{hgl(group)} shifts the curve along the concentration axis, through
#'   a deviation on \code{nec} in an NEC equation or on \code{ec50} in an ECx
#'   equation. An equation with neither parameter leaves it out.
#' - \code{(par | group)} gives the named parameters a deviation, as in
#'   \code{(bot | group)} or \code{(nec + top | group)}.
#'   \code{\link{show_params}} lists the parameters of each equation.
#'
#' A term naming a parameter that an equation does not have is left out of
#' that equation. Each equation must keep at least one group-level term on
#' every grouping variable that such a term names, and an \code{ogl()} or
#' \code{pgl()} term on the variable counts. An equation that keeps none would
#' be fitted as one curve pooled over the levels while the rest of the set fits
#' the curve of a typical level, so \code{\link{bnec}} excludes it before
#' fitting, with a message, and \code{\link{bnec_record}} records the reason.
#' A call from which every equation is excluded is refused. For example,
#' \code{bot} is a parameter of \code{nec4param} but not of \code{nec3param},
#' so with \code{crf(x, "nec")} the term \code{(bot | group)} excludes
#' \code{nec3param}. Under \code{(bot | group) + (nec | group)},
#' \code{nec3param} is fitted with the term on \code{nec} alone and
#' \code{nec4param} with both.
#'
#' The grouping inside \code{ogl()}, \code{pgl()} and \code{hgl()} accepts the
#' operators that \pkg{brms} accepts on the right of the bar, and the term is
#' expanded before it is passed to \pkg{brms}. \code{ogl(a/b)} fits one
#' deviation for each level of \code{a} and one for each level of \code{b}
#' within each level of \code{a}, as \code{(1 | a/b)} does. \code{ogl(a:b)}
#' fits one for each combination of the two, \code{ogl(a + b)} is
#' \code{ogl(a) + ogl(b)}, and \code{ogl(a*b)} also includes
#' \code{(1 | a:b)}. The grouping may also be a \code{\link[brms]{gr}} call:
#' \code{pgl(gr(plate, by = toxicant))} fits a separate standard deviation of
#' the plate deviations for each level of \code{toxicant}. A \code{gr()} call
#' on the right of the bar in a \code{(par | group)} term is refused.
#'
#' Where each level of a grouping is observed at a single concentration, such
#' as the replicate vessels at each concentration, the model weights of a set
#' leave out each level whole; see the \code{loo_controls} argument of
#' \code{\link{bnec}}. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}} describes the kinds of term and when each applies.
#'
#' Under the identity link that \code{\link{bnec}} assigns, a deviation on
#' \code{top} or \code{bot} is applied multiplicatively for every family except
#' \code{gaussian}, so that the mean stays inside the range on which the
#' likelihood is defined. The deviation of an \code{ogl()} term is applied in
#' the same way, except that it is added in an equation whose mean can fall
#' below zero, such as \code{neclin}, or reach 1 on a response between 0 and 1,
#' such as \code{nechorme}. A multiplicative deviation scales the odds of a
#' response between 0 and 1 and the value of a positive response. A deviation
#' on \code{nec}, \code{ec50}, \code{beta}, \code{slope}, \code{d} or \code{f}
#' is added, so a \code{pgl()} term combines the two. A
#' deviation of zero leaves the value unchanged, so \code{top}, \code{bot},
#' \code{nec} and \code{beta} keep their meanings and their own priors. A
#' multiplicative deviation on \code{top} or \code{bot} adds no population-level
#' parameter, and its standard deviation is named for the generated term, as
#' \code{sd(botgl_Intercept)} in place of \code{sd(bot_Intercept)}, on the
#' log-odds or log scale. With such a deviation, a prior supplied for \code{top}
#' or \code{bot} must bound it to the range on which the mean is defined, and
#' one that does not is refused with a message naming the bounds to add. The
#' generated names \code{ogl}, \code{bnecmu}, \code{topgl}, \code{botgl},
#' \code{bnectop} and \code{bnecbot} are refused as column names of the data.
#' The article
#' \href{https://open-aims.github.io/bayesnec/articles/example3.html}{\emph{Priors}}
#' describes the default priors on the deviations.
#'
#' ## Dispersion sub-models
#'
#' By default the dispersion parameter of the family is constant across the
#' curve. A \code{disp()} term lets it vary, in one of two forms, and a
#' formula can have only one such term.
#'
#' \code{disp(~x)} models the dispersion parameter as a function of the
#' predictor, through an ordinary \pkg{brms} distributional formula such as
#' \code{disp(~log(x))} or \code{disp(~s(x))}. Inside \code{disp()}, a
#' function call cannot be followed by another term: write
#' \code{disp(~z + s(x))}, not \code{disp(~s(x) + z)}, or compute the term as
#' a column of the data. This form is valid under any link.
#'
#' \code{disp("power")}, \code{disp("twosided")} and
#' \code{disp("loglinear")} model the dispersion parameter as a function of
#' the fitted mean \code{mu}, and require the identity link. Each is written on
#' the log scale of the dispersion parameter, with \code{m} a fixed reference
#' value computed from the response before fitting, on the scale of \code{mu}
#' (a count divided by its trials or by its \code{rate()} denominator):
#'
#' \tabular{lll}{
#' \bold{name} \tab \bold{form} \tab \bold{families} \cr
#' \code{"power"} \tab \code{log(dpar) = c0 + c1 * (log(mu) - log(m))} \tab
#' all eligible \cr
#' \code{"twosided"} \tab
#' \code{log(phi) = c0 + c1 * (log(mu) - log(m)) + c2 * (log(1 - mu) - log(1 - m))}
#' \tab \code{Beta}, \code{beta_binomial} \cr
#' \code{"loglinear"} \tab \code{log(dpar) = c0 + c1 * (mu - m)} \tab
#' all eligible
#' }
#'
#' Each family already has a relation between its mean and variance, so what
#' \code{c1} implies depends on the family. With \code{r = mu / m}, under
#' \code{"power"}:
#'
#' \tabular{llll}{
#' \bold{family} \tab \bold{parameter} \tab \bold{implied variance} \tab
#' \bold{constant CV at} \cr
#' \code{gaussian} \tab \code{sigma} \tab \code{(exp(c0) * r^c1)^2} \tab
#' \code{c1 = 1} \cr
#' \code{Gamma} \tab \code{shape} \tab \code{mu^2 / (exp(c0) * r^c1)} \tab
#' \code{c1 = 0} \cr
#' \code{negbinomial} \tab \code{shape} \tab
#' \code{mu + mu^2 / (exp(c0) * r^c1)} \tab \code{--} \cr
#' \code{Beta}, \code{beta_binomial} \tab \code{phi} \tab
#' \code{mu * (1 - mu) / (1 + exp(c0) * r^c1)} \tab \code{--}
#' }
#'
#' In every family \code{c1 = 0} gives the model with constant dispersion, on
#' which the default prior on \code{c1} is centred. Under \code{"power"} that
#' prior is \code{normal(0, 2)}, bounded to a range that depends on the
#' family. The range corresponds to a variance proportional to \code{mu^b},
#' with \code{b} from -2 to 2, or from 1 to 2 for a negative binomial
#' response:
#'
#' \tabular{lll}{
#' \bold{family} \tab \bold{range of c1} \tab \bold{at the two ends} \cr
#' \code{Gamma} \tab 0 to 4 \tab constant CV; variance proportional to
#' \code{mu^-2} \cr
#' \code{gaussian} \tab -1 to 1 \tab variance proportional to \code{mu^-2};
#' constant CV \cr
#' \code{negbinomial} \tab 0 to 1 \tab
#' overdispersion proportional to \code{mu^2}; to \code{mu} \cr
#' \code{Beta}, \code{beta_binomial} \tab unbounded \tab \code{--}
#' }
#'
#' The slopes of \code{"twosided"} and the slope of \code{"loglinear"}, which
#' is in units of one over the response, are not bounded. A two-block family
#' takes the range of the family of its positive block. A posterior of
#' \code{c1} concentrated against a bound indicates that the data do not
#' follow the range. A prior on \code{c1} supplied through the \code{prior}
#' argument of \code{\link{bnec}} replaces the default, bounds included, and
#' \code{prior_type = "regularizing"} centres the default on the slope that
#' the replicates show (see \code{\link{bnec}}).
#'
#' \code{"power"} and \code{"twosided"} take \code{log(mu)}, so they are
#' refused for a \code{gaussian} response with any value at or below zero,
#' such as a specific growth rate, with a message pointing to
#' \code{"loglinear"} or \code{disp(~x)}. Where the formula also has an
#' \code{ogl()} term, \code{mu} in a variance function is the curve before the
#' group-level deviation is applied, so the deviation changes the mean of each
#' group without changing its dispersion parameter. A deviation on a
#' parameter, as in \code{(bot | group)} or \code{pgl(group)}, changes the
#' curve and so is included in the variance function.
#'
#' A dispersion sub-model requires a family with a free dispersion parameter.
#' It is refused for \code{poisson}, \code{bernoulli}, \code{binomial} and
#' \code{hurdle_poisson}, whose variance is a function of the mean alone; for
#' over-dispersion use \code{negbinomial} or \code{beta_binomial}, or an
#' observation-level group-level term (see \code{\link{dispersion}}). It is
#' also refused for \code{zero_inflated_poisson} and
#' \code{zero_inflated_negbinomial}. On \code{hurdle_gamma},
#' \code{zero_inflated_beta} and \code{hurdle_negbinomial} it models the
#' dispersion parameter of the positive block (\code{shape}, \code{phi} and
#' \code{shape}), and \code{m} is computed from the positive responses. On
#' \code{hurdle_negbinomial}, \code{mu} is the negative binomial mean before
#' zero-truncation, and \code{ecx(type = "relative", dpar = "mu")} is refused
#' under \code{disp(~x)}.
#'
#' \code{disp(~z)} may name a column other than the predictor, which fits a
#' dispersion parameter for each level of a factor \code{z}, or one that
#' changes with a numeric \code{z}. Every prediction grid that \pkg{bayesnec}
#' builds includes \code{z} at one value, the first level of a factor or the
#' median of a numeric column, and the stored curve, \code{\link{ecx}},
#' \code{\link{nec}}, \code{\link{nsec}} and \code{\link{ecnsec}} use that
#' value. It does not change them, because the mean of every family that
#' accepts the term does not depend on the dispersion parameter.
#' \code{\link{bnec_newdata}} writes the same value and marks the column, and
#' \code{\link{posterior_predict}} and \code{\link{predict}} replace a marked
#' column, draw by draw, with the value of a row sampled from the data the
#' fit was made from. A \code{newdata} without \code{z} is refused. A
#' \code{disp(~z)} term naming a column other than the predictor is refused
#' for \code{hurdle_negbinomial}, fitted jointly or with \code{factorise =
#' TRUE}, whose curves depend on the shape parameter.
#'
#' The article
#' \href{https://open-aims.github.io/bayesnec/articles/example1.html}{\emph{Single
#' model usage}}
#' describes when a dispersion sub-model is needed and how to choose a
#' variance function.
#'
#' ## Addition terms
#'
#' Four \pkg{brms} addition terms are supported, and any other is refused:
#'
#' - \code{trials()}, required for a \code{binomial} or
#'   \code{beta_binomial} response, as in \code{y | trials(n)};
#' - \code{weights()}, as in \code{y | weights(w)}, which \pkg{brms} takes
#'   literally, so an observation of weight 2 counts as two observations;
#' - \code{cens()}, for a censored response;
#' - \code{rate()}, for a count observed over an exposure.
#'
#' The data frame that \code{\link{model.frame}} returns includes the
#' variables of \code{trials()}, \code{cens()} and \code{rate()}, but not that
#' of \code{weights()}.
#'
#' \code{rate(denominator)} states that the response is a count observed over
#' an exposure, such as animals per unit time or larvae per unit area. It is
#' valid for the \code{poisson} and \code{negbinomial} families only. Any
#' other family, including the zero-inflated count families, is refused
#' wherever the family is known, which excludes \code{\link{make_brmsformula}}
#' called without a family. Under the identity link, \pkg{brms} applies the
#' denominator multiplicatively on the response scale, so the mean is the
#' rate, \code{top} and \code{bot} are counts per unit exposure, and
#' \code{nec} is a concentration. The prediction grid sets the denominator to
#' 1, so a fitted curve, \code{\link{ecx}} and \code{\link{nsec}} are on the
#' scale of the rate, and plots divide the observations by the denominator.
#' The denominator must be a column of the data: an expression such as
#' \code{rate(hours / 24)} is refused, so compute the column before the call.
#'
#' \code{cens()} states that a response is censored, so that its true value
#' is known only to be within an interval: for example, rounded at the recording
#' resolution, reported below a limit of detection, or coarsened at a
#' boundary. It is written \code{y | cens(censoring)}, or
#' \code{y | cens(censoring, upper)} for interval censoring, where
#' \code{censoring} is a column of the data taking the values \code{"none"},
#' \code{"left"}, \code{"right"} or \code{"interval"} (or \code{0}, \code{-1},
#' \code{1} and \code{2}). A \code{cens()} term with no variable gives a
#' warning, because every row is then censored. For a left-censored row, the
#' response is the upper bound of the true value, not zero.
#' \code{\link{bnec}} shifts an uncensored 0 under \code{Gamma} or \code{beta},
#' and an uncensored 1 under \code{beta} or \code{zero_inflated_beta}, off the
#' boundary, but uses a censored value as given. A row left-censored at 0
#' under \code{Gamma}, \code{beta}, \code{hurdle_gamma} or
#' \code{zero_inflated_beta}, or right-censored at 1 under \code{beta} or
#' \code{zero_inflated_beta}, is refused, because the distribution has no
#' probability beyond that bound. In a two-block fit by
#' \code{\link{bnec}}, a left-censored row includes the possibility of a
#' structural zero. With \code{factorise = TRUE}, \code{\link{bnec}}
#' records the survival of an individual measured below the bound separately,
#' and \code{\link{refit_joint}} keeps that record for a Gamma refit and
#' refuses a zero-inflated Beta refit with left-censored survivors.
#'
#' @return An object of class \code{\link{bayesnecformula}} and
#' \code{\link[stats]{formula}}.
#'
#' @seealso
#'   \code{\link{check_formula}},
#'   \code{\link{model.frame}},
#'   \code{\link{models}},
#'   \code{\link{show_params}},
#'   \code{\link{make_brmsformula}}
#'
#' @examples
#' library(bayesnec)
#'
#' bayesnecformula(y ~ crf(x, "nec3param"))
#' # or use the short alias bnf
#' bayesnecformula(y ~ crf(x, "nec3param")) == bnf(y ~ crf(x, "nec3param"))
#' bnf(y | trials(tr) ~ crf(sqrt(x), "nec3param"))
#' bnf(y | trials(tr) ~ crf(x, "nec3param") + ogl(group_1) + pgl(group_2))
#' # dispersion as a function of the predictor
#' bnf(y ~ crf(x, "nec3param") + disp(~x))
#' # dispersion as a function of the fitted mean
#' bnf(y ~ crf(x, "nec3param") + disp("power"))
#' bnf(y | trials(tr) ~ crf(x, "nec3param") + (nec + top | group_1))
#'
#' \donttest{
#' # The predictor expression is passed to Stan by brms. Precompute a
#' # transformation unless its function is also defined for Stan.
#' try(bnf(y | trials(tr) ~ crf(scale(x, scale = TRUE), "nec3param")))
#' }
#' @export
bayesnecformula <- function(formula, ..., env = parent.frame()) {
  if (is.character(formula)) {
    if (!is.environment(env)) {
      # Refuse rather than pass through: as.formula(..., env = NULL) is legal
      # and would resolve symbols in the global environment only. A formula
      # object ignores env, because it already records its environment.
      stop("Argument `env` must be an environment; you supplied ",
           class(env)[1], ".", call. = FALSE)
    }
    # A character formula has no environment of its own. as.formula()'s
    # default would give this function's frame, whose lexical parent is the
    # package namespace, so a symbol the user defined would be found only at
    # the console.
    formula <- as.formula(formula, env = env)
  } else if (!inherits(formula, "formula")) {
    stop("Your formula must be either a valid character or a formula object.")
  }
  allot_class(formula, c("formula", "bayesnecformula"))
}

#' @export
bnf <- function(formula, ..., env = parent.frame()) {
  bayesnecformula(formula = formula, ..., env = env)
}

#' Check a model formula against the data
#'
#' Checks that a formula is valid for \code{\link{bnec}} and the data it will
#' be fitted to, without fitting anything.
#'
#' @param formula A \code{\link{bayesnecformula}}, as returned by
#' \code{\link{bayesnecformula}} or \code{\link{bnf}}, or a fitted
#' \code{bayesnec} object. A plain \code{\link[stats]{formula}} gives an
#' error; wrap it in \code{bnf()}.
#' @param data A \code{\link[base]{data.frame}} containing the variables
#' that \code{formula} names. For a fitted object, omit it to check each
#' stored formula against its own fitting data, or supply one data frame to
#' check every stored formula against it. For a hurdle fit, supply the
#' response data passed to \code{bnec()}, from which the growth and
#' survival data are built.
#' @param run_par_checks A \code{\link[base]{logical}}. \code{TRUE} checks
#' each group-level term of the form \code{(par | group)} against the
#' parameters of each equation named in \code{crf()}, and gives a message for
#' each equation that does not have a parameter the term names. The default is
#' \code{FALSE}. See \code{\link{bayesnecformula}} for how such an equation is
#' treated when it is fitted.
#'
#' @return The checked \code{\link{bayesnecformula}}, unchanged, or a named
#' list of checked formulas by equation, level or component for a model set,
#' grouped, hurdle or joint fit. A formula that fails a check gives an error
#' naming the problem.
#'
#' @details The checks include the form of the \code{crf()} term and its
#' predictor, the presence of every named variable in \code{data}, the
#' grouping variables of group-level terms, the \code{disp()} term, and the
#' addition terms, of which only \code{trials()}, \code{weights()},
#' \code{cens()} and \code{rate()} are accepted. Population-level terms other
#' than \code{crf()} are refused. A formula with \code{by} in \code{crf()} has
#' its grouping column and the names of any list of equations checked
#' against the observed levels. See
#' \code{\link{bayesnecformula}} for the syntax.
#'
#' @seealso
#'   \code{\link{bnec}},
#'   \code{\link{bayesnecformula}}
#'
#' @examples
#' library(bayesnec)
#' nec3param <- function(beta, nec, top, x) {
#'   top * exp(-exp(beta) * (x - nec) *
#'     ifelse(x - nec < 0, 0, 1))
#' }
#' 
#' data <- data.frame(x = seq(1, 20, length.out = 10), tr = 100, wght = c(1, 2),
#'                    group_1 = sample(c("a", "b"), 10, replace = TRUE),
#'                    group_2 = sample(c("c", "d"), 10, replace = TRUE))
#' data$y <- nec3param(beta = -0.2, nec = 4, top = 100, data$x)
#' 
#' # returns error
#' # > f_1 <- y ~ crf(x, "nec3param") + z
#' # regular formula not allowed, wrap it with function bnf
#' # > check_formula(f_1, data)
#' # population-level covariates are not allowed
#' # > check_formula(bnf(f_1), data)
#'
#' \donttest{
#' # expect a message for each NEC equation that does not
#' # have the "bot" parameter
#' f_2 <- y | trials(tr) ~ crf(x, "nec") + (nec + bot | group_1)
#' check_formula(bnf(f_2), data, run_par_checks = TRUE)
#' }
#' # runs fine
#' f_3 <- "y | trials(tr) ~ crf(sqrt(x), \"nec3param\")"
#' check_formula(bnf(f_3), data)
#' f_4 <- y | trials(tr) ~ crf(x, "nec3param") + ogl(group_1) + pgl(group_2)
#' inherits(check_formula(bnf(f_4), data), "bayesnecformula")
#'
#' @export
check_formula <- function(formula, data, run_par_checks = FALSE) {
  UseMethod("check_formula")
}

#' Check if input model formula is appropriate to use with
#' \code{\link[bayesnec:bayesnec-package]{bayesnec}}
#'
#' Perform a series of checks to ensure that the input formula is appropriately
#' set up for usage within \code{\link[bayesnec:bayesnec-package]{bayesnec}}.
#'
#' @inheritParams check_formula
#' @inherit check_formula examples details return
#' 
#' @importFrom formula.tools lhs rhs
#'
#' @export
#' @noRd
check_formula.bayesnecformula <- function(formula, data,
                                          run_par_checks = FALSE) {
  if (!inherits(formula, "bayesnecformula")) {
    stop("Your formula must be of class bayesnecformula.")
  }
  by <- get_by_from_formula(formula)
  if (!is.null(by)) {
    grp <- check_by_formula(formula, data, by = by)
  }
  # First, because several checks below, split_calls() and brms read names
  # back out of deparsed text, where a name needing backticks fails as a parse
  # error naming neither the column nor the term.
  check_syntactic_names(formula)
  # Second, because the same text is written into the formula given to
  # model.frame(), where an operator at the top of the predictor is formula
  # syntax.
  check_crf_formula_operator(formula)
  # Split the parsed terms, not the deparsed text: a text split on ") + "
  # breaks a predictor such as crf(sqrt(log(x) + 1)).
  split_rhs_calls <- vapply(rhs_term_calls(rhs(formula)), deparse1,
                            character(1))
  x_str <- grep("crf(", split_rhs_calls, fixed = TRUE, value = TRUE)
  if (length(x_str) == 0) {
    stop("You must specify which non-linear function to use with crf.",
         " See ?bayesnecformula")
  }
  check_crf_term(x_str)
  crf_vars <- all.vars(str2lang(eval(parse(text = x_str))))
  if (length(crf_vars) != 1) {
    stop("The `crf` term in your formula can only have one variable; you",
         " specified ", paste0(crf_vars, collapse = "; "), ".")
  } else if (!crf_vars %in% names(data)) {
    stop("Predictor variable \"", crf_vars, "\" not present in data.frame.")
  }
  all_models <- if (is.null(by)) {
    get_model_from_formula(formula)
  } else {
    unique(unlist(level_model_sets(formula, levels(grp)), use.names = FALSE))
  }
  model <- all_models[1]
  brms_bf <- get(paste0("bf_", model))
  split_random_call <- setdiff(split_rhs_calls, x_str)
  is_par_gl <- is_group_call(split_random_call, "pgl") |
    is_group_call(split_random_call, "hgl")
  if (any(is_par_gl)) {
    str_calls <- split_random_call[is_par_gl]
    vars <- all.vars(str2lang(paste0(str_calls, collapse = " + ")))
    for (i in seq_along(brms_bf[[2]])) {
      for (j in seq_along(vars)) {
        if (!vars[j] %in% names(data)) {
          stop("Group-level variable(s) ",
               paste0("\"", vars[j], "\"", collapse = "; "),
               " not found in dataset.")
        } else if (any(sapply(data[, vars[j]], is.numeric))) {
          stop("Group-level variables cannot be numeric.")
        }
      }
    }
    split_random_call <- setdiff(split_random_call, str_calls)
  }
  if (any(grepl("|", split_random_call, fixed = TRUE))) {
    str_calls <- grep("|", split_random_call, fixed = TRUE, value = TRUE)
    # clean_bar_glef() strips every parenthesis, so a gr() call on the right
    # of the bar would be read as one variable with a garbled name.
    has_gr <- grepl("\\|\\s*gr\\(", str_calls)
    if (any(has_gr)) {
      stop("A gr() grouping is not supported on the right of the bar in a ",
           "(par | group) term: ", paste(str_calls[has_gr], collapse = "; "),
           ". Write it inside pgl(), ogl() or hgl(), for example ",
           "pgl(gr(plate, by = toxicant)). See ?bayesnecformula.",
           call. = FALSE)
    }
    split_str_calls <- lapply(str_calls, clean_bar_glef)
    tmp_list <- list()
    for (i in seq_along(split_str_calls)) {
      if (any(grepl(" \\+ ", split_str_calls[[i]][2]))) {
        stop("Right-hand side of the \"|\" symbol in the group-level portion",
             " of your formula can only have one grouping variable. Issue",
             " found on: ", str_calls[i])
      }
      if (any(grepl(" \\+ ", split_str_calls[[i]][1]))) {
        extended_pars <- strsplit(split_str_calls[[i]][1], " \\+ ")[[1]]
        tmp_list_i <- vector(mode = "list", length = length(extended_pars))
        for (j in seq_along(tmp_list_i)) {
          tmp_list_i[[j]] <- c(extended_pars[j], split_str_calls[[i]][2])
        }
        tmp_list <- c(tmp_list, tmp_list_i)
      } else {
        tmp_list <- c(tmp_list, split_str_calls[i])
      }
    }
    split_str_calls <- tmp_list
    pars <- sapply(split_str_calls, `[[`, 1)
    vars <- sapply(split_str_calls, `[[`, 2)
    # Check the grouping of every term, not only the first.
    vars <- unique(trimws(unlist(strsplit(vars, "\\/|\\:"))))
    for (j in seq_along(vars)) {
      if (!vars[j] %in% names(data)) {
        stop("Group-level variable(s) ",
             paste0("\"", vars[j], "\"", collapse = "; "),
             " not found in dataset.")
      } else if (any(sapply(data[, vars[j]], is.numeric))) {
        stop("Group-level variables cannot be numeric.")
      }
    }
    if (run_par_checks) {
      message("Performing single parameter checks on all models...")
      for (h in seq_along(all_models)) {
        tmp_brms_bf <- get(paste0("bf_", all_models[h]))
        if (!all(pars %in% names(tmp_brms_bf[[2]]))) {
          to_flag <- pars[!pars %in% names(tmp_brms_bf[[2]])]
          message("The parameter(s) ",
                  paste0("\"", to_flag, "\"", collapse = "; "),
                  " not valid parameters in ", all_models[h], ". If this",
                  " was a mistake, check ?models and ?show_params, otherwise",
                  " ignore.")
        }
      }
    }
    split_random_call <- setdiff(split_random_call, str_calls)
  }
  if (any(is_group_call(split_random_call, "ogl"))) {
    str_calls <- split_random_call[is_group_call(split_random_call, "ogl")]
    vars <- all.vars(str2lang(paste0(str_calls, collapse = " + ")))
    for (i in seq_along(brms_bf[[2]])) {
      for (j in seq_along(vars)) {
        if (!vars[j] %in% names(data)) {
          stop("Group-level variable(s) ",
               paste0("\"", vars[j], "\"", collapse = "; "),
               " not found in dataset.")
        } else if (any(sapply(data[, vars[j]], is.numeric))) {
          stop("Group-level variables cannot be numeric.")
        }
      }
    }
    split_random_call <- setdiff(split_random_call, str_calls)
  }
  if (any(grepl("disp(", split_random_call, fixed = TRUE))) {
    str_calls <- grep("disp(", split_random_call, fixed = TRUE, value = TRUE)
    # Structural checks only. Whether the term is valid for the family, and
    # whether the response admits a log(mu) form, cannot be settled here
    # because check_formula() is not given the family -- those run in
    # wrangle_model_formula() via check_disp_spec().
    disp_spec <- parse_disp_term(formula)
    if (disp_spec$route == "A") {
      vars <- all.vars(str2lang(disp_spec$value))
      for (j in seq_along(vars)) {
        if (!vars[j] %in% names(data)) {
          stop("Dispersion sub-model variable(s) ",
               paste0("\"", vars[j], "\"", collapse = "; "),
               " not found in dataset.", call. = FALSE)
        }
      }
    } else if (!is.character(disp_spec$value) ||
                 !disp_spec$value %in% names(disp_functions)) {
      stop("The disp() term must be given either a one-sided formula, e.g.",
           " disp(~x), or the name of a variance function, one of: ",
           paste0("\"", names(disp_functions), "\"", collapse = ", "),
           ". See ?bayesnecformula", call. = FALSE)
    }
    split_random_call <- setdiff(split_random_call, str_calls)
  }
  if (length(split_random_call) > 0) {
    stop("Term(s) ", paste0(split_random_call, collapse = "; "), "; are not",
         " allowed in a bayesnec formula. See ?bayesnecformula")
  }
  lhs_vars <- all.vars(lhs(formula))
  exist_all_left <- all(lhs_vars %in% names(data))
  if (!exist_all_left) {
    to_flag <- paste0(setdiff(lhs_vars, names(data)), collapse = "; ")
    stop("Variable(s) ", to_flag, " not present in data.frame")
  }
  lhs_calls <- gsub("\\) \\+ ", ") impossiblestr ", deparse1(lhs(formula)))
  split_lhs_calls <- strsplit(lhs_calls, " \\| | impossiblestr ")[[1]]
  no_resp <- split_lhs_calls[-1]
  if (length(no_resp) > 0) {
    # Refuse any aterm bayesnec has not validated. Passed through, it can fit
    # and then fail in post-processing with a brms error about a missing
    # variable.
    validated <- "trials\\(|weights\\(|cens\\(|rate\\("
    if (isTRUE(attr(formula, "bayesnec_internal_truncation"))) {
      validated <- paste0(validated, "|trunc\\(")
    }
    unvalidated <- no_resp[!grepl(validated, no_resp)]
    if (length(unvalidated) > 0) {
      stop("You have specified brms special aterms bayesnec does not support: ",
           paste0(unvalidated, collapse = ", "),
           ". The supported aterms are trials, weights, cens and rate.",
           " See ?bayesnecformula.", call. = FALSE)
    }
    cens_calls <- grep("cens\\(", no_resp, value = TRUE)
    if (length(cens_calls) > 0 &&
          length(all.vars(str2lang(cens_calls[1]))) == 0) {
      # e.g. cens("left"), which brms recycles over every row. That is legal but
      # is almost never what is meant in a concentration-response dataset, where
      # only some rows are censored, so flag it rather than silently declaring
      # the whole response censored.
      warning("The cens() term in your formula, ", cens_calls[1], ", contains",
              " no variable, so every row of your response will be treated as",
              " censored. Censoring is normally indicated by a variable in",
              " your data taking the values \"none\", \"left\", \"right\" or",
              " \"interval\". See ?bayesnecformula.", call. = FALSE)
    }
  }
  formula
}

#' The terms of a formula's right-hand side
#'
#' @param rhs_call The right-hand side of a formula, as a call.
#'
#' @return A \code{\link[base]{list}} of calls and symbols, one for each term
#' joined by a top-level \code{+}, in the order written. A term in
#' parentheses, such as \code{(nec | group)}, is kept whole.
#'
#' @noRd
rhs_term_calls <- function(rhs_call) {
  rhs_terms <- list()
  while (is.call(rhs_call) && length(rhs_call) == 3 &&
           identical(rhs_call[[1]], quote(`+`))) {
    rhs_terms <- c(list(rhs_call[[3]]), rhs_terms)
    rhs_call <- rhs_call[[2]]
  }
  c(list(rhs_call), rhs_terms)
}

#' Refuse a formula variable whose name is not a syntactic R name
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#'
#' @details A column read from a spreadsheet or built with
#' \code{data.frame(check.names = FALSE)} can have a name such as
#' \code{odd name}, written in a formula as \code{`odd name`}.
#' \code{\link{check_formula}}, \code{split_calls()} and \pkg{brms} each
#' rebuild part of the model by parsing deparsed formula text, where such a
#' name is deparsed without its backticks, so the call ends in a parse error
#' naming neither the column nor the term. \pkg{brms} itself fails on such a
#' name, so it cannot be made to work, and it is refused once, before anything
#' else reads the formula.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @importFrom formula.tools lhs rhs
#'
#' @noRd
check_syntactic_names <- function(formula) {
  lhs_parts <- hurdle_lhs_parts(lhs(formula))
  rhs_terms <- rhs_term_calls(rhs(formula))
  term_vars <- function(term) {
    # Check only the predictor of crf(), not its model argument: a model set
    # held in a variable is evaluated by get_model_from_formula() and never
    # reaches brms, so crf(x, `my models`) fits.
    # Use match.call() rather than term[[2]], so that crf(model = m, x = conc)
    # is read correctly; a call crf() cannot match is refused later by
    # check_formula().
    if (is.call(term) && identical(term[[1]], quote(crf))) {
      x_arg <- tryCatch(match.call(crf, term)$x, error = function(e) NULL)
      if (!is.null(x_arg)) {
        return(all.vars(x_arg))
      }
    }
    # Likewise disp() given anything but a one-sided formula: parse_disp_term()
    # evaluates it as the name of a variance function, so it names no column.
    # disp(~ ...) names columns and is checked, by parse_disp_term()'s own test.
    if (is.call(term) && identical(term[[1]], quote(disp))) {
      disp_arg <- if (length(term) > 1) term[[2]] else NULL
      if (!(is.call(disp_arg) && identical(disp_arg[[1]], quote(`~`)))) {
        return(character(0))
      }
    }
    all.vars(term)
  }
  formula_terms <- c(list(lhs_parts$response), lhs_parts$aterms, rhs_terms)
  term_labels <- c("the response", vapply(c(lhs_parts$aterms, rhs_terms),
                                          deparse1, character(1)))
  vars <- lapply(formula_terms, term_vars)
  all_vars <- unique(unlist(vars))
  # make.names() is R's own definition of a syntactic name, so it catches a
  # reserved word such as `if` as well as a space or a leading digit, and it
  # also gives the replacement the message suggests. The suggestion is made
  # with unique = TRUE, because "a b" and "a-b" would otherwise both be told to
  # become "a.b".
  bad <- all_vars[all_vars != make.names(all_vars)]
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  where <- vapply(bad, function(v) {
    in_term <- vapply(vars, function(tv) v %in% tv, logical(1))
    paste0("\"", v, "\" in ", paste0(term_labels[in_term],
                                        collapse = " and "))
  }, character(1))
  stop("The formula names variable(s) that are not syntactic R names: ",
       paste0(where, collapse = "; "), ". bayesnec and brms both rebuild the",
       " model from the text of the formula, where a name that has to be",
       " written in backticks cannot be parsed. Rename the column(s) in the",
       " data and in the formula, for example with make.names(), which gives ",
       paste0("\"", make.names(bad, unique = TRUE), "\"", collapse = ", "),
       ".",
       call. = FALSE)
}

#' Refuse a crf() predictor with a formula operator at its top level
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#'
#' @details Every path reads the predictor as a model formula does, where an
#' operator at its top level is formula syntax, not arithmetic: \code{x - 1}
#' and \code{x^2} are read as \code{x}, and the minus in \code{-x} removes the
#' term. The model would then be fitted on an expression the user did not
#' write. Under \code{I()}, or inside a function call, the operator is
#' arithmetic, so the refusal offers the \code{I()} form.
#'
#' Enclosing parentheses and unary pluses are removed before the test, because
#' the formula removes them as well. A binary operator in a predictor naming
#' more than one variable is left to \code{check_formula()}, which refuses
#' the predictor for naming them.
#'
#' Called beside \code{check_syntactic_names()}, wherever that is called, so
#' that it is raised once per call, before anything is fitted.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @importFrom formula.tools rhs
#'
#' @noRd
check_crf_formula_operator <- function(formula) {
  rhs_call <- rhs(formula)
  # Parentheses around a whole crf() term also disappear when the model frame
  # reads the formula. Inspect inside them so (crf(-x)) cannot bypass the check.
  collect_rhs_terms <- function(expr) {
    if (is.call(expr) && identical(expr[[1]], quote(`(`))) {
      return(collect_rhs_terms(expr[[2]]))
    }
    if (is.call(expr) && length(expr) == 3 &&
        identical(expr[[1]], quote(`+`))) {
      return(c(collect_rhs_terms(expr[[2]]), collect_rhs_terms(expr[[3]])))
    }
    list(expr)
  }
  rhs_terms <- collect_rhs_terms(rhs_call)
  is_crf <- vapply(rhs_terms, function(term) {
    is.call(term) && identical(term[[1]], quote(crf))
  }, logical(1))
  if (!any(is_crf)) {
    return(invisible(NULL))
  }
  term <- rhs_terms[[which(is_crf)[1]]]
  # match.call() rather than term[[2]], so that crf(model = m, x = -x) is read
  # as check_syntactic_names() reads it. A term crf() cannot match is refused
  # for what it is by check_formula().
  x_arg <- tryCatch(match.call(crf, term)$x, error = function(e) NULL)
  unparen <- function(expr) {
    while (is.call(expr) && identical(expr[[1]], quote(`(`))) {
      expr <- expr[[2]]
    }
    expr
  }
  top <- x_arg
  plus_wrapped <- FALSE
  repeat {
    top <- unparen(top)
    if (!(is.call(top) && length(top) == 2 &&
          identical(top[[1]], quote(`+`)))) {
      break
    }
    plus_wrapped <- TRUE
    top <- top[[2]]
  }
  if (!is.call(top) || !is.name(top[[1]])) {
    return(invisible(NULL))
  }
  negated <- identical(top[[1]], quote(`-`)) && length(top) == 2
  # The operators stats::terms() reads as formula syntax.
  formula_ops <- c("+", "-", "*", "/", ":", "^", "%in%")
  operator <- length(top) == 3 && as.character(top[[1]]) %in% formula_ops &&
    length(all.vars(top)) == 1
  if (!negated && !operator) {
    return(invisible(NULL))
  }
  # The remedy is the user's own term with the predictor wrapped in I(), in the
  # slot the predictor was written in, so that it can be copied as it stands.
  args <- as.list(term)[-1]
  arg_names <- names(args)
  if (is.null(arg_names)) {
    arg_names <- rep("", length(args))
  }
  slot <- if ("x" %in% arg_names) {
    match("x", arg_names)
  } else {
    match("", arg_names)
  }
  remedy <- term
  remedy[[slot + 1L]] <- call("I", top)
  if (negated) {
    stop("The predictor in ", deparse1(term),
         if (plus_wrapped) " contains a negation outside I()" else
           " is written with a leading minus",
         ", which a model formula reads as the operator that removes a",
         " term, so the model would be fitted on ",
         deparse1(unparen(top[[2]])), ", not on ", deparse1(top),
         ". Write the negation inside I(), as in ",
         deparse1(remedy), ", or compute it into a column of the data and",
         " name that column in crf().", call. = FALSE)
  }
  # terms() refuses some of these forms outright, such as x * 2, and then
  # there is no single expression to name.
  reading <- tryCatch(formula_x_reading(top), error = function(e) NULL)
  stop("The predictor in ", deparse1(term), " has the formula operator ",
       as.character(top[[1]]), " at its top level, which a model formula",
       " reads as formula syntax, not as arithmetic",
       if (!is.null(reading)) {
         paste0(", so the model would be fitted on ", deparse1(reading),
                ", not on ", deparse1(top))
       },
       ". Where arithmetic is meant, write it inside I(), as in ",
       deparse1(remedy), ", or compute it into a column of the data and",
       " name that column in crf().", call. = FALSE)
}

#' @rdname model.frame
#' @order 4
#'
#' @param data A \code{\link[base]{data.frame}} containing the variables
#' specified in \code{formula}.
#'
#' @method model.frame bayesnecformula
#'
#' @inherit model.frame description return examples details
#'
#' @importFrom stats model.frame na.omit
#'
#' @export
model.frame.bayesnecformula <- function(formula, data, ...) {
  if (!inherits(data, "data.frame")) {
    stop("Argument data is not a data.frame.")
  }
  pre_list <- simplify_formula(formula, data, ...)
  data <- model.frame(pre_list$formula, data = data)
  bnec_pop <- na.omit(pre_list$pop_vars)
  attr(data, "bnec_pop") <- bnec_pop
  bnec_group <- pre_list$group_vars
  attr(data, "bnec_group") <- bnec_group
  data
}

#' @noRd
#' @importFrom formula.tools lhs rhs
#' @importFrom stats as.formula terms
simplify_formula <- function(formula, data, ...) {
  # The by column selects the rows of each level's fit, and is not a variable
  # of the model fitted to them.
  formula <- strip_by_from_formula(check_formula(formula, data, ...))
  formula_lhs <- lhs(formula)
  if (length(formula_lhs) < 3) {
    y_call <- formula_lhs
    t_call <- 1
    t_var <- NA
    c_call <- 1
    c_vars <- character(0)
    ra_call <- 1
    ra_var <- character(0)
  } else if (length(formula_lhs) == 3) {
    y_call <- formula_lhs[[2]]
    split_terms <- split_calls(formula_lhs[[3]])
    t_call <- split_terms$t_call
    t_var <- split_terms$t_var
    c_call <- split_terms$c_call
    c_vars <- split_terms$c_vars
    ra_call <- split_terms$ra_call
    ra_var <- split_terms$ra_var
  }
  y_var <- all.vars(y_call)
  term_labels <- labels(terms(formula))
  x_str <- grep("crf(", term_labels, fixed = TRUE, value = TRUE)
  x_call <- str2lang(eval(parse(text = x_str)))
  x_var <- all.vars(x_call)
  # Variables named in a disp(~...) term are predictors of the dispersion
  # parameter, not grouping variables. Without this they would fall through to
  # r_vars below and silently acquire a group-level effect on every curve
  # parameter. They are not added to short_form either: brm() is handed the
  # user's full data.frame, so brms resolves them itself.
  disp_spec <- parse_disp_term(formula)
  disp_vars <- if (!is.null(disp_spec) && disp_spec$route == "A") {
    all.vars(str2lang(disp_spec$value))
  } else {
    character(0)
  }
  # A name in the model list can also name a data column. Only look for
  # grouping variables in terms outside crf().
  other_vars <- unlist(lapply(setdiff(term_labels, x_str), function(term) {
    all.vars(str2lang(term))
  }), use.names = FALSE)
  r_vars <- intersect(names(data), setdiff(other_vars, c(x_var, disp_vars)))
  if (length(r_vars) == 0) {
    r_call <- 1
    r_vars <- NA
  } else {
    r_call <- str2lang(paste0(r_vars, collapse = " + "))
  }
  # The rate slot goes between censoring and the grouping terms, in the order
  # pop_vars below lists it. retrieve_var() finds a variable by its position in
  # bnec_pop and indexes the model frame with it, so the term order here and
  # the name order there must match.
  short_form <- substitute(a ~ b + c + d + f + e, list(a = y_call, b = x_call,
                                                       c = t_call, d = c_call,
                                                       f = ra_call,
                                                       e = r_call))
  # Name the slots here rather than assume positions downstream: the trials
  # slot can be absent while the censoring slot is present.
  pop_vars <- c(y_var, x_var, t_var, c_vars, ra_var)
  names(pop_vars) <- c(rep("y_var", length(y_var)),
                       rep("x_var", length(x_var)),
                       rep("trials_var", length(t_var)),
                       names(c_vars),
                       rep("rate_var", length(ra_var)))
  # model.frame() resolves anything that is not a column of the data in the
  # formula's own environment, so attach the user's environment here;
  # as.formula()'s default would give this function's frame. Bind trials() as
  # well: short_form keeps it as a call, and bayesnec does not export it.
  list(formula = as.formula(short_form,
                            env = formula_eval_env(formula, trials = trials)),
       pop_vars = pop_vars, group_vars = r_vars)
}

#' Write the crf() predictor into an equation's right-hand side
#'
#' @param new_x The predictor's column name in the model frame, such as
#' \code{"log(x)"} or \code{"I(x - 1)"}.
#' @param brms_rhs The equation's right-hand side as text, written in
#' \code{x}.
#'
#' @return A \code{\link[base]{character}} string.
#'
#' @noRd
substitute_x_in_formula <- function(new_x, brms_rhs) {
  gsub("[x](?![[:alpha:]])", brms_x_text(new_x), brms_rhs, perl = TRUE)
}

#' The crf() predictor as text for a brms formula
#'
#' @param new_x The predictor's column name in the model frame, such as
#' \code{"log(x)"} or \code{"I(x - 1)"}.
#'
#' @details \pkg{brms} writes a non-linear formula into the Stan program as it
#' stands, and Stan has no \code{I()}, so the expression inside \code{I()} is
#' written instead, including when \code{I()} is nested inside another call.
#' An expression that is neither a name nor a function call
#' is put in parentheses, so that the equation cannot regroup it: written
#' bare into \code{(x - nec)}, \code{x > 1} would read as
#' \code{x > (1 - nec)}.
#'
#' Leave a name or a function call as it is. \code{stored_model_survival()}
#' and \code{identify_dpar_model()} match a stored fit's formula against one
#' built here, so added parentheses would match no fit made before them.
#'
#' @return A \code{\link[base]{character}} string.
#'
#' @noRd
brms_x_text <- function(new_x) {
  unwrapped <- FALSE
  strip_i <- function(expr) {
    if (!is.call(expr)) {
      return(expr)
    }
    if (identical(expr[[1]], quote(I)) && length(expr) == 2) {
      unwrapped <<- TRUE
      return(call("(", strip_i(expr[[2]])))
    }
    for (i in seq_along(expr)[-1]) {
      expr[[i]] <- strip_i(expr[[i]])
    }
    expr
  }
  expr <- strip_i(str2lang(new_x))
  # Keep grouping inside the expression, but use the existing outer form.
  while (is.call(expr) && identical(expr[[1]], quote(`(`))) {
    expr <- expr[[2]]
  }
  fun <- if (is.call(expr) && is.name(expr[[1]])) as.character(expr[[1]])
  if (is.name(expr) || (!is.null(fun) && identical(make.names(fun), fun))) {
    return(if (unwrapped) deparse1(expr) else new_x)
  }
  paste0("(", deparse1(expr), ")")
}

#' @noRd
#' @importFrom formula.tools lhs
wrangle_model_formula <- function(model, formula, data, family = NULL,
                                  model_survival = NULL, level_spec = NULL) {
  bnec_pop_vars <- attr(data, "bnec_pop")
  new_x <- names(data)[which(names(bnec_pop_vars) == "x_var")]
  if (isTRUE(level_spec$composed)) {
    brms_bf <- compose_level_formula(formula, data, level_spec, family)
    # The tagged coefficients already differ by level. Only the dispersion
    # may need a level term after the variance function is added.
    curve_pars <- character()
  } else {
    brms_bf <- get(paste0("bf_", model))
    brms_bf[[1]][[2]] <- lhs(formula)
    brms_rhs <- deparse1(brms_bf[[1]][[3]])
    tmp <- substitute_x_in_formula(new_x, brms_rhs)
    brms_bf[[1]][[3]] <- str2lang(tmp)
    # Only curve parameters take level terms. Read them before adding any
    # group-level, hurdle or dispersion parameters.
    curve_pars <- names(brms_bf[[2]])
    bnec_group_vars <- attr(data, "bnec_group")
    if (any(!is.na(bnec_group_vars))) {
      brms_bf <- add_formula_glef(model, brms_bf, formula, data,
                                  family = family)
    }
  }
  # Hurdle families get a second, derived parameter block for the hurdle
  # probability. Add it after the group-level terms so that those apply to the
  # response block only: a group-level effect shared by the two blocks would
  # break the factorisation that a factorised hurdle fit relies on.
  # The second block may use a different equation, named by model_survival;
  # it defaults to the response block's.
  if (!is.null(family) && is_hurdle_family(family)) {
    hu_model <- if (is.null(model_survival)) model else model_survival
    brms_bf <- add_hu_block(brms_bf, hu_model, new_x, hurdle_dpar(family))
  }
  # A disp() term adds a sub-model for the family's dispersion parameter. Added
  # last so that the curve expression it duplicates (route B) is the one any
  # group-level terms above have already been applied to.
  disp_spec <- parse_disp_term(formula)
  # brms accepts rate() for poisson and negbinomial only. The check needs the
  # family, so it is made here rather than in check_formula(). The
  # zero-inflated count families get their own message, because they are what
  # a user reaches for next, and no offset does the same job under an identity
  # link.
  rate_var <- retrieve_var(data, "rate_var")
  if (!is.null(rate_var) && !is.null(family)) {
    fam_tag <- if (inherits(family, "family")) family$family else family
    if (!fam_tag %in% c("poisson", "negbinomial")) {
      extra <- if (grepl("^zero_inflated_", fam_tag)) {
        paste0(" brms cannot place a rate denominator on a zero-inflated",
               " count family, and under bnec()'s identity link there is no",
               " offset that would do the same job. Model the exposure as a",
               " predictor, or use family = \"", sub("^zero_inflated_", "",
                                                    fam_tag), "\".")
      } else {
        " Use family = \"poisson\" or family = \"negbinomial\"."
      }
      stop("A rate() term is only valid for the poisson and negbinomial",
           " families; you supplied \"", fam_tag, "\".", extra,
           call. = FALSE)
    }
  }
  if (!is.null(disp_spec)) {
    if (is.null(family)) {
      stop("A disp() term needs the model family to know which dispersion",
           " parameter it applies to. Pass `family` to make_brmsformula(), or",
           " build the formula through bnec().", call. = FALSE)
    }
    # The response on the scale of the mean the variance function is written
    # in; see disp_response(). rate_var is the read made for the family check
    # above. bnec() makes the same check before its model loop, and this one is
    # the backstop for make_brmsformula() and the other direct routes.
    disp_y <- disp_response(data, family, rate_var = rate_var)
    check_disp_spec(disp_spec, family, response = disp_y)
    if (shape_in_reported_mean(formula, family)) {
      check_disp_count_truncation(formula, family)
    }
    brms_bf <- add_disp_block(brms_bf, model, disp_spec, family, new_x, disp_y)
  }
  # Apply the level terms last so they preserve the group-level terms.
  if (!is.null(level_spec)) {
    brms_bf <- add_formula_level_terms(brms_bf, level_spec, curve_pars, family)
  }
  # brms resolves every name in the formula that is not a column of the data,
  # sub-models included, in the environment of the top-level formula. The
  # bf_<model> template gives the global environment, so set the user's here.
  # Setting it on a sub-model formula alone has no effect.
  environment(brms_bf$formula) <- formula_env(formula)
  brms_bf
}

#' @noRd
#' @importFrom stats update terms
single_model_formula <- function(formula, model) {
  # update() drops attributes, so carry the internal ones across by hand.
  internal_truncation <- attr(formula, "bayesnec_internal_truncation")
  tested_range <- attr(formula, "bayesnec_tested_range")
  tested_levels <- attr(formula, "bayesnec_tested_levels")
  survivor_cens <- attr(formula, "bayesnec_survivor_cens")
  formula <- swap_crf_model(formula, model)
  attr(formula, "bayesnec_internal_truncation") <- internal_truncation
  attr(formula, "bayesnec_tested_range") <- tested_range
  attr(formula, "bayesnec_tested_levels") <- tested_levels
  attr(formula, "bayesnec_survivor_cens") <- survivor_cens
  bayesnecformula(formula)
}

#' @noRd
clean_bar_glef <- function(x) {
  x <- strsplit(x, split = " | ", fixed = TRUE)[[1]]
  gsub("\\(|\\)", "", x)
}

#' Match a whole group-level call name
#'
#' @param terms Deparsed right-hand-side terms.
#' @param name The call name to match.
#' @return A logical vector parallel to \code{terms}.
#' @noRd
is_group_call <- function(terms, name) {
  vapply(terms, function(term) {
    expr <- str2lang(term)
    is.call(expr) && identical(expr[[1]], as.name(name))
  }, logical(1))
}

#' The grouping terms written inside ogl(), pgl() or hgl()
#'
#' @param str_calls A \code{\link[base]{character}} vector of deparsed
#' \code{ogl()}, \code{pgl()} or \code{hgl()} calls, as split from the
#' right-hand side of a \code{\link{bayesnecformula}}.
#'
#' @details R's formula terms expand each argument, so that
#' \code{ogl(a + b)} remains the two terms \code{(1 | a) + (1 | b)}. A nesting
#' operator is expanded by the rule \pkg{brms} applies,
#' \code{a/b} to \code{a} and \code{a:b}, and \code{a/b/c} to \code{a},
#' \code{a:b} and \code{a:b:c}. The same expansion also resolves \code{a*b}
#' to \code{a}, \code{b} and \code{a:b}, so these terms can be deduplicated.
#'
#' The nesting is expanded here rather than passed to \pkg{brms} as
#' \code{(1 | a/b)} so that duplicates can be removed across terms:
#' \pkg{brms} refuses \code{(1 | a/b) + (1 | a)} as a duplicated group-level
#' effect. The expanded terms are the ones \pkg{brms} builds from
#' \code{(1 | a/b)}, with the same group names, so the model is the same.
#'
#' Do not reduce the terms to their variable names: \code{a/b} and \code{a:b}
#' would both become \code{(1 | a) + (1 | b)}, which is a different model.
#'
#' @return A \code{\link[base]{character}} vector of grouping terms, with
#' duplicates removed.
#'
#' @noRd
gl_term_groups <- function(str_calls) {
  # Use the same formula algebra that brms applies to a bar term. Keeping an
  # expression such as a*b intact would hide its a term from deduplication.
  groups <- lapply(str_calls, function(s) {
    lapply(as.list(str2lang(s))[-1], function(arg) {
      attr(stats::terms(stats::as.formula(call("~", arg))), "term.labels")
    })
  })
  unique(unlist(groups, use.names = FALSE))
}

#' @noRd
gl_term_vars <- function(str_calls) {
  groups <- gl_term_groups(str_calls)
  unique(unlist(lapply(groups, function(group) {
    expr <- str2lang(group)
    if (is.call(expr) && identical(expr[[1]], as.name("gr"))) {
      expr <- expr[[2]]
    }
    all.vars(expr)
  }), use.names = FALSE))
}

#' Apply a group-level deviation to one parameter multiplicatively
#'
#' @param brmform The \pkg{brms} formula being built.
#' @param par A \code{\link[base]{character}} string naming the parameter.
#' @param var A \code{\link[base]{character}} string naming the grouping
#' variable.
#' @param kind \code{"logit"} or \code{"log"}, from
#' \code{\link{par_transform_kind}}.
#'
#' @details The parameter-level form of the multiplicative deviation that
#' \code{ogl()} applies to the mean. Instead of \code{bot ~ 1 + (1 | g)},
#' which adds an unconstrained deviation to \code{bot} on its own scale and
#' lets a leapfrog step take it below zero, the curve reads an intermediate:
#'
#' \preformatted{
#'   y       ~ bnecbot + (top - bnecbot) * exp(...)
#'   bnecbot ~ bot * exp(botgl) / (1 - bot + bot * exp(botgl))
#'   bot     ~ 1
#'   botgl   ~ 0 + (1 | g)
#' }
#'
#' \code{bot} is still a population-level non-linear parameter with its own
#' prior and name, so \code{b_bot_Intercept} and everything that reads it are
#' unchanged. A zero deviation leaves \code{bot} unchanged. For an admissible
#' \code{bot}, the logit form above preserves \code{(0, 1)}; the log form
#' \code{bot * exp(botgl)} preserves positivity.
#'
#' The deviation has no population intercept. \code{bnecbot} depends on
#' \code{bot} and \code{botgl} only through their combination, so a free
#' \code{b_botgl} would be unidentified against \code{bot}, and
#' \code{b_bot_Intercept} would no longer be the asymptote that
#' \code{ecx(type = "relative")} and \code{\link{expand_nec}} read. Writing
#' the sub-formula with \code{0 +} declares no \code{b_botgl}. \code{ogl()}
#' differs here: it keeps its own intercept.
#'
#' The intermediate is built by setting the \code{nl} and \code{loop}
#' attributes, because \code{brms::nlf()} returns a list for \code{bf()} to
#' unpack rather than a formula.
#'
#' @return The modified \pkg{brms} formula.
#'
#' @importFrom stats as.formula
#' @importFrom formula.tools rhs `rhs<-`
#'
#' @noRd
add_par_gl_term <- function(brmform, par, var, kind) {
  nms <- par_gl_names(par)
  if (is.null(brmform[[2]][[nms[["dev"]]]])) {
    # First term on this parameter. Substitution is on the symbol rather than
    # on the deparsed string so that a parameter name occurring inside a longer
    # name cannot be hit by accident.
    brmform[[1]][[3]] <- eval(call("substitute", brmform[[1]][[3]],
                                   stats::setNames(list(as.name(nms[["inter"]])),
                                                   par)))
    brmform[[2]][[nms[["dev"]]]] <- as.formula(paste(nms[["dev"]], "~ 0"))
    inter_form <- as.formula(
      paste(nms[["inter"]], "~",
            ogl_transform_expr(kind, m = par, o = nms[["dev"]]))
    )
    attr(inter_form, "nl") <- TRUE
    attr(inter_form, "loop") <- TRUE
    brmform[[2]][[nms[["inter"]]]] <- inter_form
  }
  tmp_rhs <- deparse1(rhs(brmform[[2]][[nms[["dev"]]]]))
  # Test for the term, not the variable name: a name test would drop a
  # grouping whose name is a substring of one already added, such as grp
  # after grp2.
  if (!has_gl_term(tmp_rhs, var)) {
    rhs(brmform[[2]][[nms[["dev"]]]]) <-
      str2lang(paste0(tmp_rhs, " + (1 |", var, ")"))
  }
  brmform
}

#' Whether a sub-formula's right-hand side already groups by a variable
#'
#' @param rhs_str The deparsed right-hand side.
#' @param var A \code{\link[base]{character}} string naming the grouping
#' variable.
#'
#' @details \code{deparse1()} of a term appended as \code{" + (1 |", var, ")"}
#' renders as \code{(1 | var)}, with the space \pkg{R} inserts around the bar.
#' Both spellings are tested so that this does not depend on how the string was
#' built.
#'
#' @return A \code{\link[base]{logical}}.
#' @noRd
has_gl_term <- function(rhs_str, var) {
  any(vapply(c(paste0("(1 | ", var, ")"), paste0("(1 |", var, ")")),
             grepl, logical(1), x = rhs_str, fixed = TRUE))
}

#' @noRd
#' @importFrom stats terms
#' @importFrom formula.tools rhs `rhs<-`
add_formula_glef <- function(model, brmform, bnecform, data,
                             family = NULL) {
  crf_term <- grep("crf(", labels(terms(bnecform)), fixed = TRUE,
                   value = TRUE)
  to_eval <- paste0("update(bnecform, ~ . - ", crf_term, ")")
  random_call <- rhs(eval(parse(text = to_eval)))
  random_call <- gsub("\\) \\+ ", ") impossiblestr ", deparse1(random_call))
  split_random_call <- strsplit(random_call, " impossiblestr ")[[1]]
  # Decide once, before expansion, so that pgl() expands to exactly the
  # (par | group) terms written out by hand. Only top and bot are transformed;
  # see par_transform_pars().
  par_kind <- par_transform_kind(family)
  # Read before expansion, because add_par_gl_term() appends sub-formulas of
  # its own. Iterating over a list that is growing would put a group-level term
  # on the generated terms as well as on the parameters, and validating the
  # explicit terms against it would accept (botgl | group) as a parameter of the
  # model whenever a pgl term had already generated botgl.
  model_pars <- names(brmform[[2]])
  # Report the invalid parameters of every bar term in one message, after the loop.
  invalid_pars <- character(0)
  # brms uses the written order for group-level coefficients and default priors.
  for (term in split_random_call) {
    if (is_group_call(term, "pgl")) {
      for (par in model_pars) {
        for (var in gl_term_groups(term)) {
          if (par_is_transformed(par, par_kind)) {
            brmform <- add_par_gl_term(brmform, par, var, par_kind)
          } else {
            tmp_rhs <- deparse1(rhs(brmform[[2]][[par]]))
            if (!has_gl_term(tmp_rhs, var)) {
              rhs(brmform[[2]][[par]]) <- str2lang(paste0(tmp_rhs,
                                                          " + (1 |", var, ")"))
            }
          }
        }
      }
    } else if (is_group_call(term, "hgl")) {
      par <- if ("nec" %in% model_pars) "nec" else
        if ("ec50" %in% model_pars) "ec50" else NULL
      if (is.null(par)) next
      for (var in gl_term_groups(term)) {
        tmp_rhs <- deparse1(rhs(brmform[[2]][[par]]))
        if (!has_gl_term(tmp_rhs, var)) {
          rhs(brmform[[2]][[par]]) <- str2lang(paste0(tmp_rhs, " + (1 |",
                                                      var, ")"))
        }
      }
    } else if (grepl("|", term, fixed = TRUE)) {
      parts <- clean_bar_glef(term)
      pars <- trimws(strsplit(parts[1], " \\+ ")[[1]])
      invalid_pars <- c(invalid_pars, pars[!pars %in% model_pars])
      pars <- pars[pars %in% model_pars]
      for (par in pars) {
        if (par_is_transformed(par, par_kind)) {
          brmform <- add_par_gl_term(brmform, par, parts[2], par_kind)
          next
        }
        tmp_rhs <- deparse1(rhs(brmform[[2]][[par]]))
        if (!has_gl_term(tmp_rhs, parts[2])) {
          rhs(brmform[[2]][[par]]) <- str2lang(paste0(tmp_rhs, " + (1 |",
                                                      parts[2], ")"))
        }
      }
    }
  }
  if (length(invalid_pars)) {
    message("The parameter(s) ",
            paste0("\"", invalid_pars, "\"", collapse = "; "),
            " are not valid parameters in ", model, ". Ignoring...")
  }
  if (any(is_group_call(split_random_call, "ogl"))) {
    str_calls <- split_random_call[is_group_call(split_random_call, "ogl")]
    vars <- gl_term_groups(str_calls)
    kind <- ogl_transform_kind(model, family)
    if (identical(kind, "none")) {
      # The additive offset, kept for a mean the likelihood does not
      # constrain, for a non-identity link, where the offset is already on the
      # linear predictor, and for equations whose mean can reach or pass a
      # bound, where the transform is undefined. See ogl_transform_kind().
      tmp <- paste0("ogl + ", deparse1(brmform[[1]][[3]]))
      brmform[[1]][[3]] <- str2lang(tmp)
    } else {
      # The curve becomes an intermediate and the deviation is applied to it
      # multiplicatively, so mu cannot leave its support however long the
      # leapfrog trajectory is. The deviation is zero-centred, so top, bot, nec
      # and beta keep their meanings. The nl and loop attributes are set
      # directly, because brms::nlf() returns a list rather than a formula.
      curve <- deparse1(brmform[[1]][[3]])
      brmform[[1]][[3]] <- str2lang(ogl_transform_expr(kind))
      curve_form <- stats::as.formula(paste("bnecmu ~", curve))
      attr(curve_form, "nl") <- TRUE
      attr(curve_form, "loop") <- TRUE
      # Prepended, so the intermediate is defined before the terms that read it.
      brmform[[2]] <- c(list(bnecmu = curve_form), brmform[[2]])
    }
    brmform[[2]]$ogl <- ogl ~ 1
    for (j in seq_along(vars)) {
      brmform[[2]]$ogl <- str2lang(paste0(deparse1(brmform[[2]]$ogl),
                                          " + (1 |", vars[j], ")"))
    }
  }
  brmform
}

#' Give every curve parameter a separate value per level of a factor
#'
#' @param brmform The \pkg{brms} formula being built.
#' @param level_spec The level-term specification built by
#' \code{\link{refit_joint}}; see its \code{group_var}, \code{levels} and
#' \code{disp} elements.
#' @param curve_pars The equation's own parameters, read from the formula
#' before any block was appended to it.
#' @param family An object of class \code{\link[stats]{family}}, or
#' \code{NULL}.
#'
#' @details For a joint refit by \code{\link{refit_joint}}. Where
#' \code{\link{add_formula_glef}} \emph{appends} a group-level term to a
#' parameter's right-hand side, this \emph{replaces} the population part of
#' it: \code{top ~ 1} becomes \code{top ~ 0 + site}, dummy coding of the
#' factor onto that parameter. \code{0 +} rather than \code{1 +} gives every
#' level a coefficient on the parameter's own scale, so the bounds
#' \code{\link{define_prior}} declares apply to each of them.
#'
#' Only the leading \code{1} is replaced, so a group-level term already
#' appended survives: \code{1 + (1 | tank)} becomes
#' \code{0 + site + (1 | tank)}.
#'
#' The dispersion parameter is treated the same way where \code{disp} is
#' \code{TRUE} and the family has one. \pkg{brms} puts a predicted dispersion
#' on the log link, so those coefficients take the log-scale prior
#' \code{\link{define_disp_prior}} uses for \code{c0}; see
#' \code{\link{add_level_defaults}}.
#'
#' @return An object of class \code{\link[brms]{brmsformula}}.
#'
#' @importFrom brms lf
#' @importFrom formula.tools rhs `rhs<-`
#' @importFrom stats as.formula
#'
#' @noRd
add_formula_level_terms <- function(brmform, level_spec, curve_pars,
                                    family = NULL) {
  var <- level_spec$group_var
  for (p in intersect(curve_pars, names(brmform[[2]]))) {
    tmp_rhs <- deparse1(rhs(brmform[[2]][[p]]))
    rhs(brmform[[2]][[p]]) <-
      str2lang(sub("^1", paste0("0 + ", var), tmp_rhs))
  }
  if (isTRUE(level_spec$disp) && !is.null(family) && has_disp_par(family)) {
    # lf() rather than nlf(), and for the reason add_disp_block() gives for
    # route (A): the right-hand side is an ordinary design matrix in the data.
    brmform <- brmform +
      lf(as.formula(paste0(disp_dpar(family), " ~ 0 + ", var)))
  }
  brmform
}

#' A per-level suffix for the parameters of a composed joint refit
#'
#' @param levels A \code{\link[base]{character}} vector of factor levels.
#'
#' @details Where the levels of a joint refit chose different equations, each
#' level's parameters are separate \pkg{brms} non-linear parameters and need
#' names of their own. \code{validate_par_formula()} refuses a name containing
#' a dot or an underscore, so \code{top_a} is illegal. Levels differing only in
#' punctuation, such as \code{"site 1"} and \code{"site-1"}, share an
#' alphanumeric stem, so the stem alone is not unique. The tag must also not
#' depend on the order of the levels, or the same data fitted twice would give
#' two sets of parameter names.
#'
#' The rank is therefore taken over the sorted level set and appended after a
#' literal \code{Lv}. A rank is all digits, so the last \code{Lv} in a tag is
#' always the separator and no two levels produce the same tag.
#'
#' @return A named \code{\link[base]{character}} vector, one tag per level.
#'
#' @noRd
level_par_tags <- function(levels) {
  levels <- as.character(levels)
  stem <- gsub("[^A-Za-z0-9]", "", levels)
  stem[!nzchar(stem)] <- "lev"
  stem <- substr(stem, 1, 12)
  rank <- match(levels, sort(unique(levels)))
  stats::setNames(paste0(stem, "Lv", rank), levels)
}

#' Rename the symbols of an equation template
#'
#' Walks the language object rather than editing its deparsed text, so that a
#' parameter name is never matched inside a longer one and the predictor is
#' replaced by an expression rather than by a string.
#'
#' @param e A \code{\link[base]{language}} object.
#' @param map A named \code{\link[base]{list}} of replacements, each itself a
#' language object.
#'
#' @return A \code{\link[base]{language}} object.
#'
#' @noRd
rename_syms <- function(e, map) {
  if (is.symbol(e)) {
    nm <- as.character(e)
    if (!is.null(map[[nm]])) {
      return(map[[nm]])
    }
    return(e)
  }
  if (is.call(e) && length(e) > 1) {
    # The function position is left alone: step() and exp() are calls, not
    # parameters, and a parameter never appears there.
    for (i in seq_along(e)[-1]) {
      e[[i]] <- rename_syms(e[[i]], map)
    }
  }
  e
}

#' Parameters affected by each shared group-level deviation
#'
#' @param formula A \code{bayesnecformula}.
#' @param models A named vector of equations, one per level.
#' @param family The chosen family and link.
#' @return A list of target parameters by level. The first equation supplies
#' the names of the deviations, as it does for the group-level priors.
#' @noRd
check_joint_terms <- function(formula, models, family) {
  terms <- vapply(rhs_term_calls(formula[[3]]), deparse1, character(1))
  terms <- terms[!is_group_call(terms, "crf") & !is_group_call(terms, "disp")]
  targets <- list()
  describe <- function(i) {
    paste0('"', names(models)[i], '" (', models[i], ')', collapse = ", ")
  }
  mixed <- length(unique(models)) > 1L
  if (mixed && any(is_group_call(terms, "pgl"))) {
    stop("pgl() cannot share deviations across different equations at ",
         describe(seq_along(models)), ". Name a shared parameter in ",
         "(par | group), use hgl() or ogl(), or choose a common equation.",
         call. = FALSE)
  }
  if (any(is_group_call(terms, "ogl"))) {
    scales <- vapply(models, ogl_transform_kind, character(1), family = family)
    if (length(unique(scales)) != 1L) {
      stop("ogl() needs a common offset scale. The scales differ across ",
           describe(seq_along(models)), ".", call. = FALSE)
    }
  }
  parameters <- lapply(models, function(m) names(get(paste0("bf_", m))[[2]]))
  if (any(is_group_call(terms, "hgl"))) {
    horizontal <- vapply(parameters, function(pars) {
      intersect(c("nec", "ec50"), pars)[1L]
    }, character(1))
    if (anyNA(horizontal)) {
      stop("hgl() requires nec or ec50. Neither is present at ",
           describe(which(is.na(horizontal))), ".", call. = FALSE)
    }
    targets[[horizontal[[1]]]] <- horizontal
  }
  for (term in terms[grepl("|", terms, fixed = TRUE)]) {
    pars <- strsplit(clean_bar_glef(term)[1], " + ", fixed = TRUE)[[1]]
    for (par in trimws(pars)) {
      missing <- !vapply(parameters, function(x) par %in% x, logical(1))
      if (any(missing)) {
        stop("Cannot share ", term, ": ", par, " is absent at ",
             describe(which(missing)), ".", call. = FALSE)
      }
      if (mixed && !compatible_deviation(par, models)) {
        stop("The parameter ", par, " has different meanings across ",
             describe(seq_along(models)), ". Remove ", term,
             " or choose equations with a common parameterisation.",
             call. = FALSE)
      }
      targets[[par]] <- setNames(rep(par, length(models)), names(models))
    }
  }
  targets
}

#' @noRd
compatible_deviation <- function(par, models) {
  # A shared beta can change a decay rate or a sigmoid's steepness. Likewise,
  # slope can describe either a linear decline or an increase at low doses.
  classes <- switch(par,
    beta = list(c("nec3param", "nec4param", "nechorme", "nechorme4",
                  "nechormepwr", "nechorme4pwr", "nechormepwr01", "ecxexp"),
                c("necsigm", "ecxsigm"),
                c("ecx4param", "ecxll3", "ecxll4", "ecxll5",
                  "ecxhormebc4", "ecxhormebc5"),
                c("ecxwb1", "ecxwb1p3"), c("ecxwb2", "ecxwb2p3")),
    slope = list(c("neclin", "ecxlin"),
                 c("nechorme", "nechorme4", "neclinhorme",
                   "ecxhormebc4", "ecxhormebc5"),
                 c("nechormepwr", "nechorme4pwr"))
  )
  is.null(classes) || any(vapply(classes, function(x) all(models %in% x),
                                  logical(1)))
}

#' Compose one equation per level into a single brms formula
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param data The model frame with its \code{bnec_pop} attribute.
#' @param family The response family, used for the deviation scales.
#' @param level_spec The level-term specification built by
#' \code{\link{refit_joint}}; see its \code{levels}, \code{models}, \code{tags},
#' \code{inds} and \code{x_ref} elements.
#'
#' @details The general case of a joint refit. The mean is a sum of one term
#' per level, each the level's own equation multiplied by an indicator column
#' that is one on the rows of that level and zero elsewhere. Where every level
#' chose the same equation, \code{\link{add_formula_level_terms}} builds the
#' equivalent dummy coding directly, and that branch is taken instead.
#'
#' Mask the predictor, not the result. Every level's sub-expression is
#' evaluated on every row, and some equations overflow outside the range a
#' level was measured over; in Stan \code{0 * inf} is \code{NaN}, which
#' poisons the log density. Each level's \code{x} is therefore replaced by
#' \code{ind * x + (1 - ind) * x_ref}, where \code{x_ref} is one of that
#' level's own observed predictor values. On another level's rows, a level
#' then evaluates its equation at a predictor value of its own.
#'
#' @return An object of class \code{\link[brms]{brmsformula}}.
#'
#' @importFrom brms bf
#' @importFrom formula.tools lhs
#' @importFrom stats as.formula setNames
#'
#' @noRd
compose_level_formula <- function(formula, data, level_spec, family = NULL) {
  bnec_pop_vars <- attr(data, "bnec_pop")
  new_x <- names(data)[which(names(bnec_pop_vars) == "x_var")]
  terms <- character(0)
  pforms <- list()
  adjusted <- list()
  models <- unlist(level_spec$models, use.names = TRUE)
  shared <- level_spec$shared
  if (is.null(shared)) shared <- check_joint_terms(formula, models, family)
  first <- models[[1L]]
  group_spec <- parse_group_terms(formula, first)
  par_kind <- par_transform_kind(family)
  if (!is.null(group_spec)) {
    template <- add_formula_glef(first, get(paste0("bf_", first)), formula,
                                 data, family)
    for (par in names(shared)) {
      if (par_is_transformed(par, par_kind)) {
        dev <- par_gl_names(par)[["dev"]]
        pforms[[dev]] <- template[[2]][[dev]]
      } else {
        # The tagged parameters supply the intercepts. A single term with
        # no intercept gives all levels one deviation for a given batch.
        tmp <- deparse1(template[[2]][[par]][[3]])
        pforms[[par]] <- as.formula(paste(par, "~", sub("^1", "0", tmp)))
      }
    }
  }
  # Collected separately from pforms, which is indexed by name and would
  # silently overwrite a collision rather than reveal one.
  par_names <- character(0)
  for (l in level_spec$levels) {
    tag <- level_spec$tags[[l]]
    ind <- level_spec$inds[[l]]
    tmpl <- get(paste0("bf_", level_spec$models[[l]]))
    pars <- names(tmpl[[2]])
    map <- setNames(lapply(paste0(pars, tag), as.name), pars)
    for (par in names(shared)) {
      target <- shared[[par]][[l]]
      value <- paste0(target, tag)
      adjusted_name <- paste0("bnec", value)
      expr <- if (par_is_transformed(par, par_kind)) {
        ogl_transform_expr(par_kind, value, par_gl_names(par)[["dev"]])
      } else {
        paste(value, "+", par)
      }
      # Expose the adjusted parameter for predictions conditional on a batch.
      ff <- as.formula(paste(adjusted_name, "~", expr))
      attr(ff, "nl") <- TRUE
      attr(ff, "loop") <- TRUE
      adjusted[[adjusted_name]] <- ff
      map[[target]] <- as.name(adjusted_name)
    }
    map[["x"]] <- str2lang(
      paste0("(", ind, " * (", brms_x_text(new_x), ") + (1 - ", ind,
             ") * ", format(level_spec$x_ref[[l]], digits = 17), ")")
    )
    terms <- c(terms,
               paste0(ind, " * (", deparse1(rename_syms(tmpl[[1]][[3]], map)),
                      ")"))
    for (p in pars) {
      pforms[[paste0(p, tag)]] <- as.formula(paste0(p, tag, " ~ 1"))
      par_names <- c(par_names, paste0(p, tag))
    }
  }
  if (anyDuplicated(par_names)) {
    stop("Two levels of \"", level_spec$group_var, "\" produced the same",
         " parameter name in the joint refit (",
         paste0(unique(par_names[duplicated(par_names)]), collapse = ", "),
         "). Please report this with the level names.", call. = FALSE)
  }
  mu <- as.formula(paste0("y ~ ", paste0(terms, collapse = " + ")))
  mu[[2]] <- lhs(formula)
  out <- do.call(bf, c(list(mu), unname(pforms), list(nl = TRUE)))
  out[[2]] <- c(adjusted, out[[2]])
  if (isTRUE(group_spec$ogl)) {
    # Apply the offset once to the combined mean. disp_curve() reads the
    # curve before this offset, including any parameter-level deviations.
    out[[2]]$ogl <- template[[2]]$ogl
    if (is.null(template[[2]]$bnecmu)) {
      out[[1]][[3]] <- call("+", as.name("ogl"), out[[1]][[3]])
    } else {
      before <- template[[2]]$bnecmu
      before[[3]] <- out[[1]][[3]]
      out[[2]] <- c(list(bnecmu = before), out[[2]])
      out[[1]][[3]] <- template[[1]][[3]]
    }
  }
  out
}

#' Describe the group-level structure a bayesnecformula carries
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param model A \code{\link[base]{character}} string naming a single model,
#' needed to expand a \code{pgl} term over the parameters that model actually
#' has.
#'
#' @details The counterpart of \code{\link{parse_disp_term}}. It describes the
#' group-level terms so that \code{define_prior()} can generate priors for the
#' parameters they introduce.
#'
#' The parsing repeats \code{add_formula_glef()}'s rather than sharing it, so
#' any change to the accepted term syntax has to be made in both.
#'
#' A \code{(par | group)} term naming a parameter the model does not have is
#' dropped here, because \code{add_formula_glef()} ignores it and a prior for
#' it would never reach the fit.
#'
#' \code{nlpars} names the parameters the user put a term on, not the names
#' those terms are declared under in the fit. Where the deviation is applied
#' multiplicatively the standard deviation is declared on \code{botgl} rather
#' than on \code{bot}, but that depends on the family, which this function is
#' not given. \code{\link{define_group_prior}} makes that mapping.
#'
#' @return A \code{\link[base]{list}} with elements \code{nlpars}, the
#' non-linear parameters carrying a group-level standard deviation, and
#' \code{ogl}, whether an \code{ogl} offset parameter was added; or
#' \code{NULL} when the formula carries no group-level term.
#'
#' @importFrom stats terms
#' @importFrom formula.tools rhs
#'
#' @noRd
parse_group_terms <- function(formula, model) {
  crf_term <- grep("crf(", labels(terms(formula)), fixed = TRUE, value = TRUE)
  if (length(crf_term) == 0) {
    return(NULL)
  }
  to_eval <- paste0("update(formula, ~ . - ", crf_term, ")")
  random_call <- rhs(eval(parse(text = to_eval)))
  random_call <- gsub("\\) \\+ ", ") impossiblestr ", deparse1(random_call))
  split_random_call <- strsplit(random_call, " impossiblestr ")[[1]]
  # disp() is a variance function, not a grouping term, and has its own prior
  # route through define_disp_prior(). Dropping it here keeps a formula that
  # carries only a disp() term from being reported as grouped.
  split_random_call <- split_random_call[!grepl("disp(", split_random_call,
                                                fixed = TRUE)]
  model_pars <- names(get(paste0("bf_", model))[[2]])
  nlpars <- character(0)
  has_ogl <- FALSE
  for (term in split_random_call) {
    if (is_group_call(term, "pgl")) {
      nlpars <- c(nlpars, model_pars)
    } else if (is_group_call(term, "hgl")) {
      nlpars <- c(nlpars, if ("nec" %in% model_pars) "nec" else
        if ("ec50" %in% model_pars) "ec50")
    } else if (is_group_call(term, "ogl")) {
      has_ogl <- TRUE
      nlpars <- c(nlpars, "ogl")
    } else if (grepl("|", term, fixed = TRUE)) {
      parts <- clean_bar_glef(term)
      nlpars <- c(nlpars, trimws(strsplit(parts[1], " \\+ ")[[1]]))
    }
  }
  nlpars <- intersect(nlpars, c(model_pars, "ogl"))
  nlpars <- unique(nlpars)
  if (length(nlpars) == 0) {
    return(NULL)
  }
  list(nlpars = nlpars, ogl = has_ogl)
}

#' The equations that keep no group-level term on a grouping variable
#'
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param models A \code{\link[base]{character}} vector of equation names.
#'
#' @details A \code{(par | group)} term naming a parameter an equation does
#' not have is left out of that equation by \code{add_formula_glef()}. Where
#' every term on a grouping variable is left out, the equation would be fitted
#' as one curve pooled over the levels of that variable, while the rest of the
#' set fits a deviation per level, so the model weights would compare
#' different group-level structures. Such an equation is excluded before it is
#' fitted.
#'
#' The rule is applied per grouping variable: an equation must keep at least
#' one term on each variable a \code{(par | group)} or \code{hgl()}
#' term names. An
#' \code{ogl()} or \code{pgl()} term on the variable counts, because both
#' apply to every equation. A term that is only partly left out still counts:
#' under \code{(nec | batch) + (ec50 | batch)}, \code{nec3param} keeps the term
#' on \code{nec} and \code{ecxll3} the term on \code{ec50}, and both are
#' fitted.
#'
#' The rule also ensures that the data \pkg{brms} stores on every fitted
#' equation hold every grouping variable, which the prediction grid needs.
#'
#' The terms are parsed as \code{parse_group_terms()} parses them.
#'
#' @return A \code{\link[base]{data.frame}} with columns \code{model} and
#' \code{reason}, one row per equation excluded, in the form
#' \code{check_models()} records its exclusions in.
#'
#' @importFrom stats terms
#' @importFrom formula.tools rhs
#'
#' @noRd
group_term_exclusions <- function(formula, models) {
  out <- data.frame(model = character(), reason = character(),
                    stringsAsFactors = FALSE)
  crf_term <- grep("crf(", labels(terms(formula)), fixed = TRUE, value = TRUE)
  if (length(crf_term) == 0) {
    return(out)
  }
  to_eval <- paste0("update(formula, ~ . - ", crf_term, ")")
  random_call <- rhs(eval(parse(text = to_eval)))
  random_call <- gsub("\\) \\+ ", ") impossiblestr ", deparse1(random_call))
  split_random_call <- strsplit(random_call, " impossiblestr ")[[1]]
  split_random_call <- split_random_call[!grepl("disp(", split_random_call,
                                                fixed = TRUE)]
  is_gl <- is_group_call(split_random_call, "pgl") |
    is_group_call(split_random_call, "ogl")
  is_hgl <- is_group_call(split_random_call, "hgl")
  bar_calls <- split_random_call[grepl("|", split_random_call, fixed = TRUE) &
                                   !is_gl & !is_hgl]
  if (length(bar_calls) == 0 && !any(is_hgl)) {
    return(out)
  }
  gl_vars <- if (any(is_gl)) {
    gl_term_vars(split_random_call[is_gl])
  } else {
    character(0)
  }
  # The variables of a nested or interaction grouping, a/b or a:b, are each
  # held in the stored data only if a kept term names them, so the rule is
  # read per variable rather than per grouping expression.
  bars <- lapply(bar_calls, function(term) {
    parts <- clean_bar_glef(term)
    list(term = term, pars = trimws(strsplit(parts[1], " \\+ ")[[1]]),
         vars = all.vars(str2lang(parts[2])))
  })
  bars <- c(bars, lapply(split_random_call[is_hgl], function(term) {
    list(term = term, pars = c("nec", "ec50"),
         vars = gl_term_vars(term))
  }))
  bar_vars <- setdiff(unique(unlist(lapply(bars, `[[`, "vars"))), gl_vars)
  for (m in models) {
    m_pars <- names(get(paste0("bf_", m))[[2]])
    lost <- character(0)
    for (v in bar_vars) {
      on_v <- Filter(function(b) v %in% b$vars, bars)
      keeps_one <- any(vapply(on_v, function(b) any(b$pars %in% m_pars),
                              logical(1)))
      if (!keeps_one) {
        terms_v <- vapply(on_v, `[[`, character(1), "term")
        lost <- c(lost, paste0(
          "keeps no group-level term on \"", v, "\": ",
          if (length(terms_v) == 1) {
            if (is_group_call(terms_v, "hgl")) {
              paste0(terms_v, " has neither nec nor ec50")
            } else {
              paste0(terms_v, " names no parameter it has")
            }
          } else if (any(is_group_call(terms_v, "hgl"))) {
            paste0("none of ", paste0(terms_v, collapse = ", "),
                   " applies to a parameter it has")
          } else {
            paste0("none of ", paste0(terms_v, collapse = ", "),
                   " names a parameter it has")
          }
        ))
      }
    }
    if (length(lost) > 0) {
      out <- rbind(out, data.frame(model = m,
                                   reason = paste0(lost, collapse = "; "),
                                   stringsAsFactors = FALSE))
    }
  }
  out
}

#' Exclude the equations that keep no group-level term on a variable
#'
#' @param model A \code{\link[base]{character}} vector of equation names.
#' @param formula An object of class \code{\link{bayesnecformula}}.
#' @param report Whether to report the exclusions by message.
#' \code{fit_factorised_levels()} reports them once for every level and sets
#' this to \code{FALSE} for each level's \code{bnec()} call.
#'
#' @details Raised where the model set is fixed for the whole call: in
#' \code{bnec()} before its model loop, in \code{fit_factorised_levels()} before
#' its level loop, and in \code{amend()} for the equations it adds. Left to
#' \code{fit_bayesnec()}, which runs inside the \code{try()} of the model loop,
#' a refusal would be printed once per equation and the call would end on the
#' advice that none of the models fitted. \code{fit_bayesnec()} keeps the test
#' as the backstop for \code{refit_joint()} on a \code{bayesnecgroupfit}, which
#' fits through it directly. See \code{group_term_exclusions()} for the rule.
#'
#' @return A \code{\link[base]{list}} with elements \code{model}, the equations
#' kept, in their order, and \code{excluded}, the rows to add to the exclusion
#' record. Stops where the rule leaves no equation.
#'
#' @noRd
check_group_terms <- function(model, formula, report = TRUE) {
  excluded <- group_term_exclusions(formula, model)
  kept <- setdiff(model, excluded$model)
  # Refused only where this rule emptied the set. A set that check_models()
  # has already emptied is passed through, so that the refusal the caller
  # raises for it, which names the family or the predictor, is the one
  # reported.
  if (length(kept) == 0 && nrow(excluded) > 0) {
    stop(group_terms_refusal(excluded), call. = FALSE)
  }
  if (report && nrow(excluded) > 0) {
    message(group_terms_report(excluded))
  }
  list(model = kept, excluded = excluded)
}

#' The report of the equations excluded for their group-level terms
#'
#' @param excluded The rows \code{group_term_exclusions()} returns.
#'
#' @return A \code{\link[base]{character}} string.
#' @noRd
group_terms_report <- function(excluded) {
  paste0("Dropping the model(s) ", paste0(excluded$model, collapse = ", "),
         " as each would be fitted as one curve pooled over the levels of a",
         " grouping variable the formula gives a group-level term: ",
         paste0(excluded$model, " ", excluded$reason, collapse = "; "),
         ". The reasons are recorded; see ?bnec_record.")
}

#' The refusal for a set from which every equation is excluded
#'
#' @param excluded The rows \code{group_term_exclusions()} returns.
#'
#' @return A \code{\link[base]{character}} string.
#' @noRd
group_terms_refusal <- function(excluded) {
  paste0("No equation requested can be fitted with the group-level terms in",
         " the formula: ",
         paste0(excluded$model, " ", excluded$reason, collapse = "; "),
         ". An equation is fitted only where it keeps at least one term on",
         " each grouping variable a (par | group) or hgl() term names, because",
         " without",
         " one it would be fitted as one curve pooled over the levels of that",
         " variable. Write a term on a parameter the equations have (see",
         " ?show_params), choose an equation with nec or ec50 for hgl(), or",
         " use ogl() or pgl(), which apply to every",
         " equation. See ?bayesnecformula.")
}

#' @noRd
#' @importFrom stats terms
crf_model_value <- function(formula, argument) {
  x_str <- grep("crf(", labels(terms(formula)), fixed = TRUE, value = TRUE)
  if (length(x_str) == 0) {
    stop("You must specify which non-linear function to use with crf")
  }
  check_crf_term(x_str)
  x_str <- paste0(substr(x_str, 1, nchar(x_str) - 1),
                  ", arg_to_retrieve = \"", argument, "\")")
  # Evaluate in a frame that binds crf() and inherits from the formula's own
  # environment. crf() is not exported, so environment(formula) alone cannot
  # find it, and crf() resolves its model argument in parent.frame(), which
  # is this frame.
  eval(parse(text = x_str), envir = formula_eval_env(formula, crf = crf))
}

#' @noRd
is_equation_list <- function(model) {
  is.list(model) && length(model) > 0 &&
    all(vapply(model, inherits, logical(1), what = "brmsformula"))
}

#' @noRd
crf_model_set <- function(model, argument = "model") {
  if (is_equation_list(model) && !is.null(names(model)) &&
      !anyNA(names(model)) && all(nzchar(names(model)))) {
    model <- names(model)
  }
  # Check here rather than leave it to expand_model_set(), which fails with
  # "'match' requires vector arguments" for anything that is not a vector,
  # such as a function or data frame the name is bound to in the caller.
  if (!is.character(model) || length(model) == 0) {
    stop("The `", argument, "` argument of crf() must be a character vector naming one",
         " or more equations or model groups, or a named list of equation",
         " formulas returned by models();",
         " here it resolved to an object of",
         " class \"", class(model)[1], "\" and length ", length(model),
         ". See ?models.", call. = FALSE)
  }
  model <- expand_model_set(model)
  # Refuse a misspelt name here, before anything calls get("bf_<name>").
  check_equation_names(model)
  model
}

#' @noRd
get_model_from_formula <- function(formula, argument = "model") {
  model <- crf_model_value(formula, argument)
  if (identical(argument, "survival") && is.null(model)) {
    return(NULL)
  }
  if (identical(argument, "model") && is.list(model) &&
      !is.data.frame(model) && !is_equation_list(model)) {
    stop("A list of equations by level requires `by` in crf().",
         call. = FALSE)
  }
  crf_model_set(model, argument)
}

#' Resolve the equations for each observed level of `by`
#'
#' @param formula A \code{bayesnecformula} with \code{by} in \code{crf()}.
#' @param levels The observed levels of the grouping factor in fitting order.
#'
#' @return A named list of character vectors in the order of \code{levels}.
#' @noRd
level_model_sets <- function(formula, levels) {
  if (any(!nzchar(trimws(levels)))) {
    stop("The grouping column \"", get_by_from_formula(formula),
         "\" has a blank level. Give each observed level a non-blank label.",
         call. = FALSE)
  }
  model <- crf_model_value(formula, "model")
  # A vector would otherwise give every level all of its equations.
  if (is.character(model) && any(names(model) %in% levels)) {
    example <- if (all(names(model) %in% levels)) {
      paste0(", as in list(",
             paste0(names(model), " = \"", model, "\"", collapse = ", "), ")")
    } else {
      paste0(" with one entry for each level of \"",
             get_by_from_formula(formula), "\" (",
             paste0("\"", levels, "\"", collapse = ", "), ")")
    }
    stop("Name equations by level with a list", example, ", not with c().",
         call. = FALSE)
  }
  # models() names its formula list by equation, even where the user has a
  # factor whose levels happen to be equation names.
  if (!is.list(model) || is.data.frame(model) || is_equation_list(model)) {
    common <- crf_model_set(model)
    return(setNames(rep(list(common), length(levels)), levels))
  }
  by <- get_by_from_formula(formula)
  if (is.null(by)) {
    stop("A list of equations by level requires `by` in crf().",
         call. = FALSE)
  }
  nms <- names(model)
  if (is.null(nms) || anyNA(nms) || any(!nzchar(trimws(nms))) ||
      anyDuplicated(nms) || !setequal(nms, levels)) {
    stop("Supply one named entry in `model` for each observed level of \"",
         by, "\": ", paste0("\"", levels, "\"", collapse = ", "),
         ". Names cannot be missing, blank, duplicated or unknown.",
         call. = FALSE)
  }
  setNames(lapply(levels, function(level) {
    tryCatch(crf_model_set(model[[level]]), error = function(e) {
      stop("At level \"", level, "\" of \"", by, "\": ", conditionMessage(e),
           call. = FALSE)
    })
  }), levels)
}

#' @noRd
get_survival_from_formula <- function(formula) {
  get_model_from_formula(formula, "survival")
}

#' The column named by the \code{by} argument of \code{crf()}
#'
#' @param by The \code{by} argument as written, unevaluated, or \code{NULL}.
#'
#' @return The column name as a \code{\link[base]{character}} string, or
#' \code{NULL} where \code{by} is absent. Anything other than a bare name is
#' refused.
#'
#' @noRd
by_column_name <- function(by) {
  if (is.null(by)) {
    return(NULL)
  }
  if (!is.name(by)) {
    stop("The `by` argument of crf() must be a bare column name, as in",
         " crf(x, \"nec3param\", by = toxicant); you supplied ",
         deparse1(by), ". To fit a curve for each combination of two or",
         " more factors, add a column holding them, for example with",
         " interaction(), and name that column.", call. = FALSE)
  }
  as.character(by)
}

#' The \code{by} column of a formula's \code{crf()} term
#'
#' @param formula A \code{\link{bayesnecformula}}.
#'
#' @details Reads the term without evaluating it. A formula with no
#' \code{crf()} term, or more than one, gives \code{NULL}, so that the checks
#' that refuse it can name the fault.
#'
#' @return The column name as a \code{\link[base]{character}} string, or
#' \code{NULL}.
#'
#' @noRd
get_by_from_formula <- function(formula) {
  term <- crf_term_call(formula)
  if (is.null(term)) {
    return(NULL)
  }
  matched <- tryCatch(match.call(crf, term), error = function(e) NULL)
  by_column_name(matched$by)
}

#' The single \code{crf()} call of a formula, without enclosing parentheses
#'
#' @param formula A \code{\link[stats]{formula}}.
#'
#' @return A call, or \code{NULL} where the formula has no \code{crf()} term
#' or more than one.
#'
#' @noRd
crf_term_call <- function(formula) {
  x_str <- grep("crf(", labels(terms(formula)), fixed = TRUE, value = TRUE)
  if (length(x_str) != 1) {
    return(NULL)
  }
  term <- str2lang(x_str)
  while (is.call(term) && identical(term[[1]], as.name("("))) {
    term <- term[[2]]
  }
  if (!is.call(term) || !identical(term[[1]], as.name("crf"))) {
    return(NULL)
  }
  term
}

#' Remove the \code{by} argument from a formula's \code{crf()} term
#'
#' @param formula A \code{\link{bayesnecformula}}.
#'
#' @details Edits the call in place, so that the other terms keep their
#' order and the formula keeps its class, environment and attributes. Each
#' level of a factorised fit receives this formula, which must equal the
#' formula the user would write for that level alone.
#'
#' @return \code{formula} without \code{by}.
#'
#' @noRd
strip_by_from_formula <- function(formula) {
  if (is.null(get_by_from_formula(formula))) {
    return(formula)
  }
  strip <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    if (identical(e[[1]], as.name("crf"))) {
      # Match the position of each argument, so that a positional `by` is
      # found as well as a named one.
      positions <- e
      for (i in seq_along(e)[-1]) {
        positions[[i]] <- i
      }
      at <- match.call(crf, positions)$by
      return(if (is.null(at)) e else e[-at])
    }
    for (i in seq_along(e)[-1]) {
      e[[i]] <- strip(e[[i]])
    }
    e
  }
  formula[[length(formula)]] <- strip(formula[[length(formula)]])
  formula
}

#' Check the \code{by} column of a formula against the data
#'
#' @param formula A \code{\link{bayesnecformula}}.
#' @param data A \code{\link[base]{data.frame}}.
#' @param by The column name, read from \code{formula} by default.
#'
#' @details Refuses a column that is missing, numeric or has a missing value,
#' fewer than two levels, a level with fewer than four observations, and a
#' group-level or \code{disp()} term on the same column, which has one value
#' within each level. \code{bnec()} calls it before any level is fitted, and
#' \code{check_formula()} calls it too.
#'
#' @return The column as a \code{\link[base]{factor}}, invisibly, or
#' \code{NULL} where the formula has no \code{by}.
#'
#' @noRd
check_by_formula <- function(formula, data, by = get_by_from_formula(formula)) {
  if (is.null(by)) {
    return(invisible(NULL))
  }
  if (!by %in% names(data)) {
    stop("The `by` column \"", by, "\" named in crf() is not a column of",
         " `data`.", call. = FALSE)
  }
  grp <- data[[by]]
  if (is.numeric(grp)) {
    stop("The `by` column \"", by, "\" is numeric. A factor covariate must",
         " be a character or a factor, so that its levels are unambiguous; a",
         " numeric column is almost always a predictor that belongs in the",
         " first argument of crf() instead.", call. = FALSE)
  }
  # Refuse missing values rather than drop them. factor() and table() ignore
  # NA, so a missing level would pass the checks below unnoticed.
  if (anyNA(grp)) {
    stop("The `by` column \"", by, "\" has ", sum(is.na(grp)),
         " missing value(s). Every observation must belong to a known level.",
         " Drop or impute those rows before calling bnec().", call. = FALSE)
  }
  grp <- factor(grp)
  if (nlevels(grp) < 2) {
    stop("The `by` column \"", by, "\" has ", nlevels(grp), " level;",
         " there is nothing to compare. Remove `by` from crf() to fit one",
         " model to the data.", call. = FALSE)
  }
  counts <- table(grp)
  if (any(counts < 4)) {
    thin <- names(counts)[counts < 4]
    stop("Level(s) ", paste0("\"", thin, "\"", collapse = ", "),
         " have fewer than 4 observations. Each level is fitted as a complete",
         " concentration-response model in its own right, so it needs enough",
         " data to support one.", call. = FALSE)
  }
  check_by_terms(formula, by)
  invisible(grp)
}

#' @noRd
check_by_terms <- function(formula, by) {
  on_by <- terms_on_column(formula, by)
  if (length(on_by) > 0) {
    stop("The term(s) ", paste(on_by, collapse = ", "), " use \"", by,
         "\", the `by` column of crf(), as a grouping variable or a",
         " dispersion covariate. Remove the term. Each level already has",
         " its own curve parameters and, without a disp() term, its own",
         " dispersion parameter where the family has one.", call. = FALSE)
  }
  invisible(NULL)
}

#' The group-level and \code{disp()} terms of a formula that name a column
#'
#' @param formula A \code{\link{bayesnecformula}}.
#' @param column A column name.
#'
#' @details A term counts where \code{column} is its grouping variable, as in
#' \code{ogl(g)}, \code{pgl(g)}, \code{hgl(g)} or \code{(nec | g)}, or a
#' variable of its \code{disp(~...)} formula. A \code{gr(plate, by = g)}
#' grouping does not count, because \code{plate} is still the grouping
#' variable.
#'
#' @return A \code{\link[base]{character}} vector of the terms as written.
#'
#' @noRd
terms_on_column <- function(formula, column) {
  calls <- rhs_term_calls(rhs(formula))
  hits <- vapply(calls, function(term) {
    while (is.call(term) && identical(term[[1]], as.name("("))) {
      term <- term[[2]]
    }
    if (!is.call(term)) {
      return(FALSE)
    }
    head <- deparse1(term[[1]])
    if (head %in% c("pgl", "ogl", "hgl")) {
      return(column %in% gl_term_vars(deparse1(term)))
    }
    if (head %in% c("|", "||")) {
      return(column %in% all.vars(term[[3]]))
    }
    if (identical(head, "disp") && length(term) > 1 &&
          is.call(term[[2]]) && identical(term[[2]][[1]], as.name("~"))) {
      return(column %in% all.vars(term[[2]]))
    }
    FALSE
  }, logical(1))
  vapply(calls[hits], deparse1, character(1))
}

#' Refuse more than one crf() term, or one that names no equation
#'
#' @param x_str The \code{crf()} terms of the formula, as text.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @noRd
check_crf_term <- function(x_str) {
  if (length(x_str) > 1) {
    stop("The formula has ", length(x_str), " crf() terms, and one is",
         " allowed: ", paste(x_str, collapse = ", "), ". A single crf() term",
         " names the predictor and every equation fitted to it, as in",
         " crf(x, c(\"nec3param\", \"ecx4param\")).", call. = FALSE)
  }
  term <- str2lang(x_str)
  # A term may be written in parentheses, as in y ~ (crf(x, "nec3param")).
  while (is.call(term) && identical(term[[1]], as.name("("))) {
    term <- term[[2]]
  }
  term <- match.call(crf, term)
  if (is.null(term$model)) {
    stop("crf() needs the equations to fit as its second argument, as in",
         " crf(", deparse1(term$x), ", \"nec3param\"); ", x_str,
         " names none. See ?models for the equations and groups.",
         call. = FALSE)
  }
  invisible(NULL)
}

#' @noRd
split_calls <- function(formula_part) {
  t_call <- 1
  t_var <- NA
  c_call <- 1
  c_vars <- character(0)
  ra_call <- 1
  ra_var <- character(0)
  if (length(formula_part) >= 2) {
    tmp_ <- list()
    n <- 0
    # aterms are joined by "+", so peel the chain apart from the right. The
    # `+` test matters: without it any two-argument aterm call is itself length
    # 3 and gets destructured as though it were a chain, which silently loses
    # cens(indicator, upper_bound) -- the interval-censoring form.
    while (length(formula_part) == 3 &&
             identical(formula_part[[1]], quote(`+`))) {
      n <- n + 1
      tmp_[[n]] <- formula_part[[3]]
      formula_part <- formula_part[[2]]
    }
    tmp_[[n + 1]] <- formula_part
    if (any(grepl("trials(", tmp_, fixed = TRUE))) {
      t_call <- tmp_[[grep("trials(", tmp_, fixed = TRUE)]]
      t_var <- all.vars(t_call)
    }
    if (any(grepl("cens(", tmp_, fixed = TRUE))) {
      # Taken argument by argument rather than with a single all.vars() call, so
      # that the indicator and the interval upper bound stay distinguishable.
      # Either may be a literal -- cens(indicator, 0.005) is a variable
      # indicator with a constant bound -- and a literal must drop out without
      # shifting the one after it into its slot.
      cens_args <- as.list(tmp_[[grep("cens(", tmp_, fixed = TRUE)[1]]])[-1]
      cens_args <- cens_args[seq_len(min(2, length(cens_args)))]
      c_vars <- vapply(cens_args, function(arg) {
        vars <- all.vars(arg)
        if (length(vars) > 0) vars[1] else NA_character_
      }, character(1))
      names(c_vars) <- c("cens_var", "cens_y2_var")[seq_along(c_vars)]
      c_vars <- c_vars[!is.na(c_vars)]
      # Keep the censoring variables as plain columns, not as the cens() call
      # the way trials() is kept: cens() takes two arguments, so model.frame()
      # has no single value to return for it.
      if (length(c_vars) > 0) {
        c_call <- str2lang(paste0(c_vars, collapse = " + "))
      }
    }
    if (any(grepl("rate(", tmp_, fixed = TRUE))) {
      # Kept as a plain column, as cens() is. Keeping the bare column name
      # avoids a clean_aterms() special case and lets find_transformations()
      # match it.
      ra_call_raw <- tmp_[[grep("rate(", tmp_, fixed = TRUE)[1]]]
      # Accept only a bare column. The denominator is kept as a plain column,
      # so an expression would be reduced to its first variable while
      # brms keeps the expression, and the priors, the prediction grid and the
      # plots would divide by a different quantity from the fit. Refuse it
      # here, where every route passes.
      if (length(ra_call_raw) > 1 && !is.symbol(ra_call_raw[[2]])) {
        # The call is deparsed whole rather than rebuilt around its argument.
        # check_formula()'s aterm pattern is unanchored, so a user-defined
        # myrate() reaches this branch, and a message rebuilt as "rate(...)"
        # would then name a call they did not write.
        stop("A rate() denominator must be a column of the data; you supplied",
             " ", deparse1(ra_call_raw), ". bayesnec carries the",
             " denominator as a plain column through the default priors, the",
             " prediction grid and the plotting paths, and an expression",
             " cannot be carried there. Compute the column first and name it",
             " in rate().", call. = FALSE)
      }
      ra_var <- all.vars(ra_call_raw)
      if (length(ra_var) > 0) {
        ra_var <- ra_var[1]
        names(ra_var) <- "rate_var"
        ra_call <- str2lang(ra_var)
      } else {
        ra_var <- character(0)
      }
    }
  }
  list(t_call = t_call, t_var = t_var, c_call = c_call, c_vars = c_vars,
       ra_call = ra_call, ra_var = ra_var)
}

#' The environment in which a formula's symbols are resolved
#'
#' @param formula A \code{\link[stats]{formula}}.
#'
#' @details A formula records the environment it was written in, and a symbol
#' the user put in it, such as a variable holding the model set or a function
#' transforming the predictor, must be looked up there. Evaluated without it,
#' the symbol resolves through the package namespace and then the global
#' environment, so it is found only at the console.
#'
#' @return An \code{\link[base]{environment}}.
#'
#' @noRd
formula_env <- function(formula) {
  env <- environment(formula)
  # Treat emptyenv() like NULL: nothing resolves through it, not even base.
  # Return the global environment for both.
  if (is.null(env) || identical(env, emptyenv())) globalenv() else env
}

#' An evaluation frame chained to a formula's own environment
#'
#' @param formula A \code{\link[stats]{formula}}.
#' @param ... Named objects to bind in the frame.
#'
#' @details A \code{\link{bayesnecformula}} names functions that
#' \code{\link[bayesnec:bayesnec-package]{bayesnec}} defines internally and does
#' not export – \code{crf} in the term itself, \code{trials} in the reduced
#' formula \code{\link{model.frame}} is built from. Evaluating in
#' \code{environment(formula)} alone therefore fails on the function, while
#' evaluating in a frame inside the namespace fails on the user's own symbols.
#' Binding the internal functions in a frame whose parent is the formula's
#' environment resolves both.
#'
#' @return An \code{\link[base]{environment}}.
#'
#' @noRd
formula_eval_env <- function(formula, ...) {
  # list2env() rather than a loop over names(), which binds nothing at all for
  # an argument passed positionally and defers the failure to a "could not find
  # function" a long way from the call. list2env() refuses an unnamed element.
  list2env(list(...), envir = new.env(parent = formula_env(formula)))
}

#' @noRd
crf <- function(x, model, survival = NULL, by = NULL,
                arg_to_retrieve = "x") {
  mf <- match.call(expand.dots = FALSE)
  if (arg_to_retrieve == "x") {
    m <- match("x", names(mf), 0L)
    deparse(substitute(a, list(a = mf[[m]])))
  } else if (arg_to_retrieve == "by") {
    # Read the argument as written. Evaluating it would look up a column name
    # in the caller's workspace.
    by_column_name(mf$by)
  } else if (arg_to_retrieve %in% c("model", "survival")) {
    m <- match(arg_to_retrieve, names(mf), 0L)
    if (m == 0L) {
      return(NULL)
    }
    # Evaluate in parent.frame(), not crf()'s own frame, whose lexical chain
    # never reaches the caller. get_model_from_formula() supplies a calling
    # frame that inherits from the formula's environment.
    eval(mf[[m]], envir = parent.frame())
  } else {
    stop("arg_to_retrieve must be \"x\", \"model\", \"survival\" or",
         " \"by\".")
  }
}

#' @noRd
trials <- function(...) {
  identity(...)
}

#' Expose the final \code{\link[brms]{brmsformula}}
#'
#' Checks a formula against the data, as \code{\link{check_formula}} does, and
#' returns the \code{\link[brms]{brmsformula}} that \pkg{brms} fits for each
#' equation named in \code{crf()}.
#'
#' @param formula A \code{\link[stats]{formula}}, or a
#' \code{\link[base]{character}} string that can be coerced to one, in the
#' syntax described in \code{\link{bayesnecformula}}.
#' @param data A \code{\link[base]{data.frame}} containing the variables that
#' \code{formula} names.
#' @param family A \code{\link[stats]{family}} object, or \code{NULL} (the
#' default). The family sets the parts of the formula that depend on it: the
#' second parameter block of a two-block family, fitted with the equation
#' that \code{crf(..., survival = )} names, the dispersion parameter a
#' \code{disp()} term models, and whether the deviation of an \code{ogl()}
#' term, or on \code{top} or \code{bot}, is applied multiplicatively (see
#' \code{\link{bayesnecformula}}). With \code{by}, the family and links are
#' chosen as in \code{\link{bnec}}. Without \code{by} the following rules
#' apply. With \code{NULL}, a \code{disp()} term and
#' \code{crf(..., survival = )} are refused, deviations are added, and a
#' \code{rate()} term is not checked against the family. The family is used
#' as given: unlike \code{\link{bnec}}, this function does not assign the
#' identity link, so pass, for example, \code{Beta(link = "identity")} to see
#' the formula that \code{bnec(family = Beta())} fits.
#'
#' @importFrom stats model.frame
#'
#' @return A named \code{\link[base]{list}} of \code{\link[brms]{brmsformula}}
#' objects, one for each equation, named by equation.
#' With \code{by}, a list with one element named \code{joint}, which
#' \code{print()} shows without its attributes. Use
#' \code{attr(result, "data")} and \code{attr(result, "family")} with
#' \code{result$joint} to include any indicator columns and adjusted
#' dispersion link needed by the joint model.
#'
#' @seealso
#'   \code{\link{bayesnecformula}},
#'   \code{\link{check_formula}}
#'
#' @examples
#' library(bayesnec)
#' nec3param <- function(beta, nec, top, x) {
#'   top * exp(-exp(beta) * (x - nec) *
#'     ifelse(x - nec < 0, 0, 1))
#' }
#' 
#' data <- data.frame(x = seq(1, 20, length.out = 10), tr = 100, wght = c(1, 2),
#'                    group_1 = sample(c("a", "b"), 10, replace = TRUE),
#'                    group_2 = sample(c("c", "d"), 10, replace = TRUE))
#' data$y <- nec3param(beta = -0.2, nec = 4, top = 100, data$x)
#'
#' # one equation
#' f_1 <- "y | trials(tr) ~ crf(sqrt(x), \"nec3param\")"
#' make_brmsformula(f_1, data)
#' # a group of equations
#' f_2 <- y ~ crf(x, "ecx") + ogl(group_1) + pgl(group_2)
#' make_brmsformula(f_2, data)
#'
#' @export
make_brmsformula <- function(formula, data, family = NULL) {
  # parent.frame() so that a character formula resolves symbols where
  # make_brmsformula() was called from rather than in its own frame.
  formula <- bnf(formula, env = parent.frame())
  if (!is.null(get_by_from_formula(formula))) {
    link_source <- family_link_source(substitute(family), env = parent.frame())
    args <- if (is.null(family)) list() else list(family = family)
    return(direct_joint(formula, data, args, link_source, prepare = "formula"))
  }
  # Check names before single_model_formula() rebuilds crf() from text;
  # a non-syntactic predictor would otherwise fail to parse.
  check_syntactic_names(formula)
  check_crf_formula_operator(formula)
  all_models <- get_model_from_formula(formula)
  model_survival <- get_survival_from_formula(formula)
  out <- list()
  for (i in seq_along(all_models)) {
    formula_i <- single_model_formula(formula, all_models[i])
    bdat_i <- model.frame(formula_i, data = data, run_par_checks = FALSE)
    if (i == 1) {
      model_survival <- check_model_survival(model_survival, family, bdat_i)
    }
    out[[i]] <- wrangle_model_formula(all_models[i], formula_i, bdat_i, family,
                                      model_survival = model_survival)
  }
  names(out) <- all_models
  out
}

#' Print the joint formula returned by make_brmsformula()
#'
#' @param x An object of class \code{jointbrmsformula}.
#' @param ... Unused.
#'
#' @return \code{x}, invisibly.
#' @noRd
#' @method print jointbrmsformula
#' @export
print.jointbrmsformula <- function(x, ...) {
  print(x$joint)
  cat("\nThe joint model also needs attr(x, \"data\") and",
      "attr(x, \"family\").\n")
  invisible(x)
}
