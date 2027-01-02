# Internals for the joint two-block families, where the response and the
# probability of a zero are two parameter blocks inside one brms fit.
#
# brms names the second block "hu" for the hurdle families and "zi" for the
# zero-inflated ones. bayesnec treats the two alike and passes the name through
# rather than branching on it. That is safe because Gamma and Beta emit no zeros
# of their own, and a count hurdle's positive block is zero-truncated. In a fit
# the name prefixes every non-linear parameter of the second block: `top`
# belongs to mu, `hutop` or `zitop` to the second block.

#' Whether a family is a joint two-block (hurdle or zero-inflated) family
#'
#' @param family Either a \code{\link[stats]{family}} object or a family tag.
#'
#' @return A \code{\link[base]{logical}}.
#'
#' @noRd
is_hurdle_family <- function(family) {
  fam_tag <- if (inherits(family, "family")) family$family else family
  isTRUE(fam_tag %in% names(hurdle_fams))
}

#' Is this family a joint count hurdle?
#'
#' @param family Either a \code{\link[stats]{family}} object or a family tag.
#'
#' @details \code{hurdle_poisson} and \code{hurdle_negbinomial}, whose
#' positive block is a zero-truncated count in the likelihood \pkg{brms}
#' writes for them.
#'
#' @return A \code{\link[base]{logical}}.
#'
#' @noRd
is_count_hurdle <- function(family) {
  is_hurdle_family(family) &&
    isTRUE(unname(hurdle_mu_fams[[canonical_fam_tag(family)]]) %in%
             c("poisson", "negbinomial"))
}

#' Name brms gives the second parameter block for this family
#'
#' @param family Either a \code{\link[stats]{family}} object or a family tag.
#'
#' @return A \code{\link[base]{character}} string, "hu" or "zi".
#'
#' @noRd
hurdle_dpar <- function(family) {
  fam_tag <- if (inherits(family, "family")) family$family else family
  unname(hurdle_fams[[fam_tag]])
}

#' Family whose defaults the mu block reuses
#'
#' The mu block describes the response with the zeros set aside. Its priors
#' and initial values reuse its base family: Gamma for hurdle_gamma, Beta for
#' zero_inflated_beta, and the count family for hurdle_poisson and
#' hurdle_negbinomial. The positive count likelihood is zero-truncated.
#'
#' The caller's mean link is kept. brms applies the inverse mean link to the
#' whole non-linear expression, so under a log or logit link \code{top} and
#' \code{bot} are on the link scale, and \code{\link{define_prior}} must build
#' their priors on that scale. An identity-link family here gives priors on the
#' wrong scale, such as a prior bounded to \code{[0, 1]} for a logit-scale
#' \code{bot} that must be negative when the response floor is below 0.5.
#'
#' The second block stays on the identity link, which
#' \code{\link{validate_family}} requires because the block is written as
#' \code{1 - <non-zero probability>}.
#'
#' @param family Either a \code{\link[stats]{family}} object or a family tag.
#' A tag takes the identity link, the one \code{\link{bnec}} assigns where it
#' chooses one.
#'
#' @return An object of class \code{\link[stats]{family}}.
#'
#' @importFrom stats Gamma poisson
#' @importFrom brms Beta brmsfamily negbinomial
#'
#' @noRd
hurdle_mu_family <- function(family) {
  is_fam <- inherits(family, "family")
  fam_tag <- if (is_fam) family$family else family
  link <- if (is_fam && !is.null(family$link)) family$link else "identity"
  switch(unname(hurdle_mu_fams[[fam_tag]]),
         Gamma = Gamma(link = link),
         beta = Beta(link = link),
         poisson = brmsfamily("poisson", link = link),
         negbinomial = negbinomial(link = link),
         stop("No mu family defined for ", fam_tag, ".", call. = FALSE))
}

#' The two-block family whose first block is a growth family
#'
#' @param growth_tag The tag of a growth family, such as \code{"Gamma"} or
#' \code{"beta"}.
#'
#' @return The two-block tag, such as \code{"hurdle_gamma"}, or \code{NA}
#' where there is none.
#'
#' @noRd
two_block_family_tag <- function(growth_tag) {
  names(hurdle_mu_fams)[match(tolower(growth_tag),
                              tolower(unname(hurdle_mu_fams)))]
}

#' The tag of a family given as a string, a constructor or an object
#'
#' @param family A family as \code{bnec()} accepts it.
#'
#' @return The tag, or \code{NA} where \code{family} is not recognisably a
#' family.
#'
#' @noRd
family_tag <- function(family) {
  if (is.character(family) && length(family) == 1) {
    return(canonical_fam_tag(family))
  }
  if (is.function(family)) {
    family <- tryCatch(family(), error = function(e) NULL)
  }
  if (inherits(family, "family") && is.character(family$family)) {
    return(canonical_fam_tag(family$family))
  }
  NA_character_
}

#' The growth family of a factorised hurdle fit
#'
#' @param family The family of the whole response, as the caller gave it.
#' @param link_source What \code{family_link_source()} read from the caller's
#' \code{family} argument.
#' @param route \code{"bnec"} or \code{"update"}, the function the caller
#' called, which the refusal of a family with one block names.
#'
#' @details Refuses a family with one block and the zero-inflated count
#' families, which cannot be split. The two-block family is validated under
#' the caller's link policy, which refuses a second-block link other than
#' identity, and its mean and dispersion links are kept on the growth family.
#'
#' @return An object of class \code{\link[stats]{family}}, not yet validated.
#'
#' @importFrom brms brmsfamily
#'
#' @noRd
factorised_growth_family <- function(family, link_source = "none",
                                     route = c("bnec", "update")) {
  route <- match.arg(route)
  tag <- family_tag(family)
  if (is.na(tag)) {
    # validate_family() names the fault in an argument that is not a family.
    tag <- validate_family(family, link_source = link_source)$family
  }
  if (tag %in% c("zero_inflated_poisson", "zero_inflated_negbinomial")) {
    stop("factorise = TRUE cannot split ", tag, " into two fits. A hurdle",
         " treats every zero as structural, which is what lets the two",
         " components be fitted separately. A zero-inflated count model is a",
         " mixture, because ", sub("^zero_inflated_", "", tag), " can emit",
         " a zero of its own: a zero is evidence about both components at",
         " once, and the likelihood does not separate. Fit the mixture with",
         " bnec(family = \"", tag, "\") without factorise. If every zero is",
         " structural, pass family = ", sub("^zero_inflated_", "hurdle_", tag),
         "() for the hurdle model on counts. See ?factorised_hurdle.",
         call. = FALSE)
  }
  if (!tag %in% names(hurdle_mu_fams)) {
    two_block <- two_block_family_tag(tag)
    # brms tags Beta() as "beta"; name it as the user writes it.
    shown <- if (identical(tag, "beta")) "Beta" else tag
    stop(if (identical(route, "update")) {
      paste0("update() on a bayesnechurdlefit takes the family of the whole",
             " response, a two-block family: ")
    } else {
      paste0("Without `by` in crf(), factorise = TRUE fits the two blocks of",
             " a two-block family separately: ")
    },
    "hurdle_gamma, zero_inflated_beta, hurdle_poisson or",
    " hurdle_negbinomial. ", shown, " has one block",
    if (!is.na(two_block)) {
      paste0("; pass family = ", two_block, "() for a ", shown,
             " growth component")
    },
    ".",
    if (identical(route, "bnec")) {
      paste0(" To fit each level of a factor separately, name the factor",
             " in crf(), as in crf(x, \"nec3param\", by = site).")
    },
    " See ?factorised_hurdle.", call. = FALSE)
  }
  two_block <- validate_family(family, link_source = link_source)
  links <- grep("^link", names(two_block), value = TRUE)
  links <- setdiff(links, paste0("link_", unique(hurdle_fams)))
  links <- unclass(two_block)[links]
  links <- links[vapply(links, function(x) is.character(x) && length(x) == 1,
                        logical(1))]
  do.call(brmsfamily, c(list(family = unname(hurdle_mu_fams[[tag]])), links))
}

#' Conditional mean of the positive part of a count distribution
#'
#' @param mu A numeric matrix of mean-parameter draws.
#' @param family Either \code{"hurdle_poisson"} or
#' \code{"hurdle_negbinomial"}.
#' @param shape A numeric matrix of negative-binomial shape draws, required for
#' \code{"hurdle_negbinomial"}.
#'
#' @return A numeric matrix with the same dimensions as \code{mu}.
#'
#' @noRd
hurdle_positive_mean <- function(mu, family, shape = NULL) {
  if (family %in% c("poisson", "hurdle_poisson")) {
    nonzero <- -expm1(-mu)
  } else if (family %in% c("negbinomial", "hurdle_negbinomial")) {
    if (is.null(shape)) {
      stop("Negative-binomial positive means require shape draws.",
           call. = FALSE)
    }
    nonzero <- -expm1(-shape * log1p(mu / shape))
  } else {
    return(mu)
  }
  out <- mu / nonzero
  out[nonzero == 0] <- 1
  out
}

#' Conditional variance of the positive part of a count distribution
#'
#' @inheritParams hurdle_positive_mean
#'
#' @return A numeric matrix with the same dimensions as \code{mu}.
#'
#' @noRd
hurdle_positive_variance <- function(mu, family, shape = NULL) {
  if (family %in% c("poisson", "hurdle_poisson")) {
    nonzero <- -expm1(-mu)
    second_moment <- mu + mu^2
  } else if (family %in% c("negbinomial", "hurdle_negbinomial")) {
    if (is.null(shape)) {
      stop("Negative-binomial positive variances require shape draws.",
           call. = FALSE)
    }
    nonzero <- -expm1(-shape * log1p(mu / shape))
    second_moment <- mu + mu^2 / shape + mu^2
  } else {
    stop("Positive-count variances require a count family.", call. = FALSE)
  }
  positive_mean <- hurdle_positive_mean(mu, family, shape)
  out <- second_moment / nonzero - positive_mean^2
  out[nonzero == 0] <- 0
  out
}

#' Whether a formula is the truncated positive block of a count hurdle
#'
#' @param formula A bayesnec formula.
#' @param family A family object.
#'
#' @return A logical value.
#'
#' @noRd
is_factorised_count_formula <- function(formula, family) {
  isTRUE(attr(formula, "bayesnec_internal_truncation")) &&
    family$family %in% c("poisson", "negbinomial")
}

#' Whether bayesnec computes a fit's expected response itself
#'
#' @inheritParams is_factorised_count_formula
#'
#' @details \code{TRUE} for a joint count hurdle and for the positive block
#' of a factorised one, whose expected response
#' \code{factorised_count_epred()} computes from the parameter draws. A
#' caller that otherwise takes the expected response from brms, such as
#' \code{fitted()} on the \code{brmsfit}, must test this first.
#'
#' @return A logical value.
#'
#' @noRd
computes_count_mean <- function(formula, family) {
  is_count_hurdle(family) || is_factorised_count_formula(formula, family)
}

#' Exact expected response of a count fit
#'
#' @param fit A fitted \code{brmsfit}.
#' @param formula The bayesnec formula used for the fit.
#' @param dpar,nlpar Optional parameter predictions passed to
#' \code{posterior_epred}.
#' @param ndraws,draw_ids Optional posterior draw selection passed to
#' \code{posterior_epred}.
#' @param ... Further arguments passed to \code{posterior_epred}.
#'
#' @return A numeric matrix of posterior draws. Any fit other than a joint
#' count hurdle or the positive block of a factorised one, and any call with
#' \code{dpar} or \code{nlpar}, returns \code{posterior_epred()} unchanged.
#'
#' @details The function computes the zero-truncated mean of the count from
#' the \code{mu} and \code{shape} draws, and multiplies it by \code{1 - hu}
#' for a joint count hurdle. For a truncated count, brms sums a grid that can
#' miss most of an overdispersed negative binomial tail. For a joint count
#' hurdle, brms's closed form returns \code{NaN} or \code{Inf} where \code{mu}
#' is near 0 and its denominator rounds to 0.
#'
#' @importFrom brms ndraws posterior_epred
#'
#' @noRd
factorised_count_epred <- function(fit, formula, dpar = NULL, nlpar = NULL,
                                   ndraws = NULL, draw_ids = NULL, ...) {
  if (!computes_count_mean(formula, fit$family) ||
      !is.null(dpar) || !is.null(nlpar)) {
    return(posterior_epred(
      fit, dpar = dpar, nlpar = nlpar, ndraws = ndraws,
      draw_ids = draw_ids, ...
    ))
  }
  # brms samples draw_ids inside each posterior prediction call when only
  # ndraws is supplied. Every block must use the same draws, or the mean
  # combines unrelated parameters.
  if (!is.null(ndraws) && is.null(draw_ids)) {
    draw_ids <- sample.int(ndraws(fit), ndraws)
    ndraws <- NULL
  }
  block <- function(dpar) {
    posterior_epred(fit, dpar = dpar, ndraws = ndraws, draw_ids = draw_ids,
                    ...)
  }
  family <- fit$family$family
  shape <- NULL
  if (family %in% c("negbinomial", "hurdle_negbinomial")) {
    shape <- block("shape")
  }
  out <- hurdle_positive_mean(block("mu"), family, shape)
  if (is_count_hurdle(fit$family)) {
    out <- out * (1 - block(hurdle_dpar(fit$family)))
  }
  out
}

#' Posterior draws for one block of a joint hurdle fit
#'
#' @param object A \code{bayesnecfit} containing a joint hurdle family.
#' @param newdata A prediction data frame.
#' @param dpar The requested parameter block, or \code{NULL} for the combined
#' endpoint.
#' @param draw_ids Optional posterior draw positions.
#'
#' @return A numeric matrix of posterior draws.
#'
#' @importFrom brms posterior_epred
#'
#' @noRd
joint_hurdle_epred <- function(object, newdata, dpar = NULL,
                               re_formula = NA, draw_ids = NULL) {
  if (is.null(dpar)) {
    return(estimator_epred(object, newdata = newdata,
                           re_formula = re_formula, draw_ids = draw_ids))
  }
  family <- object$fit$family
  if (!is_hurdle_family(family)) {
    stop("The \"dpar\" argument is only valid for hurdle families.",
         call. = FALSE)
  }
  dpar <- match.arg(dpar, c("mu", hurdle_dpar(family)))
  out <- estimator_epred(
    object, newdata = newdata, re_formula = re_formula, dpar = dpar,
    draw_ids = draw_ids
  )
  if (dpar != "mu") {
    return(1 - out)
  }
  if (family$family == "hurdle_negbinomial") {
    shape <- estimator_epred(
      object, newdata = newdata, re_formula = re_formula, dpar = "shape",
      draw_ids = draw_ids
    )
    return(hurdle_positive_mean(out, family$family, shape))
  }
  hurdle_positive_mean(out, family$family)
}

#' Posterior draws of a fit, or of one block of a joint hurdle fit, from its
#' parts
#'
#' @param fit A \code{\link[brms]{brmsfit}}.
#' @param formula Its \code{\link{bayesnecformula}}.
#' @param newdata A prediction data frame.
#' @param re_formula Passed to \code{\link[brms]{posterior_epred}}.
#' @param dpar \code{NULL} for the expected response, or a block, as
#' \code{joint_hurdle_epred()} takes it.
#' @param draw_ids Optional posterior draw positions.
#'
#' @return A numeric matrix of posterior draws.
#'
#' @noRd
block_epred <- function(fit, formula, newdata, re_formula = NA, dpar = NULL,
                        draw_ids = NULL) {
  # brms returns the draws of a draw_ids call in increasing order. Ask in that
  # order, then put row k back at draw_ids[k].
  ord <- if (!is.null(draw_ids)) order(draw_ids)
  ids <- if (!is.null(ord)) draw_ids[ord]
  out <- if (is.null(dpar)) {
    factorised_count_epred(fit, formula, newdata = newdata,
                           re_formula = re_formula, draw_ids = ids)
  } else {
    object <- allot_class(list(fit = fit, bayesnecformula = formula),
                          c("bayesnecfit", "bnecfit"))
    joint_hurdle_epred(object, newdata, dpar, re_formula = re_formula,
                       draw_ids = ids)
  }
  if (!is.null(ord)) out[ord, ] <- out
  out
}

#' Build the zero-probability sub-model for a bayesnec equation
#'
#' Derives the second block from an existing bayesnec equation. Every
#' non-linear parameter takes the block's prefix and the right-hand side is
#' wrapped as \code{1 - (...)}. The curve then models the probability of a
#' *non*-zero, which declines with the predictor like every bayesnec equation,
#' while the block itself, the probability of a zero, increases.
#'
#' @param model A \code{\link[base]{character}} string naming a bayesnec model.
#' @param dpar The second block's name, "hu" or "zi".
#' @param rhs An earlier expression to match against a saved fit.
#'
#' @return A \code{\link[base]{list}} with elements \code{nlf} (the block's
#' formula), \code{lf} (the parameter formula) and \code{pars}.
#'
#' @importFrom stats as.formula
#'
#' @noRd
make_hu_block <- function(model, dpar, rhs = NULL) {
  bf_obj <- get(paste0("bf_", model))
  pars <- names(bf_obj$pforms)
  if (is.null(rhs)) rhs <- deparse1(bf_obj$formula[[3]])
  # Longest name first, so that "top" inside an already-substituted "hutop" is
  # never rewritten a second time. Word boundaries alone are not enough,
  # because bayesnec parameter names are substrings of one another (bot/top).
  for (p in pars[order(nchar(pars), decreasing = TRUE)]) {
    rhs <- gsub(paste0("(?<![[:alnum:]_])", p, "(?![[:alnum:]_])"),
                paste0(dpar, p), rhs, perl = TRUE)
  }
  list(nlf = as.formula(paste0(dpar, " ~ 1 - (", rhs, ")")),
       lf = as.formula(paste0(paste0(dpar, pars, collapse = " + "), " ~ 1")),
       pars = paste0(dpar, pars))
}

# Match the fitted expressions, since several equations share parameters.
# Saved fits retain the formula in use when they were sampled.
match_hu_models <- function(forms, x_var, dpar) {
  target <- vapply(forms, function(form) {
    if (length(form) < 3L) NA_character_ else deparse1(form[[3]])
  }, character(1))
  out <- rep(NA_character_, length(target))
  match_rhs <- function(model, rhs = NULL) {
    block <- make_hu_block(model, dpar, rhs)
    substitute_x_in_formula(x_var, deparse1(block$nlf[[3]]))
  }
  for (model in mod_groups$all) {
    out[which(target == match_rhs(model))] <- model
    if (!anyNA(out)) return(out)
  }
  legacy <- c(
    ecx4param = "top + (bot - top)/(1 + exp((ec50 - x) * exp(beta)))",
    ecxll3 = "0 + (top - 0)/(1 + exp(exp(beta) * (x - ec50)))",
    ecxll4 = "bot + (top - bot)/(1 + exp(exp(beta) * (x - ec50)))",
    ecxll5 = "bot + (top - bot) * exp(-exp(f) * log1p(exp(exp(beta) * (x - ec50))))",
    ecxll5 = "bot + (top - bot)/(1 + exp(exp(beta) * (x - ec50)))^exp(f)",
    ecxwb1 = "bot + (top - bot) * exp(-exp(exp(beta) * (x - ec50)))",
    ecxwb1p3 = "0 + (top - 0) * exp(-exp(exp(beta) * (x - ec50)))",
    ecxwb2 = "bot + (top - bot) * (1 - exp(-exp(-exp(beta) * (x - ec50))))",
    ecxwb2p3 = "0 + (top - 0) * (1 - exp(-exp(-exp(beta) * (x - ec50))))",
    ecxwb1 = "bot + (top - bot) * (1 - inv_cloglog(exp(beta) * (x - ec50)))",
    ecxwb1p3 = "0 + (top - 0) * (1 - inv_cloglog(exp(beta) * (x - ec50)))",
    ecxwb2 = "bot + (top - bot) * inv_cloglog(-exp(beta) * (x - ec50))",
    ecxwb2p3 = "0 + (top - 0) * inv_cloglog(-exp(beta) * (x - ec50))",
    ecxhormebc4 = "0 + (top - 0 + exp(slope) * x)/(1 + exp(exp(beta) * (x - ec50)))",
    ecxhormebc5 = "bot + (top - bot + exp(slope) * x)/(1 + exp(exp(beta) * (x - ec50)))"
  )
  # Several stored expressions can refer to the same equation.
  for (i in seq_along(legacy)) {
    model <- names(legacy)[i]
    out[which(target == match_rhs(model, legacy[[i]]))] <- model
    if (!anyNA(out)) break
  }
  out
}

#' Append the zero-probability block to a brms formula
#'
#' @param brms_bf An object of class \code{\link[brms]{brmsformula}}.
#' @param model A \code{\link[base]{character}} string naming a bayesnec model.
#' @param x_var The predictor column name, substituted for the generic "x".
#' @param dpar The second block's name, "hu" or "zi".
#'
#' @return An object of class \code{\link[brms]{brmsformula}}.
#'
#' @importFrom brms nlf lf
#' @importFrom stats as.formula
#'
#' @noRd
add_hu_block <- function(brms_bf, model, x_var, dpar) {
  hb <- make_hu_block(model, dpar)
  brms_bf + nlf(hu_block_formula(model, x_var, dpar)) + lf(hb$lf)
}

#' The zero-probability block's formula, written on the predictor column
#'
#' @inheritParams add_hu_block
#'
#' @return A \code{\link[stats]{formula}}, \code{dpar} on the left.
#'
#' @importFrom stats as.formula
#'
#' @noRd
hu_block_formula <- function(model, x_var, dpar) {
  hb <- make_hu_block(model, dpar)
  rhs <- substitute_x_in_formula(x_var, deparse1(hb$nlf[[3]]))
  as.formula(paste0(dpar, " ~ ", rhs))
}

#' Proportion of non-zero responses at each unique predictor value
#'
#' Used to prime the second block's initial-value search: the sub-model is
#' written as \code{1 - <non-zero probability>}, so the curve being initialised
#' is that probability.
#'
#' @param predictor A \code{\link[base]{numeric}} vector.
#' @param response A \code{\link[base]{numeric}} vector; zero denotes the
#' hurdle, for example, an individual that did not survive.
#'
#' @return A \code{\link[base]{list}} with elements \code{x} and \code{y}.
#'
#' @noRd
survival_by_x <- function(predictor, response) {
  ux <- sort(unique(predictor))
  p <- vapply(ux, function(z) mean(response[predictor == z] > 0), numeric(1))
  # Keep proportions inside (0, 1) for priors and initial values, as
  # response_link_scale() does. boundary_inset() derives a separate inset
  # for the initial-curve band from these clamped values.
  eps <- 1 / (2 * length(response))
  list(x = ux, y = pmin(pmax(p, eps), 1 - eps))
}

#' Split a two-block response into its two component views
#'
#' @param predictor A \code{\link[base]{numeric}} vector.
#' @param response A \code{\link[base]{numeric}} vector.
#'
#' @return A \code{\link[base]{list}} with a \code{mu} element (predictor and
#' response restricted to non-zeros) and a \code{hu} element (unique predictor
#' values and the proportion non-zero at each).
#'
#' @noRd
split_hurdle_response <- function(predictor, response) {
  keep <- response > 0
  list(mu = list(x = predictor[keep], y = response[keep]),
       hu = survival_by_x(predictor, response))
}
