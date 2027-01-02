# Use minimal structural mocks for selection and formula checks. Tests that
# need posterior draws use the cached fitted fixtures below.

mock_manec <- function(models, weights) {
  mod_stats <- data.frame(model = models, wi = weights,
                          row.names = models)
  structure(list(mod_fits = stats::setNames(vector("list", length(models)),
                                            models),
                 success_models = models, mod_stats = mod_stats,
                 ne_type = "N(S)EC"),
            class = c("bayesmanecfit", "bnecfit"))
}

mock_crossed <- function() {
  structure(list(growth = mock_manec(c("nec3param", "ecx4param"),
                                     c(0.3, 0.7)),
                 survival = mock_manec(c("nec3param", "ecx4param"),
                                       c(0.8, 0.2)),
                 data = data.frame(x = 1:4, y = c(2, 1, 0, 0)),
                 formula = bnf(y ~ crf(x, c("nec3param", "ecx4param"))),
                 y_var = "y", n_exposed = 4L, n_dead = 2L),
            class = c("bayesnechurdlefit", "bnecfit"))
}

test_that("crossed_weights is the outer product of the component weights", {
  w <- crossed_weights(mock_crossed())
  expect_equal(dim(w), c(2L, 2L))
  expect_equal(rownames(w), c("nec3param", "ecx4param"))
  expect_equal(sum(w), 1)
  expect_equal(unname(w["ecx4param", "nec3param"]), 0.7 * 0.8)
})

test_that("best_crossed returns the highest weighted pair", {
  best <- best_crossed(mock_crossed())
  expect_equal(best$growth, "ecx4param")
  expect_equal(best$survival, "nec3param")
  expect_equal(best$weight, 0.7 * 0.8)
})

test_that("a stacked hurdle fit takes each block's top equation", {
  o <- mock_crossed()
  attr(o$growth$mod_stats$wi, "method") <- "stacking"
  attr(o$survival$mod_stats$wi, "method") <- "stacking"
  expect_error(crossed_weights(o), "pseudo-BMA weights only")
  best <- best_crossed(o)
  expect_equal(best$growth, "ecx4param")
  expect_equal(best$survival, "nec3param")
  expect_identical(best$weight, NA_real_)
})

test_that("best_crossed handles a single-model component", {
  o <- mock_crossed()
  o$survival <- structure(list(model = "nec4param", ne_type = "NEC"),
                          class = c("bayesnecfit", "bnecfit"))
  best <- best_crossed(o)
  expect_equal(best$growth, "ecx4param")
  expect_equal(best$survival, "nec4param")
  expect_equal(best$weight, 0.7)
})

test_that("crossed_weights and refit_joint reject the wrong class", {
  expect_error(crossed_weights(1:3), "class bayesnechurdlefit")
  expect_error(refit_joint(1:3), "class bayesnechurdlefit")
  # The generic accepts two classes, so the refusal has to name both: a user
  # who reached it from a grouped fit is told nothing by the hurdle class
  # alone.
  expect_error(refit_joint(1:3), "bayesnecgroupfit")
  expect_error(refit_joint(manec_example), "bayesnecgroupfit")
})

test_that("refit_joint errors where there is no two-block family", {
  o <- mock_crossed()
  # a growth component fitted with a family that has no hurdle counterpart
  o$growth <- structure(
    list(model = "nec3param", ne_type = "NEC",
         fit = structure(list(family = gaussian()), class = "brmsfit")),
    class = c("bayesnecfit", "bnecfit")
  )
  expect_error(refit_joint(o), "no two-block family")
})

# A crossed mock whose growth component was fitted with `growth_family`, on
# nec_data with the responses above x = 1.8 recorded as zeros. refit_joint()
# reads the family off the first stored growth fit and nothing else from it.
mock_disp_crossed <- function(formula, growth_family, scale = 1) {
  o <- mock_crossed()
  d <- nec_data[, c("x", "y")]
  d$y[d$x > 1.8] <- 0
  d$y <- d$y * scale
  o$data <- d
  o$formula <- bnf(formula)
  o$growth$mod_fits[[1]] <- list(
    fit = structure(list(family = validate_family(growth_family)),
                    class = "brmsfit")
  )
  o
}

# Replaces bnec() inside refit_joint() and records what it was given, so the
# joint model can be built without being fitted.
capture_joint_call <- function(env = parent.frame()) {
  captured <- new.env()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      captured$formula <- formula
      captured$data <- data
      captured$family <- family
      captured$dots <- list(...)
      invisible(NULL)
    },
    .package = "bayesnec", .env = env
  )
  captured
}

test_that("a joint hurdle refit keeps the growth links", {
  o <- mock_disp_crossed(y ~ crf(x, "ecx4param"), "Beta")
  o$growth$mod_fits[[1]]$fit$family <- brms::Beta(
    link = "logit", link_phi = "identity"
  )
  captured <- capture_joint_call()
  suppressMessages(refit_joint(o))
  expect_identical(captured$family$family, "zero_inflated_beta")
  expect_identical(captured$family$link, "logit")
  expect_identical(captured$family$link_phi, "identity")
  expect_identical(captured$family$link_zi, "identity")
  expect_error(refit_joint(o, fact = TRUE), "`factorise` is an argument")
})

test_that("a supplied hurdle formula selects each block by its declaration", {
  o <- mock_disp_crossed(y ~ crf(x, c("nec3param", "ecx4param")), "Gamma")
  captured <- capture_joint_call()
  suppressMessages(refit_joint(
    o, formula = y ~ crf(x, "nec3param", survival = "ecx4param")
  ))
  expect_identical(bayesnec:::get_model_from_formula(captured$formula),
                   "nec3param")
  expect_identical(bayesnec:::get_survival_from_formula(captured$formula),
                   "ecx4param")
  suppressMessages(refit_joint(
    o, formula = y ~ crf(x, c("nec3param", "ecx4param"),
                         survival = c("nec3param", "ecx4param"))
  ))
  expect_identical(bayesnec:::get_model_from_formula(captured$formula),
                   "ecx4param")
  expect_identical(bayesnec:::get_survival_from_formula(captured$formula),
                   "nec3param")
})

test_that("named equations retain the block names for joint priors", {
  o <- mock_disp_crossed(y ~ crf(x, "ecx4param"), "Gamma")
  captured <- capture_joint_call()
  suppressMessages(refit_joint(
    o, formula = y ~ crf(x, c(a = "ecx4param"), survival = c(b = "ecxll5")),
    prior_type = "regularizing"
  ))
  expect_identical(captured$dots$.bayesnec_joint_source$models,
                   c(growth = "ecx4param", survival = "ecxll5"))
})

test_that("the joint refit of a stacked hurdle fit names no crossed weight", {
  o <- mock_disp_crossed(y ~ crf(x, c("nec3param", "ecx4param")), "Gamma")
  captured <- capture_joint_call()
  msgs <- capture_messages(refit_joint(o))
  expect_match(grep("Refitting jointly", msgs, value = TRUE),
               "(crossed weight 0.56)", fixed = TRUE)
  attr(o$growth$mod_stats$wi, "method") <- "stacking"
  attr(o$survival$mod_stats$wi, "method") <- "stacking"
  msgs <- capture_messages(refit_joint(o))
  expect_identical(bayesnec:::get_model_from_formula(captured$formula),
                   "ecx4param")
  expect_identical(bayesnec:::get_survival_from_formula(captured$formula),
                   "nec3param")
  msg <- grep("Refitting jointly", msgs, value = TRUE)
  expect_length(msg, 1L)
  expect_false(grepl("crossed weight", msg))
})

test_that("refit_joint() keeps hgl() in a hurdle refit", {
  o <- mock_disp_crossed(y ~ crf(x, "nec3param"), "Gamma")
  o$data$tank <- factor(rep(c("t1", "t2"), length.out = nrow(o$data)))
  captured <- capture_joint_call()
  suppressMessages(refit_joint(
    o, formula = y ~ crf(x, "nec3param") + hgl(tank)
  ))
  joint <- make_brmsformula(captured$formula, captured$data,
                            family = validate_family(captured$family))[[1]]
  expect_match(deparse1(joint$pforms$nec), "(1 | tank)", fixed = TRUE)
})

test_that("hurdle starts map growth and survival separately", {
  growth <- manec_example$mod_fits[["nec4param"]]$fit
  survival <- manec_example$mod_fits[["ecx4param"]]$fit
  growth$family <- validate_family("Gamma")
  old <- mock_crossed()
  old$growth <- structure(list(model = "nec4param", fit = growth),
                          class = c("bayesnecfit", "bnecfit"))
  old$survival <- structure(list(model = "ecx4param", fit = survival),
                            class = c("bayesnecfit", "bnecfit"))
  old$formula <- bnf(y ~ crf(x, "nec4param", survival = "ecx4param"))
  old$data <- nec_data[, c("x", "y")]
  old$data$y[old$data$x > 2.5] <- 0
  captured <- capture_joint_call()
  suppressMessages(refit_joint(old))
  source <- captured$dots$.bayesnec_joint_source
  expect_identical(source$route, "hurdle")
  expect_identical(source$fits$growth, growth)
  expect_identical(source$fits$survival, survival)
  for (tag in c("hurdle_gamma", "zero_inflated_beta")) {
    family <- validate_family(tag)
    formula <- make_brmsformula(captured$formula, captured$data,
                                family = family)[[1]]
    top <- paste0("b_", hurdle_dpar(family), "top")
    chain <- list(b_top = as.array(1))
    chain[[top]] <- as.array(1)
    mapped <- joint_start_values(rep(list(chain), 2), source, formula,
                                 captured$data, family, NULL, seed = 632)
    for (i in seq_along(mapped$init)) {
      draw <- mapped$record$chains[[i]]$draws
      expect_equal(as.numeric(mapped$init[[i]]$b_top),
                   brms::as_draws_df(growth)$b_top_Intercept[[draw[["growth"]]]])
      expect_equal(as.numeric(mapped$init[[i]][[top]]),
                   brms::as_draws_df(survival)$b_top_Intercept[[draw[["survival"]]]])
    }
  }
})

test_that("an inherited hurdle control still uses recorded priors", {
  o <- mock_disp_crossed(y ~ crf(x, "nec3param"), "Gamma")
  o$growth$mod_fits[[1]]$call_args <- list(x_control = 1)
  captured <- capture_joint_call()
  suppressMessages(refit_joint(o))
  expect_true(captured$dots$.bayesnec_joint_source$reuse_applied_prior)
})

test_that("a factorised censored survivor is marked for a joint likelihood", {
  o <- mock_disp_crossed(
    'y | cens(censor) ~ crf(x, c("nec3param", "ecx4param"))', "Gamma"
  )
  o$data$censor <- rep("none", nrow(o$data))
  survivor <- which(o$data$y > 0)[1]
  o$data$censor[survivor] <- "left"
  captured <- capture_joint_call()
  suppressMessages(refit_joint(o))
  expect_true(is.list(attr(captured$formula,
                           "bayesnec_survivor_cens")))
  expect_identical(captured$data, o$data)
  suppressMessages(refit_joint(
    o, formula = y ~ crf(x, "nec3param")
  ))
  expect_null(attr(captured$formula, "bayesnec_survivor_cens"))
})

test_that("a Beta joint refit with a censored survivor stops before fitting", {
  o <- mock_disp_crossed(
    'y | cens(censor) ~ crf(x, c("nec3param", "ecx4param"))', "Beta"
  )
  o$data$censor <- rep("none", nrow(o$data))
  survivor <- which(o$data$y > 0)[1]
  o$data$censor[survivor] <- "left"
  captured <- capture_joint_call()
  expect_error(refit_joint(o), "beta_lccdf\\(0\\)")
  expect_null(captured$formula)
  suppressMessages(refit_joint(o, formula = y ~ crf(x, "nec3param")))
  expect_null(attr(captured$formula, "bayesnec_survivor_cens"))
  o$data$censor[survivor] <- "right"
  suppressMessages(refit_joint(o))
  expect_null(attr(captured$formula, "bayesnec_survivor_cens"))
})

test_that("refit_joint includes the growth component's disp() term (#410)", {
  cases <- list(
    list(family = "Gamma", scale = 10, joint = "hurdle_gamma", dpar = "shape",
         disp = 'disp("power")'),
    list(family = "Beta", scale = 1, joint = "zero_inflated_beta",
         dpar = "phi", disp = 'disp("twosided")')
  )
  for (cs in cases) {
    f <- paste0('y ~ crf(x, c("nec3param", "ecx4param")) + ', cs$disp)
    o <- mock_disp_crossed(f, cs$family, cs$scale)
    captured <- capture_joint_call()
    suppressMessages(refit_joint(o))
    expect_equal(captured$family$family, cs$joint)
    expect_false(is.null(bayesnec:::parse_disp_term(captured$formula)))
    # The joint model's dispersion sub-model is the one the growth component
    # is built with: same curve, same centring literal. ecx4param is the
    # growth equation best_crossed() picks from mock_crossed()'s weights.
    joint <- make_brmsformula(captured$formula, captured$data,
                              family = validate_family(cs$joint))[[1]]
    growth <- make_brmsformula(
      bnf(paste0('y ~ crf(x, "ecx4param") + ', cs$disp)),
      o$data[o$data$y > 0, ], family = validate_family(cs$family)
    )[[1]]
    expect_identical(deparse1(joint$pforms[[cs$dpar]][[3]]),
                     deparse1(growth$pforms[[cs$dpar]][[3]]))
  }
})

test_that("a formula passed to refit_joint replaces the held disp() term", {
  o <- mock_disp_crossed(
    'y ~ crf(x, c("nec3param", "ecx4param")) + disp("power")', "Gamma", 10
  )
  captured <- capture_joint_call()
  suppressMessages(refit_joint(o, formula = y ~ crf(x, "nec3param")))
  expect_null(bayesnec:::parse_disp_term(captured$formula))
})

test_that("refit_joint refuses a non-syntactic name before rebuilding (#398)", {
  # Check names before rebuilding crf() from text, which cannot retain
  # backticked column names.
  o <- mock_disp_crossed('y ~ crf(x, c("nec3param", "ecx4param"))', "Gamma",
                         10)
  captured <- capture_joint_call()
  expect_error(refit_joint(o, formula = y ~ crf(`odd x`, "nec3param")),
               "not syntactic R names.*odd x")
  expect_null(captured$formula)
})

test_that("refit_joint refuses a crf() predictor with a leading minus (#438)", {
  # Refuse before rebuilding crf(), calling bnec() or announcing a refit.
  o <- mock_disp_crossed('y ~ crf(x, c("nec3param", "ecx4param"))', "Gamma",
                         10)
  captured <- capture_joint_call()
  msgs <- character(0)
  err <- withCallingHandlers(
    tryCatch(refit_joint(o, formula = y ~ crf(-x, "nec3param")),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, "is written with a leading minus")
  # The same refusal applies to other top-level formula operators.
  err <- withCallingHandlers(
    tryCatch(refit_joint(o, formula = y ~ crf(x^2, "nec3param")),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, "has the formula operator ^ at its top level",
               fixed = TRUE)
  expect_false(any(grepl("Refitting jointly", msgs)))
  expect_null(captured$formula)
})

test_that("refit_joint refits a negative binomial growth disp() jointly (#410)",
          {
  # The joint model takes the growth component's variance function and
  # centring literal.
  d_counts <- function(o) {
    o$data$y <- as.integer(round(o$data$y * 20))
    o
  }
  o <- d_counts(mock_disp_crossed(
    'y ~ crf(x, c("nec3param", "ecx4param")) + disp("power")', "negbinomial"
  ))
  captured <- capture_joint_call()
  suppressMessages(refit_joint(o))
  expect_equal(captured$family$family, "hurdle_negbinomial")
  expect_equal(bayesnec:::parse_disp_term(captured$formula),
               list(route = "B", value = "power"))
  joint <- make_brmsformula(captured$formula, captured$data,
                            family = validate_family("hurdle_negbinomial"))[[1]]
  growth <- make_brmsformula(
    bnf('y ~ crf(x, "ecx4param") + disp("power")'),
    o$data[o$data$y > 0, ], family = validate_family("negbinomial")
  )[[1]]
  expect_identical(deparse1(joint$pforms$shape[[3]]),
                   deparse1(growth$pforms$shape[[3]]))
})

test_that("refit_joint refuses a disp(~z) column on hurdle_negbinomial up front", {
  # Only a supplied formula can hold the column, because bnec(factorise =
  # TRUE) refuses it on a held one.
  o <- mock_disp_crossed('y ~ crf(x, c("nec3param", "ecx4param"))',
                         "negbinomial")
  o$data$y <- as.integer(round(o$data$y * 20))
  o$data$z <- factor(rep(c("a", "b"), length.out = nrow(o$data)))
  captured <- capture_joint_call()
  msgs <- character(0)
  err <- withCallingHandlers(
    tryCatch(refit_joint(o, formula = y ~ crf(x, "nec3param") + disp(~z)),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, paste0("\"z\" cannot be fitted on the two-block family",
                           " hurdle_negbinomial.*`formula`"))
  expect_false(any(grepl("Refitting jointly", msgs)))
  expect_null(captured$formula)
  # a term on the predictor reaches bnec()
  suppressMessages(refit_joint(o, formula = y ~ crf(x, "nec3param") + disp(~x)))
  expect_equal(captured$family$family, "hurdle_negbinomial")
  expect_equal(bayesnec:::parse_disp_term(captured$formula)$route, "A")
})

# Use mocks for checks made before compilation. The missing response stops
# fit_bayesnec() at its model frame; posterior tests share a fitted fixture.

mock_group_fit <- function(weights) {
  fits <- lapply(weights, function(w) mock_manec(names(w), unname(w)))
  structure(
    list(fits = fits, group_var = "site", levels = names(weights),
         formula = bnf(y ~ crf(x, c("nec3param", "nec4param", "ecx4param"))),
         data = data.frame(x = c(1, 2, 3, 4), site = c("a", "a", "b", "b"),
                           stringsAsFactors = FALSE),
         family = gaussian(), n = c(2L, 2L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
}

test_that("a new equation respects the bound with one supplied site prior", {
  g <- mock_group_fit(list(a = c(ecxll4 = 1), b = c(ecxll4 = 1)))
  d <- expand.grid(site = c("a", "b"), x = (0:5) * 1e4, batch = 1:3)
  d$y <- ifelse(d$site == "a", 2, 20) / (1 + d$x / 1e4)
  g$data <- d
  g$formula <- bnf(y ~ crf(x, "ecxll4", by = site))
  supplied <- prior_string("normal(0, 5)", nlpar = "beta", coef = "sitea")
  sent <- NULL
  local_mocked_bindings(
    brm = function(..., init, prior) {
      sent <<- list(init = init, prior = as.data.frame(prior))
      stop("sampler reached")
    },
    .package = "bayesnec"
  )
  expect_error(suppressWarnings(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param"), prior_type = "regularizing",
    prior = supplied, seed = 706, chains = 4
  ))), "sampler reached")
  ub <- with(sent$prior, as.numeric(ub[nlpar == "beta" & !nzchar(coef)]))
  starts <- unlist(lapply(sent$init, function(chain) chain$b_beta))
  expect_equal(ub, log(log(9) / 1e3))
  expect_length(starts, 8)
  expect_true(all(starts < ub))

  # A supplied bound alone leaves both site distributions to the defaults.
  bound <- prior_string("", nlpar = "beta", ub = -7)
  expect_error(suppressWarnings(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param"), prior_type = "regularizing",
    prior = bound, seed = 706, chains = 4
  ))), "sampler reached")
  beta <- sent$prior[sent$prior$nlpar == "beta", ]
  expect_identical(beta$prior[nzchar(beta$coef)], rep("normal(0, 5)", 2))
  expect_equal(as.numeric(beta$ub[!nzchar(beta$coef)]), -7)
  starts <- unlist(lapply(sent$init, function(chain) chain$b_beta))
  expect_length(starts, 8)
  expect_true(all(starts < -7))
})

test_that("a joint formula keeps the fitted response and predictor", {
  grouped <- mock_group_fit(list(a = c(nec3param = 1),
                                 b = c(nec3param = 1)))
  hurdle <- mock_crossed()
  for (object in list(grouped, hurdle)) {
    messages <- character(0)
    for (formula in list(y ~ crf(log(x), "nec3param"),
                         other_y ~ crf(x, "nec3param"))) {
      err <- withCallingHandlers(
        tryCatch(refit_joint(object, formula = formula),
                 error = conditionMessage),
        message = function(m) {
          messages <<- c(messages, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
      expect_match(err, "Fit the grouped or hurdle model again on the new scale",
                   fixed = TRUE)
      if (identical(formula[[2]], quote(other_y))) {
        expect_match(err, "response from `y` to `other_y`", fixed = TRUE)
      } else {
        expect_match(err, "predictor from `x` to `log(x)`", fixed = TRUE)
      }
    }
    expect_length(messages, 0L)
  }
  expect_error(refit_joint(grouped, formula = y ~ 1),
               "must contain one crf() term", fixed = TRUE)
  expect_error(refit_joint(hurdle, formula = y ~ 1),
               "must contain one crf() term", fixed = TRUE)
})

# nec4param sums to 0.8 of the 2 available and nec3param to 0.7, so nothing
# holds half, and the two levels favour different equations.
spread_group_fit <- function() {
  mock_group_fit(list(
    a = c(nec3param = 0.4, nec4param = 0.35, ecx4param = 0.25),
    b = c(nec4param = 0.45, nec3param = 0.3, ecx4param = 0.25)
  ))
}

test_that("the summed weight adds over levels, a dropped equation as zero", {
  g <- mock_group_fit(list(a = c(nec3param = 0.6, nec4param = 0.4),
                           b = c(nec4param = 0.7, ecx4param = 0.3)))
  w <- joint_equation_weights(g)
  expect_equal(names(w)[1], "nec4param")
  expect_equal(unname(w[["nec4param"]]), 1.1)
  expect_equal(unname(w[["nec3param"]]), 0.6)
  expect_equal(unname(w[["ecx4param"]]), 0.3)
})

test_that("each level is fitted the equation its own weights favour", {
  # Choose an equation per level; a summed-weight winner can impose a form
  # that an individual level rejects.
  g <- spread_group_fit()
  expect_equal(joint_level_equations(g),
               c(a = "nec3param", b = "nec4param"))
  msg <- paste(capture_messages(try(refit_joint(g), silent = TRUE)),
               collapse = "")
  expect_match(msg, "composing nec3param at \"a\", nec4param at \"b\"")
  expect_match(msg, "each level with its own curve parameters")
})

test_that("one equation in crf() is fitted at every level", {
  g <- spread_group_fit()
  msg <- paste(
    capture_messages(try(refit_joint(g, formula = y ~ crf(x, "ecx4param")),
                         silent = TRUE)),
    collapse = ""
  )
  expect_match(msg, "Refitting jointly as one ecx4param model")
  expect_false(grepl("composing", msg))
  expect_error(refit_joint(g, model = "nec3param"),
               "Name the equation in crf()")
  expect_error(refit_joint(g, mod = "nec3param"),
               "Name the equation in crf() in `formula` instead of passing `model`",
               fixed = TRUE)
  msg <- paste(capture_messages(try(refit_joint(
    g, formula = y ~ crf(x, c("nec3param", "nec4param"))
  ), silent = TRUE)), collapse = "")
  expect_match(msg, "composing nec3param at \"a\", nec4param at \"b\"")
})

test_that("levels that agree take the dummy-coded form, not a composition", {
  # When every level favours one equation, use the ordinary shared-equation
  # route and name that equation in the message.
  g <- mock_group_fit(list(a = c(nec3param = 0.6, nec4param = 0.4),
                           b = c(nec3param = 0.8, nec4param = 0.2)))
  msg <- paste(capture_messages(try(refit_joint(g), silent = TRUE)),
               collapse = "")
  expect_match(msg, "Refitting jointly as one nec3param model")
  expect_false(grepl("composing", msg))
})

test_that("a composed refit accepts tagged priors but refuses init", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  captured <- new.env()
  local_mocked_bindings(
    fit_bayesnec = function(formula, data, model, brm_args, ...) {
      captured$brm_args <- brm_args
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  tagged <- brms::prior(normal(0, 1), nlpar = "topaLv1")
  expect_error(suppressMessages(refit_joint(g, prior = tagged)), "fit reached")
  expect_identical(captured$brm_args$prior, tagged)
  expect_error(refit_joint(g, init = list(list(b_top = 0.5))),
               "cannot be supplied where the levels favour different")
  # A direct init can still name the coefficients of a single equation.
  expect_false(grepl("cannot be supplied", paste(capture_messages(try(
    refit_joint(g, formula = y ~ crf(x, "nec3param"),
                init = list(list(b_top = 0.5))),
    silent = TRUE)), collapse = "")))
})

# The record fit_bayesnec() stores on each equation, as bnec() would leave it
# for a call that passed the three prior arguments.
prior_record <- function(prior_type = "regularizing", asymptote_observed = FALSE,
                         predictor_scale = "concentration") {
  list(model_survival = NULL, control = NULL, seed = NULL,
       prior_type = prior_type, asymptote_observed = asymptote_observed,
       predictor_scale = predictor_scale, x_control = NULL, prior = NULL)
}

# Replaces fit_bayesnec() inside refit_joint() and records what it was given.
capture_joint_fit <- function(env = parent.frame()) {
  captured <- new.env()
  local_mocked_bindings(
    fit_bayesnec = function(formula, data, model, brm_args, ...) {
      captured$formula <- formula
      captured$data <- data
      captured$brm_args <- brm_args
      captured$dots <- list(...)
      stop("fit reached")
    },
    .package = "bayesnec", .env = env
  )
  captured
}

test_that("a composed refit shares an offset and a dispersion formula", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  g$data$tank <- rep(c("a", "b"), 2)
  captured <- capture_joint_fit()
  f <- y ~ crf(x, list(b = "nec4param", a = "nec3param"), by = site) +
    ogl(tank) + disp(~x)
  expect_error(suppressMessages(refit_joint(g, f, disp_by_level = FALSE)),
               "fit reached")
  expect_identical(unlist(captured$dots$level_spec$models),
                   c(a = "nec3param", b = "nec4param"))
  expect_false(captured$dots$level_spec$disp)
  expect_true(parse_group_terms(captured$formula, "nec3param")$ogl)
  expect_identical(parse_disp_term(captured$formula)$route, "A")
  expect_error(refit_joint(g, f), "already has a disp", fixed = TRUE)
  expect_error(refit_joint(g, y ~ crf(x, "nec3param") + ogl(site)),
               "the `by` column")
  g$formula <- bnf(y ~ crf(x, "nec3param") + pgl(tank))
  expect_error(refit_joint(g), "pgl()", fixed = TRUE)
})

test_that("a shared horizontal shift reads the source parameter by level", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  g$data$tank <- rep(c("a", "b"), 2)
  captured <- capture_joint_fit()
  f <- y ~ crf(x, list(a = "nec3param", b = "ecxll5"), by = site) +
    hgl(tank)
  expect_error(suppressMessages(refit_joint(g, f)), "fit reached")
  source <- captured$dots$joint_source
  expect_identical(joint_source_parameter(source, "nec", "a"), "nec")
  expect_identical(joint_source_parameter(source, "nec", "b"), "ec50")
  expect_identical(joint_source_parameter(source, "top", "b"), "top")
})

test_that("different equations need one prior with level-specific names", {
  d <- rbind(transform(nec_data, site = "a"), transform(nec_data, site = "b"))
  f <- y ~ crf(x, list(a = "nec3param", b = "ecxll5"), by = site)
  expect_error(make_brmsformula(f, transform(d, topaLv1 = 1), family = "beta"),
               "topaLv1")
  prior <- get_priors(f, d, family = "beta")
  expect_error(suppressMessages(bnec(f, d, family = "beta",
                                     prior = list(nec3param = prior))),
               "one brmsprior")
  local_mocked_bindings(brm = function(...) stop("sampler reached"),
                        .package = "bayesnec")
  expect_no_warning(expect_error(suppressMessages(
    bnec(f, d, family = "beta", prior = prior, chains = 1, seed = 17)
  ), "sampler reached"))
})

test_that("a supplied grouped formula fits its equation at every level", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  captured <- capture_joint_fit()
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "ecx4param")
  )), "fit reached")
  expect_identical(unlist(captured$dots$level_spec$models),
                   c(a = "ecx4param", b = "ecx4param"))
})

test_that("a grouped joint refit keeps the mean link with either dispersion", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  g$family <- brms::Beta(link = "logit")
  captured <- capture_joint_fit()
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param", by = site)
  )), "valid for a logit link")
  for (separate in c(TRUE, FALSE)) {
    expect_error(suppressMessages(refit_joint(
      g, formula = y ~ crf(x, "ecx4param", by = site), disp_by_level = separate
    )), "fit reached")
    expect_identical(captured$brm_args$family$link, "logit")
    expect_identical(captured$brm_args$family$link_phi,
                     if (separate) "identity" else "log")
  }
})

test_that("a grouped refit reads `by` only as the grouping column", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  captured <- capture_joint_fit()
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "ecx4param", by = site)
  )), "fit reached")
  expect_identical(unlist(captured$dots$level_spec$models),
                   c(a = "ecx4param", b = "ecx4param"))
  g$data$tank <- c("p", "q", "p", "q")
  expect_error(refit_joint(g, formula = y ~ crf(x, "ecx4param", by = tank)),
               "levels of this fit are those of \"site\"")
  expect_error(refit_joint(mock_crossed(),
                           formula = y ~ crf(x, "nec3param", by = site)),
               "A hurdle fit has no levels")
  expect_error(refit_joint(g, factorise = TRUE),
               "`factorise` is an argument of bnec()", fixed = TRUE)
})

test_that("refit_joint() keeps hgl() in a grouped refit", {
  g <- spread_group_fit()
  g$data$tank <- factor(c("t1", "t2", "t1", "t2"))
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  captured <- capture_joint_fit()
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param") + hgl(tank)
  )), "fit reached")
  joint <- make_brmsformula(captured$formula, captured$data,
                            family = captured$brm_args$family)[[1]]
  expect_match(deparse1(joint$pforms$nec), "(1 | tank)", fixed = TRUE)
})

test_that("a grouped joint refit builds its priors as the grouped fit did (#516)", {
  # Composed, then one equation at every level.
  for (g in list(spread_group_fit(),
                 mock_group_fit(list(a = c(nec3param = 0.6, nec4param = 0.4),
                                     b = c(nec3param = 0.8, nec4param = 0.2)))
  )) {
    g$data$y <- c(0.9, 0.8, 0.5, 0.3)
    captured <- capture_joint_fit()
    # A fit that records nothing takes bnec()'s defaults.
    expect_error(suppressMessages(refit_joint(g)), "fit reached")
    expect_identical(captured$dots$prior_type, "uninformative")
    expect_true(captured$dots$asymptote_observed)
    expect_identical(captured$dots$predictor_scale, "auto")
    # The record of the first level supplies them.
    g$fits[[1]]$mod_fits[[1]] <- list(call_args = prior_record())
    expect_error(suppressMessages(refit_joint(g)), "fit reached")
    expect_identical(captured$dots$prior_type, "regularizing")
    expect_false(captured$dots$asymptote_observed)
    expect_identical(captured$dots$predictor_scale, "concentration")
    # An argument supplied here replaces the record, and none reaches brm().
    expect_error(suppressMessages(
      refit_joint(g, asymptote_observed = TRUE, prior_type = "uninformative")
    ), "fit reached")
    expect_true(captured$dots$asymptote_observed)
    expect_identical(captured$dots$prior_type, "uninformative")
    expect_identical(captured$dots$predictor_scale, "concentration")
    expect_identical(names(captured$brm_args), "family")
  }
  # A `prior` for brm() is not read as `prior_type`.
  top_prior <- brms::prior(normal(0, 1), nlpar = "top")
  expect_error(suppressMessages(
    refit_joint(g, formula = y ~ crf(x, "nec3param"), prior = top_prior)
  ), "fit reached")
  expect_identical(captured$brm_args$prior, top_prior)
  expect_identical(captured$dots$prior_type, "regularizing")
  # Checked as bnec() checks them, before the refit is announced.
  g <- spread_group_fit()
  expect_error(refit_joint(g, asymptote_observed = NA), "asymptote_observed")
  expect_error(refit_joint(g, predictor_scale = "linear"), "should be one of")
})

test_that("a grouped joint refit checks a missing control despite partial priors", {
  g <- mock_group_fit(list(a = c(nec3param = 0.8, nec4param = 0.2),
                           b = c(nec3param = 0.8, nec4param = 0.2)))
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  for (i in seq_along(g$fits)) {
    rec <- prior_record(asymptote_observed = TRUE)
    rec$x_control <- 1
    g$fits[[i]]$mod_fits[[1]] <- list(call_args = rec)
  }
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("fit reached"),
    .package = "bayesnec"
  )
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param"),
    prior = brms::prior(normal(0, 1), nlpar = "bot")
  )), "Supply a prior for `top`")
  expect_error(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param"),
    prior = brms::prior(normal(0, 1), nlpar = "top")
  )), "fit reached")
})

test_that("control checks combine recorded priors and current overrides", {
  earlier <- prior_record(asymptote_observed = TRUE)
  earlier$x_control <- 0
  earlier$prior <- list(nec3param = brms::prior(normal(4, 1), nlpar = "top"))
  g <- mock_group_fit(list(a = c(nec3param = 1), b = c(nec3param = 1)))
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  for (i in seq_along(g$fits)) {
    g$fits[[i]]$mod_fits[[1]] <- list(call_args = earlier)
  }
  o <- mock_disp_crossed(y ~ crf(x, "nec3param"), "Gamma", scale = 10)
  o$data$x <- o$data$x + 1
  o$growth$mod_fits[[1]]$call_args <- earlier
  earlier$prior <- brms::prior(beta(4, 1), nlpar = "top", lb = 0, ub = 1)
  o$survival$mod_fits[[1]] <- list(call_args = earlier)
  prepared <- NULL
  build <- fit_bayesnec
  local_mocked_bindings(
    fit_bayesnec = function(..., prepare = NULL) {
      prepared <<- build(..., prepare = "priors")
      stop("priors ready")
    },
    .package = "bayesnec"
  )
  refit <- function(obj, prior = NULL) {
    suppressMessages(suppressWarnings(refit_joint(
      obj, formula = y ~ crf(x, "nec3param"), prior = prior
    )))
  }
  beta <- brms::prior(normal(1, 2), nlpar = "beta")
  for (p in list(NULL, beta)) {
    expect_error(refit(g, p), "priors ready")
    rows <- prepared$nlpar == "top" & nzchar(prepared$coef)
    expect_equal(prepared$prior[rows], rep("normal(4, 1)", 2))
    expect_error(refit(o, p), "priors ready")
    expect_identical(prepared$prior[prepared$nlpar == "top"], "normal(4, 1)")
    expect_identical(prepared$prior[prepared$nlpar == "hutop"], "beta(4, 1)")
  }
  o$survival$mod_fits[[1]]$call_args$prior <- NULL
  expect_error(refit(o, beta), "for survival. Supply a prior for `hutop`",
               fixed = TRUE)
  g$fits$b$mod_fits[[1]]$call_args$prior <- NULL
  expect_error(refit(g, beta), 'level "b".*Supply a prior for `top`')
})

test_that("a hurdle refit accepts the recorded bot on a log link", {
  o <- mock_disp_crossed(y ~ crf(x, c("nec3param", "ecx4param")), "Gamma",
                         scale = 10)
  rec <- prior_record()
  rec$prior <- list(ecx4param = brms::prior(normal(0, 1), nlpar = "bot"))
  o$growth$mod_fits[[1]]$fit$family <- Gamma(link = "log")
  o$growth$mod_fits[[1]]$call_args <- rec
  o$growth$mod_fits[[2]] <- o$growth$mod_fits[[1]]
  prepared <- NULL
  build <- fit_bayesnec
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      prepared <<- build(..., prepare = "priors")
      stop("priors ready")
    },
    .package = "bayesnec"
  )
  expect_error(suppressMessages(suppressWarnings(refit_joint(o))), "priors ready")
  expect_identical(prepared$prior[prepared$nlpar == "bot"], "normal(0, 1)")
  o$growth$mod_fits[[2]]$call_args$prior <- NULL
  expect_error(suppressMessages(refit_joint(o)), '"log" link', fixed = TRUE)
})

test_that("a hurdle joint refit builds its priors as the hurdle fit did (#516)", {
  o <- mock_disp_crossed(y ~ crf(x, c("nec3param", "ecx4param")), "Gamma",
                         scale = 10)
  seen <- new.env()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      seen$dots <- list(...)
      invisible(NULL)
    },
    .package = "bayesnec"
  )
  suppressMessages(refit_joint(o))
  expect_identical(seen$dots$prior_type, "uninformative")
  expect_true(seen$dots$asymptote_observed)
  expect_identical(seen$dots$predictor_scale, "auto")
  o$growth$mod_fits[[1]]$call_args <- prior_record()
  suppressMessages(refit_joint(o))
  expect_identical(seen$dots$prior_type, "regularizing")
  expect_false(seen$dots$asymptote_observed)
  expect_identical(seen$dots$predictor_scale, "concentration")
  suppressMessages(refit_joint(o, predictor_scale = "log"))
  expect_identical(seen$dots$predictor_scale, "log")
  # A `prior` for bnec() is not read as `prior_type`.
  top_prior <- brms::prior(normal(0, 1), nlpar = "top")
  suppressMessages(refit_joint(o, prior = top_prior))
  expect_identical(seen$dots$prior, top_prior)
  expect_identical(seen$dots$prior_type, "regularizing")
})

test_that("each refit_joint() method refuses the other's argument", {
  # Passed on to brm(), either argument fails only after sampling.
  o <- mock_disp_crossed(y ~ crf(x, c("nec3param", "ecx4param")), "Gamma")
  captured <- capture_joint_call()
  expect_error(refit_joint(o, disp_by_level = FALSE),
               paste0("`disp_by_level` applies to refit_joint() on a",
                      " bayesnecgroupfit, and this is a bayesnechurdlefit."),
               fixed = TRUE)
  expect_null(captured$formula)
  suppressMessages(refit_joint(o))
  expect_false(is.null(captured$formula))
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  reached <- capture_joint_fit()
  expect_error(refit_joint(g, model = "nec3param"),
               "Name the equation in crf()", fixed = TRUE)
  expect_error(refit_joint(g, model_s = "nec3param"),
               "Name the equation in crf() in `formula` instead of passing `model_survival`",
               fixed = TRUE)
  expect_null(reached$brm_args)
  expect_error(suppressMessages(refit_joint(g)), "fit reached")
})

test_that("fit_bayesnec() records the arguments that build the priors (#516)", {
  local_mocked_bindings(
    brm = function(...) structure(list(), class = "brmsfit"),
    are_chains_correct = function(...) TRUE,
    .package = "bayesnec"
  )
  d <- data.frame(x = nec_data$x, y = nec_data$y)
  out <- suppressWarnings(suppressMessages(fit_bayesnec(
    bnf(y ~ crf(x, "nec4param")), data = d, model = "nec4param",
    brm_args = list(family = validate_family("Beta"), chains = 1,
                    init = list(list())),
    prior_type = "regularizing", asymptote_observed = FALSE,
    predictor_scale = "concentration"
  )))
  expect_identical(out$call_args, prior_record())
})

test_that("a level tag is legal, unique, and independent of the level order", {
  # brms refuses a non-linear parameter name containing a dot or an underscore
  # (validate_par_formula), so the tag can use neither.
  tags <- level_par_tags(c("site 1", "site-1", "b"))
  expect_false(any(grepl("[._]", tags)))
  expect_equal(length(unique(tags)), 3L)
  # The two levels differing only in punctuation share a stem and are still
  # distinct, and an empty stem is given one.
  expect_true(all(grepl("^site1Lv", tags[1:2])))
  expect_equal(unname(level_par_tags("!!")), "levLv1")
  # The rank is taken over the sorted level set, so reordering the levels does
  # not rename a level's parameters.
  expect_equal(level_par_tags(c("b", "a"))[["a"]],
               level_par_tags(c("a", "b"))[["a"]])
  expect_error(brms::bf(y ~ top_a * x, top_a ~ 1, nl = TRUE),
               "dots or underscores")
})

composed_spec <- function(models = list(a = "nec3param", b = "ecxll5"),
                          disp = TRUE) {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  f <- bnf(y ~ crf(x, "nec3param"))
  cd <- compose_level_data(f, d, c("a", "b"), "site")
  spec <- list(group_var = "site", levels = c("a", "b"), models = models,
               composed = TRUE, disp = disp, tags = cd$tags, inds = cd$inds,
               x_ref = cd$x_ref, groups = cd$data$site,
               source_priors = list(a = NULL, b = NULL))
  list(data = cd$data, formula = f, spec = spec,
       family = validate_family("beta"))
}

test_that("the composed formula carries one equation per level", {
  cs <- composed_spec()
  bdat <- model.frame(cs$formula, data = cs$data)
  bff <- wrangle_model_formula("nec3param", cs$formula, bdat, cs$family,
                               level_spec = cs$spec)
  pars <- names(bff[[2]])
  expect_true(all(c("topaLv1", "betaaLv1", "necaLv1") %in% pars))
  expect_true(all(c("botbLv2", "topbLv2", "betabLv2", "ec50bLv2", "fbLv2") %in%
                    pars))
  # nec3param has no ec50 and ecxll5 has no nec, so a name from one level's
  # equation must not appear under the other's tag.
  expect_false("ec50aLv1" %in% pars)
  expect_false("necbLv2" %in% pars)
  mu <- deparse1(bff$formula[[3]])
  expect_match(mu, "bnecindaLv1 * (", fixed = TRUE)
  expect_match(mu, "bnecindbLv2 * (", fixed = TRUE)
  # The predictor is masked, not the result: on a row it does not own, a level
  # evaluates its equation at one of its own observed predictor values.
  expect_match(mu, "(1 - bnecindaLv1) * ", fixed = TRUE)
  expect_true(cs$spec$x_ref$a %in% cs$data$x)
  sc <- brms::stancode(bff, data = cs$data, family = cs$family)
  expect_match(sc, "b_topaLv1", fixed = TRUE)
  expect_match(sc, "b_fbLv2", fixed = TRUE)
})

test_that("three levels with colliding stems compose to a valid model", {
  # More than two levels, three different equations, and two level names that
  # differ only in punctuation, which is the case the rank in the tag exists
  # for. No sampling: what is asserted is the model brms is asked to build.
  levs <- c("site 1", "site-1", "b")
  d <- do.call(rbind, lapply(levs, function(l)
    transform(nec_data[, c("x", "y")], site = l)))
  d$site <- factor(d$site, levels = levs)
  f <- bnf(y ~ crf(x, "nec3param"))
  cd <- compose_level_data(f, d, levs, "site")
  spec <- list(group_var = "site", levels = levs,
               models = stats::setNames(
                 list("nec3param", "ecxll5", "nechormepwr01"), levs),
               composed = TRUE, disp = TRUE, tags = cd$tags, inds = cd$inds,
               x_ref = cd$x_ref, groups = cd$data$site,
               source_priors = stats::setNames(vector("list", 3), levs))
  fam <- validate_family("beta")
  bff <- wrangle_model_formula("nec3param", f, model.frame(f, data = cd$data),
                               fam, level_spec = spec)
  expect_equal(unname(unlist(cd$tags)),
               c("site1Lv2", "site1Lv3", "bLv1"))
  expect_true(all(c("necsite1Lv2", "fsite1Lv3", "slopebLv1") %in%
                    names(bff[[2]])))
  expect_length(unique(names(bff[[2]])), length(names(bff[[2]])))
  expect_match(brms::stancode(bff, data = cd$data, family = fam),
               "b_slopebLv1", fixed = TRUE)
  out <- suppressMessages(
    add_level_defaults(list(chains = 1, seed = 1), spec, fam, cd$data$y,
                       predictor = cd$data$x)
  )
  # Twelve curve parameters over the three equations, each with a prior row and
  # an initial value under its own level's tag.
  pr <- as.data.frame(out$prior)
  expect_length(pr$nlpar[nzchar(pr$nlpar)], 12L)
  expect_setequal(setdiff(names(out$init[[1]]), "b_phi"),
                  paste0("b_", pr$nlpar[nzchar(pr$nlpar)]))
})

test_that("a level that favours ecxflat composes with a curve (#485)", {
  # A grouped fit of a group holding ecxflat can favour it at one level. That
  # level then has top as its only curve parameter. No sampling.
  cs <- composed_spec(models = list(a = "nec3param", b = "ecxflat"))
  bdat <- model.frame(cs$formula, data = cs$data)
  bff <- wrangle_model_formula("nec3param", cs$formula, bdat, cs$family,
                               level_spec = cs$spec)
  pars <- names(bff[[2]])
  expect_setequal(pars[endsWith(pars, "bLv2")], "topbLv2")
  expect_true(all(c("topaLv1", "betaaLv1", "necaLv1") %in% pars))
  expect_match(deparse1(bff$formula[[3]]), "bnecindbLv2 * (topbLv2",
               fixed = TRUE)
  sc <- brms::stancode(bff, data = cs$data, family = cs$family)
  expect_match(sc, "b_topbLv2", fixed = TRUE)
  out <- suppressMessages(
    add_level_defaults(list(chains = 1, seed = 1), cs$spec, cs$family,
                       cs$data$y, predictor = cs$data$x)
  )
  pr <- as.data.frame(out$prior)
  expect_setequal(pr$nlpar[nzchar(pr$nlpar)],
                  c("topaLv1", "betaaLv1", "necaLv1", "topbLv2"))
  expect_setequal(setdiff(names(out$init[[1]]), "b_phi"),
                  paste0("b_", c("topaLv1", "betaaLv1", "necaLv1", "topbLv2")))
  # The refit fits ecxflat at the level whose weights favour it.
  g <- mock_group_fit(list(a = c(ecxflat = 0.6, nec3param = 0.4),
                           b = c(nec3param = 0.7, ecxflat = 0.3)))
  expect_equal(joint_level_equations(g), c(a = "ecxflat", b = "nec3param"))
  msg <- paste(capture_messages(try(refit_joint(g), silent = TRUE)),
               collapse = "")
  expect_match(msg, "composing ecxflat at \"a\", nec3param at \"b\"",
               fixed = TRUE)
})

test_that("an indicator column that would overwrite the data is refused", {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  d$bnecindaLv1 <- 1
  expect_error(compose_level_data(bnf(y ~ crf(x, "nec3param")), d,
                                  c("a", "b"), "site"),
               "which the data already")
})

test_that("a composed level takes its own equation's priors and inits", {
  cs <- composed_spec()
  cs$data$y[cs$data$site == "b"] <- cs$data$y[cs$data$site == "b"] / 2
  brm_args <- list(chains = 2, seed = 1)
  out <- suppressMessages(
    add_level_defaults(brm_args, cs$spec, cs$family, cs$data$y,
                       predictor = cs$data$x)
  )
  pr <- as.data.frame(out$prior)
  # Every parameter of each level's own equation has a row under that level's
  # tag, and no parameter of the other equation does.
  expect_setequal(pr$nlpar[nzchar(pr$nlpar)],
                  c("topaLv1", "betaaLv1", "necaLv1",
                    "botbLv2", "topbLv2", "betabLv2", "ec50bLv2", "fbLv2"))
  # And the bounds are the equation's own.
  expect_equal(pr$lb[pr$nlpar == "topaLv1"], "0")
  expect_equal(length(out$init), 2L)
  expect_setequal(names(out$init[[1]]),
                  c(paste0("b_", c("topaLv1", "betaaLv1", "necaLv1",
                                   "botbLv2", "topbLv2", "betabLv2",
                                   "ec50bLv2", "fbLv2")), "b_phi"))
  expect_equal(length(out$init[[1]]$b_phi), 2L)
})

test_that("a composed joint refit takes the declaration (#516)", {
  # The composed branch builds each equation's priors itself, so the
  # declaration has to reach it as well as add_brm_defaults().
  cs <- composed_spec()
  nec_ub <- function(declared) {
    out <- suppressMessages(
      add_level_defaults(list(chains = 1, seed = 1), cs$spec, cs$family,
                         cs$data$y, predictor = cs$data$x,
                         asymptote_observed = declared)
    )
    pr <- as.data.frame(out$prior)
    pr$ub[pr$nlpar == "necaLv1"]
  }
  expect_equal(as.numeric(nec_ub(TRUE)), max(cs$data$x))
  expect_true(is.na(nec_ub(FALSE)) || !nzchar(nec_ub(FALSE)))
})

joint_prior_fixture <- function() {
  d <- expand.grid(site = c("a", "b"), x = c(0.1, 0.2, 0.5, 1, 2),
                   replicate = 1:2)
  d$site <- factor(d$site, levels = c("a", "b"))
  d$x[d$site == "b"] <- 2 * d$x[d$site == "b"]
  d$y <- ifelse(d$site == "a", 2, 20) / (1 + d$x)
  family <- validate_family("Gamma")
  spec <- list(group_var = "site", levels = levels(d$site),
               models = list(a = "ecxll5", b = "ecxll5"),
               nlpars = names(bf_ecxll5[[2]]), composed = FALSE,
               disp = FALSE, groups = d$site,
               source_priors = list(a = NULL, b = NULL))
  pooled <- define_prior("ecxll5", family, d$x, d$y)
  list(data = d, family = family, spec = spec, pooled = pooled)
}

test_that("partial source priors use the joint fit's settings", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  top <- brms::prior(normal(9, 1), nlpar = "top")
  fixture$spec$source_priors$a <- top
  settings <- 'prior_type = "regularizing" and asymptote_observed = FALSE'
  expect_warning(
    per_level <- joint_level_priors(fixture$spec, fixture$family, d$x, d$y,
                                   "regularizing", FALSE, "auto", NULL, NULL),
    settings, fixed = TRUE
  )
  expect_identical(joint_curve_prior_row(per_level$a, "top")$prior, top$prior)
  a <- d$site == "a"
  expected <- define_prior("ecxll5", fixture$family, d$x[a], d$y[a],
                           prior_type = "regularizing", asymptote_observed = FALSE)
  expect_equal(joint_curve_prior_row(per_level$a, "ec50"),
               joint_curve_prior_row(expected, "ec50"), ignore_attr = TRUE)

  family <- validate_family("hurdle_gamma")
  d$y[d$x > 1] <- 0
  pooled <- define_prior("nec3param", family, d$x, d$y)
  source <- list(models = c(growth = "nec3param", survival = "nec3param"),
                 source_priors = list(growth = top))
  expect_warning(
    joint <- joint_hurdle_priors(pooled, source, family, d$x, d$y,
                                 "regularizing", FALSE, "auto", NULL, NULL,
                                 range(d$x)),
    settings, fixed = TRUE
  )
  expect_identical(joint_curve_prior_row(joint, "top")$prior, top$prior)
  expected <- define_prior("nec3param", fixture$family, d$x[d$y > 0],
                           d$y[d$y > 0], tested_range = range(d$x),
                           prior_type = "regularizing", asymptote_observed = FALSE)
  expect_equal(joint_curve_prior_row(joint, "nec"),
               joint_curve_prior_row(expected, "nec"), ignore_attr = TRUE)
})

test_that("a refit reports only defaults used alongside inherited priors", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  d$y[d$x > 1] <- 0
  top <- brms::prior(normal(44, 1), nlpar = "top")
  beta <- brms::prior(normal(1, 2), nlpar = "beta")
  source <- list(route = "hurdle",
                 models = c(growth = "nec3param", survival = "nec3param"),
                 source_priors = list(growth = top))
  result <- collect_warnings(add_brm_defaults(
    list(prior = beta, init = "random"), "nec3param",
    validate_family("hurdle_gamma"), d$x, d$y, FALSE, NULL,
    prior_type = "regularizing", joint_source = source
  ))
  expect_length(result$warnings, 2L)
  expect_match(result$warnings[1], "(growth) has no entry for nec.", fixed = TRUE)
  expect_match(result$warnings[2], "(survival) has no entry for hutop", fixed = TRUE)
  expect_identical(joint_curve_prior_row(result$value$prior, "top")$prior, top$prior)
  expect_identical(joint_curve_prior_row(result$value$prior, "beta")$prior, beta$prior)

  # Neither component has an observation at the stated control.
  supplied <- top + brms::prior(beta(5, 1), nlpar = "hutop", lb = 0, ub = 1)
  source$source_priors <- NULL
  result <- collect_warnings(add_brm_defaults(
    list(prior = supplied, init = "random"), "nec3param",
    validate_family("hurdle_gamma"), d$x, d$y, FALSE, NULL,
    prior_type = "regularizing", x_control = 0, joint_source = source
  ))
  expect_length(result$warnings, 2L)
  expect_false(any(grepl("top", result$warnings)))
  expect_identical(joint_curve_prior_row(result$value$prior, "hutop")$prior,
                   "beta(5, 1)")
})

test_that("a complete joint prior supersedes an incomplete recorded list", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  spec <- fixture$spec
  spec$source_priors$a <- list(nec3param = brms::prior(normal(1, 2), nlpar = "top"))
  current <- fixture$pooled
  current$prior[current$nlpar == "top"] <- "normal(37, 1)"
  spec$overrides <- joint_curve_overrides(current, spec)
  expect_silent(result <- add_brm_defaults(
    list(prior = current, init = "random"), "ecxll5", fixture$family, d$x, d$y,
    FALSE, NULL, level_spec = spec, prior_type = "regularizing"
  ))
  expect_identical(result$prior, current)
})

test_that("an omitted equation can still inherit priors in a joint refit", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  spec <- fixture$spec
  earlier <- fixture$pooled
  earlier$prior[earlier$nlpar == "top"] <- "normal(37, 1)"
  spec$source_priors <- list(a = earlier, b = earlier)
  other <- list(nec3param = brms::prior(normal(9, 1), nlpar = "top"))
  expect_message(result <- add_brm_defaults(
    list(prior = other, init = "random"), "ecxll5", fixture$family, d$x, d$y,
    FALSE, NULL, level_spec = spec, prior_type = "regularizing"
  ), 'without inherited priors.*prior_type = "regularizing"')
  top <- result$prior$nlpar == "top" & nzchar(result$prior$coef)
  expect_identical(result$prior$prior[top], rep("normal(37, 1)", 2))
})

test_that("a failed pooled default leaves no flat priors after rebuilding", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  build <- define_prior
  local_mocked_bindings(
    define_prior = function(model, family, predictor, ...) {
      if (length(predictor) == nrow(d)) stop("no pooled defaults")
      build(model, family, predictor, ...)
    },
    .package = "bayesnec"
  )
  top <- brms::prior(normal(9, 1), nlpar = "top")
  result <- collect_warnings(add_brm_defaults(
    list(prior = top, init = "random"), "ecxll5", fixture$family, d$x, d$y,
    FALSE, NULL, level_spec = fixture$spec
  ))
  expect_length(result$warnings, 0L)
  pr <- result$value$prior
  expect_setequal(pr$nlpar[nzchar(pr$prior)], fixture$spec$nlpars)
})

test_that("same-equation curves use the levels' own priors and union bounds", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  result <- add_level_defaults(
    list(prior = fixture$pooled, init = "random"), fixture$spec,
    fixture$family, d$y, predictor = d$x)
  pr <- as.data.frame(result$prior)
  for (level in fixture$spec$levels) {
    rows <- d$site == level
    own <- define_prior("ecxll5", fixture$family, d$x[rows], d$y[rows])
    for (name in fixture$spec$nlpars) {
      expected <- joint_curve_prior_row(own, name)$prior[[1]]
      actual <- pr$prior[pr$nlpar == name &
                           pr$coef == paste0("site", level)]
      expect_identical(actual, expected)
    }
  }
  own_a <- joint_curve_prior_row(
    define_prior("ecxll5", fixture$family, d$x[d$site == "a"],
                 d$y[d$site == "a"]), "ec50")
  own_b <- joint_curve_prior_row(
    define_prior("ecxll5", fixture$family, d$x[d$site == "b"],
                 d$y[d$site == "b"]), "ec50")
  bound <- pr[pr$nlpar == "ec50" & !nzchar(pr$coef), ]
  expect_equal(as.numeric(bound$lb), min(as.numeric(own_a$lb),
                                          as.numeric(own_b$lb)))
  expect_equal(as.numeric(bound$ub), max(as.numeric(own_a$ub),
                                          as.numeric(own_b$ub)))
  formula <- brms::bf(y ~ ec50, ec50 ~ 0 + site, nl = TRUE)
  code <- brms::make_stancode(formula, d, family = gaussian(),
                               prior = result$prior[pr$nlpar == "ec50", ])
  expect_match(code, "vector<lower=0.1,upper=4>[K_ec50] b_ec50",
               fixed = TRUE)
  expect_match(code, "lognormal_lpdf(b_ec50[1]", fixed = TRUE)
  expect_match(code, "lognormal_lpdf(b_ec50[2]", fixed = TRUE)
})

test_that("level defaults use the earlier checked response", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  a <- d$site == "a"
  fixture$spec$source_values <- list(
    a = list(predictor = d$x[a], response = d$y[a] / 3),
    b = list(predictor = d$x[!a], response = d$y[!a]))
  own <- define_prior("ecxll5", fixture$family, d$x[a], d$y[a] / 3)
  result <- joint_level_priors(fixture$spec, fixture$family, d$x, d$y,
                               "uninformative", TRUE, "auto", NULL, NULL)
  expect_identical(joint_curve_prior_row(result$a, "top")$prior,
                   joint_curve_prior_row(own, "top")$prior)
  pooled_slice <- define_prior("ecxll5", fixture$family, d$x[a], d$y[a])
  expect_false(identical(joint_curve_prior_row(result$a, "top")$prior,
                         joint_curve_prior_row(pooled_slice, "top")$prior))
})

test_that("composed curves keep their own bounds and supplied source priors", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  spec <- fixture$spec
  spec$models$b <- "nec4param"
  spec$composed <- TRUE
  spec$tags <- as.list(level_par_tags(spec$levels))
  spec$source_priors$a <- brms::prior(normal(9, 1), nlpar = "top")
  result <- suppressWarnings(add_level_defaults(
    list(prior = fixture$pooled, init = "random"), spec,
    fixture$family, d$y, predictor = d$x, init_supplied = TRUE))
  pr <- as.data.frame(result$prior)
  expect_identical(pr$prior[pr$nlpar == paste0("top", spec$tags$a)],
                   "normal(9, 1)")
  for (level in spec$levels) {
    rows <- d$site == level
    model <- spec$models[[level]]
    own <- define_prior(model, fixture$family, d$x[rows], d$y[rows])
    name <- if (level == "a") "ec50" else "nec"
    expected <- joint_curve_prior_row(own, name)
    actual <- pr[pr$nlpar == paste0(name, spec$tags[[level]]), ]
    expect_identical(actual$prior, expected$prior)
    expect_equal(as.numeric(actual$lb), as.numeric(expected$lb))
    expect_equal(as.numeric(actual$ub), as.numeric(expected$ub))
  }
  user <- brms::prior_string("normal(44, 1)",
                             nlpar = paste0("top", spec$tags$a))
  supplied <- suppressWarnings(fill_missing_priors(user, fixture$pooled,
                                                    "ecxll5"))
  chosen <- suppressWarnings(add_level_defaults(
    list(prior = supplied, init = "random"), spec, fixture$family, d$y,
    predictor = d$x, init_supplied = TRUE, prior_supplied = TRUE,
    user_prior = user))
  selected <- as.data.frame(chosen$prior)
  expect_identical(selected$prior[selected$nlpar ==
                                     paste0("top", spec$tags$a)],
                   "normal(44, 1)")
  expect_true(nzchar(selected$prior[selected$nlpar ==
                                            paste0("top", spec$tags$b)]))
})

test_that("shared priors stay pooled and a joint prior takes precedence", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  f <- bnf(y ~ crf(x, "ecxll5") + disp("power"))
  pooled <- define_prior("ecxll5", fixture$family, d$x, d$y,
                         disp_spec = parse_disp_term(f))
  user <- brms::prior(normal(100, 2), nlpar = "top")
  filled <- suppressWarnings(fill_missing_priors(user, pooled, "ecxll5"))
  result <- add_level_defaults(
    list(prior = filled, init = "random"), fixture$spec,
    fixture$family, d$y, predictor = d$x, user_prior = user,
    prior_supplied = TRUE)
  pr <- as.data.frame(result$prior)
  pp <- as.data.frame(pooled)
  expect_identical(pr$prior[pr$nlpar == "top"], "normal(100, 2)")
  expect_equal(sum(pr$nlpar == "bot" & nzchar(pr$coef)), 2L)
  for (name in c("c0", "c1")) {
    expect_identical(pr$prior[pr$nlpar == name],
                     pp$prior[pp$nlpar == name])
  }
  one_level <- brms::prior(normal(99, 3), nlpar = "bot",
                            coef = "sitea")
  filled_one <- suppressWarnings(fill_missing_priors(
    one_level, pooled, "ecxll5"))
  changed <- add_level_defaults(
    list(prior = filled_one, init = "random"), fixture$spec,
    fixture$family, d$y, predictor = d$x, user_prior = one_level,
    prior_supplied = TRUE, init_supplied = TRUE)
  rows <- as.data.frame(changed$prior)
  expect_identical(rows$prior[rows$nlpar == "bot" &
                                rows$coef == "sitea"], "normal(99, 3)")
  expect_true(nzchar(rows$prior[rows$nlpar == "bot" &
                                     rows$coef == "siteb"]))
})

test_that("hurdle growth and survival use their component priors", {
  x <- rep(as.numeric(1:4), each = 5)
  y <- c(rep(c(2, 4, 3, 5, 4), 3), rep(0, 5))
  family <- validate_family("hurdle_gamma")
  growth <- define_prior("nec3param", validate_family("Gamma"),
                         x[y > 0], y[y > 0], tested_range = range(x))
  survival <- define_prior("ecx4param",
                           brms::bernoulli(link = "identity"), x,
                           as.numeric(y > 0))
  pooled <- define_prior("nec3param", family, x, y,
                         model_survival = "ecx4param",
                         tested_range = range(x))
  source <- list(models = c(growth = "nec3param", survival = "ecx4param"),
                 fits = list(growth = list(prior = growth),
                             survival = list(prior = survival)),
                 reuse_applied_prior = TRUE)
  result <- joint_hurdle_priors(pooled, source, family, x, y,
                                "uninformative", TRUE, "auto", NULL, NULL,
                                range(x))
  for (name in names(bf_nec3param[[2]])) {
    expect_identical(joint_curve_prior_row(result, name)$prior,
                     joint_curve_prior_row(growth, name)$prior)
  }
  for (name in names(bf_ecx4param[[2]])) {
    expect_identical(joint_curve_prior_row(result, paste0("hu", name))$prior,
                     joint_curve_prior_row(survival, name)$prior)
  }
  expect_false(identical(joint_curve_prior_row(pooled, "nec")$prior,
                         joint_curve_prior_row(result, "nec")$prior))
})

test_that("a grouped refit inherits the vector bounds on an Intercept prior", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  spec <- fixture$spec
  p <- brms::prior_string("", nlpar = "beta", lb = 0, ub = 1) +
    brms::prior(normal(0, 2), nlpar = "beta", coef = "Intercept")
  spec$source_priors <- list(a = p, b = p)
  result <- suppressWarnings(add_level_defaults(
    list(prior = fixture$pooled, init = "random"), spec, fixture$family, d$y,
    predictor = d$x, init_supplied = TRUE
  ))
  beta <- result$prior[result$prior$nlpar == "beta", ]
  expect_equal(as.numeric(beta$lb[!nzchar(beta$coef)]), 0)
  expect_equal(as.numeric(beta$ub[!nzchar(beta$coef)]), 1)
  expect_identical(beta$prior[nzchar(beta$coef)], rep("normal(0, 2)", 2))
})

test_that("a level override can use the bounds of a flat prior", {
  g <- mock_group_fit(list(a = c(nec3param = 1), b = c(nec3param = 1)))
  g$data <- joint_prior_fixture()$data
  rec <- prior_record(asymptote_observed = TRUE)
  rec$prior <- brms::prior_string("", nlpar = "nec", lb = 0.1, ub = 1)
  for (i in seq_along(g$fits)) {
    g$fits[[i]]$mod_fits[[1]] <- list(call_args = rec)
  }
  code <- NULL
  local_mocked_bindings(
    brm = function(formula, data, family, prior, ...) {
      code <<- brms::make_stancode(formula, data, family = family, prior = prior)
      stop("sampler reached")
    },
    .package = "bayesnec"
  )
  refit <- function(...) suppressWarnings(suppressMessages(refit_joint(
    g, formula = y ~ crf(x, "nec3param"), ...
  )))
  current <- brms::prior(normal(0.5, 0.2), nlpar = "nec", coef = "sitea") +
    brms::prior(normal(0.6, 0.2), nlpar = "nec", coef = "siteb")
  expect_error(refit(prior = current, init = 0), "sampler reached")
  expect_match(code, "vector<lower=0.1,upper=1>[K_nec] b_nec", fixed = TRUE)
  expect_match(code, "normal_lpdf(b_nec[1] | 0.5, 0.2)", fixed = TRUE)
  expect_match(code, "normal_lpdf(b_nec[2] | 0.6, 0.2)", fixed = TRUE)
  expect_error(refit(init = 0), "sampler reached")
  expect_match(code, "vector<lower=0.1,upper=1>[K_nec] b_nec", fixed = TRUE)
  expect_false(grepl("_lpdf(b_nec", code, fixed = TRUE))
  expect_error(refit(), "No prior was built for joint curve parameter nec")

  for (i in seq_along(g$fits)) {
    g$fits[[i]]$mod_fits[[1]]$call_args$prior$ub <- "1.0/2.0"
  }
  expect_error(refit(init = 0), "sampler reached")
  expect_match(code, "vector<lower=0.1,upper=1.0/2.0>[K_nec] b_nec", fixed = TRUE)
  expect_error(refit(prior = current), "sampler reached")
  expect_match(code, "vector<lower=0.1,upper=1.0/2.0>[K_nec] b_nec", fixed = TRUE)

  g$fits$b$mod_fits[[1]]$call_args$prior$ub <- "sqrt(2.0)"
  expect_error(refit(init = 0), "Supply a common bound")
  shared <- brms::prior_string("", nlpar = "nec", lb = 0.1, ub = 0.8)
  expect_error(refit(prior = shared, init = 0), "sampler reached")
  expect_match(code, "vector<lower=0.1,upper=0.8>[K_nec] b_nec", fixed = TRUE)
})

test_that("a hurdle refit preserves a bounded flat growth prior", {
  d <- joint_prior_fixture()$data
  d$y[d$x > 1] <- 0
  family <- validate_family("hurdle_gamma")
  growth <- define_prior("nec3param", validate_family("Gamma"),
                         d$x[d$y > 0], d$y[d$y > 0])
  growth <- growth[growth$nlpar != "nec", ] +
    brms::prior_string("", nlpar = "nec", lb = 0.01, ub = 1)
  source <- list(route = "hurdle", reuse_applied_prior = TRUE,
                 models = c(growth = "nec3param", survival = "nec3param"),
                 fits = list(growth = list(prior = growth)))
  p <- add_brm_defaults(list(init = 0), "nec3param", family, d$x, d$y,
                        FALSE, NULL, joint_source = source)$prior
  expect_identical(p$prior[p$nlpar == "nec"], "")
  expect_equal(as.numeric(p$lb[p$nlpar == "nec"]), 0.01)
  expect_equal(as.numeric(p$ub[p$nlpar == "nec"]), 1)
  f <- bnf(y ~ crf(x, "nec3param"))
  joint <- wrangle_model_formula("nec3param", f, model.frame(f, d), family)
  code <- brms::make_stancode(joint, d, family = family, prior = p)
  expect_match(code, "vector<lower=0.01,upper=1>[K_nec] b_nec", fixed = TRUE)
})

test_that("a hurdle group term keeps its source prior beside a new term", {
  d <- data.frame(y = rep(c(2, 3, 4, 5), 4),
                  tank = factor(rep(c("a", "b"), each = 8)),
                  batch = factor(rep(c("x", "y"), 8)))
  source_formula <- brms::bf(y ~ top, top ~ 1 + (1 | tank), nl = TRUE)
  joint_formula <- brms::bf(y ~ top,
                            top ~ 1 + (1 | tank) + (1 | batch), nl = TRUE)
  source_fit <- list(formula = source_formula, data = d,
                     family = gaussian())
  growth <- brms::prior(student_t(3, 0, 1), class = "sd", nlpar = "top")
  pooled <- brms::prior(student_t(3, 0, 2), class = "sd", nlpar = "top")
  current <- brms::prior(normal(3, 2), nlpar = "top")
  # Only the new batch term needs the pooled standard deviation.
  expect_silent(joint_hurdle_group_priors(
    pooled, growth, source_fit, source_formula, d, gaussian(), current,
    model = "nec3param"
  ))
  expect_warning(
    out <- joint_hurdle_group_priors(pooled, growth, source_fit,
                                     joint_formula, d, gaussian(), current,
                                     model = "nec3param"),
    "has no entry for sd(top) for batch.", fixed = TRUE
  )
  pr <- as.data.frame(out)
  expect_identical(pr$prior[pr$group == "tank"], "student_t(3, 0, 1)")
  expect_identical(pr$prior[!nzchar(pr$group)], "student_t(3, 0, 2)")
  expect_false("batch" %in% pr$group)
  code <- brms::make_stancode(
    joint_formula, d, family = gaussian(),
    prior = out + current)
  expect_match(code, "student_t_lpdf(sd_1 | 3, 0, 2)", fixed = TRUE)
  expect_match(code, "student_t_lpdf(sd_2 | 3, 0, 1)", fixed = TRUE)
})

test_that("a refit keeps the group bound and the Intercept distribution", {
  d <- joint_prior_fixture()$data
  f <- brms::bf(y ~ beta, beta ~ 1 + (1 | site), nl = TRUE)
  fit <- list(formula = f, data = d, family = gaussian())
  base <- brms::prior(normal(1, 2), nlpar = "beta")
  pooled <- brms::prior(student_t(3, 0, 0.2), class = "sd", nlpar = "beta")
  bound <- brms::prior_string("", class = "sd", nlpar = "beta",
                              group = "site", ub = 2)
  specific <- brms::prior(student_t(3, 0, 1), class = "sd", nlpar = "beta",
                          group = "site", coef = "Intercept")
  fit$prior <- brms::validate_prior(base + bound + specific, f, d, gaussian())
  saved <- get_priors(structure(list(fit = fit), class = "bayesnecfit"))
  expect_identical(saved$prior[saved$coef == "Intercept"], specific$prior)
  code <- brms::make_stancode(f, d, family = gaussian(), prior = saved)
  expect_match(code, "student_t_lpdf(sd_1[1] | 3, 0, 1)", fixed = TRUE)
  expect_match(code, "vector<lower=0,upper=2>[M_1] sd_1", fixed = TRUE)

  bound$prior <- "student_t(3, 0, 4)"
  inherited <- joint_hurdle_group_priors(
    pooled, bound + specific, fit, f, d, gaussian())
  expect_identical(inherited$prior[inherited$group == "site"], specific$prior)
  expect_equal(as.numeric(inherited$ub[inherited$group == "site"]), 2)
  code <- brms::make_stancode(f, d, family = gaussian(), prior = base + inherited)
  expect_match(code, "student_t_lpdf(sd_1 | 3, 0, 1)", fixed = TRUE)
  expect_match(code, "vector<lower=0,upper=2>[M_1] sd_1", fixed = TRUE)

  current <- brms::prior_string("", class = "sd", nlpar = "beta", ub = 0.5)
  p <- fill_missing_priors(current, pooled, "nec3param", report = FALSE)
  revised <- joint_hurdle_group_priors(
    p, fit$prior, fit, f, d, gaussian(), as.data.frame(current))
  code <- brms::make_stancode(f, d, family = gaussian(), prior = base + revised)
  expect_match(code, "vector<lower=0,upper=0.5>[M_1] sd_1", fixed = TRUE)
  expect_match(code, "student_t_lpdf(sd_1 | 3, 0, 1)", fixed = TRUE)
})

test_that("a refit distinguishes a rebuilt sd from an inherited one", {
  d <- joint_prior_fixture()$data
  d$y[d$x > 1] <- 0
  family <- validate_family("hurdle_gamma")
  form <- bnf(y ~ crf(x, "nec3param") + (beta | site))
  group <- parse_group_terms(form, "nec3param")
  joint <- wrangle_model_formula("nec3param", form, model.frame(form, d), family)
  growth <- list(formula = brms::bf(y ~ beta, beta ~ 1 + (1 | site), nl = TRUE),
                 data = d[d$y > 0, ], family = validate_family("Gamma"))
  source <- list(route = "hurdle", fits = list(growth = growth),
                 models = c(growth = "nec3param", survival = "nec3param"))
  curves <- define_prior("nec3param", family, d$x, d$y)
  refit <- function(source) {
    collect_warnings(add_brm_defaults(
      list(prior = curves, init = "random"), "nec3param", family, d$x, d$y,
      FALSE, NULL, group_spec = group, joint_source = source,
      brms_formula = joint, model_data = d, prior_type = "regularizing"
    ))
  }
  rebuilt <- refit(source)
  expect_length(rebuilt$warnings, 1L)
  expect_match(rebuilt$warnings, "has no entry for sd(beta).", fixed = TRUE)
  expect_match(rebuilt$warnings, 'prior_type = "regularizing"', fixed = TRUE)
  p <- rebuilt$value$prior
  expect_identical(p$prior[p$class == "sd" & p$group == "site"],
                   "student_t(3, 0, 0.2)")
  source$source_priors <- list(growth = brms::prior(
    student_t(3, 0, 1), class = "sd", nlpar = "beta"))
  inherited <- refit(source)
  expect_length(inherited$warnings, 0L)
  p <- inherited$value$prior
  expect_identical(p$prior[p$class == "sd" & p$group == "site"],
                   "student_t(3, 0, 1)")

  # A current prior for site leaves batch to use the pooled default.
  source$source_priors <- NULL
  d$batch <- factor(d$replicate)
  form <- bnf(y ~ crf(x, "nec3param") + (beta | site) + (beta | batch))
  group <- parse_group_terms(form, "nec3param")
  joint <- wrangle_model_formula("nec3param", form, model.frame(form, d), family)
  inspect <- function() {
    collect_warnings(get_priors(form, d, family = "hurdle_gamma",
                                prior = curves, prior_type = "regularizing"))
  }
  curves <- curves + brms::prior(student_t(3, 0, 1), class = "sd",
                                  group = "site", nlpar = "beta")
  partial <- refit(source)
  inspected <- inspect()
  expect_length(partial$warnings, 1L)
  expect_match(partial$warnings, "sd(beta) for batch.", fixed = TRUE)
  expect_identical(inspected$warnings, partial$warnings)
  expect_equal(inspected$value, partial$value$prior)
  code <- brms::make_stancode(joint, d, family = family,
                              prior = partial$value$prior)
  expect_match(code, "student_t_lpdf(sd_1 | 3, 0, 0.2)", fixed = TRUE)
  expect_match(code, "student_t_lpdf(sd_2 | 3, 0, 1)", fixed = TRUE)

  curves <- curves + brms::prior(student_t(3, 0, 4), class = "sd",
                                  group = "batch", nlpar = "beta")
  complete <- refit(source)
  inspected <- inspect()
  expect_length(complete$warnings, 0L)
  expect_length(inspected$warnings, 0L)
  expect_equal(complete$value$prior, curves)
  expect_equal(inspected$value, curves)
})

test_that("an inherited site prior leaves the growth default for batch", {
  d <- joint_prior_fixture()$data
  d$y[d$x > 1] <- 0
  d$batch <- factor(d$replicate)
  family <- validate_family("hurdle_gamma")
  form <- bnf(y ~ crf(x, "nec3param") + (nec | site) + (nec | batch))
  joint <- wrangle_model_formula("nec3param", form, model.frame(form, d), family)
  growth <- list(
    formula = brms::bf(y ~ nec, nec ~ 1 + (1 | site) + (1 | batch), nl = TRUE),
    data = d[d$y > 0, ], family = validate_family("Gamma"))
  source <- list(route = "hurdle", fits = list(growth = growth),
                 models = c(growth = "nec3param", survival = "nec3param"))
  refit <- function(source) {
    collect_warnings(add_brm_defaults(
      list(init = "random"), "nec3param", family, d$x, d$y, FALSE, NULL,
      group_spec = parse_group_terms(form, "nec3param"), joint_source = source,
      brms_formula = joint, model_data = d, prior_type = "regularizing"
    ))
  }
  # The range of concentrations among survivors is narrower than the full
  # range. The two sets of data therefore give different scales for sd(nec).
  baseline <- refit(source)$value$prior
  source$source_priors <- list(growth = define_prior(
    "nec3param", growth$family, growth$data$x, growth$data$y
  ) + brms::prior(student_t(3, 0, 1), class = "sd", group = "site",
                  nlpar = "nec"))
  result <- refit(source)
  expect_length(result$warnings, 1L)
  expect_match(result$warnings, "sd(nec) for batch.", fixed = TRUE)
  p <- result$value$prior
  expect_identical(p$prior[p$group == "batch"],
                   baseline$prior[baseline$group == "batch"])
  code <- brms::make_stancode(joint, d, family = family, prior = p)
  expect_match(code, "student_t_lpdf(sd_1 | 3, 0, 0.036)", fixed = TRUE)
  expect_match(code, "student_t_lpdf(sd_2 | 3, 0, 1)", fixed = TRUE)
})

test_that("level dispersion keeps the source prior on its original scale", {
  fixture <- joint_prior_fixture()
  d <- fixture$data
  spec <- fixture$spec
  spec$disp <- TRUE
  spec$source_disp_priors <- list(
    a = as.data.frame(brms::prior(gamma(2, 3), class = "shape", lb = 0)),
    b = as.data.frame(brms::prior(gamma(4, 5), class = "shape", lb = 0)))
  family <- brms::brmsfamily("Gamma", link = "identity",
                              link_shape = "identity")
  out <- add_level_defaults(list(prior = fixture$pooled, init = "random"),
                            spec, family, d$y, predictor = d$x)
  pr <- as.data.frame(out$prior)
  shape <- pr[pr$class == "b" & pr$dpar == "shape", ]
  expect_identical(shape$prior[shape$coef == "sitea"], "gamma(2, 3)")
  expect_identical(shape$prior[shape$coef == "siteb"], "gamma(4, 5)")
  expect_equal(as.numeric(shape$lb[!nzchar(shape$coef)]), 0)
  f <- bnf(y ~ crf(x, "ecxll5"))
  bf <- wrangle_model_formula("ecxll5", f, model.frame(f, d), family,
                              level_spec = spec)
  code <- brms::make_stancode(bf, d, family = family, prior = out$prior)
  expect_match(code, "vector<lower=0>[K_shape] b_shape", fixed = TRUE)
  expect_match(code, "gamma_lpdf(b_shape[1] | 2, 3)", fixed = TRUE)
  expect_match(code, "gamma_lpdf(b_shape[2] | 4, 5)", fixed = TRUE)
  expect_false(grepl("shape = exp(shape)", code, fixed = TRUE))
})

test_that("grouped refits refuse terms they cannot represent", {
  g <- spread_group_fit()
  g$data$y <- c(0.9, 0.8, 0.5, 0.3)
  g$data$x[1] <- -1
  expect_error(suppressMessages(refit_joint(
    g, y ~ crf(x, "necsigm", by = site)
  )), "negative predictor values")
  f <- y ~ crf(x, "nec3param", survival = "ecx4param", by = site)
  expect_error(refit_joint(g, f), "only applies to the two-block families")
  expect_error(refit_joint(
    g, y ~ crf(x, c("nec3param", "nec4param"), by = site) + disp(~x),
    disp_by_level = TRUE
  ), "already has a disp", fixed = TRUE)
  for (tag in c("hurdle_gamma", "zero_inflated_beta")) {
    g$family <- validate_family(tag)
    expect_error(refit_joint(g), "grouped two-block fit")
    expect_error(refit_joint(g, f), "grouped two-block fit")
  }
})

test_that("the composed grid carries an indicator column per level", {
  cs <- composed_spec()
  fake <- list(data = cs$data, family = cs$family)
  g <- prediction_grid(fake, cs$formula, resolution = 5,
                       level_spec = cs$spec)$newdata
  expect_equal(nrow(g), 10L)
  expect_true(all(c("bnecindaLv1", "bnecindbLv2") %in% names(g)))
  expect_equal(g$bnecindaLv1, rep(c(1, 0), each = 5))
  expect_equal(g$bnecindbLv2, rep(c(0, 1), each = 5))
  # One level predicted still writes every level's column, because the composed
  # mean reads all of them on every row.
  cs$spec$predict_levels <- "b"
  one <- prediction_grid(fake, cs$formula, resolution = 5,
                         level_spec = cs$spec)$newdata
  expect_equal(nrow(one), 5L)
  expect_equal(one$bnecindaLv1, rep(0, 5))
  expect_equal(one$bnecindbLv2, rep(1, 5))
})

level_term_formulas <- function() {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  f <- bnf(y ~ crf(x, "nec3param"))
  bdat <- model.frame(f, data = d)
  fam <- validate_family("beta")
  plain <- wrangle_model_formula("nec3param", f, bdat, fam)
  spec <- list(group_var = "site", levels = c("a", "b"),
               nlpars = names(plain[[2]]), disp = TRUE,
               models = list(a = "nec3param", b = "nec3param"),
               groups = d$site,
               source_priors = list(a = NULL, b = NULL))
  shared_spec <- spec
  shared_spec$disp <- FALSE
  list(data = d, family = fam, plain = plain,
       by_level = wrangle_model_formula("nec3param", f, bdat, fam,
                                        level_spec = spec),
       shared_disp = wrangle_model_formula("nec3param", f, bdat, fam,
                                           level_spec = shared_spec))
}

test_that("a level term replaces the intercept on every curve parameter", {
  fs <- level_term_formulas()
  expect_equal(unname(vapply(fs$plain[[2]], deparse1, character(1))),
               c("top ~ 1", "beta ~ 1", "nec ~ 1"))
  expect_equal(
    unname(vapply(fs$by_level[[2]][c("top", "beta", "nec")], deparse1,
                  character(1))),
    c("top ~ 0 + site", "beta ~ 0 + site", "nec ~ 0 + site")
  )
})

test_that("disp_by_level decides whether the dispersion varies by level", {
  fs <- level_term_formulas()
  expect_true("phi" %in% names(fs$by_level[[2]]))
  expect_false("phi" %in% names(fs$shared_disp[[2]]))
  # Read off the Stan program rather than the formula alone, because what the
  # argument is for is the number of dispersion coefficients declared.
  sc_by <- brms::stancode(fs$by_level, data = fs$data, family = fs$family)
  sc_sh <- brms::stancode(fs$shared_disp, data = fs$data, family = fs$family)
  expect_match(sc_by, "vector[K_phi] b_phi", fixed = TRUE)
  expect_false(grepl("b_phi", sc_sh, fixed = TRUE))
  expect_match(sc_sh, "real<lower=0> phi;", fixed = TRUE)
})

test_that("a disp() term and disp_by_level cannot both model the dispersion", {
  g <- spread_group_fit()
  g$formula <- bnf(y ~ crf(x, "nec3param") + disp("power"))
  expect_error(refit_joint(g, formula = y ~ crf(x,
                                                "nec3param") + disp("power")),
               "disp\\(\\) term")
})

test_that("the level coefficients take the priors and inits of one pass", {
  fs <- level_term_formulas()
  d <- fs$data
  priors <- define_prior("nec3param", fs$family, d$x, d$y)
  brm_args <- list(
    prior = priors,
    init = list(list(b_top = as.array(0.9), b_beta = as.array(0),
                     b_nec = as.array(1)))
  )
  spec <- list(group_var = "site", levels = c("a", "b"),
               nlpars = c("top", "beta", "nec"), disp = TRUE,
               models = list(a = "nec3param", b = "nec3param"),
               groups = d$site,
               source_priors = list(a = NULL, b = NULL))
  out <- add_level_defaults(brm_args, spec, fs$family, d$y,
                            predictor = d$x)
  # One value per level for each curve parameter, and every level starts from
  # the value the search found for the model with no level term.
  expect_equal(unname(vapply(out$init[[1]][c("b_top", "b_beta", "b_nec")],
                             length, integer(1))), c(2L, 2L, 2L))
  expect_equal(as.numeric(out$init[[1]]$b_top), c(0.9, 0.9))
  pr <- as.data.frame(out$prior)
  expect_equal(pr$coef[pr$nlpar == "top" & nzchar(pr$prior)],
               c("sitea", "siteb"))
  disp_row <- pr[pr$class == "b" & pr$dpar == "phi", ]
  expect_equal(nrow(disp_row), 2L)
  expect_equal(disp_row$prior, rep("normal(4, 3)", 2))
  expect_equal(as.numeric(out$init[[1]]$b_phi), c(4, 4))
})

test_that("no dispersion prior is added where disp_by_level is FALSE", {
  fs <- level_term_formulas()
  d <- fs$data
  brm_args <- list(prior = define_prior("nec3param", fs$family, d$x, d$y),
                   init = list(list(b_top = as.array(0.9))))
  spec <- list(group_var = "site", levels = c("a", "b"),
               nlpars = c("top", "beta", "nec"), disp = FALSE,
               models = list(a = "nec3param", b = "nec3param"),
               groups = d$site,
               source_priors = list(a = NULL, b = NULL))
  out <- add_level_defaults(brm_args, spec, fs$family, d$y,
                            predictor = d$x)
  pr <- as.data.frame(out$prior)
  expect_equal(nrow(pr[pr$class == "b" & pr$dpar == "phi", ]), 0L)
  expect_null(out$init[[1]]$b_phi)
})

test_that("a two-block family's dispersion prior and init name one family", {
  # Key the dispersion defaults by the positive block's family, including
  # both its prior and its initial value.
  y <- c(0, 0, 0.3, 0.5, 0.8, 0.9)
  expected <- list(
    hurdle_gamma = list(dpar = "shape", prior = "normal(2, 2)", init = 2),
    zero_inflated_beta = list(dpar = "phi", prior = "normal(4, 3)", init = 4)
  )
  for (f in names(expected)) {
    ex <- expected[[f]]
    fam <- unmark_family(validate_family(f))
    brm_args <- list(prior = brms::empty_prior(),
                     init = list(list(b_top = 1), list(b_top = 1)))
    out <- add_level_disp_defaults(
      brm_args, list(disp = TRUE, levels = c("a", "b"),
                     group_var = "site",
                     groups = factor(rep(c("a", "b"), each = 3))),
      fam, y, 2L)
    pr <- as.data.frame(out$prior)
    expect_equal(pr$class, rep("b", 2))
    expect_equal(pr$dpar, rep(ex$dpar, 2))
    expect_equal(pr$prior, rep(ex$prior, 2))
    # Every chain starts each level's coefficient at the location of that
    # same prior.
    for (chain in out$init) {
      expect_equal(as.numeric(chain[[paste0("b_", ex$dpar)]]),
                   rep(ex$init, 2))
    }
    expect_equal(as.numeric(sub("^normal\\(([^,]+),.*$", "\\1", pr$prior)),
                 rep(ex$init, 2))
  }
})

test_that("update() shifts the new data of a joint fit by level", {
  d <- data.frame(
    x = rep(c(0.1, 0.5, 1, 2, 4, 8), 2),
    y = c(0.9, 0.8, 0.6, 0.4, 0.3, 0, 0.5, 0.3, 0.2, 0.1, 0.05, 0),
    site = factor(rep(c("low", "high"), each = 6), levels = c("low", "high"))
  )
  j <- allot_class(
    list(fit = list(family = brms::Beta(link = "identity")), data = d,
         group_var = "site", levels = c("low", "high"),
         models = c(low = "nec4param", high = "ecxll4"),
         bayesnecformula = bnf(y ~ crf(x, "nec4param"))),
    c("bayesnecjointfit", "bnecfit")
  )
  attr(j, "bnec_record") <- list(substitutions = NULL)
  msg <- capture_messages(out <- joint_update_data(j, d))
  # A pooled shift would give both levels a tenth of 0.05.
  expect_equal(out$data$y[d$site == "low" & d$y == 0], 0.03)
  expect_equal(out$data$y[d$site == "high" & d$y == 0], 0.005)
  expect_identical(out$substitutions$level, c("low", "high"))
  expect_match(msg, "At level \"high\" of site", fixed = TRUE, all = FALSE)
})

skip_unless_full_suite()

# Share one posterior fixture: it requires two level fits and one joint refit.
joint_gate_fixture <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) {
      return(cached)
    }
    d <- rbind(
      transform(nec_data[, c("x", "y")], site = "a"),
      transform(nec_data[, c("x", "y")],
                y = pmin(pmax(y * 0.6, 0.001), 0.999), site = "b")
    )
    d$site <- factor(d$site)
    grouped <- suppressWarnings(suppressMessages(
      bnec(y ~ crf(x, "nec3param", by = site), data = d,
           iter = 2000, warmup = 1000, chains = 2, seed = 7,
           refresh = 0, factorise = TRUE)
    ))
    joint <- suppressWarnings(suppressMessages(
      refit_joint(grouped, iter = 2000, warmup = 1000, chains = 2, seed = 7,
                 refresh = 0)
    ))
    cached <<- list(data = d, grouped = grouped, joint = joint)
    cached
  }
})

test_that("residuals of a joint refit cover the rows of every level", {
  skip_on_cran()
  f <- joint_gate_fixture()
  res <- residuals(f$joint)
  expect_equal(nrow(res), nrow(f$data))
  epred <- posterior_epred(f$joint)
  expect_equal(unname(res[, "Estimate"]),
               f$joint$fit$data$y - colMeans(epred))
  expect_error(residuals(f$joint, level = "a"), "takes no `level`")
  grouped <- residuals(f$grouped)
  expect_named(grouped, c("a", "b"))
  expect_equal(grouped$b, residuals(f$grouped$fits$b))
})

test_that("a grouped joint refit starts each level at its own posterior draw", {
  skip_on_cran()
  f <- joint_gate_fixture()
  record <- f$joint$init_source
  expect_identical(record$origin, "posterior")
  expect_identical(record$route, "grouped")
  expect_identical(record$equations, f$joint$models)
  expect_equal(length(record$chains), 2L)
  for (level in f$joint$levels) {
    expect_false(identical(record$chains[[1]]$draws[[level]],
                           record$chains[[2]]$draws[[level]]))
  }
  for (chain in seq_along(f$joint$init)) {
    for (i in seq_along(f$joint$levels)) {
      level <- f$joint$levels[[i]]
      selected <- record$chains[[chain]]$draws[[level]]
      old <- brms::as_draws_df(f$grouped$fits[[level]]$fit)
      for (p in c("top", "beta", "nec")) {
        expected <- old[[paste0("b_", p, "_Intercept")]][[selected]]
        expect_equal(as.numeric(f$joint$init[[chain]][[paste0("b_", p)]][i]),
                     expected)
      }
      expect_equal(as.numeric(f$joint$init[[chain]]$b_phi[i]),
                   old$phi[[selected]])
    }
    expect_setequal(record$chains[[chain]]$mapped,
                    c(paste0("b_top[", 1:2, "]"),
                      paste0("b_beta[", 1:2, "]"),
                      paste0("b_nec[", 1:2, "]"),
                      paste0("b_phi[", 1:2, "]")))
  }
})

test_that("a split group term reads its by levels from data sorted by level", {
  d <- data.frame(
    site = factor(rep(c("a", "b"), c(12, 18))),
    plate = factor(c(rep(paste0("a", 1:3), each = 4),
                     rep(paste0("b", 1:3), each = 6))),
    y = 1)
  formula <- brms::bf(y ~ top, top ~ 0 + site + (1 | gr(plate, by = site)),
                      nl = TRUE)
  sdata <- brms::make_standata(formula, d, family = gaussian())
  groups <- joint_stan_groups(formula, gaussian(), sdata, d)
  expect_length(groups, 1L)
  expect_identical(groups[[1]]$by_labels, c("a", "b"))
  expect_identical(groups[[1]]$group_by, rep(c("a", "b"), each = 3))
  expect_identical(groups[[1]]$labels, c(paste0("a", 1:3), paste0("b", 1:3)))
})

test_that("a shared variance-function intercept starts on the joint centre", {
  fam <- brms::brmsfamily("gamma", link = "identity")
  centred <- function(ref) {
    brms::bf(y ~ top, top ~ 1, nl = TRUE) +
      brms::nlf(stats::as.formula(paste0("shape ~ c0 + c1 * (log((top)) - ",
                                         ref, ")"))) +
      brms::lf(c0 + c1 ~ 1)
  }
  expect_equal(joint_disp_centre(centred(3), fam), c(LOGREF = 3))
  expect_null(joint_disp_centre(brms::bf(y ~ top, top ~ 1, nl = TRUE), fam))
  fit <- list(draws = data.frame(b_c0_Intercept = c(1, 4),
                                 b_c1_Intercept = c(0.5, 0.8)))
  expect_equal(joint_disp_value(fit, 2, "c0", c(LOGREF = 3), c(LOGREF = 2)),
               4 + 0.8 * (3 - 2))
  expect_equal(joint_disp_value(fit, 2, "c1", c(LOGREF = 3), c(LOGREF = 2)),
               0.8)
  expect_true(is.na(joint_disp_value(fit, 2, "c0", c(LOGREF = 3),
                                     c(REF = 2))))
  expect_equal(joint_disp_value(fit, 2, "c0", NULL, NULL), 4)
})

test_that("a missing level posterior leaves its current starts in place", {
  skip_on_cran()
  f <- joint_gate_fixture()
  source <- list(route = "grouped", fits = list(a = f$grouped$fits$a$fit,
                                                b = NULL),
                 levels = f$joint$levels, tags = NULL, group_var = "site")
  current <- f$joint$init
  out <- joint_start_values(current, source, f$joint$fit$formula,
                            f$joint$fit$data, f$joint$fit$family,
                            f$joint$fit$prior, seed = 17)
  expect_identical(out$init[[1]]$b_top[2], current[[1]]$b_top[2])
  expect_true("b_top[2]" %in% out$record$chains[[1]]$kept)
  expect_true("b_top[1]" %in% out$record$chains[[1]]$mapped)
  user <- list(list(b_top = as.array(c(0.8, 0.7))))
  chosen <- joint_start_values(user, source, f$joint$fit$formula,
                               f$joint$fit$data, f$joint$fit$family,
                               f$joint$fit$prior, supplied = TRUE)
  expect_identical(chosen$init, user)
  expect_identical(chosen$record$origin, "user")
  random <- joint_start_values("random", source, f$joint$fit$formula,
                               f$joint$fit$data, f$joint$fit$family,
                               f$joint$fit$prior, seed = 17, chains = 2L)
  expect_identical(random$record$fallback, "Stan random")
  expect_true("b_top[1]" %in% random$record$chains[[1]]$mapped)
  expect_true("b_top[2]" %in% random$record$chains[[1]]$kept)
  expect_true(is.finite(random$init[[1]]$b_top[2]))
})

test_that("a posterior value outside a joint bound keeps the current start", {
  skip_on_cran()
  f <- joint_gate_fixture()
  source <- list(route = "grouped",
                 fits = lapply(f$grouped$fits, `[[`, "fit"),
                 levels = f$joint$levels, tags = NULL, group_var = "site")
  current <- f$joint$init
  current[[1]]$b_top[] <- 0.0005
  prior <- brms::set_prior("normal(0, 1)", nlpar = "top", ub = 0.001)
  out <- joint_start_values(current, source, f$joint$fit$formula,
                            f$joint$fit$data, f$joint$fit$family,
                            prior, seed = 19)
  expect_equal(as.numeric(out$init[[1]]$b_top), c(0.0005, 0.0005))
  expect_setequal(out$record$chains[[1]]$outside_bounds,
                  c("b_top[1]", "b_top[2]"))
  expect_true(all(c("b_top[1]", "b_top[2]") %in%
                    out$record$chains[[1]]$kept))
})

test_that("the joint refit carries a coefficient per level", {
  skip_on_cran()
  f <- joint_gate_fixture()
  expect_s3_class(f$joint, "bayesnecjointfit")
  expect_equal(f$joint$group_var, "site")
  expect_equal(f$joint$levels, c("a", "b"))
  expect_equal(f$joint$model, "nec3param")
  # Both levels use nec3param, so this exercises dummy coding without
  # composed per-level equation tags.
  expect_false(isTRUE(f$joint$level_spec$composed))
  expect_equal(unname(unlist(f$joint$models)), c("nec3param", "nec3param"))
  expect_null(f$joint$level_spec$tags)
  vars <- brms::variables(f$joint$fit)
  expect_true(all(c("b_top_sitea", "b_top_siteb", "b_beta_sitea",
                    "b_beta_siteb", "b_nec_sitea", "b_nec_siteb",
                    "b_phi_sitea", "b_phi_siteb") %in% vars))
  expect_false("phi" %in% vars)
})

test_that("per-level estimates agree with the grouped fit on the same equation",
          {
  # Matching priors give the two representations the same target posterior.
  # Compare their fitted parameters within the tolerance below; this is a
  # finite-sample check, not a diagnosis of why a comparison might fail.
  skip_on_cran()
  f <- joint_gate_fixture()
  jf <- suppressWarnings(summary(f$joint$fit))$fixed
  for (lev in c("a", "b")) {
    gf <- suppressWarnings(summary(f$grouped$fits[[lev]]$fit))$fixed
    for (p in c("top", "beta", "nec")) {
      j <- jf[paste0(p, "_site", lev), ]
      g <- gf[paste0(p, "_Intercept"), ]
      mcse <- sqrt(j[["Est.Error"]]^2 / j[["Bulk_ESS"]] +
                     g[["Est.Error"]]^2 / g[["Bulk_ESS"]])
      expect_lt(abs(j[["Estimate"]] - g[["Estimate"]]) / mcse, 5)
      expect_gt(j[["Est.Error"]] / g[["Est.Error"]], 0.8)
      expect_lt(j[["Est.Error"]] / g[["Est.Error"]], 1.25)
    }
  }
})

# Prediction grids and per-level estimates.

test_that("the level column is added only where a level spec asks for it", {
  # Use a structural mock: prediction_grid() needs the family and data, not a
  # posterior. A call without level_spec must retain the ordinary grid.
  d <- data.frame(x = c(1, 2, 3, 4), y = c(0.9, 0.6, 0.3, 0.1),
                  site = factor(c("a", "a", "b", "b")))
  fake <- list(data = d, family = gaussian())
  f <- bnf(y ~ crf(x, "nec3param"))
  plain <- prediction_grid(fake, f, resolution = 7)$newdata
  expect_equal(nrow(plain), 7L)
  expect_false("site" %in% names(plain))
  spec <- list(group_var = "site", levels = c("a", "b"))
  by_level <- prediction_grid(fake, f, resolution = 7,
                              level_spec = spec)$newdata
  expect_equal(nrow(by_level), 14L)
  expect_equal(levels(by_level$site), c("a", "b"))
  # The level varies slowest, so a posterior over this grid splits into
  # contiguous per-level blocks.
  expect_equal(as.character(by_level$site), rep(c("a", "b"), each = 7))
  expect_equal(by_level$x[1:7], plain$x)
  expect_equal(by_level$x[8:14], plain$x)
  # One level predicted keeps every level on the factor, because brms builds
  # the design matrix against the levels the fit was given.
  spec$predict_levels <- "b"
  one <- prediction_grid(fake, f, resolution = 7, level_spec = spec)$newdata
  expect_equal(nrow(one), 7L)
  expect_equal(levels(one$site), c("a", "b"))
  expect_true(all(one$site == "b"))
})

test_that("bnec_newdata on a joint refit gives resolution rows per level", {
  skip_on_cran()
  f <- joint_gate_fixture()
  nd <- bnec_newdata(f$joint, resolution = 10)
  expect_equal(nrow(nd), 20L)
  expect_equal(as.character(nd$site), rep(c("a", "b"), each = 10))
  # The level-aware grid must reach posterior_epred() with its required column.
  pe <- brms::posterior_epred(f$joint$fit, newdata = nd, re_formula = NA)
  expect_equal(ncol(pe), 20L)
})

test_that("the estimators report one row per level of a joint refit", {
  skip_on_cran()
  f <- joint_gate_fixture()
  e <- suppressWarnings(suppressMessages(ecx(f$joint, ecx_val = 10)))
  expect_s3_class(e, "data.frame")
  expect_equal(e$level, c("a", "b"))
  # Keep the level, three quantiles and a bound marker for each quantile.
  expect_equal(ncol(e), 7L)
  expect_equal(names(e)[5:7], c("bound_Q50", "bound_Q2.5", "bound_Q97.5"))
  n <- nec(f$joint)
  expect_equal(n$level, c("a", "b"))
  s <- suppressWarnings(suppressMessages(nsec(f$joint)))
  expect_equal(s$level, c("a", "b"))
  # Match grouped output columns. nec() additionally identifies each level's
  # equation and estimate type because composed levels can differ.
  expect_equal(names(s),
               names(suppressWarnings(suppressMessages(nsec(f$grouped)))))
  expect_equal(names(n), c("level", "model", "ne_type",
                           names(nec(f$grouped))[-1]))
  # Both levels here were fitted nec3param, so both rows are a NEC.
  expect_equal(n$model, c("nec3param", "nec3param"))
  expect_equal(n$ne_type, c("NEC", "NEC"))
  expect_false(anyNA(n$Q50))
  # ecnsec() has to be given a method of its own: a bayesnecjointfit inherits
  # from bnecfit, so without one the inherited ecnsec.bnecfit() ran on the
  # multi-level grid and returned a number for the fit rather than per level.
  en <- suppressWarnings(suppressMessages(ecnsec(f$joint)))
  expect_equal(en$level, c("a", "b"))
  expect_equal(names(en), names(e))
  # posterior = TRUE has no one-row-per-level form, and unlike a grouped fit
  # there are no per-level fits to send the user to, so the draws come back as
  # a named list rather than being refused.
  ep <- suppressWarnings(suppressMessages(
    ecx(f$joint, ecx_val = 10, posterior = TRUE)
  ))
  expect_named(ep, c("a", "b"))
  expect_equal(length(ep$a), brms::ndraws(f$joint$fit))
})

test_that("joint posterior comparisons use the levels' matching draws", {
  skip_on_cran()
  f <- joint_gate_fixture()
  for (what in c("nec", "n(s)ec", "nsec", "ecx")) {
    result <- suppressWarnings(suppressMessages(compare_posterior(
      f$joint, comparison = what, resolution = 30
    )))
    direct <- suppressWarnings(suppressMessages(switch(what,
      "nec" = nec(f$joint, posterior = TRUE),
      "n(s)ec" = nec(f$joint, no_effect = TRUE, posterior = TRUE,
                     resolution = 30),
      "nsec" = nsec(f$joint, posterior = TRUE, resolution = 30),
      "ecx" = ecx(f$joint, posterior = TRUE, resolution = 30)
    )))
    expect_equal(result$posterior_list, direct, label = what)
    known <- !is.na(direct$a) & !is.na(direct$b)
    ca <- attr(direct$a, "censored")
    cb <- attr(direct$b, "censored")
    if (!is.null(ca)) known <- known & !ca$above & !ca$below
    if (!is.null(cb)) known <- known & !cb$above & !cb$below
    expect_true(any(known), label = what)
    expect_equal(result$diff_list[["a-b"]][known],
                 as.numeric(direct$a[known] - direct$b[known]), label = what)
  }
  fitted <- compare_posterior(f$joint, comparison = "fitted", resolution = 6)
  expect_equal(fitted$diff_list[["a-b"]],
               fitted$posterior_list$a - fitted$posterior_list$b)
  expect_equal(ncol(fitted$posterior_list$a), 6L)
  fixed <- compare_posterior(f$joint, comparison = "fitted", resolution = 6,
                             draw_ids = 1:20)
  for (lev in f$joint$levels) {
    level_fit <- joint_level_fit(f$joint, lev)
    grid <- bnec_newdata(level_fit, resolution = 6,
                         x_range = range(f$data$x))
    expected <- estimator_epred(level_fit, newdata = grid,
                                re_formula = NA, draw_ids = 1:20)
    expect_equal(fixed$posterior_list[[lev]], expected, label = lev)
  }
  expect_true(any(fixed$diff_list[["a-b"]] != 0))
})

test_that("per-level ecx from a joint refit agrees with the grouped fit", {
  # Compare estimator output after the parameter-level checks. A discrepancy
  # confined to this comparison warrants checking the grid and extraction.
  skip_on_cran()
  f <- joint_gate_fixture()
  jp <- suppressWarnings(suppressMessages(
    ecx(f$joint, ecx_val = 10, posterior = TRUE)
  ))
  for (lev in c("a", "b")) {
    gp <- suppressWarnings(suppressMessages(
      ecx(f$grouped$fits[[lev]], ecx_val = 10, posterior = TRUE)
    ))
    j <- jp[[lev]]
    # Combine sd/sqrt(n) from the independent fits as a comparison scale. This
    # does not estimate median-specific error or adjust for autocorrelation.
    mcse <- sqrt(stats::sd(j, na.rm = TRUE)^2 / sum(!is.na(j)) +
                   stats::sd(gp, na.rm = TRUE)^2 / sum(!is.na(gp)))
    expect_lt(
      abs(stats::median(j, na.rm = TRUE) -
            stats::median(gp, na.rm = TRUE)) / mcse,
      6
    )
  }
})

test_that("autoplot and ggbnec_data carry the level of a joint refit", {
  skip_on_cran()
  f <- joint_gate_fixture()
  dat <- suppressWarnings(suppressMessages(ggbnec_data(f$joint)))
  expect_true("panel" %in% names(dat))
  expect_equal(levels(dat$panel), c("a", "b"))
  expect_equal(attr(dat, "panel_var"), "site")
  expect_equal(attr(dat, "group_var"), "site")
  expect_true(attr(dat, "group_fitted"))
  # One raw observation per fitted row, split between the panels as the data
  # were.
  raw <- dat[!is.na(dat$y_r), ]
  expect_equal(as.integer(table(raw$panel)), c(nrow(nec_data), nrow(nec_data)))
  # Each level gets its own curve and its own three NEC rows.
  expect_equal(as.integer(table(dat$panel[!is.na(dat$nec_vals)])), c(3L, 3L))
  p <- suppressWarnings(suppressMessages(autoplot(f$joint)))
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$layers[[1]]$data$model), c("site = a", "site = b"))
})

test_that("joint panels mark each level's NSEC and ECx", {
  skip_on_cran()
  f <- joint_gate_fixture()
  joint <- f$joint
  joint$fit$data$x[joint$fit$data$site == "b"] <-
    joint$fit$data$x[joint$fit$data$site == "b"] + 0.2
  expected_nsec <- suppressWarnings(suppressMessages(
    nsec(joint, sig_val = 0.05, x_control = "shared", resolution = 50)
  ))
  expected_ecx <- suppressWarnings(suppressMessages(
    ecx(joint, ecx_val = 10, x_control = "shared", resolution = 50)
  ))
  expect_false(isTRUE(all.equal(expected_nsec$Q50[1], expected_nsec$Q50[2])))
  expect_false(isTRUE(all.equal(expected_ecx$Q50[1], expected_ecx$Q50[2])))
  data <- suppressWarnings(suppressMessages(
    ggbnec_data(joint, add_nec = FALSE, add_nsec = TRUE,
                add_ecx = TRUE, ecx_val = 10, type = "absolute",
                sig_val = 0.05, x_control = "shared",
                resolution = 50)
  ))
  for (level in joint$levels) {
    panel <- data[data$panel == level, , drop = FALSE]
    expect_equal(unname(panel$nsec_vals[!is.na(panel$nsec_vals)]),
                 unname(unlist(expected_nsec[expected_nsec$level == level,
                                            c("Q50", "Q2.5", "Q97.5")],
                               use.names = FALSE)))
    expect_equal(unname(panel$ecx_vals[!is.na(panel$ecx_vals)]),
                 unname(unlist(expected_ecx[expected_ecx$level == level,
                                           c("Q50", "Q2.5", "Q97.5")],
                               use.names = FALSE)))
  }
  plot <- suppressWarnings(suppressMessages(
    autoplot(joint, nec = FALSE, nsec = TRUE, ecx = TRUE,
             ecx_val = 10, type = "absolute", sig_val = 0.05,
             x_control = "shared", resolution = 50)
  ))
  expect_equal(levels(plot$layers[[1]]$data$model), c("site = a", "site = b"))
  expect_equal(sum(vapply(plot$layers, function(layer) {
    inherits(layer$geom, "GeomVline")
  }, logical(1))), 2L)
  panels <- c(a = "site = a", b = "site = b")
  expect_built_marks(plot, "firebrick4", expected_nsec, panels)
  expect_built_marks(plot, "dodgerblue4", expected_ecx, panels)

  pooled <- suppressWarnings(suppressMessages(
    ecx(joint, ecx_val = 10, pool = "mean_estimate", resolution = 50)
  ))
  pooled_plot <- suppressWarnings(suppressMessages(
    autoplot(joint, nec = FALSE, ecx = TRUE, ecx_val = 10,
             type = "absolute", pool = "mean_estimate", resolution = 50)
  ))
  expect_built_marks(pooled_plot, "dodgerblue4", pooled, panels)

  xform <- function(x) x^3
  transformed <- suppressWarnings(suppressMessages(
    nsec(joint, sig_val = 0.05, x_control = "shared", xform = xform,
         resolution = 50)
  ))
  transformed_plot <- suppressWarnings(suppressMessages(
    autoplot(joint, nec = FALSE, nsec = TRUE, sig_val = 0.05,
             x_control = "shared", xform = xform, resolution = 50)
  ))
  expect_built_marks(transformed_plot, "firebrick4", transformed, panels)
})

# Mock grouped weights to select different equations, then fit the composed
# posterior and separate level comparisons. This avoids fitting a full
# two-equation model set at every level.
composed_gate_fixture <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) {
      return(cached)
    }
    set.seed(101)
    xb <- nec_data$x
    mu_b <- 0.05 + (0.9 - 0.05) / (1 + exp(2 * (xb - 1.4)))
    yb <- pmin(pmax(stats::rnorm(length(xb), mu_b, 0.05), 0.001), 0.999)
    d <- rbind(data.frame(x = nec_data$x, y = nec_data$y, site = "a"),
               data.frame(x = xb, y = yb, site = "b"))
    d$site <- factor(d$site)
    grouped <- mock_group_fit(list(a = c(nec3param = 0.8, ecx4param = 0.2),
                                   b = c(ecx4param = 0.9, nec3param = 0.1)))
    grouped$data <- d
    grouped$formula <- bnf(y ~ crf(x, c("nec3param", "ecx4param")))
    grouped$family <- validate_family("beta")
    brm_opts <- list(iter = 2000, warmup = 1000, chains = 2, seed = 7,
                     refresh = 0)
    joint <- suppressWarnings(suppressMessages(
      do.call(refit_joint, c(list(grouped), brm_opts))
    ))
    singles <- list(
      a = suppressWarnings(suppressMessages(do.call(bnec, c(
        list(y ~ crf(x, "nec3param"), data = d[d$site == "a", ]), brm_opts)))),
      b = suppressWarnings(suppressMessages(do.call(bnec, c(
        list(y ~ crf(x, "ecx4param"), data = d[d$site == "b", ]), brm_opts))))
    )
    cached <<- list(data = d, joint = joint, singles = singles)
    cached
  }
})

test_that("composed level names map back to their fitted equations", {
  skip_on_cran()
  f <- composed_gate_fixture()
  source <- list(route = "grouped",
                 fits = lapply(f$singles, `[[`, "fit"),
                 levels = f$joint$levels,
                 tags = f$joint$level_spec$tags,
                 group_var = "site")
  mapped <- joint_start_values(f$joint$init, source,
                               f$joint$fit$formula, f$joint$fit$data,
                               f$joint$fit$family, f$joint$fit$prior,
                               seed = 11)
  for (level in f$joint$levels) {
    draw <- mapped$record$chains[[1]]$draws[[level]]
    old <- brms::as_draws_df(f$singles[[level]]$fit)
    tag <- f$joint$level_spec$tags[[level]]
    expect_equal(as.numeric(mapped$init[[1]][[paste0("b_top", tag)]]),
                 old$b_top_Intercept[[draw]])
  }
})

test_that("a composed refit carries one equation per level in one posterior", {
  skip_on_cran()
  f <- composed_gate_fixture()
  expect_true(isTRUE(f$joint$level_spec$composed))
  expect_equal(unname(unlist(f$joint$models)), c("nec3param", "ecx4param"))
  expect_true(is.na(f$joint$model))
  vars <- brms::variables(f$joint$fit)
  # Level a's nec3param parameters and level b's ecx4param parameters, with
  # neither level carrying a parameter of the other's equation.
  expect_true(all(paste0("b_", c("topaLv1", "betaaLv1", "necaLv1"),
                         "_Intercept") %in% vars))
  expect_true(all(paste0("b_", c("botbLv2", "ec50bLv2", "topbLv2", "betabLv2"),
                         "_Intercept") %in% vars))
  expect_false("b_necbLv2_Intercept" %in% vars)
  expect_false("b_ec50aLv1_Intercept" %in% vars)
  # disp_by_level keeps its meaning: the dispersion is a linear term on the
  # factor either way, so it is named as the dummy-coded branch names it.
  expect_true(all(c("b_phi_sitea", "b_phi_siteb") %in% vars))
  expect_output(print(f$joint), "a = nec3param, b = ecx4param")
})

test_that("a composed refit agrees with a fit of each level's own equation", {
  # Compare each composed level with an independent fit of its own equation,
  # using the parameter and ECx tolerances below.
  skip_on_cran()
  f <- composed_gate_fixture()
  jf <- suppressWarnings(summary(f$joint$fit))$fixed
  for (lev in c("a", "b")) {
    tag <- f$joint$level_spec$tags[[lev]]
    m <- f$joint$models[[lev]]
    gf <- suppressWarnings(summary(pull_brmsfit(f$singles[[lev]])))$fixed
    for (p in names(get(paste0("bf_", m))[[2]])) {
      j <- jf[paste0(p, tag, "_Intercept"), ]
      g <- gf[paste0(p, "_Intercept"), ]
      mcse <- sqrt(j[["Est.Error"]]^2 / j[["Bulk_ESS"]] +
                     g[["Est.Error"]]^2 / g[["Bulk_ESS"]])
      expect_lt(abs(j[["Estimate"]] - g[["Estimate"]]) / mcse, 5)
      expect_gt(j[["Est.Error"]] / g[["Est.Error"]], 0.8)
      expect_lt(j[["Est.Error"]] / g[["Est.Error"]], 1.25)
    }
  }
  jp <- suppressWarnings(suppressMessages(
    ecx(f$joint, ecx_val = 10, posterior = TRUE)
  ))
  for (lev in c("a", "b")) {
    gp <- suppressWarnings(suppressMessages(
      ecx(f$singles[[lev]], ecx_val = 10, posterior = TRUE)
    ))
    j <- jp[[lev]]
    mcse <- sqrt(stats::sd(j, na.rm = TRUE)^2 / sum(!is.na(j)) +
                   stats::sd(gp, na.rm = TRUE)^2 / sum(!is.na(gp)))
    expect_lt(abs(stats::median(j, na.rm = TRUE) -
                    stats::median(gp, na.rm = TRUE)) / mcse, 6)
  }
})

test_that("the composed curve at a level matches a fit of that level alone", {
  # Check curves directly: NSEC crossings near a flat control tail can differ
  # substantially despite close curves. The estimator comparison above uses
  # ECx, whose crossing is on a steeper part of this fixture.
  skip_on_cran()
  f <- composed_gate_fixture()
  for (lev in c("a", "b")) {
    lf <- joint_level_fit(f$joint, lev)
    ndj <- bnec_newdata(lf, resolution = 25)
    ndg <- bnec_newdata(f$singles[[lev]], resolution = 25)
    pj <- brms::posterior_epred(f$joint$fit, newdata = ndj, re_formula = NA)
    pg <- brms::posterior_epred(pull_brmsfit(f$singles[[lev]]),
                                newdata = ndg, re_formula = NA)
    expect_lt(max(abs(apply(pj, 2, stats::median) -
                        apply(pg, 2, stats::median))), 0.01)
  }
})

test_that("the estimators and the plot follow each level's own equation", {
  skip_on_cran()
  f <- composed_gate_fixture()
  e <- suppressWarnings(suppressMessages(ecx(f$joint, ecx_val = 10)))
  expect_equal(e$level, c("a", "b"))
  expect_equal(length(joint_level_fit(f$joint, "a")$ne_posterior),
               brms::ndraws(f$joint$fit))
  expect_null(joint_level_fit(f$joint, "b")$ne_posterior)
  dat <- suppressWarnings(suppressMessages(ggbnec_data(f$joint)))
  # Read row-to-level assignments from indicator columns; a composed fit with
  # shared dispersion need not include the grouping factor in its formula.
  expect_equal(as.integer(table(dat$panel[!is.na(dat$nec_vals)])), c(3L, 3L))
  expect_equal(as.integer(table(joint_row_levels(f$joint))),
               c(nrow(nec_data), nrow(nec_data)))
  p <- suppressWarnings(suppressMessages(autoplot(f$joint)))
  expect_s3_class(p, "ggplot")
  # The annotation names what was read off each panel's own curve: a threshold
  # equation reports its nec parameter, a smooth one its NSEC. Read off the
  # plot rather than ggbnec_data(), which does not carry the tag.
  tagged <- p$layers[[which(vapply(p$layers, function(l)
    is.data.frame(l$data) && "tag" %in% names(l$data), logical(1)))[1]]]$data
  expect_equal(unique(as.character(tagged$tag[tagged$panel == "a"])), "NEC")
  expect_equal(unique(as.character(tagged$tag[tagged$panel == "b"])), "NSEC")
})

# Reuse the mixed threshold/smooth fixture to check both forms of nec().

test_that("the strict nec() gives NA where a level's equation has no nec", {
  skip_on_cran()
  f <- composed_gate_fixture()
  n <- suppressMessages(nec(f$joint))
  expect_s3_class(n, "data.frame")
  expect_equal(n$level, c("a", "b"))
  # The equation is in the table, so the NA reads as a property of ecx4param
  # rather than as a failure of the fit.
  expect_equal(n$model, c("nec3param", "ecx4param"))
  expect_equal(n$ne_type, c("NEC", NA_character_))
  expect_false(anyNA(unlist(n[1, c("Q50", "Q2.5", "Q97.5")])))
  expect_true(all(is.na(unlist(n[2, c("Q50", "Q2.5", "Q97.5")]))))
  expect_message(nec(f$joint), "no nec parameter")
  expect_message(nec(f$joint), "no_effect = TRUE")
  # The threshold level is the number nec() on that level alone returns.
  # as.numeric() on both sides: nec() carries a toxicity_estimate attribute
  # that the table column does not, and expect_equal() compares attributes.
  expect_equal(as.numeric(unlist(n[1, c("Q50", "Q2.5", "Q97.5")])),
               as.numeric(nec(joint_level_fit(f$joint, "a"))))
  # posterior = TRUE keeps one element per level, each of ndraws, and the
  # level with no nec parameter is NA throughout rather than zero: a vector of
  # zeros would read as a no-effect estimate at the origin.
  p <- suppressMessages(nec(f$joint, posterior = TRUE))
  expect_named(p, c("a", "b"))
  expect_equal(unname(lengths(p)),
               rep(brms::ndraws(f$joint$fit), 2))
  expect_true(all(is.na(p$b)))
  expect_false(anyNA(p$a))
  expect_equal(unname(attr(p, "model")), c("nec3param", "ecx4param"))
  expect_equal(unname(attr(p, "ne_type")), c("NEC", NA_character_))
})

test_that("no_effect = TRUE labels the no-effect estimate at every level", {
  skip_on_cran()
  f <- composed_gate_fixture()
  strict <- suppressMessages(nec(f$joint))
  ne <- suppressWarnings(suppressMessages(nec(f$joint, no_effect = TRUE)))
  expect_equal(ne$level, c("a", "b"))
  expect_equal(ne$model, c("nec3param", "ecx4param"))
  # One equation per level, so each row is a NEC or an NSEC and the table says
  # which. A bayesmanecfit cannot: its estimate is a weighted mixture of both.
  expect_equal(ne$ne_type, c("NEC", "NSEC"))
  expect_false(anyNA(ne$Q50))
  # The threshold level is the strict NEC unchanged.
  expect_equal(ne[1, c("Q50", "Q2.5", "Q97.5")],
               strict[1, c("Q50", "Q2.5", "Q97.5")])
  # Reuse the same single-level nsec() call so the smooth-level values agree
  # exactly; a separate crossing search need not do so.
  s <- suppressWarnings(suppressMessages(nsec(f$joint)))
  expect_equal(ne[2, c("Q50", "Q2.5", "Q97.5")],
               s[2, c("Q50", "Q2.5", "Q97.5")])
  pn <- suppressWarnings(suppressMessages(
    nec(f$joint, posterior = TRUE, no_effect = TRUE)
  ))
  sp <- suppressWarnings(suppressMessages(nsec(f$joint, posterior = TRUE)))
  expect_equal(as.numeric(pn$b), as.numeric(sp$b))
  expect_equal(unname(attr(pn, "ne_type")), c("NEC", "NSEC"))
  # And the annotation autoplot() draws names the same two types, so the
  # figure and the table cannot disagree about which level holds which.
  expect_equal(vapply(c("a", "b"), joint_level_is_threshold, logical(1),
                      object = f$joint, USE.NAMES = FALSE),
               ne$ne_type == "NEC")
})

test_that("a refit whose levels are all smooth refuses nec()", {
  # The refusal precedes any read of posterior draws, so a structural mock
  # reaches it.
  o <- structure(list(group_var = "site", levels = c("a", "b"),
                      models = list(a = "ecx4param", b = "ecxll5"),
                      level_spec = list(composed = TRUE)),
                 class = c("bayesnecjointfit", "bnecfit"))
  expect_error(nec(o), "nec\\(\\) is not defined at any level")
  expect_error(nec(o), "\"a\" \\(ecx4param\\) and \"b\" \\(ecxll5\\) have")
  expect_error(nec(o), "no_effect = TRUE")
  expect_error(nec(o, prob_vals = c(0.5, 0.7)), "central, lower and upper")
})

test_that("the joint annotation keeps the marks of a censored NSEC (#404)", {
  # Use a mock to ensure the smooth-level annotation retains censoring marks;
  # as.numeric() alone would turn a bound into an unmarked number.
  est <- c(Q50 = 2.5, Q2.5 = 1.5, Q97.5 = 3.2)
  attr(est, "censored_summary") <- list(bound = c("", "", ">="), upper = 3.2,
                                        lower = 0.1, n_above = 150L,
                                        n_below = 0L, n_draws = 4000L)
  attr(est, "resolution") <- 200
  local_mocked_bindings(
    joint_level_fit = function(object, level) list(ne_posterior = NULL),
    nsec = function(object, ...) est,
    .package = "bayesnec"
  )
  out <- joint_level_ne(list(), "a")
  expect_equal(unname(as.numeric(out)), c(2.5, 1.5, 3.2))
  expect_named(out, c("Estimate", "Q2.5", "Q97.5"))
  expect_equal(attr(out, "censored_summary")$bound, c("", "", ">="))
  # Only the record travels; the estimator's other attributes are not the
  # annotation's.
  expect_null(attr(out, "resolution"))
  # And the mark reaches the label, through the remapping every plotting path
  # applies before bind_nec().
  mapped <- remap_summary(out, identity, seq(0.1, 3.2, length.out = 10))
  labs <- bind_nec(data.frame(x = 1:3, y = 1:3), mapped)
  expect_equal(labs$nec_labs_u[4], ">=3.20")
  expect_equal(labs$nec_labs[4], "2.50")
})

test_that("a supplied formula with a non-syntactic name is refused (#398)", {
  # The grouped method rebuilds the crf() term from deparsed text as the
  # hurdle method does, so the same refusal comes first.
  g <- spread_group_fit()
  msgs <- character(0)
  err <- withCallingHandlers(
    tryCatch(refit_joint(g, formula = y ~ crf(`odd x`, "nec3param")),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, "not syntactic R names.*odd x")
  expect_false(any(grepl("Refitting jointly", msgs)))
})

test_that("a supplied formula with a leading minus in crf() is refused (#438)", {
  g <- spread_group_fit()
  msgs <- character(0)
  err <- withCallingHandlers(
    tryCatch(refit_joint(g, formula = y ~ crf(-x, "nec3param")),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, "is written with a leading minus")
  # The same refusal applies to other top-level formula operators.
  err <- withCallingHandlers(
    tryCatch(refit_joint(g, formula = y ~ crf(log(x) + 1, "nec3param")),
             error = conditionMessage),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(err, "has the formula operator + at its top level",
               fixed = TRUE)
  expect_false(any(grepl("Refitting jointly", msgs)))
})

test_that("a grouping variable with a non-syntactic name is refused (#398)", {
  # Check grouping-variable names before constructing the joint formula or
  # announcing a refit.
  g <- spread_group_fit()
  names(g$data)[names(g$data) == "site"] <- "odd site"
  g$group_var <- "odd site"
  for (m in list(NULL, "nec3param")) {
    msgs <- character(0)
    err <- withCallingHandlers(
      tryCatch(refit_joint(g, formula = if (is.null(m)) NULL else
                            y ~ crf(x, "nec3param")), error = conditionMessage),
      message = function(cnd) {
        msgs <<- c(msgs, conditionMessage(cnd))
        invokeRestart("muffleMessage")
      }
    )
    # Composed and dummy coded alike, before the refit is announced.
    expect_match(err, "grouping variable \"odd site\" is not a syntactic")
    expect_match(err, "\"odd.site\"", fixed = TRUE)
    expect_false(any(grepl("Refitting jointly", msgs)))
  }
})

test_that("a grouped fit accepts a grouping variable the refit refuses", {
  # A per-level fit never writes the grouping variable into a formula, so the
  # refusal belongs to refit_joint() alone. The first per-level bnec() call is
  # replaced, so that reaching it is the evidence and nothing is fitted.
  d <- rbind(transform(nec_data[, c("x", "y")], g = "a"),
             transform(nec_data[, c("x", "y")], g = "b"))
  names(d)[3] <- "odd site"
  local_mocked_bindings(
    bnec = function(...) stop("reached the per-level bnec() call"),
    .package = "bayesnec"
  )
  expect_error(
    suppressMessages(bnec(y ~ crf(x, "nec3param", by = `odd site`), data = d,
                          family = "beta", factorise = TRUE)),
    "reached the per-level bnec\\(\\) call"
  )
})

test_that("brms renames a level label and keeps the level order", {
  # Read coefficient names from brms's design matrix: sanitised labels need
  # not equal the original labels, and columns follow factor-level order.
  # lv is deliberately unsorted, so that order is not alphabetical.
  lv <- c("Site A", "site-b", "10", "2")
  d <- data.frame(x = rep(1:5, 4), y = seq(0.1, 0.9, length.out = 20),
                  site = factor(rep(lv, each = 5), levels = lv))
  sd <- brms::standata(
    brms::bf(y ~ top * exp(-x), top ~ 0 + site, nl = TRUE),
    data = d, family = gaussian()
  )
  cols <- paste0("b_top_", colnames(sd$X_top))
  expect_false(any(paste0("b_top_site", lv[1:2]) %in% cols))
  expect_equal(vapply(lv, joint_level_coef, character(1), vars = cols,
                      par = "top", group_var = "site", levels = lv),
               setNames(cols, lv))
})

test_that("a dummy-coded refit reads a level whose label brms renamed", {
  # Mock draws with brms's sanitised coefficient names. Pasting the original
  # label onto a prefix can miss both the NEC and the lower asymptote.
  draws <- list(b_bot_siteSiteA = c(0.10, 0.12, 0.14, 0.16),
                b_bot_siteSiteB = c(0.20, 0.22, 0.24, 0.26),
                b_nec_siteSiteA = c(1.1, 1.2, 1.3, 1.4),
                b_nec_siteSiteB = c(2.1, 2.2, 2.3, 2.4),
                b_phi_siteSiteA = c(4, 4, 4, 4),
                b_phi_siteSiteB = c(5, 5, 5, 5))
  local_mocked_bindings(
    variables = function(x, ...) names(draws),
    as_draws_df = function(x, variable = NULL, ...) {
      as.data.frame(draws[variable])
    },
    .package = "bayesnec"
  )
  lv <- c("Site A", "Site B")
  j <- allot_class(
    list(fit = structure(list(), class = "brmsfit"), group_var = "site",
         levels = lv, models = list(`Site A` = "nec4param",
                                    `Site B` = "nec4param"),
         model = "nec4param", bayesnecformula = bnf(y ~ crf(x, "nec4param")),
         level_spec = list(composed = FALSE)),
    c("bayesnecjointfit", "bnecfit")
  )
  expect_equal(joint_level_draws(j, "nec", "Site B"), draws$b_nec_siteSiteB)
  n <- nec(j)
  expect_equal(n$level, lv)
  expect_equal(n$Q50, c(1.25, 2.25))
  # The relative ECx is measured towards the level's own bot.
  expect_equal(ecx_asymptote(joint_level_fit(j, "Site A"), "relative"),
               draws$b_bot_siteSiteA)
  expect_equal(unname(joint_level_ne(j, "Site B")[["Estimate"]]), 2.25)
  e <- exceedance(j, threshold = 1.5)
  expect_equal(e$prob, c(0, 1))
  # A parameter the equation does not have is still absent rather than an
  # error, and a set of coefficients that cannot be matched to the levels is
  # refused rather than read by position.
  expect_null(joint_level_draws(j, "ec50", "Site A"))
  expect_error(joint_level_coef(names(draws)[1:2], "bot", "site",
                                c("Site A", "Site B", "Site C"), "Site A"),
               "cannot be matched to its levels")
})

test_that("the membership test is the nec group, not the equation name", {
  # mod_groups$nec is the group of equations that estimate a nec parameter.
  # A match on "ecx" in the name agrees across every equation shipped, so
  # only a name outside the convention separates the two rules.
  expect_true(joint_level_is_threshold(
    list(models = list(a = "neclin")), "a"))
  expect_false(joint_level_is_threshold(
    list(models = list(a = "ecxll5")), "a"))
  expect_false(joint_level_is_threshold(
    list(models = list(a = "ecxflat")), "a"))
  expect_setequal(c(mod_groups$nec, mod_groups$ecx), mod_groups$all)
  expect_length(intersect(mod_groups$nec, mod_groups$ecx), 0L)
})

# Each level's concentration range.

# Split the stored nec4param data into levels with different ranges so a
# whole-fit grid cannot substitute for either level's own concentrations.
level_split <- function() {
  d <- nec4param$fit$data
  d$site <- ifelse(d$x < 1, "low", "high")
  list(fit = nec4param$fit, bayesnecformula = nec4param$bayesnecformula,
       group_var = "site", data = d)
}

joint_level_view <- function(level_x) {
  structure(list(fit = nec4param$fit,
                 bayesnecformula = nec4param$bayesnecformula,
                 level_x = level_x),
            class = c("bayesnecjointlevel", "bayesnecfit", "bnecfit"))
}

test_that("a joint level's concentrations are read from its own rows", {
  obj <- level_split()
  d <- obj$data
  expect_equal(range(joint_level_x(obj, "low")), range(d$x[d$site == "low"]))
  expect_equal(range(joint_level_x(obj, "high")),
               range(d$x[d$site == "high"]))
  # Without a data column to read the level from, the whole data are used as
  # before, which is what a NULL leads to.
  expect_null(joint_level_x(modifyList(obj, list(data = NULL)), "low"))
  expect_null(joint_level_x(modifyList(obj, list(group_var = "plate")), "low"))
  expect_null(joint_level_x(obj, "absent"))
})

test_that("a joint level's grid and control value are its own", {
  captured <- NULL
  local_mocked_bindings(
    prediction_grid = function(fit, formula, x_range, resolution,
                               level_spec, x_control = NULL) {
      captured <<- x_range
      list(newdata = data.frame(x = x_range))
    },
    joint_level_spec = function(object, ...) NULL
  )
  lvl <- joint_level_view(c(0.5, 2, 3))
  bnec_newdata(lvl, resolution = 10)
  expect_equal(captured, c(0.5, 3))
  expect_equal(control_x(lvl), 0.5)
  # A range the caller supplies is used as given.
  bnec_newdata(lvl, resolution = 10, x_range = c(0.1, 9))
  expect_equal(captured, c(0.1, 9))
  # With no level values recorded, the whole data are used, as before.
  whole <- joint_level_view(NULL)
  bnec_newdata(whole, resolution = 10)
  expect_true(all(is.na(captured)))
  expect_equal(control_x(whole), min(nec4param$fit$data$x))
})

# Methods a joint refit defines and refuses. joint_split() needs no sampling.

test_that("every generic of a bayesnecfit has a joint method", {
  # Without one, the bnecfit or default method runs on a list that is not a
  # fit and fails without naming the cause.
  s3 <- getNamespaceInfo(asNamespace("bayesnec"), "S3methods")
  plain <- unique(s3[s3[, 2] == "bayesnecfit", 1])
  joint <- unique(s3[s3[, 2] == "bayesnecjointfit", 1])
  # group_model_label() is used only while printing separate grouped fits.
  expect_equal(setdiff(plain, c(joint, "group_model_label")), character(0))
  expect_false(is.null(getS3method("print", "jointsummary", optional = TRUE)))
})

test_that("a joint refit refuses amend, pull_out, c and +, saying why", {
  j <- joint_split()
  expect_error(amend(j, add = "nec3param"),
               paste0("amend() is not defined for a bayesnecjointfit, which",
                      " fits every level of \"site\" in one posterior."),
               fixed = TRUE)
  expect_error(amend(j, x_range = c(0, 1)),
               "nec() take those when called", fixed = TRUE)
  expect_error(amend(j, add = "nec3param"), "amend() the grouped fit",
               fixed = TRUE)
  expect_error(pull_out(j, model = "nec4param"),
               "name it in crf() in bnec() or in refit_joint(formula = )",
               fixed = TRUE)
  expect_error(amend(j, add = "nec3param"), "call bnec() again", fixed = TRUE)
  # Refused whichever side of the call the joint refit is on.
  expect_error(c(j, nec4param), "cannot join a set", fixed = TRUE)
  expect_error(c(nec4param, j), "cannot join a set", fixed = TRUE)
  expect_error(nec4param + j, "cannot join a set", fixed = TRUE)
})

test_that("the joint methods that read no draws describe the one fit", {
  j <- joint_split()
  expect_identical(pull_brmsfit(j), j$fit)
  # One brmsfit, so one set of priors, as get_priors() reads them from it.
  expect_identical(get_priors(j), get_priors(nec4param))
  expect_message(pull_best(j), "(low = nec4param, high = nec4param)",
                 fixed = TRUE)
  expect_identical(suppressMessages(pull_best(j)), j)
  expect_s3_class(failed_models(j), "bnecfailures")
  expect_length(failed_models(j), 0L)
  f <- formula(j)
  expect_named(f, c("low", "high"))
  expect_s3_class(f$high, "bayesnecformula")
  expect_equal(get_model_from_formula(f$high), "nec4param")
})

test_that("a joint newdata names its level, and update() keeps the model", {
  j <- joint_split()
  expect_error(fitted(j, newdata = data.frame(x = 1)),
               "`newdata` has no column \"site\"", fixed = TRUE)
  expect_error(predict(j, newdata = data.frame(x = 1, site = "mid")),
               "it holds \"mid\"", fixed = TRUE)
  expect_error(posterior_epred(j, newdata = data.frame(x = 1, site = NA)),
               "in every row", fixed = TRUE)
  expect_null(joint_newdata(j, NULL))
  # A composed refit reads an indicator column per level, written here from
  # the level column, so a grid written by hand needs only x and the level.
  j$level_spec$inds <- list(low = "bnecindlowLv2", high = "bnecindhighLv1")
  nd <- joint_newdata(j, data.frame(x = c(1, 2), site = c("high", "low")))
  expect_equal(levels(nd$site), c("low", "high"))
  expect_equal(nd$bnecindlowLv2, c(0, 1))
  expect_equal(nd$bnecindhighLv1, c(1, 0))
  # Each is refused before brms is reached.
  expect_error(update(j, family = Beta()), "keeps the family", fixed = TRUE)
  expect_error(update(j, family = Beta()), "call bnec() with that family",
               fixed = TRUE)
  expect_error(update(j, formula. = ~ .), "keeps its formula", fixed = TRUE)
  expect_error(update(j, formula. = ~ .), "pass it to bnec()", fixed = TRUE)
  expect_error(update(j, x_range = c(0, 1)), "`x_range` cannot be passed",
               fixed = TRUE)
  expect_error(update(j, prior_type = "regularizing"),
               "builds the default priors", fixed = TRUE)
  expect_error(update(j, newdata = j$data[j$data$site == "low", ]),
               "has no row at \"high\"", fixed = TRUE)
  expect_error(pp_check(j, newdata = j$data), "takes no `newdata`",
               fixed = TRUE)
})

test_that("`which` on a joint refit is refused by the joint class", {
  # Refused before any level is read, so that the message names the joint
  # class rather than the internal class of one level.
  j <- joint_split()
  msg <- "A bayesnecjointfit has no components"
  expect_error(nec(j, which = "growth"), msg)
  expect_error(ecx(j, which = "growth"), msg)
  expect_error(nsec(j, which = "survival"), msg)
  expect_error(ecnsec(j, which = "combined"), msg)
  expect_error(nec(j, which = "growth"), "one row per level of \"site\"",
               fixed = TRUE)
  expect_no_match(tryCatch(nec(j, which = "growth"),
                           error = conditionMessage),
                  "bayesnecjointlevel")
})

test_that("print() on a joint refit reports its equations and weights", {
  j <- joint_split()
  j$models <- c(low = "nec4param", high = "nec4param")
  j$family <- j$fit$family
  j$disp_by_level <- FALSE
  j$model_weight_share <- 0.9
  j$level_weights <- c(low = 1, high = 0.8)
  out <- paste(capture.output(print(j)), collapse = "\n")
  expect_match(out, "equation          : nec4param", fixed = TRUE)
  expect_match(out, "grouping variable : site", fixed = TRUE)
  expect_match(out, "levels            : low, high", fixed = TRUE)
  expect_match(out, "dispersion        : shared", fixed = TRUE)
  expect_match(out, "summed weight     : 0.9 of the available weight",
               fixed = TRUE)
  expect_match(out, "weight at level   : low 1, high 0.8", fixed = TRUE)
  expect_match(out, "b_<parameter>_site<level>", fixed = TRUE)
  # Levels fitted different equations name each one and its tag, and no
  # summed-weight share is reported, since no equation was imposed.
  j$models <- c(low = "nec4param", high = "ecx4param")
  j$level_spec$tags <- list(low = "lowLv2", high = "highLv1")
  j$model_weight_share <- NA_real_
  j$disp_by_level <- TRUE
  out <- paste(capture.output(print(j)), collapse = "\n")
  expect_match(out, "equations         : low = nec4param, high = ecx4param",
               fixed = TRUE)
  expect_match(out, "dispersion        : per level", fixed = TRUE)
  expect_match(out, "low = lowLv2, high = highLv1", fixed = TRUE)
  expect_no_match(out, "summed weight", fixed = TRUE)
  j$family <- brms::brmsfamily("binomial", link = "identity")
  out <- paste(capture.output(print(j)), collapse = "\n")
  expect_match(out, "dispersion        : none", fixed = TRUE)
})

# The methods a joint refit shares with a bayesnecfit, on the fitted refits.

test_that("summary() of a joint refit gives the estimator rows per level", {
  skip_on_cran()
  for (f in list(joint_gate_fixture(), composed_gate_fixture())) {
    j <- f$joint
    s <- suppressWarnings(suppressMessages(
      summary(j, ecx = TRUE, ecx_vals = c(10, 50))
    ))
    expect_s3_class(s, "jointsummary")
    # The rows are the estimator tables themselves, so they cannot disagree.
    expect_equal(s$ne, suppressWarnings(suppressMessages(
      nec(j, no_effect = TRUE)
    )))
    expect_equal(s$ecs$EC50, suppressWarnings(suppressMessages(
      ecx(j, ecx_val = 50)
    )))
    expect_equal(rownames(s$bayesr2), j$levels)
    expect_true(all(s$bayesr2[, "Estimate"] > 0 & s$bayesr2[, "Estimate"] < 1))
    expect_named(s$rhat_issues, j$levels)
    expect_equal(s$divergences,
                 sum(brms::nuts_params(j$fit, pars = "divergent__")$Value))
    expect_equal(s$divergence_draws, brms::ndraws(j$fit))
    expect_equal(s$divergence_cutoff, 0.00125)
    out <- paste(capture.output(print(s)), collapse = "\n")
    expect_match(out, "a: nec3param (NEC)", fixed = TRUE)
    expect_match(out, "b EC50", fixed = TRUE)
  }
  # The composed fixture fits a smooth equation at b, read as an NSEC.
  expect_match(out, "b: ecx4param (NSEC)", fixed = TRUE)
  expect_match(out, "equations         : a = nec3param, b = ecx4param",
               fixed = TRUE)
  expect_match(out, "An NSEC is read off the fitted curve", fixed = TRUE)
  # print() warns of a level that fails the Rhat cutoff.
  bad <- suppressWarnings(suppressMessages(summary(j, rhat_cutoff = 0.5)))
  expect_warning(capture.output(print(bad)), "Rhat > 0.5", fixed = TRUE)
  # It warns where the divergences of the whole fit exceed the proportion.
  div <- suppressWarnings(suppressMessages(summary(j)))
  div$divergences <- 17
  div$divergence_draws <- 8000
  expect_warning(capture.output(print(div)), paste0(
    "17 divergent transitions after warmup (0.21% of 8000 draws), more",
    " than 0.125%."
  ), fixed = TRUE)
  div$divergences <- 10
  expect_no_warning(capture.output(print(div)))
  # A summary stored before the draws were recorded holds a count cutoff.
  div$divergence_draws <- NULL
  div$divergence_cutoff <- 9
  expect_warning(capture.output(print(div)),
                 "10 divergent transitions after warmup, more than 9.",
                 fixed = TRUE)
})

test_that("plot() of a joint refit draws each level's own panel", {
  skip_on_cran()
  f <- composed_gate_fixture()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(suppressMessages(plot(f$joint, add_ec10 = TRUE)))
  panels <- list()
  local_mocked_bindings(
    draw_fit_panel = function(x_dat, y_dat, x_vec, curve, nec, ec10,
                              nec_tag, ...) {
      panels[[length(panels) + 1]] <<- list(n = length(y_dat), tag = nec_tag,
                                            nec = nec)
      graphics::plot.new()
    }
  )
  suppressMessages(plot(f$joint))
  expect_length(panels, 2L)
  expect_equal(vapply(panels, `[[`, character(1), "tag"), c("NEC", "NSEC"))
  expect_equal(vapply(panels, `[[`, integer(1), "n"),
               rep(nrow(nec_data), 2))
  # Each annotation is the no-effect estimate nec() returns at that level.
  ne <- suppressWarnings(suppressMessages(nec(f$joint, no_effect = TRUE)))
  for (i in 1:2) {
    expect_equal(unname(as.numeric(panels[[i]]$nec)),
                 unname(unlist(ne[i, c("Q50", "Q2.5", "Q97.5")])))
  }
})

test_that("the joint predictions are those of the fit at each row's level", {
  skip_on_cran()
  f <- composed_gate_fixture()
  j <- f$joint
  # Without newdata, the fitted rows of every level, as for a bayesnecfit.
  expect_equal(fitted(j), fitted(j$fit))
  expect_equal(dim(predict(j)), c(nrow(j$fit$data), 4L))
  # A grid written by hand names the level; the indicators are added to it.
  nd <- data.frame(x = c(0.5, 2), site = c("b", "a"))
  expect_equal(posterior_epred(j, newdata = nd),
               brms::posterior_epred(j$fit, newdata = joint_newdata(j, nd)))
  grid <- bnec_newdata(j, resolution = 4)
  expect_equal(fitted(j, newdata = grid), fitted(j$fit, newdata = grid))
  expect_equal(dim(posterior_predict(j, newdata = nd)),
               c(brms::ndraws(j$fit), 2L))
})

test_that("a joint negative-binomial level reads constant shape draws", {
  joint <- joint_split()
  joint$fit$family <- brms::hurdle_negbinomial()
  level <- joint_level_fit(joint, "a")
  shape_calls <- 0L
  local_mocked_bindings(
    factorised_count_epred = function(fit, formula, newdata, dpar, ...) {
      expect_identical(fit$family$family, "hurdle_negbinomial")
      expect_identical(dpar, "shape")
      expect_equal(nrow(newdata), 1L)
      shape_calls <<- shape_calls + 1L
      matrix(c(2, 4), ncol = 1)
    },
    .package = "bayesnec"
  )
  actual <- count_positive_asymptote(
    level, "mu", c(1, 2), bnec_newdata(level, resolution = 2)
  )
  expected <- as.numeric(hurdle_positive_mean(
    c(1, 2), "hurdle_negbinomial", matrix(c(2, 4), ncol = 1)
  ))
  expect_equal(actual, expected)
  expect_identical(shape_calls, 1L)
})

test_that("relative ECx uses shape draws on a joint negative-binomial fit", {
  joint <- joint_split()
  joint$fit$family <- brms::hurdle_negbinomial()
  shape_calls <- 0L
  local_mocked_bindings(
    factorised_count_epred = function(fit, formula, newdata, dpar, ...) {
      n <- brms::ndraws(fit)
      if (identical(dpar, "shape")) {
        shape_calls <<- shape_calls + 1L
        return(matrix(2, nrow = n, ncol = nrow(newdata)))
      }
      expect_identical(dpar, "mu")
      matrix(rep(10 - 2 * newdata$x, each = n), nrow = n)
    },
    .package = "bayesnec"
  )
  result <- suppressWarnings(suppressMessages(
    ecx(joint, ecx_val = 10, dpar = "mu", type = "relative",
        resolution = 10)
  ))
  expect_equal(result$level, c("low", "high"))
  expect_true(all(is.finite(result$Q50)))
  expect_gt(shape_calls, 0L)
})

test_that("joint prediction methods refuse an unused level", {
  joint <- joint_split()
  for (predictor in list(stats::fitted, stats::predict,
                         brms::posterior_epred, brms::posterior_predict)) {
    expect_error(predictor(joint, level = "a"),
                 "Use newdata with rows for one level")
  }
})

test_that("joint methods that return every level refuse a level", {
  joint <- joint_split()
  methods <- list(rhat = rhat, curve_params = curve_params,
                  formula = stats::formula, model.frame = stats::model.frame,
                  check_fit = check_fit, check_chains = check_chains,
                  plot = plot, autoplot = ggplot2::autoplot,
                  ggbnec_data = ggbnec_data, pp_check = brms::pp_check,
                  pull_brmsfit = pull_brmsfit)
  for (name in names(methods)) {
    expect_error(methods[[name]](joint, level = "low"),
                 paste0(name, "() on a bayesnecjointfit returns every level"),
                 fixed = TRUE)
  }
})

test_that("a joint-level adapter exposes estimators only", {
  level <- joint_level_fit(joint_split(), "a")
  expect_identical(class(level), "bayesnecjointlevel")
  expect_false(inherits(level, "bayesnecfit"))
  for (name in c("nec", "nsec", "ecx", "ecnsec")) {
    expect_true(is.function(getS3method(name, "bayesnecjointlevel")))
  }
  expect_error(stats::fitted(level),
               "unavailable for a bayesnecjointlevel")
  for (name in c("predict", "posterior_epred",
                 "posterior_predict", "check_fit", "pp_check", "rhat",
                 "check_chains", "check_priors", "summary", "update", "c")) {
    expect_null(getS3method(name, "bayesnecjointlevel", optional = TRUE))
  }
})

test_that("joint predictions use only rows of a requested level", {
  skip_on_cran()
  j <- composed_gate_fixture()$joint
  rows <- joint_level_rows(j)
  nd <- j$fit$data[rows$b[1:3], c("x", "site"), drop = FALSE]
  expect_equal(nrow(fitted(j, newdata = nd)), 3L)
  expect_equal(nrow(predict(j, newdata = nd)), 3L)
  expect_equal(dim(posterior_epred(j, newdata = nd, ndraws = 4)),
               c(4L, 3L))
  expect_equal(dim(posterior_predict(j, newdata = nd, ndraws = 4)),
               c(4L, 3L))
  expect_true(all(as.character(nd$site) == "b"))
})

test_that("pp_check() on a joint refit checks each level on its own rows", {
  skip_on_cran()
  f <- joint_gate_fixture()
  pp <- suppressMessages(pp_check(f$joint, ndraws = 10))
  expect_named(pp, c("a", "b"))
  expect_s3_class(pp$b, "ggplot")
  expect_equal(pp$b$labels$title, "site = b")
})

test_that("rhat() on a joint refit reports each level's own coefficients", {
  skip_on_cran()
  r <- rhat(joint_gate_fixture()$joint)
  expect_named(r, c("a", "b"))
  expect_true(all(c("top_sitea", "beta_sitea", "nec_sitea", "phi_sitea",
                    "lp__") %in% names(r$a$rhat_vals)))
  expect_false(any(grepl("siteb", names(r$a$rhat_vals))))
  expect_false(r$a$failed)
  expect_true(rhat(joint_gate_fixture()$joint, rhat_cutoff = 0.5)$b$failed)
  rc <- rhat(composed_gate_fixture()$joint)
  expect_true("necaLv1" %in% names(rc$a$rhat_vals))
  expect_false("ec50bLv2" %in% names(rc$a$rhat_vals))
  expect_true("ec50bLv2" %in% names(rc$b$rhat_vals))
})

test_that("check_chains() and check_priors() draw a page per level", {
  skip_on_cran()
  j <- composed_gate_fixture()$joint
  pages <- joint_fixef_pages(j)
  expect_named(pages, c("a", "b"))
  expect_setequal(pages$a$pars, c("topaLv1_Intercept", "betaaLv1_Intercept",
                                  "necaLv1_Intercept", "phi_sitea"))
  # Every population-level parameter is on exactly one page.
  expect_setequal(unlist(lapply(pages, `[[`, "pars"), use.names = FALSE),
                  rownames(brms::fixef(j$fit)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(check_chains(j))
  plots <- check_priors(j, ask = FALSE)
  expect_named(plots, c("a", "b"))
  expect_s3_class(plots$b, "ggplot")
  expect_setequal(unique(plots$b$data$ind),
                  c("botbLv2", "ec50bLv2", "topbLv2", "betabLv2", "phi_siteb"))
  # Each coefficient's prior draws are drawn beside its posterior.
  expect_setequal(unique(plots$b$data$Type), c("Prior", "Posterior"))
})

test_that("check_fit() on a joint refit gives one table per level", {
  skip_on_cran()
  f <- joint_gate_fixture()
  j <- f$joint
  checked <- collect_warnings(check_fit(j, ndraws = 100))
  # Each level's unreplicated predictor is binned, and the warning names it.
  expect_match(checked$warnings[1], "^Level a: The predictor has unreplicated")
  expect_match(checked$warnings[2], "^Level b: The predictor has unreplicated")
  cf <- checked$value
  expect_s3_class(cf, "checkfit_group")
  expect_named(cf$fits, c("a", "b"))
  expect_s3_class(cf$fits$a, "checkfit")
  expect_equal(sum(cf$fits$a$n), nrow(nec_data))
  expect_equal(attr(cf$fits$b, "model"), "nec3param")
  # Level b's response is level a's scaled by 0.6, and its table shows that.
  expect_equal(cf$fits$b$obs_mean, 0.6 * cf$fits$a$obs_mean,
               tolerance = 0.05)
  # One value per fitted row is split by level.
  grp <- rep(seq_len(5), length.out = nrow(j$fit$data))
  expect_equal(nrow(check_fit(j, group = grp, ndraws = 50)$fits$a), 5L)
  expect_error(check_fit(j, group = 1:3), "one non-missing value per row")
})

test_that("curve_params() on a joint refit gives each level's equation", {
  skip_on_cran()
  j <- composed_gate_fixture()$joint
  cp <- suppressMessages(curve_params(j))
  expect_equal(names(cp)[1], "level")
  expect_equal(cp$parameter[cp$level == "a"], c("top", "beta", "nec"))
  expect_equal(cp$parameter[cp$level == "b"], c("top", "bot", "beta", "ec50"))
  expect_equal(unique(cp$model[cp$level == "b"]), "ecx4param")
  expect_true(all(cp$wi == 1))
  # The nec row of a threshold level is the number nec() returns there.
  expect_equal(cp$Estimate[cp$level == "a" & cp$parameter == "nec"],
               suppressMessages(nec(j))$Q50[1])
  # The draws are the level's own coefficients.
  d <- curve_params(j, summary = FALSE)
  expect_named(d, c("a", "b"))
  expect_equal(unname(d$b$ecx4param[, "ec50"]),
               brms::as_draws_df(j$fit, variable = "b_ec50bLv2_Intercept")$
                 b_ec50bLv2_Intercept)
  g <- joint_gate_fixture()$joint
  cg <- suppressMessages(curve_params(g))
  expect_equal(cg$Estimate[cg$level == "b" & cg$parameter == "top"],
               stats::median(brms::as_draws_df(g$fit, variable = "b_top_siteb")$
                               b_top_siteb))
})

test_that("formula() splits a joint refit by level and model.frame() binds it", {
  skip_on_cran()
  f <- composed_gate_fixture()
  j <- f$joint
  fo <- formula(j)
  expect_named(fo, c("a", "b"))
  expect_equal(get_model_from_formula(fo$a), "nec3param")
  expect_equal(get_model_from_formula(fo$b), "ecx4param")
  mf <- model.frame(j)
  expect_s3_class(mf, "data.frame")
  expect_equal(names(mf)[1], "level")
  expect_equal(unique(mf$level), c("a", "b"))
  expect_equal(nrow(mf), nrow(j$fit$data))
  expect_true(all(mf$bnecindbLv2[mf$level == "b"] == 1))
  expect_equal(mf$x[mf$level == "a"], f$data$x[f$data$site == "a"])
})

test_that("update() refits a joint refit and keeps its levels", {
  skip_on_cran()
  f <- joint_gate_fixture()
  j <- f$joint
  brm_opts <- list(iter = 300, warmup = 150, chains = 2, seed = 3,
                   refresh = 0)
  u <- suppressWarnings(suppressMessages(do.call(update, c(list(j),
                                                           brm_opts))))
  expect_s3_class(u, "bayesnecjointfit")
  expect_equal(brms::ndraws(u$fit), 300)
  expect_equal(u$levels, j$levels)
  expect_identical(u$data, j$data)
  # New data refit the same model, and level b's coefficients follow them.
  nd <- f$data
  b <- nd$site == "b"
  nd$y[b] <- pmin(nd$y[b] * 1.3, 0.999)
  u2 <- suppressWarnings(suppressMessages(do.call(update, c(
    list(j, newdata = nd), brm_opts
  ))))
  expect_equal(u2$fit$data$y, nd$y)
  expect_equal(levels(u2$data$site), c("a", "b"))
  top_b <- function(x) {
    stats::median(brms::as_draws_df(x$fit, variable = "b_top_siteb")$
                    b_top_siteb)
  }
  expect_gt(top_b(u2), top_b(j) * 1.2)
})

test_that("check_sampling() and screen_models() read a joint refit per level", {
  skip_on_cran()
  j <- joint_gate_fixture()$joint
  tab <- check_sampling(j)
  expect_equal(tab$level, c("a", "b"))
  expect_equal(tab$model, c("nec3param", "nec3param"))
  # Each row reduces over the parameters rhat() reports for that level.
  expect_equal(tab$max_rhat[2], max(rhat(j)$b$rhat_vals))
  expect_equal(tab$n_divergent,
               rep(sum(brms::nuts_params(j$fit, pars = "divergent__")$Value),
                   2))
  # The count is for the whole fit, so the ratio uses the whole fit's draws.
  expect_equal(tab$divergent_ratio, tab$n_divergent / brms::ndraws(j$fit))
  expect_message(out <- screen_models(j),
                 "All 2 levels of the joint refit passed", fixed = TRUE)
  expect_identical(out, j)
  # No level can be dropped, so a failure stops with each level named.
  expect_error(screen_models(j, rhat_cutoff = 0.5),
               "  -  b (nec3param): Rhat", fixed = TRUE)
})
