level_data <- data.frame(
  x = rep(c(0, 1, 2, 4), each = 4, times = 2),
  y = rep(c(1.1, 0.9, 0.8, 0.6), each = 4, times = 2) +
    c(0.02, -0.02, 0.01, -0.01),
  metal = rep(c("Cu", "Zn"), each = 16)
)
level_formula <- y ~ crf(x, "nec4param", by = metal)
cu_top <- brms::prior_string("normal(1, 0.2)", nlpar = "top")
zn_top <- brms::prior_string("normal(1, 0.5)", nlpar = "top")

level_call <- function(prior, data = level_data, formula = level_formula, ...) {
  bnec_unmocked(formula, data, family = gaussian(), factorise = TRUE,
                prior = prior, seed = 744, ...)
}

test_that("each level receives its own prior in factor order", {
  local_mocked_bindings(bnec = function(..., prior = NULL) prior)
  p <- list(Zn = zn_top, Cu = cu_top)
  expect_identical(suppressMessages(level_call(p))$fits, p[c("Cu", "Zn")])
  p$Zn <- list(nec3param = zn_top, nec4param = cu_top)
  f <- y ~ crf(x, list(Cu = "nec4param", Zn = c("nec3param", "nec4param")),
               by = metal)
  fit <- suppressMessages(level_call(p, formula = f))
  expect_identical(fit$fits, p[c("Cu", "Zn")])
  common <- suppressMessages(level_call(cu_top))
  expect_identical(common$fits, list(Cu = cu_top, Zn = cu_top))
})

test_that("an equation list still applies wherever the equation is fitted", {
  p <- list(ecxll5 = cu_top)
  local_mocked_bindings(bnec = function(formula, data, family, ..., prior) {
    expect_identical(prior, p)
    suppressWarnings(get_priors(formula, data, family, prior = prior))
  })
  f <- y ~ crf(x, list(Cu = "ecxll5", Zn = "nec3param"), by = metal)
  fit <- suppressMessages(level_call(p, formula = f))
  expect_equal(fit$fits$Cu$prior[fit$fits$Cu$nlpar == "top"], cu_top$prior)
  expect_equal(fit$fits$Zn, get_priors(y ~ crf(x, "nec3param"),
                                      level_data[level_data$metal == "Zn", ],
                                      family = gaussian()))
})

test_that("an omitted level uses defaults from its own observations", {
  local_mocked_bindings(bnec = function(formula, data, family, ..., prior = NULL) {
    suppressWarnings(get_priors(formula, data, family, prior = prior,
                                 prior_type = "regularizing"))
  })
  d <- level_data
  d$y[d$metal == "Zn"] <- d$y[d$metal == "Zn"] * 2
  messages <- capture_messages(
    fit <- level_call(list(Cu = cu_top), d, prior_type = "regularizing")
  )
  omitted <- grep("No prior supplied", messages, value = TRUE)
  expect_length(omitted, 1)
  expect_match(omitted, 'level "Zn".*prior_type = "regularizing"')
  expect_match(omitted, "asymptote_observed = TRUE")
  expect_equal(fit$fits$Zn, get_priors(y ~ crf(x, "nec4param"),
                                      d[d$metal == "Zn", ], family = gaussian(),
                                      prior_type = "regularizing"))
})

test_that("a bad prior at any level prevents every fit", {
  calls <- 0L
  local_mocked_bindings(bnec = function(...) calls <<- calls + 1L)
  expect_error(level_call(list(Cu = cu_top, nec4param = zn_top)), "mix level")
  expect_error(level_call(list(Cu = cu_top, Z = zn_top)), "neither an observed")
  expect_error(level_call(list(nec = cu_top)), "neither an observed")
  d <- level_data
  d$metal[d$metal == "Zn"] <- "nec3param"
  expect_error(level_call(list(nec3param = zn_top), d), "both a level")
  expect_error(level_call(list(Cu = cu_top, Cu = zn_top)), "Duplicate level")
  expect_error(level_call(list(Cu = cu_top, zn_top)), "Name each prior")
  expect_error(level_call(list(Cu = cu_top, Zn = NULL)), 'Omit level "Zn"')
  expect_error(level_call(list(Cu = cu_top, Zn = list(bad = zn_top))),
               "Level Zn.*not an equation")
  expect_error(level_call(list(Cu = cu_top, Zn = list(zn_top))),
               "Level Zn.*named list")
  invalid <- brms::prior_string("normal(1, 0)", nlpar = "top")
  expect_error(level_call(list(Cu = cu_top, Zn = invalid)), "Level Zn.*scale")
  expect_identical(calls, 0L)
})

test_that("the control check uses the prior at the unobserved control", {
  d <- level_data[!(level_data$metal == "Zn" & level_data$x == 0), ]
  local_mocked_bindings(bnec = function(...) list())
  run <- function(p) suppressMessages(level_call(
    p, d, x_control = 0, prior_type = "regularizing"
  ))
  expect_error(run(list(Cu = cu_top)), "Level Zn.*Supply a prior for `top`")
  expect_no_error(run(list(Zn = list(nec4param = zn_top))))
})

test_that("the flatness report covers only levels using sensitive defaults", {
  local_mocked_bindings(bnec = function(...) list())
  full <- get_priors(y ~ crf(x, "nec4param"), level_data, family = gaussian())
  messages <- capture_messages(level_call(list(Cu = full, Zn = zn_top)))
  report <- grep("still declining", messages, value = TRUE)
  expect_length(report, 1)
  expect_match(report, 'level "Zn"')
  expect_false(grepl('level "Cu"', report))
})

test_that("a supplied bot covers only the level with a negative response", {
  d <- level_data
  d$y[d$metal == "Zn"] <- d$y[d$metal == "Zn"] - 2
  bot <- brms::prior_string("normal(-2, 0.5)", nlpar = "bot")
  local_mocked_bindings(bnec = function(...) list())
  run <- function(p) suppressMessages(level_call(p, d, asymptote_observed = FALSE))
  expect_error(run(list(Cu = bot)), "Level Zn.*`prior` argument")
  expect_no_error(run(list(Zn = bot)))
  f <- y ~ crf(x, list(Cu = "nec4param", Zn = "nec3param"), by = metal)
  expect_no_error(suppressMessages(level_call(
    NULL, d, f, asymptote_observed = FALSE
  )))
})

test_that("grouped refits explain which priors they take", {
  local_mocked_bindings(bnec = function(...) nec4param)
  fit <- suppressMessages(level_call(NULL))
  p <- list(Cu = cu_top, Zn = list(nec4param = zn_top))
  expect_error(update(fit, prior = p), "one brmsprior for all levels")
  expect_error(amend(fit, add = "nec3param", priors = p), "named by equation")
  expect_error(refit_failing(fit, prior = p), "only sampler settings")
  expect_error(refit_joint(fit, prior = p), "one brmsprior")
})

test_that("a joint formula rejects a list of separate priors", {
  for (p in list(list(Cu = cu_top), list(Zn = list(nec4param = zn_top)))) {
    expect_error(get_priors(level_formula, level_data, family = gaussian(),
                            prior = p), "one brmsprior")
    expect_error(bnec(level_formula, level_data, family = gaussian(),
                      prior = p), "one brmsprior")
  }
  joint <- get_priors(level_formula, level_data, family = gaussian())
  expect_equal(get_priors(level_formula, level_data, family = gaussian(),
                          prior = joint), joint)
})

mock_level_sampler <- function(env = parent.frame()) {
  local_mocked_bindings(
    brm = function(formula, data, family, prior, ...) {
      structure(list(formula = formula, data = data, family = family,
                     prior = prior, algorithm = "sampling"), class = "brmsfit")
    },
    are_chains_correct = function(...) TRUE,
    expand_nec = function(x, ...) x,
    .package = "bayesnec", .env = env
  )
}

test_that("a joint refit inherits the prior supplied only for zinc", {
  mock_level_sampler()
  d <- level_data
  d$y[d$metal == "Zn"] <- d$y[d$metal == "Zn"] - 2
  bot <- brms::prior_string("normal(-2, 0.5)", nlpar = "bot")
  fit <- suppressWarnings(suppressMessages(level_call(
    list(Zn = bot), d, asymptote_observed = FALSE, init = "random"
  )))
  expect_warning(
    refit <- suppressMessages(refit_joint(fit, init = "random", seed = 744)),
    'nec4param at level "Zn" has no entry'
  )
  joint <- get_priors(refit)
  for (level in fit$levels) {
    own <- get_priors(fit, level = level)
    row <- joint$nlpar == "bot" & joint$coef == paste0("metal", level)
    expect_equal(joint$prior[row], own$prior[own$nlpar == "bot"])
  }
  expect_equal(joint$prior[joint$nlpar == "bot" & joint$coef == "metalZn"],
               bot$prior)
  fit$fits$Zn$call_args["prior"] <- list(NULL)
  expect_error(suppressMessages(refit_joint(fit, init = "random", seed = 744)),
               "negative values")
})

test_that("a supplied bot needs no positive observation at its level", {
  mock_level_sampler()
  d <- level_data
  d$y[d$metal == "Zn"] <- 0
  bot <- brms::prior_string("normal(-1, 0.5)", nlpar = "bot")
  expect_error(suppressMessages(level_call(
    list(Zn = zn_top), d, asymptote_observed = FALSE, init = "random"
  )), "Level Zn.*no value above that floor")
  expect_warning(fit <- suppressMessages(level_call(
    list(Zn = bot), d, asymptote_observed = FALSE, init = "random"
  )), "has no entry for beta, top, nec")
  zn <- get_priors(fit, level = "Zn")
  expect_setequal(zn$nlpar, c("top", "bot", "beta", "nec"))
  expect_identical(zn$prior[zn$nlpar == "bot"], bot$prior)
  expect_identical(zn$prior[zn$nlpar == "top"], "normal(0, 1)")
  expect_true(is.na(zn$ub[zn$nlpar == "nec"]))
  expect_warning(refit <- suppressMessages(refit_joint(
    fit, init = "random", seed = 744
  )), 'nec4param at level "Zn" has no entry')
  joint <- get_priors(refit)
  for (par in zn$nlpar) {
    row <- joint$nlpar == par & joint$coef == "metalZn"
    expect_identical(joint$prior[row], zn$prior[zn$nlpar == par])
  }
})

test_that("normal priors for a constant level have a positive scale", {
  d <- level_data
  d$y[d$metal == "Zn"] <- -5
  for (type in c("uninformative", "regularizing")) {
    p <- get_priors(level_formula, d, family = gaussian(), prior_type = type)
    zinc <- p$coef == "metalZn" & p$nlpar %in% c("top", "bot")
    expect_identical(p$prior[zinc], rep("normal(-5, 0.5)", 2))
    expect_equal(get_priors(level_formula, d, family = gaussian(),
                            prior_type = type, prior = p), p)
  }
})

test_that("a joint refit keeps the defaults used by an added equation", {
  mock_level_sampler()
  local_mocked_bindings(
    make_good_inits = function(...) list(random = "random"),
    extract_simdat = function(...) {
      list(iter = 200, warmup = 100, thin = 1, chains = 2, sample_prior = "yes")
    },
    expand_manec = function(mod_fits, ...) {
      list(mod_fits = mod_fits,
           mod_stats = data.frame(wi = c(0.2, 0.8), row.names = names(mod_fits)))
    }
  )
  fit <- suppressWarnings(suppressMessages(level_call(
    list(Cu = cu_top, Zn = zn_top), init = "random"
  )))
  changed <- suppressMessages(amend(fit, add = "nec3param"))
  joint <- get_priors(suppressMessages(refit_joint(
    changed, formula = y ~ crf(x, "nec3param"), seed = 744, init = "random"
  )))
  for (level in fit$levels) {
    own <- get_priors(changed, level = level)
    added <- own$nec3param
    old <- own$nec4param
    top <- added$prior[added$nlpar == "top"]
    expect_false(identical(top, old$prior[old$nlpar == "top"]))
    row <- joint$nlpar == "top" & joint$coef == paste0("metal", level)
    expect_identical(joint$prior[row], top)
  }
  changed <- suppressMessages(amend(fit, add = "nec3param",
                                    prior_type = "regularizing"))
  joint <- get_priors(suppressMessages(refit_joint(
    changed, formula = y ~ crf(x, "nec3param"), seed = 744, init = "random"
  )))
  added <- get_priors(changed, level = "Zn")$nec3param
  expect_identical(joint$prior[joint$nlpar == "top" & joint$coef == "metalZn"],
                   added$prior[added$nlpar == "top"])
  bound <- joint$nlpar == "beta" & !nzchar(joint$coef)
  expect_equal(as.numeric(joint$ub[bound]), as.numeric(added$ub[added$nlpar == "beta"]))
})

test_that("a new joint equation takes only priors intended for it", {
  mock_level_sampler()
  old <- brms::prior_string("normal(-5, 0.1)", nlpar = "beta")
  new <- brms::prior_string("normal(1, 0.5)", nlpar = "beta")
  old_sigma <- brms::prior_string("exponential(77)", class = "sigma", lb = 0)
  new_sigma <- brms::prior_string("exponential(6)", class = "sigma")
  priors <- list(Cu = list(ecxll4 = old + old_sigma,
                           nec3param = new + new_sigma),
                 Zn = old + old_sigma)
  fit <- suppressWarnings(suppressMessages(level_call(
    priors, formula = y ~ crf(x, "ecxll4", by = metal), init = "random"
  )))
  refit <- function(...) {
    get_priors(suppressWarnings(suppressMessages(refit_joint(
      fit, formula = y ~ crf(x, "nec3param"), init = "random", seed = 744, ...
    ))))
  }
  joint <- refit()
  beta <- function(p, coef) p$prior[p$nlpar == "beta" & p$coef == coef]
  expect_identical(beta(joint, "metalCu"), new$prior)
  expect_identical(beta(joint, "metalZn"), "normal(0, 5)")
  sigma <- joint[joint$dpar == "sigma", ]
  expect_identical(sigma$prior[sigma$coef == "metalCu"], new_sigma$prior)
  expect_identical(sigma$prior[sigma$coef == "metalZn"], old_sigma$prior)
  expect_equal(as.numeric(sigma$lb[!nzchar(sigma$coef)]), 0)
  override <- brms::prior_string("normal(2, 1)", nlpar = "beta", coef = "metalZn")
  disp <- brms::prior_string("exponential(3)", coef = "metalCu", dpar = "sigma")
  changed <- refit(prior = override + disp)
  expect_identical(beta(changed, "metalZn"), override$prior)
  expect_identical(changed$prior[changed$dpar == "sigma" &
                                 changed$coef == "metalCu"], disp$prior)
})

mock_level_update <- function(env = parent.frame()) {
  mock_level_sampler(env)
  local_refit_update(function(object, ..., prior = NULL, newdata = NULL) {
    if (!inherits(object, "brmsfit")) {
      return(stats::update(object, ..., prior = prior, newdata = newdata))
    }
    if (!is.null(newdata)) object$data <- newdata
    family <- list(...)[["family"]]
    if (!is.null(family)) object$family <- family
    if (!is.null(prior)) object$prior <- c(object$prior, prior, replace = TRUE)
    object
  }, .env = env)
}

test_that("a partial update preserves each level's other supplied priors", {
  mock_level_update()
  beta <- brms::prior_string("normal(0, 2)", nlpar = "beta")
  old <- brms::prior_string("normal(0, 4)", nlpar = "beta")
  priors <- list(Cu = cu_top + old,
                 Zn = list(nec4param = zn_top, nec3param = cu_top))
  fit <- suppressWarnings(suppressMessages(level_call(priors, init = "random")))
  updated <- update(fit, prior = beta)
  unchanged <- update(updated, prior = NULL)
  expect_identical(unchanged$fits$Zn$call_args$prior$nec3param, cu_top)
  # Rebuilding the defaults uses the explicit rows saved by update().
  joint <- get_priors(suppressMessages(suppressWarnings(refit_joint(
    unchanged, init = "random", seed = 744, prior_type = "regularizing"
  ))))
  for (level in fit$levels) {
    original <- get_priors(fit, level = level)
    row <- joint$coef == paste0("metal", level)
    expect_identical(joint$prior[row & joint$nlpar == "top"],
                     original$prior[original$nlpar == "top"])
    expect_identical(joint$prior[row & joint$nlpar == "beta"], beta$prior)
  }
})

test_that("a joint refit keeps vector bounds after an Intercept update", {
  mock_level_update()
  fit <- suppressWarnings(suppressMessages(level_call(
    list(Cu = cu_top), init = "random"
  )))
  nec <- brms::prior_string("normal(1.5, 0.5)", nlpar = "nec", coef = "Intercept")
  changed <- update(fit, prior = nec)
  joint <- get_priors(suppressWarnings(suppressMessages(refit_joint(
    changed, init = "random", seed = 744
  ))))
  bound <- joint$nlpar == "nec" & !nzchar(joint$coef)
  expect_equal(as.numeric(joint$lb[bound]), 0)
  expect_equal(as.numeric(joint$ub[bound]), 4)
  expect_identical(joint$prior[joint$nlpar == "nec" & nzchar(joint$coef)],
                   rep(nec$prior, 2))
})

test_that("a joint refit keeps the priors retained after a link change", {
  mock_level_update()
  fit <- suppressWarnings(suppressMessages(level_call(
    list(Cu = cu_top), init = "random"
  )))
  changed <- suppressMessages(update(fit, family = gaussian("log"),
                                     force_fit = TRUE))
  own <- get_priors(changed, level = "Zn")
  joint <- get_priors(suppressWarnings(suppressMessages(refit_joint(
    changed, init = "random", seed = 744
  ))))
  expect_identical(joint$prior[joint$nlpar == "top" & joint$coef == "metalZn"],
                   own$prior[own$nlpar == "top"])
})

test_that("a joint refit reuses the priors retained by an update with new data", {
  mock_level_update()
  fit <- suppressWarnings(suppressMessages(level_call(
    list(Cu = cu_top), init = "random"
  )))
  d <- transform(level_data, y = 2 * y)
  changed <- update(fit, newdata = d)
  refit <- function(...) {
    get_priors(suppressWarnings(suppressMessages(refit_joint(
      changed, init = "random", seed = 744, ...
    ))))
  }
  joint <- refit()
  for (level in fit$levels) {
    own <- get_priors(fit, level = level)
    for (par in c("top", "bot")) {
      row <- joint$coef == paste0("metal", level) & joint$nlpar == par
      expect_identical(joint$prior[row], own$prior[own$nlpar == par])
    }
  }
  rebuilt <- refit(prior_type = "regularizing")
  fresh <- get_priors(level_formula, d, family = gaussian(),
                      prior_type = "regularizing")
  top <- function(p, coef) p$prior[p$nlpar == "top" & p$coef == coef]
  expect_identical(top(rebuilt, "metalCu"), cu_top$prior)
  expect_identical(top(rebuilt, "metalZn"), top(fresh, "metalZn"))
  expect_false(identical(top(rebuilt, "metalZn"), top(joint, "metalZn")))
})

fit_level_priors <- function(prior) {
  suppressWarnings(suppressMessages(bnec(
    y ~ crf(x, "ecxflat", by = metal), data = level_data,
    family = gaussian(), factorise = TRUE, prior = prior,
    chains = 2, cores = 1, iter = 200, warmup = 100, seed = 744, refresh = 0
  )))
}

metal_fit <- local({
  fit <- NULL
  function() {
    if (is.null(fit)) fit <<- fit_level_priors(list(Cu = cu_top, Zn = zn_top))
    fit
  }
})

test_that("separate ecxflat fits use different priors for top", {
  skip_unless_full_suite()
  skip_on_cran()
  fit <- metal_fit()
  expect_equal(get_priors(fit, level = "Cu")$prior, cu_top$prior)
  expect_equal(get_priors(fit, level = "Zn")$prior, zn_top$prior)
})

test_that("refitting with the grouped priors reproduces both fitted priors", {
  skip_unless_full_suite()
  skip_on_cran()
  supplied <- get_priors(metal_fit())
  expect_named(supplied, c("Cu", "Zn"))
  refit <- fit_level_priors(supplied)
  expect_equal(get_priors(refit), supplied)
})
