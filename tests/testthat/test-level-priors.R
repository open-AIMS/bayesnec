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

test_that("a joint refit inherits the prior supplied only for zinc", {
  local_mocked_bindings(
    brm = function(formula, data, family, prior, ...) {
      structure(list(formula = formula, data = data, family = family,
                     prior = prior), class = "brmsfit")
    },
    are_chains_correct = function(...) TRUE,
    expand_nec = function(x, ...) x
  )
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
