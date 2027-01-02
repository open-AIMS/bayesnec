level_data <- data.frame(
  x = rep(c(0, 1, 2, 4), each = 4, times = 2),
  y = rep(c(1, 0.9, 0.8, 0.6), each = 4, times = 2) +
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
  expect_message(
    fit <- level_call(list(Cu = cu_top), d, prior_type = "regularizing"),
    'level "Zn".*prior_type = "regularizing" and asymptote_observed = TRUE'
  )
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
  expect_error(level_call(list(Cu = cu_top, zn_top)), "Name each entry")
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
