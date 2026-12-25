skip_on_cran()

quiet_refit <- function(...) {
  suppressWarnings(suppressMessages(refit_failing(...)))
}

short_grid <- function(x) {
  with_expand_record(x, expand_record(resolution = 50, fitting = list()))
}

test_that("only the lower-ESS equation is updated, once, even if it still fails", {
  set.seed(17)
  record <- expand_record(resolution = 50, fitting = list())
  x <- with_expand_record(manec_example, record)
  x$failed_models <- list(nechorme = list(message = "initial fit failed"))
  attr(x, "bnec_version")$bayesnec <- "old"
  cutoff <- mean(check_sampling(x)$min_ess)
  calls <- list()
  expansions <- 0L
  expand <- bayesnec:::expand_manec
  local_refit_update(
    update = function(object, ...) {
      calls[[length(calls) + 1L]] <<- list(fit = object, args = list(...))
      object
    },
    expand_manec = function(...) {
      expansions <<- expansions + 1L
      expand(...)
    },
    .package = "bayesnec"
  )
  printed <- capture.output(out <- quiet_refit(x, ess_cutoff = cutoff))
  expect_length(calls, 1)
  expect_identical(calls[[1]]$fit, x$mod_fits$ecx4param$fit)
  expect_equal(calls[[1]]$args$iter, 2720)
  expect_equal(calls[[1]]$args$warmup, 500)
  expect_null(calls[[1]]$args$control)
  expect_identical(expansions, 1L)
  expect_true(any(grepl("ecx4param", printed)))
  expect_true(any(grepl("TRUE", printed)))
  expect_false(any(grepl("nec4param", printed)))
  expect_identical(out$mod_fits$nec4param, x$mod_fits$nec4param)
  expect_identical(bnec_record(out), bnec_record(x))
  expect_identical(failed_models(out), failed_models(x))
  expect_identical(attr(out, "bnec_expand_args"), record)
  expect_equal(nrow(out$w_pred_vals$data), record$resolution)
  v <- bnec_version(out)
  expect_equal(v$bayesnec[v$model == "nec4param"], "old")
  expect_equal(v$bayesnec[v$model == "ecx4param"],
               as.character(utils::packageVersion("bayesnec")))
})

test_that("explicit names replace the screen and preserve the order of the set", {
  set.seed(17)
  calls <- 0L
  local_refit_update(
    update = function(object, ...) {
      calls <<- calls + 1L
      attr(object, "refitted") <- calls
      object
    }, .package = "bayesnec"
  )
  x <- short_grid(manec_example)
  capture.output(out <- quiet_refit(
    x, model = c("ecx4param", "nec4param", "ecx4param"), iter = 100,
    warmup = 60, thin = 2, control = list(adapt_delta = 0.95), seed = 17,
    init = "0", recompile = FALSE
  ))
  expect_identical(calls, 2L)
  expect_identical(names(out$mod_fits), names(x$mod_fits))
  expect_identical(attr(out$mod_fits$nec4param$fit, "refitted"), 1L)
  expect_identical(attr(out$mod_fits$ecx4param$fit, "refitted"), 2L)
  expect_equal(out$mod_fits$ecx4param$call_args$control$adapt_delta, 0.95)
  expect_equal(out$mod_fits$nec4param$call_args$seed, 17)
  expect_identical(out$mod_fits$nec4param$init, "0")
  expect_identical(out$mod_fits$nec4param$fit$stan_args$init, "0")
})

test_that("recompilation alone keeps the sampler defaults", {
  set.seed(17)
  args <- NULL
  local_refit_update(
    count_divergent = function(fit) 100L,
    update = function(object, ...) {
      args <<- list(...)
      object
    }, .package = "bayesnec"
  )
  capture.output(out <- quiet_refit(short_grid(nec4param), recompile = TRUE))
  expect_true(args$recompile)
  expect_equal(args$iter, 2720)
  expect_equal(args$warmup, 500)
  expect_equal(args$control$adapt_delta, 0.99)
})

test_that("divergence defaults and explicit settings reach a single equation", {
  set.seed(17)
  args <- NULL
  local_refit_update(
    count_divergent = function(fit) 100L,
    update = function(object, ...) {
      args <<- list(...)
      object
    }, .package = "bayesnec"
  )
  x <- short_grid(nec4param)
  capture.output(out <- quiet_refit(x))
  expect_s3_class(out, "bayesnecfit")
  expect_equal(args$control$adapt_delta, 0.99)
  capture.output(out <- quiet_refit(
    x, iter = 200, warmup = 100, thin = 2, control = list(adapt_delta = 0.9)
  ))
  expect_equal(args$control$adapt_delta, 0.9)
  expect_equal(c(args$iter, args$warmup, args$thin), c(200, 100, 2))
})

# The arguments the refit of one equation passes to brms::update().
refit_args <- function(x, ...) {
  args <- NULL
  local_refit_update(
    update = function(object, ...) {
      args <<- list(...)
      object
    }, .package = "bayesnec"
  )
  capture.output(out <- quiet_refit(x, ...))
  list(args = args, out = out)
}

test_that("a refit starts from new initial values under a derived seed", {
  x <- short_grid(manec_example)
  original <- x$mod_fits$nec4param
  set.seed(1)
  first <- refit_args(x, model = "nec4param")
  expect_identical(first$args$seed, bayesnec:::refit_seed(10))
  expect_false(first$args$seed == 10)
  expect_length(first$args$init, 2)
  expect_identical(lapply(first$args$init, names), lapply(original$init, names))
  expect_false(isTRUE(all.equal(first$args$init, original$init)))
  expect_equal(c(first$args$iter, first$args$warmup), c(2720, 500))
  refitted <- first$out$mod_fits$nec4param
  expect_identical(refitted$call_args$seed, first$args$seed)
  expect_identical(refitted$init, first$args$init)
  expect_identical(refitted$fit$stan_args$init, first$args$init)
  # The same fit gives the same refit, whatever the session's stream.
  set.seed(2)
  again <- refit_args(x, model = "nec4param")
  expect_identical(again$args[c("seed", "init")], first$args[c("seed", "init")])
  # A refit of the result uses a further seed and further initial values.
  second <- refit_args(first$out, model = "nec4param")
  expect_identical(second$args$seed, bayesnec:::refit_seed(first$args$seed))
  expect_false(second$args$seed %in% c(10, first$args$seed))
  expect_false(isTRUE(all.equal(second$args$init, first$args$init)))
})

test_that("seed and init alone keep the defaults and are used as given", {
  x <- short_grid(manec_example)
  seeded <- refit_args(x, model = "nec4param", seed = 42, cores = 1,
                       refresh = 0)
  expect_identical(seeded$args$seed, 42)
  expect_equal(c(seeded$args$iter, seeded$args$warmup), c(2720, 500))
  expect_identical(seeded$out$mod_fits$nec4param$call_args$seed, 42)
  # The seed of the original fit draws the values it started from. Compare
  # them with a tolerance: the stored values were drawn on another platform,
  # and the arithmetic that follows the draw differs in the last bit or two
  # between architectures.
  replay <- refit_args(x, model = "nec4param", seed = 10)
  expect_equal(replay$args$init, x$mod_fits$nec4param$init)
  given <- refit_args(x, model = "nec4param", init = "0")
  expect_identical(given$args$init, "0")
  expect_equal(c(given$args$iter, given$args$warmup), c(2720, 500))
  expect_identical(given$args$seed, bayesnec:::refit_seed(10))
})

test_that("an equation that records no seed draws from the session's stream", {
  x <- short_grid(nec4param)
  set.seed(1)
  first <- refit_args(x, model = "nec4param")
  set.seed(1)
  same <- refit_args(x, model = "nec4param")
  set.seed(2)
  other <- refit_args(x, model = "nec4param")
  expect_type(first$args$seed, "integer")
  expect_identical(first$args$seed, same$args$seed)
  expect_false(identical(first$args$seed, other$args$seed))
  expect_identical(same$args$init, first$args$init)
  expect_false(isTRUE(all.equal(other$args$init, first$args$init)))
  expect_null(first$out$call_args$seed)
})

test_that("starts are drawn from the fitted priors where the defaults differ", {
  eq <- manec_example$mod_fits$nec4param
  fitted <- bayesnec:::fitted_user_prior(eq$fit)
  rebuilt <- suppressMessages(bayesnec:::fit_bayesnec(
    eq$bayesnecformula, eq$fit$data, model = "nec4param",
    brm_args = list(family = eq$fit$family, chains = 2), skip_check = TRUE,
    prepare = "priors"
  ))
  expect_true(bayesnec:::same_priors(rebuilt, fitted))
  expect_true(bayesnec:::same_priors(rebuilt[nrow(rebuilt):1, ], fitted))
  changed <- eq$fit$prior
  changed$ub[changed$nlpar == "nec"] <- "0.5"
  expect_false(bayesnec:::same_priors(
    rebuilt, bayesnec:::fitted_user_prior(list(prior = changed))
  ))
  # With the recorded priors, several of these chains start above 0.5.
  eq$fit$prior <- changed
  eq$call_args <- list(prior_type = "uninformative")
  starts <- suppressMessages(bayesnec:::refit_chain_inits(eq, 10, 8))
  expect_true(all(vapply(starts, function(chain) chain$b_nec < 0.5,
                         logical(1))))
})

test_that("a refit uses the fitted sd bounds when the call omits prior", {
  d <- nec_data
  d$site <- factor(rep(1:2, length.out = nrow(d)))
  f <- bnf(y ~ crf(x, "nec3param") + (beta | site))
  family <- validate_family("gaussian")
  bf <- make_brmsformula(f, d, family = family)[[1]]
  p <- get_priors(f, d, family = family, prior_type = "regularizing")
  stored <- function(p) {
    list(data = d, family = family,
         prior = brms::validate_prior(p, bf, d, family = family))
  }
  expect_true(same_priors(p, fitted_user_prior(stored(p))))
  bounded <- p
  bounded$ub[p$class == "sd"] <- 0.05
  fit <- stored(bounded)
  expect_false(same_priors(p, fitted_user_prior(fit)))
  expect_true(same_priors(bounded, fitted_user_prior(fit)))
  eq <- list(model = "nec3param", fit = fit, bayesnecformula = f,
             call_args = list(prior_type = "regularizing"))
  starts <- suppressMessages(refit_chain_inits(eq, 1001, 1))
  expect_gt(as.numeric(starts[[1]]$sd_1), 0)
  expect_lt(as.numeric(starts[[1]]$sd_1), 0.05)
})

test_that("a hurdle refit recovers inherited priors at an unobserved control", {
  d <- nec_data
  d$y[d$x > 2.5] <- 0
  d$y <- d$y * 10
  f <- bnf(y ~ crf(x, "nec3param"))
  family <- validate_family("hurdle_gamma")
  source <- list(
    route = "hurdle", models = c(growth = "nec3param", survival = "nec3param"),
    source_priors = list(
      growth = brms::prior(normal(9, 1), nlpar = "top", lb = 0),
      survival = brms::prior(beta(5, 1), nlpar = "top", lb = 0, ub = 1))
  )
  p <- suppressWarnings(fit_bayesnec(
    f, d, "nec3param", list(family = family), prepare = "priors",
    joint_source = source, x_control = 0, prior_type = "regularizing",
    model_survival = "nec3param"
  ))
  bf <- make_brmsformula(f, d, family = family)[[1]]
  fit <- list(data = d, family = family,
              prior = brms::validate_prior(p, bf, d, family = family))
  eq <- list(model = "nec3param", fit = fit, bayesnecformula = f,
             call_args = list(prior_type = "regularizing", x_control = 0,
                              model_survival = "nec3param", prior = NULL))
  starts <- suppressMessages(refit_chain_inits(eq, 1001, 1))
  expect_true(all(c("b_top", "b_hutop") %in% names(starts[[1]])))
  eq$fit$prior <- NULL
  expect_error(refit_chain_inits(eq, 1001, 1), "needs an observed response")
})

test_that("an equation is kept when no initial values can be drawn", {
  x <- short_grid(manec_example)
  calls <- 0L
  local_refit_update(
    refit_chain_inits = function(...) stop("no values found."),
    update = function(object, ...) {
      calls <<- calls + 1L
      object
    }, .package = "bayesnec"
  )
  expect_message(
    out <- refit_failing(x, model = "nec4param"),
    "nec4param. Keeping the original fit. No new initial values.*no values"
  )
  expect_identical(calls, 0L)
  expect_identical(out, x)
})

refit_group <- function(a, b) {
  structure(list(fits = list(a = a, b = b), levels = c("a", "b"),
                 level_seeds = c(11L, 12L)),
            class = c("bayesnecgroupfit", "bnecfit"))
}

test_that("a failure at one level leaves the other level intact", {
  set.seed(17)
  shifted <- unconverged_manec(shift = c(nec4param = 0.16, ecx4param = 0))
  x <- refit_group(short_grid(shifted), manec_example)
  calls <- 0L
  local_refit_update(
    update = function(object, ...) {
      calls <<- calls + 1L
      manec_example$mod_fits$nec4param$fit
    }, .package = "bayesnec"
  )
  printed <- capture.output(out <- quiet_refit(x, seed = 42))
  expect_identical(calls, 1L)
  set.seed(23)
  capture.output(again <- quiet_refit(x, seed = 42))
  expect_identical(out$fits$a$w_draw_seed, again$fits$a$w_draw_seed)
  expect_identical(out$fits$a$w_draw_index, again$fits$a$w_draw_index)
  expect_true(any(grepl("a +nec4param", printed)))
  expect_identical(out$fits$b, x$fits$b)
  expect_identical(out$fits$a$mod_fits$ecx4param, x$fits$a$mod_fits$ecx4param)
  expect_false(any(check_sampling(out)$failed))
  expect_null(out$level_seeds)
})

test_that("an unsuccessful refit keeps the equation and its version", {
  set.seed(17)
  x <- short_grid(manec_example)
  attr(x, "bnec_version")$bayesnec <- "old"
  local_refit_update(
    update = function(object, ...) {
      if (identical(object, x$mod_fits$nec4param$fit)) stop("sampler error")
      object
    }, .package = "bayesnec"
  )
  printed <- capture.output(suppressWarnings(suppressMessages(
    expect_message(out <- refit_failing(x, model = names(x$mod_fits)),
                   "nec4param.*sampler error")
  )))
  expect_identical(out$mod_fits$nec4param, x$mod_fits$nec4param)
  expect_equal(bnec_version(out)$bayesnec[1], "old")
  expect_false(any(grepl("nec4param", printed)))
  expect_true(any(grepl("ecx4param", printed)))
  expect_message(same <- refit_failing(x, model = "nec4param"), "Keeping")
  expect_identical(same, x)
})

test_that("no failures leave the fit unchanged and invalid calls do not sample", {
  calls <- 0L
  local_refit_update(
    update = function(...) {
      calls <<- calls + 1L
      stop("unexpected refit")
    }, .package = "bayesnec"
  )
  expect_message(out <- refit_failing(manec_example), "passed")
  expect_identical(out, manec_example)
  expect_error(refit_failing(manec_example, model = "unknown"), "fitted equation")
  expect_error(refit_failing(manec_example, divergence_cutoff = 1), "proportion")
  expect_error(refit_failing(joint_split()), "update")
  hurdle <- structure(list(), class = c("bayesnechurdlefit", "bnecfit"))
  expect_error(refit_failing(hurdle), "update")
  expect_error(refit_failing(nec4param, model = "nec4param", newdata = nec_data),
               "newdata")
  kfold <- with_expand_record(manec_example, expand_record(leave_out = "kfold"))
  expect_error(refit_failing(refit_group(manec_example, kfold),
                             model = "nec4param"), "K-fold")
  expect_identical(calls, 0L)
})

test_that("chain counts are checked for all selected equations before sampling", {
  x <- manec_example
  x$mod_fits$ecx4param$fit$fit@sim$chains <- 3L
  calls <- 0L
  # Only the recorded chain count changed, so read diagnostics from the source.
  tab <- check_sampling(manec_example)
  local_refit_update(
    check_sampling = function(...) tab,
    update = function(...) {
      calls <<- calls + 1L
      stop("unexpected refit")
    }, .package = "bayesnec"
  )
  expect_error(stats::update(x, chains = 2), "ecx4param")
  expect_error(refit_failing(x, model = names(x$mod_fits), chains = 2),
               "ecx4param")
  expect_identical(calls, 0L)
})

expect_stored_weights <- function(out, criterion) {
  scores <- lapply(out$mod_fits, function(eq) {
    eq$fit$criteria[[criterion]]$pointwise[, "elpd_loo"]
  })
  pointwise <- do.call(cbind, scores)
  expected <- loo::pseudobma_weights(pointwise, BB = FALSE)
  expect_equal(out$mod_stats$elpd, unname(colSums(pointwise)))
  expect_equal(as.numeric(out$mod_stats$wi), as.numeric(expected))
}

test_that("observation weights use the stored scores of unchanged equations", {
  set.seed(17)
  record <- expand_record(resolution = 50, fitting = list())
  record$loo_controls$weights$BB <- FALSE
  x <- with_expand_record(manec_example, record)
  # Distinguish the stored score from one recomputed on the shipped draws.
  held <- x$mod_fits$nec4param$fit$criteria$loo
  held$pointwise[1, "elpd_loo"] <- held$pointwise[1, "elpd_loo"] - 2
  held$estimates["elpd_loo", "Estimate"] <- sum(held$pointwise[, "elpd_loo"])
  x$mod_fits$nec4param$fit$criteria$loo <- held
  local_refit_update(update = function(object, ...) object,
                        .package = "bayesnec")
  capture.output(out <- quiet_refit(x, model = "ecx4param"))
  expect_identical(out$mod_fits$nec4param$fit, x$mod_fits$nec4param$fit)
  expect_stored_weights(out, "loo")
})

test_that("only the new fit needs exact leave-one-group-out refits", {
  set.seed(17)
  record <- expand_record(resolution = 50, fitting = list(), refit = TRUE)
  record$loo_controls$weights$BB <- FALSE
  x <- with_expand_record(manec_example, record)
  ll <- matrix(stats::rnorm(4000, -2, 0.1), 1000, 4)
  held <- loo::loo(ll, r_eff = rep(1, 4))
  attr(held, "group") <- "cell"
  attr(held, "levels") <- letters[1:4]
  held$diagnostics$pareto_k <- c(0, 0.9, 0.1, 0.2)
  attr(held, "refitted") <- "a"
  attr(held, "refit_failed") <- "b"
  x$mod_fits$nec4param$fit$criteria$logo <- held
  x$mod_fits$ecx4param$fit$criteria$logo <- held
  approximate <- character()
  exact <- character()
  sampler_seed <- score_seed <- score_recompile <- NULL
  score <- bayesnec:::weight_criteria
  local_refit_update(
    update = function(object, ...) {
      sampler_seed <<- list(...)$seed
      object$criteria <- list()
      object
    },
    weight_criteria = function(object, x, ...) {
      # Add a grouping only for scoring. The shipped curves have no group terms.
      cell <- rep(letters[1:4], length.out = length(x))
      object[[1]]$fit$data$cell <- cell
      object[[1]]$fit$ranef <- data.frame(group = "cell", coef = "Intercept",
                                          nlpar = "ogl", dpar = "", id = 1L)
      score(object, match(cell, letters), ...)
    },
    logo_criterion = function(fit, group, level) {
      approximate <<- c(approximate, attr(fit$criteria$loo, "model_name"))
      fresh <- held
      attr(fresh, "refitted") <- attr(fresh, "refit_failed") <- NULL
      fresh
    },
    logo_refit_level = function(base, o, group, level, g) {
      score_seed <<- o$call_args$seed
      score_recompile <<- o[["recompile"]]
      exact <<- c(exact, paste(o$model, g))
      list(elpd = -3, rhat = 1, fit = base)
    },
    .package = "bayesnec"
  )
  capture.output(out <- quiet_refit(x, model = "ecx4param", seed = NA))
  expect_type(sampler_seed, "integer")
  expect_identical(score_seed, sampler_seed)
  expect_null(score_recompile)
  expect_true(is.na(out$mod_fits$ecx4param$call_args$seed))
  expect_identical(approximate, "ecx4param")
  expect_identical(exact, "ecx4param b")
  expect_identical(out$mod_fits$nec4param$fit, x$mod_fits$nec4param$fit)
  updated <- out$mod_fits$ecx4param$fit$criteria$logo
  expect_identical(attr(updated, "refitted"), "b")
  expect_equal(unname(updated$pointwise[2, "elpd_loo"]), -3)
  capture.output(out <- quiet_refit(x, model = "ecx4param", recompile = FALSE))
  expect_false(score_recompile)
  expect_null(out$mod_fits$ecx4param[["recompile"]])
  expect_stored_weights(out, "logo")
})

test_that("selective refits require sampler settings and matching level names", {
  calls <- 0L
  local_refit_update(
    update = function(...) {
      calls <<- calls + 1L
      stop("unexpected refit")
    }, .package = "bayesnec"
  )
  x <- refit_group(nec4param, nec4param)
  expect_error(refit_failing(x, model = "nec4param", sample_prior = "only"),
               "sample_prior")
  expect_error(refit_failing(x, model = "nec4param", empty = TRUE), "empty")
  expect_error(refit_failing(x, model = "nec4param", algorithm = "meanfield"),
               "algorithm")
  expect_error(refit_failing(x, model = "nec4param", cha = 1), "cha")
  expect_error(refit_failing(x, model = "nec4param", control = list(data = 1)),
               "control[$]data")
  expect_error(refit_failing(x, model = "nec4param", control = list(seed = 42)),
               "control[$]seed")
  x$fits <- rev(x$fits)
  expect_error(refit_failing(x, model = "nec4param"), "levels.*fits")
  expect_identical(calls, 0L)
})

test_that("a grouped refit derives a distinct sampler seed for each level", {
  set.seed(17)
  local_refit_update(update = function(object, ...) object,
                        .package = "bayesnec")
  fit <- short_grid(nec4param)
  x <- refit_group(fit, fit)
  capture.output(out <- quiet_refit(x, model = "nec4param", seed = 42))
  seeds <- vapply(out$fits, function(fit) fit$call_args$seed, numeric(1))
  expect_equal(unname(seeds), bayesnec:::group_level_seeds(2L, 42))
  expect_null(out$level_seeds)
})

test_that("each level derives its seed from its own level seed", {
  set.seed(17)
  calls <- list()
  local_refit_update(
    update = function(object, ...) {
      calls[[length(calls) + 1L]] <<- list(...)
      object
    }, .package = "bayesnec"
  )
  level_fit <- function(seed) {
    fit <- short_grid(manec_example)
    for (m in names(fit$mod_fits)) fit$mod_fits[[m]]$call_args$seed <- seed
    fit
  }
  x <- refit_group(level_fit(11L), level_fit(12L))
  capture.output(out <- quiet_refit(x, model = "nec4param"))
  seeds <- vapply(calls, function(args) args$seed, integer(1))
  expected <- vapply(c(11L, 12L), bayesnec:::refit_seed, integer(1))
  expect_identical(seeds, expected)
  expect_false(any(seeds %in% c(11L, 12L)))
  expect_false(isTRUE(all.equal(calls[[1]]$init, calls[[2]]$init)))
  expect_identical(out$fits$b$mod_fits$nec4param$call_args$seed, expected[2])
  expect_identical(out$fits$a$mod_fits$ecx4param$call_args$seed, 11L)
})

test_that("a sampler that returns no draws leaves the original fit intact", {
  local_refit_update(
    update = function(object, ...) {
      object$fit@sim <- list()
      object
    }, .package = "bayesnec"
  )
  x <- refit_group(nec4param, ecx4param)
  expect_message(out <- refit_failing(x, model = "nec4param"),
                 "Level a: .*nec4param.*no draws")
  expect_identical(out, x)
})

test_that("an incomplete refit keeps the original chains", {
  local_refit_update(
    update = function(object, ...) {
      object$fit@sim$chains <- 1L
      object
    }, .package = "bayesnec"
  )
  expect_message(out <- refit_failing(nec4param, model = "nec4param"),
                 "nec4param.*Expected 2 chains but received 1")
  expect_identical(out, nec4param)
  expect_message(out <- refit_failing(nec4param, model = "nec4param", chains = 3),
                 "nec4param.*Expected 3 chains but received 1")
  expect_identical(out, nec4param)
})

test_that("a backend change clears initial values that brms discards", {
  eq <- manec_example$mod_fits$nec4param
  eq$init <- eq$fit$stan_args$init <- "0"
  local_refit_update(update = function(object, ...) object,
                        .package = "bayesnec")
  out <- bayesnec:::update_equation(eq, NULL, FALSE, list(backend = "cmdstanr"))
  expect_null(out$init)
  expect_null(out$fit$stan_args$init)
})

# The rows printed, the messages raised and the object returned by one refit.
refit_report <- function(...) {
  messages <- character()
  res <- NULL
  printed <- withCallingHandlers(
    suppressWarnings(utils::capture.output(res <- refit_failing(...))),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  list(printed = printed, messages = paste(messages, collapse = " "),
       out = res)
}

test_that("the default weight cutoff refits every failing equation", {
  set.seed(17)
  x <- short_grid(unconverged_manec())
  x$mod_stats$wi[] <- c(1, 0)
  refitted <- 0L
  local_refit_update(
    update = function(object, ...) {
      refitted <<- refitted + 1L
      object
    }, .package = "bayesnec"
  )
  expect_true(all(check_sampling(x)$failed))
  report <- refit_report(x)
  expect_identical(refitted, 2L)
  expect_match(report$printed[1], "model\\s+weight\\s+max_rhat")
  expect_true(any(grepl("nec4param\\s+1\\s", report$printed)))
  expect_true(any(grepl("ecx4param\\s+0\\s", report$printed)))
  expect_false(grepl("weight_cutoff", report$messages))
})

test_that("a positive cutoff skips the only failure when its weight is zero", {
  set.seed(17)
  shift <- c(nec4param = 0, ecx4param = 0.05)
  x <- short_grid(unconverged_manec(shift = shift))
  x$mod_stats$wi[] <- c(1, 0)
  rownames(x$mod_stats) <- NULL
  local_refit_update(update = function(...) stop("unexpected refit"))
  report <- refit_report(x, weight_cutoff = 0.01)
  expect_identical(report$out, x)
  expect_match(report$messages, "ecx4param (0)", fixed = TRUE)
  expect_false(grepl("nec4param|All equations passed|Could not refit",
                     report$messages))
})

test_that("an unknown weight leaves a failing equation eligible for refitting", {
  set.seed(17)
  x <- short_grid(unconverged_manec())
  x$mod_stats <- x$mod_stats[1, , drop = FALSE]
  local_refit_update(update = function(object, ...) object)
  report <- refit_report(x, weight_cutoff = 0.9)
  expect_match(report$messages, "nec4param")
  expect_true(any(grepl("ecx4param\\s+NA", report$printed)))

  x$mod_stats$wi <- NULL
  attr(x, "bnec_expand_args")$loo_controls$weights$method <- "stacking"
  report <- refit_report(x, weight_cutoff = 0.9)
  expect_true(any(grepl("nec4param\\s+NA", report$printed)))
  expect_true(any(grepl("ecx4param\\s+NA", report$printed)))
  expect_identical(attr(report$out$mod_stats$wi, "method"), "stacking")
})

test_that("small weights stay legible and below the stated cutoff", {
  rows <- data.frame(model = letters[1:3], weight = c(0, 1e-75, 0.009999))
  expect_equal(bayesnec:::weight_labels(rows, FALSE, 0.01),
               c("a (0)", "b (1e-75)", "c (0.009999)"))
})

test_that("a named equation is refitted whatever its weight", {
  set.seed(17)
  x <- short_grid(manec_example)
  refitted <- 0L
  local_refit_update(
    update = function(object, ...) {
      refitted <<- refitted + 1L
      object
    }, .package = "bayesnec"
  )
  # manec_example passes the screen and ecx4param has 0.23 of the weight.
  report <- refit_report(x, weight_cutoff = 0.9, model = "ecx4param")
  expect_identical(refitted, 1L)
  expect_true(any(grepl("ecx4param", report$printed)))
  expect_false(any(grepl("nec4param", report$printed)))
  expect_false(grepl("weight_cutoff", report$messages))
  positional <- refit_report(x, 1.01, 400, 0.00125, "ecx4param")
  expect_identical(refitted, 2L)
  expect_identical(positional$printed, report$printed)
})

test_that("the one equation of a bayesnecfit is refitted at any cutoff", {
  set.seed(17)
  refitted <- 0L
  local_refit_update(
    count_divergent = function(fit) 100L,
    update = function(object, ...) {
      refitted <<- refitted + 1L
      object
    }, .package = "bayesnec"
  )
  x <- short_grid(nec4param)
  expect_identical(as.numeric(bayesnec:::fit_model_weights(x)), 1)
  report <- refit_report(x, weight_cutoff = 1)
  expect_identical(refitted, 1L)
  expect_s3_class(report$out, "bayesnecfit")
  expect_false(grepl("weight_cutoff", report$messages))
})

test_that("a set whose failing equations are all below the cutoff is kept", {
  set.seed(17)
  x <- short_grid(unconverged_manec())
  calls <- 0L
  local_refit_update(
    update = function(...) {
      calls <<- calls + 1L
      stop("unexpected refit")
    }, .package = "bayesnec"
  )
  report <- refit_report(x, weight_cutoff = 0.9)
  expect_identical(calls, 0L)
  expect_identical(report$out, x)
  expect_length(report$printed, 0)
  expect_match(report$messages, "nec4param \\(0\\.77\\)")
  expect_match(report$messages, "ecx4param \\(0\\.23\\)")
  expect_match(report$messages, "received 0\\.9 or more of the model weight")
  expect_false(grepl("All equations passed", report$messages))
})

test_that("each level of a grouped fit is screened against its own weights", {
  set.seed(17)
  shifted <- short_grid(unconverged_manec())
  shifted$mod_stats$wi[] <- c(0.75, 0.25)
  other <- shifted
  # Reverse level b's weights, so that a different equation falls below the
  # cutoff at each level.
  other$mod_stats$wi[] <- rev(as.numeric(other$mod_stats$wi))
  other$mod_stats <- other$mod_stats[2:1, , drop = FALSE]
  rownames(other$mod_stats) <- NULL
  attr(other, "bnec_expand_args")$loo_controls$weights$BB <- FALSE
  x <- refit_group(shifted, other)
  local_refit_update(update = function(object, ...) object,
                     .package = "bayesnec")
  report <- refit_report(x, weight_cutoff = 0.75)
  expect_true(any(grepl("a\\s+nec4param\\s+0\\.75", report$printed)))
  expect_true(any(grepl("b\\s+ecx4param\\s+0\\.75", report$printed)))
  expect_false(any(grepl("a\\s+ecx4param", report$printed)))
  expect_false(any(grepl("b\\s+nec4param", report$printed)))
  expect_match(report$messages, "ecx4param at \"a\" \\(0\\.25\\)")
  expect_match(report$messages, "nec4param at \"b\" \\(0\\.25\\)")
  expect_stored_weights(report$out$fits$b, "loo")
})

test_that("a level named like an rbind argument is still screened", {
  set.seed(17)
  x <- refit_group(manec_example, unconverged_manec())
  names(x$fits) <- x$levels <- c("a", "deparse.level")
  expect_identical(unique(check_sampling(x)$level), x$levels)
  local_refit_update(update = function(...) stop("unexpected refit"))
  report <- refit_report(x, weight_cutoff = 0.9)
  expect_identical(report$out, x)
  expect_match(report$messages, 'nec4param at "deparse.level"', fixed = TRUE)
  expect_match(report$messages, 'ecx4param at "deparse.level"', fixed = TRUE)
})

test_that("a weight cutoff outside 0 to 1 is refused", {
  expect_error(refit_failing(manec_example, weight_cutoff = 1.5), "0 to 1")
  expect_error(refit_failing(manec_example, weight_cutoff = -0.1), "0 to 1")
  expect_error(refit_failing(manec_example, weight_cutoff = c(0.1, 0.2)),
               "number")
  expect_error(refit_failing(manec_example, weight_cutoff = "0.1"), "number")
})

# What a refit must reproduce whatever plan ran it. The compiled Stan program
# is left out: R rebuilds the Rcpp class definitions of a stanfit that was
# deserialised in another process, so two identical refits differ there.
refit_signature <- function(x) {
  one <- function(fit) {
    list(draws = lapply(fit$mod_fits, function(eq) {
           brms::as_draws_matrix(eq$fit)
         }),
         init = lapply(fit$mod_fits, function(eq) eq$init),
         seed = lapply(fit$mod_fits, function(eq) eq$call_args$seed),
         sampler_seed = lapply(fit$mod_fits, function(eq) {
           attr(eq$fit, "refit_seed")
         }),
         weights = fit$mod_stats,
         draw_seed = fit$w_draw_seed,
         draw_index = fit$w_draw_index,
         ne_posterior = fit$w_ne_posterior,
         pred_vals = fit$w_pred_vals)
  }
  if (inherits(x, "bayesnecgroupfit")) lapply(x$fits, one) else one(x)
}

# Record where each refit ran and what compile directory it wrote to, so that
# a test can tell a worker's refit from the calling session's.
local_branded_refit <- function(.env = parent.frame()) {
  local_refit_update(
    update = function(object, ...) {
      attr(object, "refit_seed") <- list(...)$seed
      attr(object, "refit_pid") <- Sys.getpid()
      attr(object, "refit_cache") <- getOption("cmdstanr_write_stan_file_dir")
      object
    }, .package = "bayesnec", .env = .env
  )
}

refit_pids <- function(fit) {
  vapply(fit$mod_fits, function(eq) attr(eq$fit, "refit_pid"), integer(1))
}

test_that("a parallel refit of a set reproduces a sequential one", {
  skip_unless_future()
  set.seed(17)
  x <- short_grid(unconverged_manec())
  local_branded_refit()
  local_mocked_bindings(
    bayesnec_description = function() list(Version = as.character(Sys.getpid())),
    .package = "bayesnec"
  )
  expect_true(all(check_sampling(x)$failed))
  capture.output(sequential <- quiet_refit(x))
  parallel <- NULL
  messages <- capture_messages(
    capture.output(parallel <- suppressWarnings(
      with_fork_plan(refit_failing(x))
    ))
  )
  expect_match(paste(messages, collapse = " "),
               "Fitting 2 models in parallel over 2 workers")
  expect_false(any(grepl("failed_models", messages)))
  expect_match(paste(messages, collapse = " "),
               "pass `cores` to refit_failing\\(\\)")
  # Two equations over two forked workers, neither in this session.
  expect_length(unique(refit_pids(parallel)), 2L)
  expect_false(any(refit_pids(parallel) == Sys.getpid()))
  expect_true(all(refit_pids(sequential) == Sys.getpid()))
  expect_identical(bnec_version(parallel)$bayesnec,
                   as.character(refit_pids(parallel)))
  expect_equal(refit_signature(parallel), refit_signature(sequential))
})

test_that("a grouped refit under a plan refits the levels in parallel", {
  skip_unless_future()
  set.seed(17)
  # One failing equation per level, so that the levels take fewer rounds than
  # the equations and plan_group_levels() dispatches them.
  shifted <- short_grid(unconverged_manec(shift = c(nec4param = 0.16,
                                                    ecx4param = 0)))
  x <- refit_group(shifted, shifted)
  local_branded_refit()
  capture.output(sequential <- quiet_refit(x, seed = 42))
  parallel <- NULL
  messages <- capture_messages(
    capture.output(parallel <- suppressWarnings(
      with_fork_plan(refit_failing(x, seed = 42))
    ))
  )
  expect_match(paste(messages, collapse = " "),
               "Fitting 2 levels in parallel over 2 workers")
  pids <- vapply(parallel$fits, function(fit) {
    attr(fit$mod_fits$nec4param$fit, "refit_pid")
  }, integer(1))
  expect_length(unique(pids), 2L)
  expect_false(any(pids == Sys.getpid()))
  # Concurrent levels refit the same equation, so each worker needs its own
  # Stan compile directory.
  caches <- vapply(parallel$fits, function(fit) {
    attr(fit$mod_fits$nec4param$fit, "refit_cache")
  }, character(1))
  expect_length(unique(caches), 2L)
  expect_match(basename(caches), "^bayesnec-stan-.+-[0-9]+$")
  expect_equal(refit_signature(parallel), refit_signature(sequential))
})

test_that("unseeded levels use the caller's stream under either plan", {
  skip_unless_future()
  local_branded_refit()
  fit <- short_grid(legacy_fit(manec_example))
  single <- with_expand_record(
    nec4param, expand_record(resolution = 50, fitting = list(ndraws = 100))
  )
  x <- refit_group(fit, single)
  run <- function() {
    set.seed(123)
    capture.output(out <- quiet_refit(x, model = "nec4param"))
    out
  }
  sequential <- run()
  parallel <- with_fork_plan(run())
  expect_equal(refit_signature(parallel$fits$a),
               refit_signature(sequential$fits$a))
  a <- parallel$fits$a$mod_fits$nec4param
  b <- parallel$fits$b
  expect_type(attr(a$fit, "refit_seed"), "integer")
  expect_false(identical(attr(a$fit, "refit_seed"), attr(b$fit, "refit_seed")))
  expect_equal(b$fit$criteria$loo$pointwise,
               sequential$fits$b$fit$criteria$loo$pointwise)
  expect_false(identical(a$init, b$init))
})

test_that("one selected level uses the inner strategy of a nested plan", {
  skip_unless_future()
  set.seed(17)
  x <- refit_group(short_grid(unconverged_manec()), manec_example)
  local_branded_refit()
  report <- with_fork_plan({
    future::plan(list(future::sequential,
                      future::tweak(future::multicore, workers = I(2))))
    refit_report(x)
  })
  expect_match(report$messages, "Level a: Fitting 2 models in parallel")
  expect_false(any(refit_pids(report$out$fits$a) == Sys.getpid()))
  expect_identical(report$out$fits$b, x$fits$b)
})

test_that("multisession workers return per-equation update errors", {
  skip_unless_future()
  set.seed(17)
  x <- short_grid(manec_example)
  # brms checks the backend before compiling or sampling.
  report <- with_parallel_plan({
    skip_unless_worker_sees_internals()
    refit_report(x, model = names(x$mod_fits), init = "0",
                 backend = "invalid_backend")
  })
  expect_match(report$messages, "Fitting 2 models in parallel")
  expect_match(report$messages, "Could not refit nec4param.*Keeping")
  expect_match(report$messages, "Could not refit ecx4param.*Keeping")
  expect_match(report$messages, "cmdstanr")
  expect_identical(report$out, x)
})

test_that("one remaining refit keeps chain parallelism if another cannot start", {
  skip_unless_future()
  set.seed(17)
  x <- short_grid(unconverged_manec())
  local_refit_update(
    refit_chain_inits = function(equation, ...) {
      if (equation$model == "nec4param") stop("no values")
      "0"
    },
    update = function(object, ...) {
      attr(object, "refit_args") <- names(list(...))
      object
    }, .package = "bayesnec"
  )
  report <- with_fork_plan(refit_report(x))
  expect_match(report$messages, "Could not refit nec4param")
  expect_false(grepl("in parallel", report$messages))
  args <- attr(report$out$mod_fits$ecx4param$fit, "refit_args")
  expect_true("init" %in% args)
  expect_false("cores" %in% args)
})

test_that("the draws do not depend on the order the refits run in", {
  set.seed(17)
  x <- short_grid(unconverged_manec())
  local_branded_refit()
  capture.output(forward <- quiet_refit(x, seed = NA))
  # Evaluate the refits in the reverse order and restore the order of the
  # results, which is what a worker pool does when one equation finishes first.
  local_mocked_bindings(
    bnec_parallel_lapply = function(X, FUN, parallel = FALSE) {
      rev(lapply(rev(X), FUN))
    }, .package = "bayesnec"
  )
  set.seed(17)
  capture.output(backward <- quiet_refit(x, seed = NA))
  expect_equal(refit_signature(backward), refit_signature(forward))
  for (eq in forward$mod_fits) {
    expect_true(is.na(eq$call_args$seed))
    expect_true(is.finite(attr(eq$fit, "refit_seed")))
  }
})

test_that("a plan of one worker refits one equation at a time", {
  skip_unless_future()
  set.seed(17)
  x <- short_grid(unconverged_manec())
  args <- list()
  local_refit_update(
    update = function(object, ...) {
      args[[length(args) + 1L]] <<- list(...)
      object
    }, .package = "bayesnec"
  )
  report <- with_fork_plan(refit_report(x), workers = 1)
  expect_match(report$messages, "resolves to a single worker")
  # A single worker keeps chain parallelism: no cores limit is applied.
  expect_length(args, 2)
  expect_false(any(vapply(args, function(a) "cores" %in% names(a),
                          logical(1))))
})

test_that("an unavailable compiled model is rebuilt with the same starts and seed", {
  set.seed(17)
  calls <- list()
  local_refit_update(update = function(object, ...) {
    calls[[length(calls) + 1L]] <<- c(list(...), list(draw = stats::runif(1)))
    if (length(calls) == 1L) {
      stop("the compiled object from C++ code for this model is invalid")
    }
    object
  })
  report <- refit_report(short_grid(nec4param), model = "nec4param", seed = NA)
  expect_match(report$messages, "Recompiling nec4param")
  expect_length(calls, 2L)
  expect_null(calls[[1]]$recompile)
  expect_true(calls[[2]]$recompile)
  expect_identical(calls[[1]]$init, calls[[2]]$init)
  expect_identical(calls[[1]]$seed, calls[[2]]$seed)
  expect_identical(calls[[1]]$draw, calls[[2]]$draw)
  expect_identical(report$out$init, calls[[2]]$init)
})

test_that("recompilation honours explicit settings and stops after one retry", {
  set.seed(17)
  x <- short_grid(nec4param)
  calls <- 0L
  reason <- "the compiled object from C++ code for this model is invalid"
  local_refit_update(update = function(...) {
    calls <<- calls + 1L
    stop(reason)
  })
  refit <- function(...) refit_report(x, model = "nec4param", ...)
  disabled <- refit(recompile = FALSE)
  expect_match(disabled$messages, "Use recompile = TRUE")
  expect_identical(disabled$out, x)
  expect_identical(calls, 1L)
  expect_identical(refit(recompile = TRUE)$out, x)
  expect_identical(calls, 2L)
  expect_identical(refit()$out, x)
  expect_identical(calls, 4L)
  reason <- "sampler error"
  expect_identical(refit()$out, x)
  expect_identical(calls, 5L)
})
