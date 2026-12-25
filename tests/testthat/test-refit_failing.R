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
  expect_false("seed" %in% names(first$args))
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
  starts <- suppressMessages(bayesnec:::refit_inits(eq, 10, 8))
  expect_true(all(vapply(starts, function(chain) chain$b_nec < 0.5,
                         logical(1))))
})

test_that("an equation is kept when no initial values can be drawn", {
  x <- short_grid(manec_example)
  calls <- 0L
  local_refit_update(
    refit_inits = function(...) stop("no values found."),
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
  score <- bayesnec:::weight_criteria
  local_refit_update(
    update = function(object, ...) {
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
      exact <<- c(exact, paste(o$model, g))
      list(elpd = -3, rhat = 1, fit = base)
    },
    .package = "bayesnec"
  )
  capture.output(out <- quiet_refit(x, model = "ecx4param"))
  expect_identical(approximate, "ecx4param")
  expect_identical(exact, "ecx4param b")
  expect_identical(out$mod_fits$nec4param$fit, x$mod_fits$nec4param$fit)
  updated <- out$mod_fits$ecx4param$fit$criteria$logo
  expect_identical(attr(updated, "refitted"), "b")
  expect_equal(unname(updated$pointwise[2, "elpd_loo"]), -3)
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
