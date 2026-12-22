skip_on_cran()

# The shipped equations give WAIC and Pareto k warnings on re-expansion.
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
  local_mocked_bindings(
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
  local_mocked_bindings(
    update = function(object, ...) {
      calls <<- calls + 1L
      attr(object, "refitted") <- calls
      object
    }, .package = "bayesnec"
  )
  x <- short_grid(manec_example)
  capture.output(out <- quiet_refit(
    x, model = c("ecx4param", "nec4param", "ecx4param"), iter = 100,
    warmup = 60, thin = 2, control = list(adapt_delta = 0.95), seed = 17
  ))
  expect_identical(calls, 2L)
  expect_identical(names(out$mod_fits), names(x$mod_fits))
  expect_identical(attr(out$mod_fits$nec4param$fit, "refitted"), 1L)
  expect_identical(attr(out$mod_fits$ecx4param$fit, "refitted"), 2L)
  expect_equal(out$mod_fits$ecx4param$call_args$control$adapt_delta, 0.95)
  expect_equal(out$mod_fits$nec4param$call_args$seed, 17)
})

test_that("recompilation alone keeps the sampler defaults", {
  set.seed(17)
  args <- NULL
  local_mocked_bindings(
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
  local_mocked_bindings(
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
  local_mocked_bindings(
    update = function(object, ...) {
      calls <<- calls + 1L
      manec_example$mod_fits$nec4param$fit
    }, .package = "bayesnec"
  )
  printed <- capture.output(out <- quiet_refit(x))
  expect_identical(calls, 1L)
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
  local_mocked_bindings(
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
  local_mocked_bindings(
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
  local_mocked_bindings(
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
