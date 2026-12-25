skip_unless_full_suite()
skip_on_cran()

# Both tests use one real refit. Only nec4param at level a fails the screen.
set.seed(17)
shifted <- unconverged_manec(shift = c(nec4param = 0.16, ecx4param = 0))
first <- with_expand_record(shifted, expand_record(resolution = 50,
                                                  fitting = list()))
group <- structure(
  list(fits = list(a = first, b = manec_example), levels = c("a", "b")),
  class = c("bayesnecgroupfit", "bnecfit")
)
printed <- capture.output(refitted <- suppressWarnings(
  refit_failing(group, iter = 200, warmup = 100, chains = 2, cores = 1,
                recompile = TRUE, seed = 17, refresh = 0)
))

test_that("a real refit replaces one equation and averages unequal draw counts", {
  out <- refitted$fits$a
  expect_s3_class(out, "bayesmanecfit")
  expect_equal(brms::ndraws(out$mod_fits$nec4param$fit), 200)
  expect_identical(out$mod_fits$ecx4param$fit, first$mod_fits$ecx4param$fit)
  expect_equal(out$sample_size, 200)
  expect_length(out$w_ne_posterior, 200)
  expect_equal(sum(out$mod_stats$wi), 1)
  expect_equal(out$mod_fits$nec4param$call_args$seed,
               bayesnec:::group_level_seeds(2L, 17)[1])
})

test_that("a real grouped refit changes and prints only the failing level", {
  expect_s3_class(refitted, "bayesnecgroupfit")
  expect_identical(refitted$fits$b, group$fits$b)
  expect_true(any(grepl("a +nec4param", printed)))
  expect_false(any(grepl("b +nec4param", printed)))
})

test_that("a real refit starts its chains from the new initial values", {
  refit <- refitted$fits$a$mod_fits$nec4param
  pars <- names(refit$init[[1]])
  used <- lapply(refit$fit$fit@inits, function(chain) unlist(chain[pars]))
  expect_equal(used, lapply(refit$init, unlist))
  expect_identical(refit$fit$stan_args$init, refit$init)
  expect_false(isTRUE(all.equal(refit$init, first$mod_fits$nec4param$init)))
})

test_that("real unseeded refits agree across sequential and forked levels", {
  skip_unless_future()
  skip_if(identical(Sys.getenv("BAYESNEC_SINGLE_STAN"), "true"),
          "This machine permits one Stan fitting process at a time")
  # Reuse the compiled nec4param equation at both levels. Request fewer
  # draws so that returning the original fit cannot pass the comparison.
  x <- refitted
  x$fits$b <- x$fits$a
  run <- function() {
    set.seed(123)
    capture.output(out <- suppressWarnings(refit_failing(
      x, model = "nec4param", seed = NA, iter = 160, warmup = 80,
      chains = 2, cores = 1, refresh = 0, recompile = FALSE
    )))
    lapply(out$fits, function(fit) {
      eq <- fit$mod_fits$nec4param
      list(draws = brms::as_draws_matrix(eq$fit), init = eq$init,
           scores = eq$fit$criteria$loo$pointwise, weights = fit$mod_stats$wi,
           index = fit$w_draw_index)
    })
  }
  sequential <- suppressMessages(run())
  expect_message(parallel <- with_fork_plan(run()),
                 "Fitting 2 levels in parallel over 2 workers")
  expect_equal(nrow(parallel$a$draws), 160)
  expect_equal(nrow(parallel$b$draws), 160)
  expect_false(identical(parallel$a$draws, parallel$b$draws))
  expect_equal(parallel, sequential)
})
