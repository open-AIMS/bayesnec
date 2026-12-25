# future plans for the tests that exercise the parallel fitting paths. Each
# restores the caller's plan. setup.R sets mc.cores to one, which parallelly
# otherwise treats as the budget for these explicit worker tests, so the limit
# is lifted while the plan is in effect.

# Use multisession to exercise serialisation on every supported platform.
with_parallel_plan <- function(code, workers = 2) {
  old_limit <- options(parallelly.maxWorkers.localhost = Inf)
  on.exit(options(old_limit), add = TRUE)
  old <- future::plan(future::multisession, workers = workers)
  on.exit(future::plan(old), add = TRUE)
  code
}

# Exercise forked workers separately: they inherit memory and RNG state and
# share stderr, so multisession alone does not cover this backend. A fork also
# inherits a mocked binding, which a multisession worker does not.
# Skip when future cannot provide the requested forked workers.
with_fork_plan <- function(code, workers = 2) {
  old_limit <- options(parallelly.maxWorkers.localhost = Inf)
  on.exit(options(old_limit), add = TRUE)
  old <- suppressWarnings(future::plan(future::multicore, workers = workers))
  on.exit(future::plan(old), add = TRUE)
  # Ask future whether this plan actually forks; unavailable backends use one
  # worker. Avoid a direct call to the undeclared parallelly dependency.
  skip_if(future::nbrOfWorkers() < workers,
          "forking is not available on this platform")
  code
}

skip_unless_future <- function() {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("future.apply")
}

# Multisession workers load the installed package, not load_all() internals.
# Name every function the worker calls: probing one that predates the change
# under test lets a stale installation past this skip and fail later.
# R CMD check installs the package before running these tests.
skip_unless_worker_sees_internals <- function(
    what = c("bnec_parallel_lapply", "sample_refit", "refit_chain_inits")) {
  ok <- tryCatch(
    future.apply::future_lapply(1, function(i) {
      all(vapply(what, exists, logical(1),
                 envir = asNamespace("bayesnec"), inherits = FALSE))
    }, future.seed = TRUE)[[1]],
    error = function(e) FALSE
  )
  skip_if(!isTRUE(ok),
          "worker cannot reach the bayesnec internals under test")
}
