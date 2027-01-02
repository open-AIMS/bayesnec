skip_on_cran()

# The model weights and the model-averaging draw of a set built with a seed
# must not depend on the session's stream. Each route below reassembles the
# stored equations of manec_example, with fitting mocked where the route fits.

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

# The parts of a set that are drawn at random when it is assembled.
drawn <- function(x) {
  list(wi = x$mod_stats$wi, seed = x$w_draw_seed, index = x$w_draw_index)
}

# Assemble with `build` after set.seed(a) and set.seed(b), and return both.
under_two_streams <- function(build, a = 1, b = 2) {
  set.seed(a)
  first <- drawn(build())
  set.seed(b)
  second <- drawn(build())
  list(first = first, second = second)
}

test_that("a seed passed to bnec() fixes the weights and the draw", {
  fits <- bayesnec:::recover_prebayesnecfit(manec_example)
  local_mocked_bindings(
    fit_bayesnec = function(..., model) fits[[model]],
    .package = "bayesnec"
  )
  run <- function(...) {
    quiet(bnec(y ~ crf(x, c("nec4param", "ecx4param")),
               data = fits[[1]]$fit$data, family = gaussian(),
               resolution = 50, ...))
  }
  seeded <- under_two_streams(function() run(seed = 17))
  expect_identical(seeded$first, seeded$second)
  # Drawing under the seed leaves the stream where fitting left it, and the
  # mocked fitting draws nothing.
  set.seed(5)
  before <- get(".Random.seed", envir = globalenv())
  run(seed = 17)
  expect_identical(get(".Random.seed", envir = globalenv()), before)
  # Without a seed, or with brms's NA, set.seed() before the call fixes them.
  unseeded <- under_two_streams(run, a = 3, b = 3)
  expect_identical(unseeded$first, unseeded$second)
  expect_false(identical(under_two_streams(run, a = 3, b = 4)$second$wi,
                         unseeded$first$wi))
  set.seed(3)
  expect_identical(drawn(run(seed = NA)), unseeded$first)
})

test_that("amend() draws under the seed the set records", {
  # manec_example records seed 10. Changing the resolution makes amend()
  # reassemble the set without fitting.
  run <- function(x) function() quiet(amend(x, resolution = 50))
  seeded <- under_two_streams(run(manec_example))
  expect_identical(seeded$first, seeded$second)
  other <- manec_example
  for (m in names(other$mod_fits)) other$mod_fits[[m]]$call_args$seed <- 11
  set.seed(1)
  expect_false(identical(drawn(run(other)())$index, seeded$first$index))
  # A set that records no seed draws from the session's stream.
  legacy <- legacy_fit(manec_example)
  unseeded <- under_two_streams(run(legacy), a = 3, b = 4)
  expect_false(identical(unseeded$first$wi, unseeded$second$wi))
  set.seed(3)
  expect_identical(drawn(run(legacy)()), unseeded$first)
})

test_that("pull_out() draws under the seed the set records", {
  run <- function(x) {
    function() {
      quiet(pull_out(x, c("nec4param", "ecx4param"), resolution = 50))
    }
  }
  seeded <- under_two_streams(run(manec_example))
  expect_identical(seeded$first, seeded$second)
  # The same seed and arguments give amend() the same weights and draw.
  set.seed(1)
  expect_identical(drawn(quiet(amend(manec_example, resolution = 50))),
                   seeded$first)
  unseeded <- under_two_streams(run(legacy_fit(manec_example)), a = 3, b = 4)
  expect_false(identical(unseeded$first$wi, unseeded$second$wi))
})

test_that("update() draws under a seed passed to it", {
  local_mocked_bindings(
    update = function(object, ...) object,
    .package = "bayesnec"
  )
  # Call the generic by its namespace: the mock replaces `update` here too.
  run <- function(...) {
    function() quiet(stats::update(manec_example, resolution = 50, ...))
  }
  seeded <- under_two_streams(run(seed = 5))
  expect_identical(seeded$first, seeded$second)
  # brms does not reuse the recorded seed in a refit, so neither does the
  # model average.
  unseeded <- under_two_streams(run(), a = 3, b = 4)
  expect_false(identical(unseeded$first$wi, unseeded$second$wi))
})

test_that("refit_failing() draws under a seed passed to it or recorded", {
  local_refit_update(function(object, ...) object)
  x <- with_expand_record(manec_example,
                          expand_record(resolution = 50, fitting = list()))
  run <- function(x, ...) {
    function() {
      capture.output(out <- quiet(refit_failing(x, model = "nec4param", ...)))
      out
    }
  }
  seeded <- under_two_streams(run(x, seed = 42))
  expect_identical(seeded$first, seeded$second)
  recorded <- under_two_streams(run(x))
  expect_identical(recorded$first, recorded$second)
  for (m in names(x$mod_fits)) x$mod_fits[[m]]$call_args$seed <- NULL
  unseeded <- under_two_streams(run(x), a = 3, b = 4)
  expect_false(identical(unseeded$first$wi, unseeded$second$wi))
})

test_that("a seeded draw is the same whatever the session's generator", {
  kind <- RNGkind()
  on.exit(suppressWarnings(do.call(RNGkind, as.list(kind))), add = TRUE)
  draw <- function() {
    bayesnec:::with_averaging_seed(17, c(stats::rnorm(1),
                                         sample.int(100, 1)))
  }
  expected <- draw()
  suppressWarnings(RNGkind("L'Ecuyer-CMRG", "Box-Muller", "Rounding"))
  set.seed(5)
  # Compare with RNGkind() as set: R-devel returns a fourth kind, binom.kind.
  kind_set <- RNGkind()
  before <- get(".Random.seed", envir = globalenv())
  expect_identical(draw(), expected)
  # The session's generator and stream are restored.
  expect_identical(RNGkind(), kind_set)
  expect_identical(kind_set[1:3], c("L'Ecuyer-CMRG", "Box-Muller", "Rounding"))
  expect_identical(get(".Random.seed", envir = globalenv()), before)
})
