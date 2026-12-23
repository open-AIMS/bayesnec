# A constant prior must return its fixed value beside other priors' draws.

const_prior_set <- function(lb = c("", ""), ub = c("", "")) {
  data.frame(
    prior = c("normal(1,1)", "constant(0)"), class = "b", coef = "",
    group = "", resp = "", dpar = "", nlpar = c("top", "bot"),
    lb = lb, ub = ub, stringsAsFactors = FALSE
  )
}

test_that("sample_priors returns the fixed value for a constant prior", {
  set.seed(1)
  out <- sample_priors(const_prior_set(), n_samples = 100, plot = NA)
  expect_setequal(names(out), c("b_top", "b_bot"))
  expect_length(out$b_bot, 100)
  expect_true(all(out$b_bot == 0))
  expect_gt(length(unique(out$b_top)), 50)
})

test_that("bounds on a constant prior are ignored rather than filtered", {
  # The bound filter subsets the draws to those inside lb/ub and resamples. A
  # point mass outside its own bounds would leave nothing to resample from.
  out <- sample_priors(const_prior_set(lb = c("", "1"), ub = c("", "10")),
                       n_samples = 50, plot = NA)
  expect_true(all(out$b_bot == 0))
})

test_that("a constant prior does not stop the plot being drawn", {
  expect_s3_class(sample_priors(const_prior_set(), n_samples = 50), "ggplot")
})

# plot = NA must return draws without opening a plotting device.

test_that("plot = NA returns the draws rather than erroring", {
  out <- sample_priors(const_prior_set(), n_samples = 20, plot = NA)
  expect_type(out, "list")
  expect_false(inherits(out, "ggplot"))
  expect_length(out$b_top, 20)
})

test_that("plot still rejects a value that is neither NA nor a known option", {
  expect_error(
    sample_priors(const_prior_set(), n_samples = 20, plot = "nonsense"),
    "plot must be NA"
  )
  # Reject non-scalar options before they reach an if condition.
  expect_error(
    sample_priors(const_prior_set(), n_samples = 20, plot = NULL),
    "plot must be NA"
  )
  expect_error(
    sample_priors(const_prior_set(), n_samples = 20,
                  plot = c("ggplot", "base")),
    "plot must be NA"
  )
})

# Sampling and initialisation must recognise the same prior distributions.

test_that("lognormal priors can be sampled and drawn from", {
  ps <- data.frame(
    prior = c("normal(1,1)", "lognormal(0, 1)"), class = "b", coef = "",
    group = "", resp = "", dpar = "", nlpar = c("top", "nec"),
    lb = c("", "0"), ub = c("", "10"), stringsAsFactors = FALSE
  )
  set.seed(302)
  out <- sample_priors(ps, n_samples = 200, plot = NA)
  expect_setequal(names(out), c("b_top", "b_nec"))
  expect_length(out$b_nec, 200)
  expect_true(all(out$b_nec > 0 & out$b_nec <= 10))
})

test_that("an unsupported prior distribution is named in the error", {
  ps <- data.frame(
    prior = "cauchy(0, 1)", class = "b", coef = "", group = "", resp = "",
    dpar = "", nlpar = "top", lb = "", ub = "", stringsAsFactors = FALSE
  )
  expect_error(sample_priors(ps, n_samples = 10, plot = NA),
               "cauchy")
  expect_error(sample_priors(ps, n_samples = 10, plot = NA),
               "gamma, normal, beta, uniform, lognormal")
})

# brms stores an absent bound as "" in a fitted object's prior.

test_that("a blank bound in a stored prior is read as absent", {
  stored <- data.frame(
    prior = "lognormal(0, 1)", class = "b", coef = "", group = "", resp = "",
    dpar = "", nlpar = "nec", lb = "0.5", ub = "", stringsAsFactors = FALSE
  )
  out <- sample_priors(stored, n_samples = 200, plot = NA)
  expect_length(out$b_nec, 200)
  expect_true(all(out$b_nec > 0.5))
})

test_that("a prior with no draw inside its bounds is named in the error", {
  ps <- data.frame(
    prior = "normal(0, 1)", class = "b", coef = "", group = "", resp = "",
    dpar = "", nlpar = "top", lb = "10", ub = "11", stringsAsFactors = FALSE
  )
  expect_error(sample_priors(ps, n_samples = 100, plot = NA),
               "prior on top, normal\\(0, 1\\), fell inside its bounds")
})

test_that("a single bounded draw is returned as drawn", {
  # A bound that removes almost none of the prior leaves the draw almost as
  # the unbounded call makes it; the truncation rescales it slightly.
  ps <- data.frame(
    prior = "normal(5, 1)", class = "b", coef = "", group = "", resp = "",
    dpar = "", nlpar = "top", lb = c("0", NA), ub = NA_character_,
    stringsAsFactors = FALSE
  )
  bounded <- sample_priors(ps[1, ], n_samples = 1, plot = NA)
  unbounded <- sample_priors(ps[2, ], n_samples = 1, plot = NA)
  expect_equal(bounded$b_top, unbounded$b_top, tolerance = 1e-5)
  expect_gt(bounded$b_top, 1)
})

test_that("a tightly bounded prior returns new draws inside its bounds", {
  # Resampling the retained draws returns duplicates once few survive the
  # bounds. Each prior here keeps well under 1% of its mass.
  ps <- data.frame(
    prior = c("normal(0, 1)", "gamma(2, 1)", "beta(2, 2)", "lognormal(0, 1)",
              "uniform(0, 10)", "normal(0, 1)"),
    class = "b", coef = "", group = "", resp = "", dpar = "",
    nlpar = c("a", "b", "c", "d", "e", "f"),
    lb = c("2", "6", "0.9", "5", "4.9", ""),
    ub = c("2.05", "6.1", "0.95", "5.2", "5.1", "-2.5"),
    stringsAsFactors = FALSE
  )
  out <- sample_priors(ps, n_samples = 500, plot = NA)
  lb <- as.numeric(ps$lb)
  ub <- as.numeric(ps$ub)
  for (j in seq_along(out)) {
    expect_length(out[[j]], 500)
    expect_false(anyDuplicated(out[[j]]) > 0, info = names(out)[j])
    if (!is.na(lb[j])) expect_true(all(out[[j]] >= lb[j]), info = names(out)[j])
    expect_true(all(out[[j]] <= ub[j]), info = names(out)[j])
  }
})

test_that("an upper bound far into the normal tail gives finite prior draws", {
  p <- prior_string("normal(0, 5)", nlpar = "beta", ub = -225)
  draws <- sample_priors(p, n_samples = 100, plot = NA, seed = 706)$b_beta
  expect_true(all(is.finite(draws) & draws < -225))
  expect_length(unique(draws), 100)
  # At a moderate bound the direct draws agree with inversion on the usual scale.
  set.seed(706)
  expected <- qnorm(runif(20, max = pnorm(-1)))
  set.seed(706)
  expect_equal(bayesnec:::rnorm_upper(20, 0, 1, -1), expected)
})

test_that("joint prior inspection returns bounded draws named by level", {
  d <- expand.grid(metal = c("Zn", "Cu"), x = (0:5) * 1e12, batch = 1:3)
  d$y <- round(ifelse(d$metal == "Cu", 2, 20) / (1 + d$x / 1e12))
  for (fam in c("gaussian", "negbinomial")) {
    p <- get_priors(y ~ crf(x, "nec3param", by = metal),
                    d, family = fam, prior_type = "regularizing")
    draws <- sample_priors(p, n_samples = 100, plot = NA)
    expect_false(anyDuplicated(names(draws)) > 0L)
    dispersion <- if (fam == "gaussian") "sigma" else "shape"
    for (level in c("metalZn", "metalCu")) {
      beta <- draws[[paste0("b_beta_", level)]]
      scale <- draws[[paste0("b_", dispersion, "_", level)]]
      expect_length(beta, 100)
      expect_true(all(beta < log(log(9) / 1e11)))
      expect_length(scale, 100)
      expect_true(all(is.finite(scale) & scale > 0))
    }
  }
})

test_that("dispersion prior draws use the specified location and scale", {
  p <- prior_string("student_t(4, 2, 3)", nlpar = "s", lb = 2) +
    prior_string("inv_gamma(1, 2)", nlpar = "g", ub = 4)
  draws <- sample_priors(p, n_samples = 50, plot = NA, seed = 706)
  set.seed(706)
  expect_equal(draws$b_s, 2 + 3 * qt(runif(50, 0.5, 1), 4))
  # With shape 1 the inverse gamma distribution function is exp(-2 / x).
  expect_equal(draws$b_g, -2 / log(runif(50, 0, exp(-0.5))))
  expect_error(sample_priors(prior_string("student_t(3, 0, -1)", nlpar = "s"),
                             plot = NA), "positive scale")
})
