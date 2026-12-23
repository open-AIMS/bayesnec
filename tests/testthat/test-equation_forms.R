sigmoid_models <- c("ecx4param", "ecxll3", "ecxll4", "ecxll5", "ecxwb1",
                    "ecxwb1p3", "ecxwb2", "ecxwb2p3", "ecxhormebc4",
                    "ecxhormebc5")

# Evaluate the right-hand side of an equation's brms formula in R, with the
# Stan functions it calls taken from brms, as brms does when it predicts.
eval_bf_rhs <- function(model, pars, x) {
  rhs <- get(paste0("bf_", model), envir = asNamespace("bayesnec"))$formula[[3]]
  enclos <- list2env(mget(c("inv_logit", "log1p_exp"),
                          envir = asNamespace("brms")),
                     parent = baseenv())
  eval(rhs, c(pars, list(x = x)), enclos)
}

pred_args <- function(model, pars, x) {
  fun <- bayesnec:::pred_functions[[model]]
  args <- setdiff(names(formals(fun)), "x")
  c(stats::setNames(pars[sub("^b_", "", args)], args), list(x = x))
}

test_that("the brms formulas compute the curves of the prediction functions", {
  pars <- list(bot = 0.2, top = 0.9, beta = log(4), ec50 = 0.5, f = 0.5,
               slope = log(0.3))
  x <- seq(0, 1, length.out = 41)
  for (m in sigmoid_models) {
    fun <- bayesnec:::pred_functions[[m]]
    expect_equal(eval_bf_rhs(m, pars, x), do.call(fun, pred_args(m, pars, x)),
                 tolerance = 1e-12, info = m)
  }
})

test_that("the brms formulas stay finite where exp() of the term overflows", {
  # exp(8) * 0.5 exceeds 709.78 at both ends of the range.
  pars <- list(bot = 0.2, top = 0.9, beta = 8, ec50 = 0.5, f = -6,
               slope = log(0.3))
  x <- c(0, 1)
  for (m in sigmoid_models) {
    fun <- bayesnec:::pred_functions[[m]]
    value <- eval_bf_rhs(m, pars, x)
    expect_true(all(is.finite(value)), info = m)
    expect_equal(value, do.call(fun, pred_args(m, pars, x)), info = m)
  }
})

test_that("the Weibull curves retain small positive means", {
  pars <- list(bot = 0, top = 1, beta = 0, ec50 = 0)
  for (m in c("ecxwb1", "ecxwb1p3", "ecxwb2", "ecxwb2p3")) {
    first <- startsWith(m, "ecxwb1")
    x <- if (first) c(4, 5, 6) else c(40, 100, 700)
    expected <- if (first) -exp(x) else -x
    pred <- do.call(bayesnec:::pred_functions[[m]], pred_args(m, pars, x))
    expect_equal(log(pred), expected, tolerance = 1e-12, info = m)
    expect_equal(log(eval_bf_rhs(m, pars, x)), expected,
                 tolerance = 1e-12, info = m)
  }
})

test_that("steep sigmoid equations initialise where exp() would overflow", {
  skip_on_cran()
  skip_unless_full_suite()
  skip_if_not_installed("rstan")

  dat <- data.frame(
    x = rep(c(0, 0.125, 0.25, 0.5, 0.75, 1), each = 3),
    y = rep(c(1.05, 1.03, 0.76, 0.74, 0.75, 0.74), each = 3) +
      rep(c(-0.02, 0, 0.02), 6)
  )
  init <- c(lapply(
    list(b_bot = 0.74, b_top = 1.04, b_beta = 9, b_ec50 = 0.2),
    function(value) array(value, dim = 1)
  ), list(sigma = 0.02))
  # exp(9) * 0.2 exceeds 709.78 at both ends of the range, so the forms
  # written with exp() had no finite gradient at this starting value.
  for (m in c("ecxll4", "ecxwb1", "ecxwb2")) {
    # This short run tests initialisation, not posterior diagnostics.
    fit <- suppressWarnings(suppressMessages(bnec(
      y ~ crf(x, m), data = dat, family = gaussian(),
      init = rep(list(init), 4), chains = 4, iter = 120, warmup = 60,
      seed = 701, refresh = 0
    )))
    expect_s3_class(fit, "bayesnecfit")
    expect_equal(dim(as.array(fit$fit))[2], 4)
  }
})
