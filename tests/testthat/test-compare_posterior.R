test_that("input errors work as intended", {
  expect_error(compare_posterior(list(ecx4param, nec4param)),
               "Argument x must be a named list.")
  expect_error(compare_posterior(ecx4param), "named list of fits")
  expect_error(compare_posterior(list(a = ecx4param)), "at least two fits")
  fits <- list(a = ecx4param, b = nec4param)
  expect_error(compare_posterior(fits, comparison = nec4param),
               "comparison must be one of")
  expect_error(compare_posterior(fits, comparison = c("nec", "ecx")),
               "comparison must be one of")
  expect_error(compare_posterior(fits, comparison = NA_character_),
               "comparison must be one of")
  expect_error(compare_posterior(fits, comparison = "nec"),
               "\"a\" fit\\(s\\) a smooth equation.*n\\(s\\)ec")
  # message now names all three accepted classes, hurdle fits included
  m_0 <- "Not all objects in x are of class bayesnecfit, bayesmanecfit or"
  expect_error(compare_posterior(list(g = ecx4param, h = 12)), m_0)
})

test_that("hurdle components use the same pairing as a named list", {
  hurdle <- structure(list(growth = nec4param, survival = ecx4param),
                      class = c("bayesnechurdlefit", "bnecfit"))
  parts <- list(growth = hurdle$growth, survival = hurdle$survival)
  for (comparison in c("nsec", "ecx", "n(s)ec")) {
    direct <- suppressWarnings(suppressMessages(compare_posterior(
      hurdle, comparison = comparison, resolution = 25, seed = 616
    )))
    manual <- suppressWarnings(suppressMessages(compare_posterior(
      parts, comparison = comparison, resolution = 25, seed = 616
    )))
    expect_identical(direct, manual)
    expect_identical(names(direct$posterior_list), c("growth", "survival"))
  }
  hurdle$survival <- nec4param
  expect_identical(compare_posterior(hurdle, comparison = "nec", seed = 616),
                   compare_posterior(list(growth = nec4param,
                                          survival = nec4param),
                                     comparison = "nec", seed = 616))
  expect_error(compare_posterior(hurdle, comparison = "fitted"),
               "different response scales")
})

test_that("a model set compares the equations extracted from it", {
  direct <- suppressWarnings(suppressMessages(compare_posterior(
    manec_example, comparison = "nsec", resolution = 25, seed = 616
  )))
  equations <- names(manec_example$mod_fits)
  parts <- lapply(equations, function(model) {
    suppressWarnings(suppressMessages(pull_out(manec_example, model = model)))
  })
  names(parts) <- equations
  manual <- suppressWarnings(suppressMessages(compare_posterior(
    parts, comparison = "nsec", resolution = 25, seed = 616
  )))
  expect_identical(direct, manual)
})

test_that("joint hurdle components retain aligned posterior draws", {
  joint <- nec4param
  joint$fit$family$family <- "hurdle_gamma"
  joint$call_args <- list(model_survival = "nec3param")
  joint$hurdle <- list(mu_ne_posterior = c(0.2, 0.3, 0.4, 0.5),
                       hu_ne_posterior = c(0.1, 0.4, 0.2, 0.6))
  result <- compare_posterior(joint, comparison = "nec")
  expect_equal(result$diff_list[["growth-survival"]],
               c(0.1, -0.1, 0.2, -0.1))
  expect_equal(result$prob_diff$prob, 0.5)
  expect_identical(compare_posterior(joint, comparison = "n(s)ec", seed = 99),
                   result)
  expect_error(compare_posterior(joint, comparison = "fitted"),
               "different response scales")
  expect_error(compare_posterior(nec4param), "named list of fits")
})

test_that("joint hurdle curve estimates select and align both blocks", {
  joint <- nec4param
  joint$fit$family$family <- "hurdle_gamma"
  joint$call_args <- list(model_survival = "ecx4param")
  joint$hurdle <- list(mu_ne_posterior = c(0.2, 0.3, 0.4),
                       hu_ne_posterior = NULL)
  calls <- character()
  local_mocked_bindings(
    nsec = function(object, ..., dpar) {
      calls <<- c(calls, dpar)
      if (identical(dpar, "mu")) c(1, 2, 3) else c(0.5, 1.5, 2.5)
    },
    ecx = function(object, ..., dpar) {
      calls <<- c(calls, dpar)
      if (identical(dpar, "mu")) c(1, 2, 3) else c(0.5, 1.5, 2.5)
    }
  )
  for (comparison in c("nsec", "ecx")) {
    calls <- character()
    result <- compare_posterior(joint, comparison = comparison)
    expect_identical(calls, c("mu", "hu"))
    expect_equal(result$diff_list[["growth-survival"]], rep(0.5, 3))
  }
  expect_error(compare_posterior(joint, comparison = "nec"),
               "nec parameter in both hurdle")
})

test_that("smooth joint growth compares its own NSEC", {
  set.seed(616)
  joint <- nec4param
  joint$model <- "ecxexp"
  joint$fit$family$family <- "hurdle_gamma"
  joint$call_args <- list(model_survival = "nec3param")
  joint$ne_posterior <- c(7, 8, 9)
  joint$hurdle <- list(mu_ne_posterior = joint$ne_posterior,
                       hu_ne_posterior = c(0.2, 0.3, 0.4),
                       hu_ne_type = "nec")
  local_mocked_bindings(nsec = function(object, ..., dpar) {
    expect_identical(dpar, "mu")
    c(0.4, 0.5, 0.6)
  })
  growth <- nsec(joint, dpar = "mu", posterior = TRUE)
  result <- compare_posterior(joint, seed = 616)
  expect_identical(result$posterior_list$growth, growth)
  expect_false(identical(result$posterior_list$growth, joint$ne_posterior))
})

test_that("output is a list of appropriately name elements", {
  cp <- compare_posterior(list(ecx4param = ecx4param, nec4param = nec4param))
  expect_equal(class(cp), "list")
  expect_equal(length(cp), 5)
  expect_equal(names(cp), c("posterior_list", "posterior_data", "diff_list",
                            "diff_data", "prob_diff"))
})

test_that("posterior_data keeps the names the fits were given", {
  cp <- compare_posterior(list("2018" = ecx4param, "level b" = nec4param))
  expect_setequal(unique(cp$posterior_data$model), c("2018", "level b"))
  expect_equal(cp$prob_diff$comparison, "2018-level b")
})

test_that("joint comparisons pair estimates and retain censoring", {
  a <- c(2, 11, 4, 5)
  attr(a, "censored") <- bayesnec:::censoring_record(
    10, 0, c(FALSE, TRUE, FALSE, FALSE), rep(FALSE, 4)
  )
  b <- c(1, 5, 5, 5)
  # A hormesis threshold level reads its NSEC off the curve with these.
  joint <- structure(list(levels = c("a", "b"), model = "nechorme4"),
                     class = "bayesnecjointfit")
  passed <- NULL
  local_mocked_bindings(nec = function(...) {
    passed <<- list(...)
    list(a = a, b = b)
  })
  result <- compare_posterior(joint, comparison = "nec", sig_val = 0.05,
                              resolution = 40, x_range = c(0, 3))
  expect_equal(passed[c("sig_val", "resolution", "x_range")],
               list(sig_val = 0.05, resolution = 40, x_range = c(0, 3)))
  expect_identical(result$posterior_list$a, a)
  expect_equal(result$diff_list[["a-b"]], c(1, NA, -1, 0))
  expect_equal(result$prob_diff$prob, 0.5)
  expect_equal(result$prob_diff$censored_first, 0.25)
  expect_identical(compare_posterior(joint, comparison = "nec", seed = 99),
                   result)
  # Sampled NEC levels read no curve, so nec() is not given the defaults.
  joint$model <- "nec4param"
  compare_posterior(joint, comparison = "n(s)ec")
  expect_false(any(c("sig_val", "resolution", "x_range") %in% names(passed)))
})

test_that("a joint nec() reports curve arguments only where no level used them", {
  joint <- structure(list(levels = c("a", "b"),
                          models = c(a = "nec4param", b = "ecx4param")),
                     class = "bayesnecjointfit")
  calls <- list()
  local_mocked_bindings(
    joint_level_fit = function(object, level) level,
    nec = function(object, ...) {
      calls[[length(calls) + 1]] <<- list(fun = "nec", args = list(...))
      c(Q50 = 1, Q2.5 = 0.5, Q97.5 = 2)
    },
    nsec = function(object, ...) {
      calls[[length(calls) + 1]] <<- list(fun = "nsec", args = list(...))
      c(Q50 = 1, Q2.5 = 0.5, Q97.5 = 2)
    }
  )
  expect_no_message(bayesnec:::joint_ne_table(joint, no_effect = TRUE,
                                              sig_val = 0.05,
                                              resolution = 40))
  expect_equal(vapply(calls, `[[`, "", "fun"), c("nec", "nsec"))
  expect_null(calls[[1]]$args$sig_val)
  expect_equal(calls[[2]]$args$sig_val, 0.05)
  joint$models[["b"]] <- "nec3param"
  expect_message(bayesnec:::joint_ne_table(joint, no_effect = TRUE,
                                           sig_val = 0.05),
                 "did not use `sig_val`")
})

test_that("joint fitted curves retain shared posterior rows", {
  joint <- joint_split()
  paired <- compare_posterior(joint, comparison = "fitted", resolution = 6,
                              ndraws = 20)
  expect_equal(dim(paired$diff_list[["low-high"]]), c(20L, 6L))
  expect_true(all(paired$diff_list[["low-high"]] == 0))
  set.seed(571)
  first <- paired$posterior_list$low[, 1]
  random_width <- diff(stats::quantile(first - sample(first),
                                       c(0.025, 0.975)))
  expect_gt(random_width, 0)
  raw <- compare_posterior(joint, comparison = "fitted",
                           make_newdata = FALSE,
                           newdata = data.frame(x = c(0.1, 0.5, 1)),
                           ndraws = 20)
  expect_true(all(raw$diff_list[["low-high"]] == 0))
  expect_equal(ncol(raw$posterior_list$low), 3L)
})

test_that("a joint fitted comparison starts its grid at the recorded control", {
  real_grid <- bayesnec:::prediction_grid
  starts <- numeric(0)
  local_mocked_bindings(prediction_grid = function(...) {
    out <- real_grid(...)
    starts <<- c(starts, min(out$x_seq))
    out
  })
  joint <- joint_split()
  compare_posterior(joint, comparison = "fitted", resolution = 6, ndraws = 5)
  expect_equal(starts, rep(min(joint$data$x), 2))
  starts <- numeric(0)
  joint$x_control <- 0.01
  compare_posterior(joint, comparison = "fitted", resolution = 6, ndraws = 5)
  expect_equal(starts, c(0.01, 0.01))
})

test_that("paired joint differences retain positive covariance", {
  joint <- structure(list(levels = c("a", "b"), model = "nec4param"),
                     class = "bayesnecjointfit")
  a <- seq_len(100)
  b <- a + 5
  local_mocked_bindings(nec = function(...) list(a = a, b = b))
  paired <- compare_posterior(joint, comparison = "nec")
  expect_true(all(paired$diff_list[["a-b"]] == -5))
  set.seed(571)
  random <- a - sample(b)
  expect_gt(diff(stats::quantile(random, c(0.025, 0.975))),
            diff(stats::quantile(paired$diff_list[["a-b"]],
                                 c(0.025, 0.975))))
})

test_that("smooth joint levels compare their no-effect posteriors", {
  joint <- joint_split()
  joint$fit <- ecx4param$fit
  joint$bayesnecformula <- ecx4param$bayesnecformula
  joint$model <- "ecx4param"
  joint$data <- ecx4param$fit$data
  joint$data$site <- factor(ifelse(joint$data$x < 1, "low", "high"),
                            levels = joint$levels)
  result <- suppressWarnings(suppressMessages(compare_posterior(
    joint, comparison = "n(s)ec", resolution = 20
  )))
  direct <- suppressWarnings(suppressMessages(nsec(
    joint, posterior = TRUE, resolution = 20
  )))
  expect_equal(result$posterior_list$low, direct$low)
  expect_equal(result$posterior_list$high, direct$high)
})

test_that("a joint nec comparison refuses a level without a nec parameter", {
  joint <- joint_split()
  joint$models <- list(low = "nec4param", high = "ecx4param")
  expect_error(compare_posterior(joint, comparison = "nec"),
               "\"high\".*n\\(s\\)ec")
  expect_error(compare_posterior(joint, comparison = "ecx",
                                 x_control = "shared"),
               "`x_control`")
})

test_that("a joint fitted comparison asks for the rows it predicts", {
  joint <- joint_split()
  expect_error(compare_posterior(joint, comparison = "fitted",
                                 make_newdata = FALSE),
               "needs `newdata`")
  expect_error(compare_posterior(joint, comparison = "fitted",
                                 re_formula = NULL),
               "`re_formula`")
})

test_that("an estimate comparison of separate fits refuses unused arguments", {
  fits <- list(a = ecx4param, b = nec4param)
  expect_error(compare_posterior(fits, comparison = "nsec", foo = 1),
               "`foo`")
  expect_error(compare_posterior(fits, comparison = "nsec",
                                 hormesis_def = "max"),
               "hormesis_def has been removed")
  expect_error(compare_posterior(fits, comparison = "fitted",
                                 hormesis_def = "max"),
               "hormesis_def has been removed")
})

test_that("a joint comparison refuses hormesis_def by name", {
  joint <- joint_split()
  expect_error(compare_posterior(joint, comparison = "ecx",
                                 hormesis_def = "max"),
               "hormesis_def has been removed")
})

test_that("a fitted comparison checks the draws it is asked for", {
  fits <- list(a = ecx4param, b = nec4param)
  expect_error(compare_posterior(fits, comparison = "fitted", ndraws = 1e6),
               "`ndraws` must be one whole number from 1 to")
  expect_error(compare_posterior(fits, comparison = "fitted",
                                 draw_ids = c(0, 1)),
               "`draw_ids` must be whole numbers")
  one <- compare_posterior(fits, comparison = "fitted", resolution = 5,
                           ndraws = 1)
  expect_equal(dim(one$diff_list[["a-b"]]), c(1L, 5L))
  joint <- joint_split()
  expect_error(compare_posterior(joint, comparison = "fitted", ndraws = 1e6),
               "`ndraws` must be one whole number from 1 to")
})
