fit1 <- manec_example$mod_fits[["nec4param"]]
fit2 <- manec_example$mod_fits[["ecx4param"]]

test_that("expand_nec defaults work for nec model", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  nec_fit <- expand_nec(fit1, fit1$bayesnecformula, model = "nec4param") |>
    suppressWarnings()
  expect_equal(names(nec_fit), c("fit", "model", "init", "bayesnecformula",
                                 "call_args", "pred_vals", "top",
                                 "beta", "ne", "f", "bot", "d",
                                 "slope", "ec50", "dispersion",
                                 "ne_posterior", "ne_type"))
  expect_equal(class(nec_fit$fit), "brmsfit")
  expect_named(nec_fit$fit$criteria, "loo")
  expect_equal(nec_fit$model, "nec4param")
  # Keep the prediction summary only; do not store the full draw-by-grid matrix.
  expect_named(nec_fit$pred_vals, "data")
  expect_null(nec_fit$pred_vals$posterior)
  expect_equal(dim(nec_fit$pred_vals$data), c(1000, 4))
  expect_equal(range(nec_fit$pred_vals$data$x), c(0.03234801, 3.22051966))
})

test_that("only posterior's ESS cap warning is silenced", {
  warn <- function(...) {
    warning(warningCondition("ESS capped", class = "posterior_warning_ess_capped"))
    warning("another warning")
    1
  }
  local_mocked_bindings(
    add_criterion = warn, relative_eff = warn,
    logo_slot = function(...) list(slots = 1L),
    prepare_predictions = function(...) NULL,
    logo_integrate_slots = function(...) matrix(0, 2, 2),
    loo = function(...) list()
  )
  seen <- collect_warnings(bayesnec:::add_criteria(fit1, list(), "nec4param"))
  expect_identical(seen$warnings, "another warning")
  seen <- collect_warnings(bayesnec:::logo_criterion(
    fit1$fit, "site", factor(c("a", "b")), chunk = 5000
  ))
  expect_identical(seen$warnings, "another warning")
})

test_that("computing the LOO criterion gives no ESS cap warning", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Scored on 50 draws, ecx4param has observations whose ESS posterior caps.
  suppressWarnings(expect_no_warning(
    suppressMessages(expand_nec(fit2, fit2$bayesnecformula,
                                model = "ecx4param", resolution = 20,
                                loo_controls = expand_record()$loo_controls)),
    class = "posterior_warning_ess_capped"
  ))
})

test_that("expand_nec arguments work for nec model", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  nec_fit <- expand_nec(fit1, fit1$bayesnecformula, model = "nec4param",
                        x_range = c(0.01, 4), resolution = 20) |>
    suppressWarnings()
  expect_equal(names(nec_fit), c("fit", "model", "init", "bayesnecformula",
                                 "call_args", "pred_vals", "top",
                                 "beta", "ne", "f", "bot", "d",
                                 "slope", "ec50", "dispersion",
                                 "ne_posterior", "ne_type"))
  expect_equal(class(nec_fit$fit), "brmsfit")
  expect_equal(nec_fit$model, "nec4param")
  expect_named(nec_fit$pred_vals, "data")
  expect_equal(dim(nec_fit$pred_vals$data), c(20, 4))
  expect_equal(range(nec_fit$pred_vals$data$x), c(0.01, 4))
})

test_that("expand_ecx defaults work for ecx model", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  ecx_fit <- expand_nec(fit2, fit2$bayesnecformula, model = "ecx4param") |>
    suppressWarnings()
  expect_equal(names(ecx_fit), c("fit", "model", "init", "bayesnecformula",
                                 "call_args", "pred_vals", "top",
                                 "beta", "ne", "f", "bot", "d",
                                 "slope", "ec50", "dispersion",
                                 "ne_posterior", "ne_type"))
  expect_equal(class(ecx_fit$fit), "brmsfit")
  expect_equal(ecx_fit$model, "ecx4param")
  expect_named(ecx_fit$pred_vals, "data")
  expect_equal(dim(ecx_fit$pred_vals$data), c(1000, 4))
  expect_equal(range(ecx_fit$pred_vals$data$x), c(0.03234801, 3.22051966))
})

test_that("expand_ecx arguments work for ecx model", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  ecx_fit <- expand_nec(fit2, fit2$bayesnecformula, model = "ecx4param",
                        x_range = c(0.01, 4), resolution = 20) |>
    suppressWarnings()
  expect_equal(names(ecx_fit), c("fit", "model", "init", "bayesnecformula",
                                 "call_args", "pred_vals", "top",
                                 "beta", "ne", "f", "bot", "d", "slope",
                                 "ec50", "dispersion",
                                 "ne_posterior", "ne_type"))
  expect_equal(class(ecx_fit$fit), "brmsfit")
  expect_equal(ecx_fit$model, "ecx4param")
  expect_named(ecx_fit$pred_vals, "data")
  expect_equal(dim(ecx_fit$pred_vals$data), c(20, 4))
  expect_equal(range(ecx_fit$pred_vals$data$x), c(0.01, 4))
})

test_that("expand_ecx sig_val argument work for ecx model", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  ecx_fit_a <- expand_nec(fit2, fit2$bayesnecformula, model = "ecx4param") |>
    suppressWarnings()
  ecx_fit_b <- expand_nec(fit2, fit2$bayesnecformula, model = "ecx4param",
                          sig_val = 0.2) |>
    suppressWarnings()
  expect_gt(ecx_fit_a$ne["Estimate"], ecx_fit_b$ne["Estimate"])
})

test_that("a stored smooth NSEC reads its control where nsec() does", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # nsec() reads the control at the lowest observed concentration, whether
  # the x_range starts above it or below it.
  x_obs <- range(fit2$fit$data$x)
  for (rng in list(c(x_obs[1] + 0.3, x_obs[2]), c(x_obs[1] - 0.5, x_obs[2]))) {
    stored <- expand_nec(fit2, fit2$bayesnecformula, model = "ecx4param",
                         x_range = rng, resolution = 200) |>
      suppressWarnings() |>
      suppressMessages()
    stored <- bayesnec:::allot_class(stored, c("bayesnecfit", "bnecfit"))
    direct <- suppressWarnings(nsec(stored, x_range = rng, resolution = 200,
                                    posterior = TRUE, x_scale = "fitted"))
    expect_identical(as.numeric(stored$ne_posterior), as.numeric(direct))
    expect_identical(attr(stored$ne_posterior, "censored")[c("above", "below")],
                     attr(direct, "censored")[c("above", "below")])
  }
})

test_that("a stored NSEC under an inline transformation is nsec()'s", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Relabel the formula without refitting, so that both read one posterior.
  # The stored predictor is positive, so log(x) stays finite.
  logged <- fit2
  logged$bayesnecformula <- bnf(y ~ crf(log(x), model = "ecx4param"))
  for (rng in list(NA, range(fit2$fit$data$x) * c(1.5, 1))) {
    stored <- expand_nec(logged, logged$bayesnecformula, model = "ecx4param",
                         x_range = rng, resolution = 200) |>
      suppressWarnings() |>
      suppressMessages()
    stored <- bayesnec:::allot_class(stored, c("bayesnecfit", "bnecfit"))
    direct <- suppressWarnings(nsec(stored, x_range = rng, resolution = 200,
                                    posterior = TRUE, x_scale = "fitted"))
    expect_identical(as.numeric(stored$ne_posterior), as.numeric(direct))
    expect_identical(attr(stored$ne_posterior, "censored")[c("above", "below")],
                     attr(direct, "censored")[c("above", "below")])
    expect_identical(names(attributes(stored$ne_posterior)), "censored")
  }
})

tt1 <- manec_example$mod_fits
formulas <- lapply(tt1, `[[`, "bayesnecformula")
test_null <- NULL
tt2 <- tt1["nec4param"]

test_that("expand_manec warnings work correctly", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  expect_error(expand_manec(test_null))
  expect_message(expand_manec(tt2, formulas[["nec4param"]]),
                 "Only nec4param is fitted, no model averaging done.")
  expect_message(expand_manec(tt1, formulas),
                 "Fitted models are: nec4param ecx4param") |>
    suppressWarnings()
})

test_that("expand_manec defaults work correctly", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  tt3 <- expand_manec(tt1, formulas) |>
    suppressMessages() |>
    suppressWarnings()
  expect_false(any(c("w_predicted_y", "w_residuals") %in% names(tt3)))
  expect_named(tt3$mod_stats, c("model", "elpd", "wi", "dispersion_Estimate",
                                "dispersion_Q2.5", "dispersion_Q97.5",
                                "dispersion_P_over_1"))
  # Keep the weighted prediction summary without its full draw-by-grid matrix.
  expect_named(tt3$w_pred_vals, "data")
  expect_null(tt3$w_pred_vals$posterior)
  expect_equal(dim(tt3$w_pred_vals$data), c(1000, 4))
  expect_equal(range(tt3$w_pred_vals$data$x), c(0.03234801, 3.22051966))
})

test_that("expand_manec defaults work correctly", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  tt4 <- expand_manec(tt1, formulas, x_range = c(0.01, 4), resolution = 20) |>
    suppressMessages() |>
    suppressWarnings()
  expect_named(tt4$w_pred_vals, "data")
  expect_equal(dim(tt4$w_pred_vals$data), c(20, 4))
  expect_equal(range(tt4$w_pred_vals$data$x), c(0.01, 4))
})

test_that("model averages retain each expanded no-effect type", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # A two-block component can have a monotone response equation and a
  # curve-read combined estimate when its survival block is smooth.
  real_expand <- expand_nec
  expand_with_type <- function(kind) {
    with_mocked_bindings(
      suppressMessages(suppressWarnings(expand_manec(
        tt1, formulas, resolution = 30
      ))),
      expand_nec = function(object, ...) {
        part <- real_expand(object, ...)
        if (identical(object$model, "nec4param")) part$ne_type <- kind
        part
      },
      .package = "bayesnec"
    )
  }
  out <- expand_with_type("N(S)EC")
  expect_identical(out$ne_type, "N(S)EC")
  expect_identical(out$mod_fits$nec4param$ne_type, "N(S)EC")
  expect_identical(out$mod_fits$ecx4param$ne_type, "NSEC")
  out <- bayesnec:::allot_class(out, c("bayesmanecfit", "bnecfit"))
  expect_identical(bayesnec:::manec_ne_types(out), c("NSEC", "NSEC"))

  # Check that the aggregate uses the expanded types, including when they
  # differ from the response equation names used by the old classifier.
  all_curve_read <- expand_with_type("NSEC")
  expect_identical(all_curve_read$ne_type, "NSEC")
})

test_that("new loo_controls are incorporated", {
  get_new_method <- function(x) {
    attributes(x$mod_stats$wi)$method
  }
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Apply the package weighting default here too. Passing NULL into loo
  # would select its own stacking default instead.
  expand_manec(tt1, formulas) |>
    get_new_method() |>
    expect_equal("pseudobma") |>
    expect_message() |>
    suppressWarnings()
  # Treat an explicitly named NULL method as unspecified. Older objects can
  # reach this branch through pull_out() or update().
  expand_manec(tt1, formulas,
               loo_controls = list(weights = list(method = NULL))) |>
    get_new_method() |>
    expect_equal("pseudobma") |>
    expect_message() |>
    suppressWarnings()
  my_ctrls <- list(weights = list(method = "pseudobma"))
  expand_manec(tt1, formulas, loo_controls = my_ctrls) |>
    get_new_method() |>
    expect_equal("pseudobma") |>
    expect_message() |>
    suppressWarnings()
  my_ctrls <- list(weights = list(method = "stacking"))
  expand_manec(tt1, formulas, loo_controls = my_ctrls) |>
    get_new_method() |>
    expect_equal("stacking") |>
    expect_message() |>
    suppressWarnings()
})

test_that("weighted draws respect model shares and the total count", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Check each model's contribution against its weighted share and check
  # membership in its posterior.
  set.seed(180)
  tt5 <- expand_manec(tt1, formulas) |>
    suppressMessages() |>
    suppressWarnings()
  expect_named(tt5$w_pred_vals, "data")
  expect_null(tt5$w_pred_vals$posterior)
  n <- tt5$sample_size
  formulas_by_model <- lapply(tt5$mod_fits, `[[`, "bayesnecformula")
  idx <- tt5$w_draw_index
  for (mod in tt5$success_models) {
    full <- bayesnec:::posterior_on_grid(tt5$mod_fits[[mod]]$fit,
                                         formulas_by_model[[mod]],
                                         resolution = 1000)
    drawn <- bayesnec:::w_grid_pred_calc(mod, tt5$mod_fits, formulas_by_model,
                                         NA, 1000, idx)
    expect_equal(nrow(drawn), length(idx[[mod]]))
    expect_lte(abs(nrow(drawn) - n * tt5$mod_stats[mod, "wi"]), 1)
    expect_equal(ncol(drawn), 1000)
    # Copied values permit exact row-sum comparison on this fixture. Equal
    # row sums alone do not establish row identity for arbitrary matrices.
    expect_true(all(rowSums(drawn) %in% rowSums(full)))
  }
  # The rows contributed across all models account for the whole weighted set.
  expect_equal(sum(lengths(idx)), n)
  # The summary the plot methods use spans the grid it is supposed to.
  expect_equal(nrow(tt5$w_pred_vals$data), 1000)
  expect_named(tt5$w_pred_vals$data, c("x", "Estimate", "Q2.5", "Q97.5"))
})

test_that("posterior_epred() reproduces the draws the cache used to hold", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # This is the migration path documented in NEWS and in both class docs for
  # code that used to read pred_vals$posterior / w_pred_vals$posterior. It has
  # to actually work, on both classes, at the documented grid.
  single <- pull_out(manec_example, "nec4param") |>
    suppressMessages() |>
    suppressWarnings()
  post_single <- posterior_epred(
    single, newdata = bnec_newdata(single, resolution = 50), re_formula = NA
  )
  expect_true(is.matrix(post_single))
  expect_equal(ncol(post_single), 50)
  post_manec <- posterior_epred(
    manec_example,
    newdata = bnec_newdata(manec_example, resolution = 50), re_formula = NA
  )
  expect_true(is.matrix(post_manec))
  expect_equal(ncol(post_manec), 50)
})

test_that("posterior_epred() on the build grid reproduces w_pred_vals", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Stored summaries and later posterior_epred() calls on the same grid
  # must reuse the same model-index draw, not merely agree in distribution.
  tt6 <- expand_manec(tt1, formulas) |>
    suppressMessages() |>
    suppressWarnings() |>
    (\(z) bayesnec:::allot_class(z, c("bayesmanecfit", "bnecfit")))()
  expect_true(is.numeric(tt6$w_draw_seed))
  post <- posterior_epred(tt6, newdata = bnec_newdata(tt6, resolution = 1000),
                          re_formula = NA)
  summ <- t(apply(post, 2, bayesnec:::estimates_summary))
  expect_equal(unname(summ[, "Estimate"]), tt6$w_pred_vals$data$Estimate)
  expect_equal(unname(summ[, "Q2.5"]), tt6$w_pred_vals$data$Q2.5)
  expect_equal(unname(summ[, "Q97.5"]), tt6$w_pred_vals$data$Q97.5)
})

test_that("a partially specified x_range is rejected rather than guessed at", {
  # Reject a partially missing x_range whichever endpoint is absent.
  expect_error(bayesnec:::check_args_newdata(10, c(1, NA)), "fully specified")
  expect_error(bayesnec:::check_args_newdata(10, c(NA_real_, 4)),
               "fully specified")
  # The documented "not supplied" value, and a proper range, both still pass.
  expect_error(bayesnec:::check_args_newdata(10, NA), NA)
  expect_error(bayesnec:::check_args_newdata(10, c(0, 4)), NA)
})

test_that("an object saved with the old cache still works", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Nothing reads pred_vals$posterior any more, but an object saved before this
  # change still carries it. It must neither be needed nor get in the way.
  new_style <- expand_nec(fit1, fit1$bayesnecformula, model = "nec4param") |>
    suppressWarnings() |>
    (\(z) bayesnec:::allot_class(z, c("bayesnecfit", "bnecfit")))()
  expect_null(new_style$pred_vals$posterior)
  old_style <- new_style
  old_style$pred_vals$posterior <- bayesnec:::posterior_on_grid(
    new_style$fit, new_style$bayesnecformula, resolution = 1000
  )
  expect_false(is.null(old_style$pred_vals$posterior))
  for (obj in list(new_style, old_style)) {
    expect_equal(nrow(predict(obj)), nrow(obj$fit$data))
    expect_true(is.numeric(nec(obj)))
    expect_error(suppressWarnings(summary(obj)), NA)
    expect_error(suppressMessages(ecx(obj, ecx_val = 10)), NA)
    expect_invisible(plot(obj))
  }
  # And an old-style object can still be combined into a model set, which is
  # the one path that used to read the cache.
  combined <- c(new_style, pull_out(manec_example, "ecx4param")) |>
    suppressMessages() |>
    suppressWarnings()
  expect_s3_class(combined, "bayesmanecfit")
  expect_null(combined$mod_fits$nec4param$pred_vals$posterior)
  expect_null(combined$w_pred_vals$posterior)
})

test_that("a bayesmanecfit saved with the old weighted cache still works", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Check compatibility with an old object containing w_pred_vals$posterior.
  # If the fixture is regenerated without it, add a synthetic cache so the
  # compatibility assertion remains exercised.
  old_style <- manec_example
  if (is.null(old_style$w_pred_vals$posterior)) {
    # Only reached if the example data is ever regenerated under the new code;
    # the fixture must not quietly stop testing anything at that point.
    old_style$w_pred_vals$posterior <- posterior_epred(
      manec_example, newdata = bnec_newdata(manec_example, resolution = 1000),
      re_formula = NA
    )
  }
  expect_false(is.null(old_style$w_pred_vals$posterior))
  new_style <- old_style
  new_style$w_pred_vals$posterior <- NULL
  expect_named(new_style$w_pred_vals, "data")
  for (obj in list(new_style, old_style)) {
    expect_equal(nrow(predict(obj)), nrow(obj$mod_fits[[1]]$fit$data))
    expect_true(is.numeric(obj$w_ne))
    expect_error(suppressWarnings(summary(obj)), NA)
    expect_error(suppressMessages(ecx(obj, ecx_val = 10)), NA)
    expect_invisible(plot(obj))
    expect_s3_class(autoplot(obj), "ggplot")
  }
})

# Keep every `by`-th saved iteration of each chain, warmup and sampling
# separately, as Stan does when it thins. The draws are read, never refitted.
# manec_example holds 1200 post-warmup draws in each of 2 chains. `by = 7`
# keeps 172 of each, 344 in all, where ceiling(1200 / 7 * 2) is 343. A `by`
# that divides 1200 gives the same count both ways and tests nothing.
thin_by <- 7
thin_prebayesnecfit <- function(x, by) {
  sim <- x$fit$fit@sim
  n_warm <- sim$warmup2[1]
  n_post <- sim$n_save[1] - n_warm
  keep <- c(seq(1, n_warm, by = by), n_warm + seq(1, n_post, by = by))
  sim$samples <- lapply(sim$samples, function(chain) {
    att <- attributes(chain)
    out <- lapply(chain, `[`, keep)
    att$sampler_params <- lapply(att$sampler_params, `[`, keep)
    attributes(out) <- att
    out
  })
  sim$thin <- by
  sim$warmup2 <- rep(length(seq(1, n_warm, by = by)), sim$chains)
  sim$n_save <- rep(length(keep), sim$chains)
  kept <- sim$n_save[1] - sim$warmup2[1]
  sim$permutation <- lapply(seq_len(sim$chains), function(i) sample(kept))
  x$fit$fit@sim <- sim
  x$fit$fit@stan_args <- lapply(x$fit$fit@stan_args, function(a) {
    a$thin <- by
    a
  })
  x
}

test_that("model sets use every available draw when counts differ", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  set.seed(583)
  short <- thin_prebayesnecfit(manec_example$mod_fits$ecx4param, by = thin_by)
  long <- manec_example$mod_fits$nec4param
  n_long <- brms::ndraws(long$fit)
  n_short <- 2 * length(seq(1, n_long / 2, by = thin_by))
  expect_equal(brms::ndraws(short$fit), n_short)
  fits <- list(nec4param = long, ecx4param = short)
  formulas <- lapply(fits, `[[`, "bayesnecformula")
  controls <- list(weights = list(method = "pseudobma", BB = FALSE))
  set <- suppressMessages(suppressWarnings(
    expand_manec(fits, formulas, loo_controls = controls)))
  expect_equal(set$sample_size, n_short)
  pointwise <- lapply(set$mod_fits, function(x) {
    x$fit$criteria$loo$pointwise[, "elpd_loo"]
  })
  expected <- loo::pseudobma_weights(do.call(cbind, pointwise), BB = FALSE)
  expect_equal(as.numeric(set$mod_stats$wi), as.numeric(expected))
  expect_true(any(set$w_draw_index$nec4param > n_short))
  expect_true(all(set$w_draw_index$ecx4param <= n_short))

  long_single <- pull_out(manec_example, "nec4param")
  short_single <- thin_prebayesnecfit(
    pull_out(manec_example, "ecx4param"), by = thin_by
  )
  combined <- suppressMessages(suppressWarnings(c(long_single, short_single)))
  expect_s3_class(combined, "bayesmanecfit")
  expect_equal(combined$sample_size, n_short)
  expect_true(any(combined$w_draw_index$nec4param > n_short))
  predictions <- brms::posterior_epred(combined)
  expect_equal(nrow(predictions), combined$sample_size)
  expect_equal(predictions, do.call(rbind, lapply(names(combined$mod_fits),
    function(m) {
      brms::posterior_epred(combined$mod_fits[[m]]$fit)[
        combined$w_draw_index[[m]], , drop = FALSE]
    })))
})

test_that("equal-draw sets retain loo weights and draw indices", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  set.seed(583)
  fits <- manec_example$mod_fits
  controls <- list(weights = list(method = "pseudobma", BB = FALSE))
  out <- suppressMessages(suppressWarnings(expand_manec(
    fits, lapply(fits, `[[`, "bayesnecformula"), loo_controls = controls)))
  criteria <- lapply(out$mod_fits, function(x) x$fit$criteria$loo)
  expected <- loo::loo_model_weights(criteria, method = "pseudobma", BB = FALSE)
  expect_equal(as.numeric(out$mod_stats$wi), as.numeric(expected))
  expect_identical(out$w_draw_index,
                   weighted_draw_index(out$success_models, out$sample_size,
                                       out$mod_stats, out$w_draw_seed))
})

test_that("model weights require the same scored observations", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  criterion <- weight_criteria
  with_mocked_bindings(
    expect_error(suppressMessages(suppressWarnings(expand_manec(
      manec_example$mod_fits,
      lapply(manec_example$mod_fits, `[[`, "bayesnecformula")))),
      "different numbers of observations"),
    weight_criteria = function(...) {
      out <- criterion(...)
      out$criteria[[2]]$pointwise <- out$criteria[[2]]$pointwise[-1, ,
                                                                drop = FALSE]
      out
    },
    .package = "bayesnec"
  )
})

test_that("model weighting rejects misspelled controls", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  fits <- manec_example$mod_fits
  expect_error(suppressMessages(suppressWarnings(expand_manec(
    fits, lapply(fits, `[[`, "bayesnecformula"),
    loo_controls = list(weights = list(BB_n_typo = 5))))),
    "Unknown loo_controls\\$weights argument: BB_n_typo", fixed = FALSE)
})

thinned_set <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      set.seed(477)
      fits <- lapply(manec_example$mod_fits, thin_prebayesnecfit, by = thin_by)
      out <- expand_manec(fits, lapply(fits, `[[`, "bayesnecformula")) |>
        suppressMessages() |>
        suppressWarnings()
      cached <<- allot_class(out, c("bayesmanecfit", "bnecfit"))
    }
    cached
  }
})

# The draw index each pull_draw_index() call returned while `expr` ran.
indices_used <- function(expr) {
  pull <- pull_draw_index
  seen <- list()
  with_mocked_bindings(
    expr,
    pull_draw_index = function(object, model_set, sample_size,
                               draw_counts = NULL) {
      out <- pull(object, model_set, sample_size, draw_counts)
      seen[[length(seen) + 1]] <<- out
      out
    },
    .package = "bayesnec"
  ) |>
    suppressMessages() |>
    suppressWarnings()
  seen
}

expect_stored_index_only <- function(fit) {
  calls <- list(
    ecx = function() ecx(fit),
    nsec = function() nsec(fit),
    ecnsec = function() ecnsec(fit),
    posterior_epred = function() posterior_epred(fit),
    posterior_predict = function() posterior_predict(fit)
  )
  for (method in names(calls)) {
    seen <- indices_used(calls[[method]]())
    expect_gt(length(seen), 0, label = method)
    for (idx in seen) {
      expect_identical(idx, fit$w_draw_index[names(idx)], label = method)
    }
  }
}

test_that("a thinned set records the number of draws its fits hold", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  fit <- thinned_set()
  sim <- extract_simdat(fit$mod_fits[[1]])
  formula_n <- ceiling((sim$iter - sim$warmup) / sim$thin * sim$chains)
  expect_lt(formula_n, fit$sample_size)
  for (m in fit$success_models) {
    expect_equal(fit$sample_size, brms::ndraws(fit$mod_fits[[m]]$fit))
    expect_equal(fit$sample_size,
                 nrow(brms::as_draws_df(fit$mod_fits[[m]]$fit)))
  }
  expect_true(all(unlist(fit$w_draw_index) <= fit$sample_size))
})

test_that("posterior_epred() on a thinned set returns the stored draws", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  fit <- thinned_set()
  nd <- bnec_newdata(fit, resolution = nrow(fit$w_pred_vals$data))
  expect_equal(nd$x, fit$w_pred_vals$data$x)
  pe <- posterior_epred(fit, newdata = nd, re_formula = NA)
  rows <- do.call(rbind, lapply(fit$success_models, function(m) {
    brms::posterior_epred(fit$mod_fits[[m]]$fit, newdata = nd,
                          re_formula = NA)[fit$w_draw_index[[m]], ,
                                           drop = FALSE]
  }))
  expect_equal(unname(pe), unname(rows))
  # The plot methods draw w_pred_vals, so a band computed from
  # posterior_epred() must reproduce it.
  summ <- data.frame(t(apply(pe, 2, estimates_summary)))
  expect_equal(unname(as.matrix(summ)),
               unname(as.matrix(fit$w_pred_vals$data[, -1])))
})

test_that("every method on a thinned set uses the stored index", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  fit <- thinned_set()
  expect_stored_index_only(fit)
  ecx_draws <- ecx(fit, posterior = TRUE) |>
    suppressMessages() |>
    suppressWarnings()
  expect_length(ecx_draws, length(unlist(fit$w_draw_index)))
})

test_that("a set saved with the formula count keeps its stored index", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  # Rebuild the set as earlier versions stored it: the formula count, and an
  # index drawn from that many rows.
  fit <- thinned_set()
  sim <- extract_simdat(fit$mod_fits[[1]])
  formula_n <- ceiling((sim$iter - sim$warmup) / sim$thin * sim$chains)
  saved <- fit
  saved$sample_size <- formula_n
  saved$w_draw_index <- weighted_draw_index(fit$success_models, formula_n,
                                            fit$mod_stats, fit$w_draw_seed)
  expect_false(identical(saved$w_draw_index, fit$w_draw_index))
  expect_stored_index_only(saved)
  expect_equal(nrow(posterior_epred(saved)),
               length(unlist(saved$w_draw_index)))
  # Edge case: a caller thinning to fewer draws still rebuilds the index, in
  # range of the draws it has.
  small <- pull_draw_index(saved, saved$success_models, 10)
  expect_false(identical(small, saved$w_draw_index))
  expect_true(all(unlist(small) <= 10))
})

test_that("an undercounted set without an index rebuilds consistently", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  fit <- thinned_set()
  sim <- extract_simdat(fit$mod_fits[[1]])
  saved <- fit
  saved$sample_size <- ceiling((sim$iter - sim$warmup) / sim$thin * sim$chains)
  saved$w_draw_index <- NULL
  per_model <- lapply(saved$mod_fits, function(m) brms::posterior_epred(m$fit))
  for (seed in list(fit$w_draw_seed, NULL)) {
    saved$w_draw_seed <- seed
    expected <- weighted_draw_index(saved$success_models, saved$sample_size,
                                     saved$mod_stats, seed)
    expect_identical(pull_draw_index(saved, saved$success_models,
                                      saved$sample_size), expected)
    expect_identical(pull_draw_index(saved, saved$success_models,
                                      set_draw_count(saved$mod_fits)), expected)
    rows <- do.call(rbind, lapply(saved$success_models, function(m) {
      per_model[[m]][expected[[m]], , drop = FALSE]
    }))
    expect_equal(unname(posterior_epred(saved)), unname(rows))
    ecx_draws <- ecx(saved, posterior = TRUE) |>
      suppressMessages() |>
      suppressWarnings()
    expect_length(ecx_draws, nrow(rows))
    small <- pull_draw_index(saved, saved$success_models, 10)
    expect_identical(small, weighted_draw_index(saved$success_models, 10,
                                                saved$mod_stats, seed))
    expect_true(all(unlist(small) <= 10))
  }
})

test_that("a weights argument the method does not read is refused", {
  define <- function(weights) {
    bayesnec:::define_loo_controls(list(weights = weights), "gaussian")
  }
  # loo::pseudobma_weights() and loo::stacking_weights() read neither.
  expect_error(define(list(cores = 2)),
               "Unknown loo_controls\\$weights argument: cores")
  expect_error(define(list(method = "stacking", r_eff_list = 1)),
               "Unknown loo_controls\\$weights argument: r_eff_list")
  expect_error(define(list(optim_method = "BFGS")),
               "optim_method apply to stacking weights and are not read under method = \"pseudobma\"",
               fixed = TRUE)
  expect_error(define(list(method = "stacking", BB = FALSE, alpha = 2)),
               "BB, alpha apply to pseudobma weights", fixed = TRUE)
  expect_error(define(list(method = "pseudo")),
               "should be \"pseudobma\" or \"stacking\"", fixed = TRUE)
  # The arguments each method reads pass.
  expect_identical(define(list(BB = FALSE, BB_n = 10, alpha = 2))$weights,
                   list(BB = FALSE, BB_n = 10, alpha = 2,
                        method = "pseudobma"))
  expect_identical(define(list(method = "stacking",
                               optim_method = "BFGS"))$weights,
                   list(method = "stacking", optim_method = "BFGS"))
})
