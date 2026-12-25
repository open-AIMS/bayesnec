test_that("handle_set works", {
  m_0 <- paste0("Nothing to amend, please specify a model to either add",
                " or drop that differs from the original set.")
  handle_set(c("nec4param", "nec3param"), add = "nec4param") |>
    expect_equal("wrong_model_output") |>
    expect_message(m_0)
  handle_set(c("nec4param", "nec3param")) |>
    expect_equal("wrong_model_output") |>
    expect_message(m_0)
  handle_set(c("nec4param", "nec3param"),
             drop = c("nec4param", "nec3param")) |>
    expect_error("All models removed, nothing to return")
  handle_set(c("nec4param", "nec3param"), add = c("ecx4param", "ecxlin")) |>
    expect_equal(c("nec4param", "nec3param", "ecx4param", "ecxlin"))
  handle_set(c("nec4param", "nec3param", "ecx4param",  "ecxlin"),
             drop = c("ecxlin", "nec4param", "nec3param")) |>
    expect_equal(c("ecx4param"))
})

test_that("weighted_draw_index is a pure function of its arguments", {
  stats <- data.frame(wi = c(0.75, 0.25),
                      row.names = c("nec4param", "ecx4param"))
  models <- rownames(stats)
  a <- bayesnec:::weighted_draw_index(models, 100, stats, seed = 7)
  b <- bayesnec:::weighted_draw_index(models, 100, stats, seed = 7)
  expect_identical(a, b)
  expect_named(a, models)
  expect_equal(lengths(a), c(nec4param = 75L, ecx4param = 25L))
  expect_true(all(unlist(a) %in% seq_len(100)))
  # Different seeds must be capable of selecting different draws.
  expect_false(identical(a, bayesnec:::weighted_draw_index(models, 100, stats,
                                                           seed = 8)))
  # Objects without a stored seed must still give consistent draws.
  n1 <- bayesnec:::weighted_draw_index(models, 100, stats, seed = NULL)
  n2 <- bayesnec:::weighted_draw_index(models, 100, stats, seed = NULL)
  expect_identical(n1, n2)
})

test_that("weighted_draw_index samples the full posterior of each model", {
  stats <- data.frame(wi = c(0.75, 0.25), row.names = c("a", "b"))
  counts <- c(a = 1000, b = 2000)
  idx <- bayesnec:::weighted_draw_index(names(counts), 1000, stats,
                                        seed = 583, draw_counts = counts)
  expect_equal(lengths(idx), c(a = 750L, b = 250L))
  expect_true(all(idx$a <= counts["a"]))
  expect_true(all(idx$b <= counts["b"]))
  expect_true(any(idx$b > 1000))
})

test_that("weighted_draw_index allocates exactly the stated draw count", {
  stats <- data.frame(wi = rep(1 / 3, 3), row.names = c("a", "b", "c"))
  for (n in c(1L, 26L, 28L)) {
    idx <- bayesnec:::weighted_draw_index(rownames(stats), n, stats,
                                          seed = 583)
    expect_equal(sum(lengths(idx)), n)
    expect_true(all(unlist(idx) <= n))
  }
})

test_that("sets without a stored index retain the earlier allocation", {
  stats <- data.frame(wi = rep(1 / 3, 3), row.names = c("a", "b", "c"))
  models <- rownames(stats)
  legacy <- list(sample_size = 26, mod_stats = stats, w_draw_seed = 583,
                 w_draw_index = NULL)
  old <- bayesnec:::weighted_draw_index(models, 26, stats, seed = 583,
                                        exact_total = FALSE)
  expect_equal(sum(lengths(old)), 27)
  expect_identical(bayesnec:::pull_draw_index(legacy, models, 26), old)
})

test_that("weighted_draw_index leaves the caller's RNG stream alone", {
  stats <- data.frame(wi = c(0.5, 0.5),
                      row.names = c("nec4param", "ecx4param"))
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  first <- runif(1)
  bayesnec:::weighted_draw_index(rownames(stats), 50, stats, seed = 7)
  expect_equal(c(first, runif(2)), expected)
})

test_that("weighted_draw_index handles a model carrying no weight", {
  # A model with zero weight must contribute no rows.
  stats <- data.frame(wi = c(1, 0),
                      row.names = c("nec4param", "ecx4param"))
  idx <- bayesnec:::weighted_draw_index(rownames(stats), 40, stats, seed = 3)
  expect_length(idx$ecx4param, 0)
  expect_length(idx$nec4param, 40)
  expect_setequal(idx$nec4param, seq_len(40))
})

test_that("weighted_draw_index ignores the session's sample.kind", {
  # Pin sample.kind as well as the seed so a saved fit rebuilds the same
  # draw index under sessions with different sampling algorithms.
  stats <- data.frame(wi = c(0.6, 0.4),
                      row.names = c("nec4param", "ecx4param"))
  models <- rownames(stats)
  ref <- bayesnec:::weighted_draw_index(models, 100, stats, seed = 11)
  old_kind <- RNGkind()
  on.exit(suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3])),
          add = TRUE)
  suppressWarnings(RNGkind(sample.kind = "Rounding"))
  # The same seed under Rounding gives a different index unless pinned.
  set.seed(11)
  expect_false(identical(sample(seq_len(100), 60L), ref$nec4param))
  expect_identical(bayesnec:::weighted_draw_index(models, 100, stats, seed = 11),
                   ref)
  # The caller's choice of generator is left as it was found.
  expect_identical(RNGkind()[3], "Rounding")
})

test_that("pull_draw_index prefers the stored index over rebuilding it", {
  stats <- data.frame(wi = c(0.6, 0.4),
                      row.names = c("nec4param", "ecx4param"))
  models <- rownames(stats)
  obj <- list(sample_size = 100, mod_stats = stats, w_draw_seed = 11,
              w_draw_index = bayesnec:::weighted_draw_index(models, 100, stats,
                                                            11))
  expect_identical(bayesnec:::pull_draw_index(obj, models, 100),
                   obj$w_draw_index)
  # sample_size arrives as a double off the object and an integer off nrow().
  # identical() would call those different and take the fallback every time.
  expect_identical(bayesnec:::pull_draw_index(obj, models, 100L),
                   obj$w_draw_index)
  # Edge case: a caller thinning to fewer draws cannot use the stored index at
  # all, so the fallback has to produce one that is actually in range.
  small <- bayesnec:::pull_draw_index(obj, models, 40)
  expect_equal(lengths(small), c(nec4param = 24L, ecx4param = 16L))
  expect_true(all(unlist(small) <= 40))
  # An object saved before either field existed.
  legacy <- obj[c("sample_size", "mod_stats")]
  expect_identical(bayesnec:::pull_draw_index(legacy, models, 100),
                   bayesnec:::weighted_draw_index(models, 100, stats, NULL))
})

fake_prior <- function(nlpar, class = "b", prior = "normal(0, 1)") {
  data.frame(prior = prior, class = class, coef = "", group = "", resp = "",
             dpar = "", nlpar = nlpar, lb = NA_character_, ub = NA_character_,
             stringsAsFactors = FALSE)
}

test_that("fill_missing_priors fills gaps and names them", {
  defaults <- do.call(rbind, lapply(c("top", "beta", "bot", "nec", "c0", "c1"),
                                    fake_prior))
  supplied <- defaults[!defaults$nlpar %in% c("c0", "c1"), ]
  expect_warning(
    out <- bayesnec:::fill_missing_priors(supplied, defaults, "nec4param"),
    "no entry for c0, c1"
  )
  expect_setequal(out$nlpar, defaults$nlpar)
  expect_identical(out[out$nlpar == "top", "prior"],
                   supplied[supplied$nlpar == "top", "prior"])
})

test_that("a complete prior is returned unchanged and without a warning", {
  defaults <- do.call(rbind, lapply(c("top", "beta", "bot", "nec"), fake_prior))
  supplied <- defaults
  supplied$prior <- "normal(9, 9)"
  expect_silent(out <- bayesnec:::fill_missing_priors(supplied, defaults,
                                                      "nec4param"))
  expect_identical(out, supplied)
})

test_that("a user value overrides the default rather than being duplicated", {
  # Match class, nlpar and dpar so a user row replaces its default.
  defaults <- do.call(rbind, lapply(c("top", "beta"), fake_prior))
  supplied <- fake_prior("top", prior = "normal(100, 1)")
  expect_warning(out <- bayesnec:::fill_missing_priors(supplied, defaults,
                                                       "nec4param"),
                 "no entry for beta")
  expect_equal(sum(out$nlpar == "top"), 1)
  expect_identical(out$prior[out$nlpar == "top"], "normal(100, 1)")
})

test_that("a dispersion row is not confused with a curve parameter", {
  # class is part of the key, so a sigma row and a curve row with an empty
  # nlpar must not collide.
  defaults <- rbind(fake_prior("top"), fake_prior("", class = "sigma"))
  supplied <- fake_prior("top")
  expect_warning(out <- bayesnec:::fill_missing_priors(supplied, defaults,
                                                       "nec4param"),
                 "no entry for sigma")
  expect_equal(nrow(out), 2)
})

test_that("empty defaults are a no-op", {
  supplied <- fake_prior("top")
  expect_silent(out <- bayesnec:::fill_missing_priors(supplied,
                                                      supplied[0, ],
                                                      "nec4param"))
  expect_identical(out, supplied)
})

test_that("the warning names the switches the defaults were built with", {
  defaults <- do.call(rbind, lapply(c("top", "beta", "bot", "nec"),
                                    fake_prior))
  supplied <- defaults[defaults$nlpar == "top", ]
  expect_warning(
    bayesnec:::fill_missing_priors(supplied, defaults, "nec4param",
                                   prior_type = "regularizing",
                                   asymptote_observed = FALSE),
    'prior_type = "regularizing" and asymptote_observed = FALSE',
    fixed = TRUE
  )
  # Both are named at their defaults as well, so the message keeps one shape.
  expect_warning(
    bayesnec:::fill_missing_priors(supplied, defaults, "nec4param"),
    'prior_type = "uninformative" and asymptote_observed = TRUE',
    fixed = TRUE
  )
})

test_that("a prior fitted without the defaults warns and names what is unset", {
  # supplied_curve_pars() reads a brmsprior, so fake_prior() is not enough.
  one <- brms::prior_string("normal(0, 1)", nlpar = "bot")
  expect_warning(
    bayesnec:::warn_unfilled_prior(one, "nec4param", gaussian()),
    "sets no prior for top, beta, nec"
  )
  # A complete set leaves no curve parameter flat, so nothing is warned about.
  whole <- Reduce(`+`, lapply(c("top", "bot", "beta", "nec"), function(p) {
    brms::prior_string("normal(0, 1)", nlpar = p)
  }))
  expect_silent(warn_unfilled_prior(whole, "nec4param", gaussian()))
  bounds <- brms::prior_string("", nlpar = "nec", lb = 0)
  expect_warning(
    warn_unfilled_prior(whole[whole$nlpar != "nec", ] + bounds,
                        "nec4param", gaussian()),
    "sets no prior for nec"
  )
})

test_that("a missing group-level standard deviation is distinct from top", {
  supplied <- fake_prior("top")
  defaults <- rbind(supplied, fake_prior("top", class = "sd"))
  out <- collect_warnings(fill_missing_priors(supplied, defaults, "nec4param"))
  expect_length(out$warnings, 1L)
  expect_match(out$warnings, "has no entry for sd(top).", fixed = TRUE)
  expect_false(grepl("flat prior", out$warnings))
  expect_equal(out$value, defaults)
})

test_that("sd bounds retain the default distribution", {
  d <- nec_data
  d$site <- factor(rep(1:2, length.out = nrow(d)))
  f <- y ~ crf(x, "nec3param") + (beta | site)
  for (group in c("", "site")) {
    bounds <- brms::prior_string("", class = "sd", group = group,
                                 nlpar = "beta", ub = 1)
    expect_warning(
      p <- get_priors(f, d, family = "gaussian", prior = bounds,
                      prior_type = "regularizing"),
      "sd(beta)", fixed = TRUE
    )
    sd <- p[p$class == "sd", ]
    expect_identical(sd$prior[!nzchar(sd$group)], "student_t(3, 0, 0.2)")
    expect_equal(as.numeric(sd$ub[sd$group == group]), 1)
  }
})

test_that("a saved Intercept prior overrides the distribution for starts", {
  d <- nec_data
  f <- bnf(y ~ crf(x, "nec3param"))
  p <- get_priors(f, d, family = "gaussian")
  i <- p$nlpar == "top"
  p$prior[i] <- "constant(4)"
  p$lb[i] <- 0.85
  p$ub[i] <- 1.05
  p <- p + brms::prior(normal(0.95, 0.1), nlpar = "top", coef = "Intercept")
  saved <- get_priors(structure(list(fit = list(prior = p)), class = "bayesnecfit"))
  expect_identical(saved$prior[saved$coef == "Intercept"], "normal(0.95, 0.1)")
  starts <- suppressMessages(fit_bayesnec(
    f, d, "nec3param", list(family = validate_family("gaussian"),
                             seed = 720, chains = 1, prior = saved),
    prepare = "init"
  ))
  expect_gt(as.numeric(starts[[1]]$b_top), 0.85)
  expect_lt(as.numeric(starts[[1]]$b_top), 1.05)
  saved$ub[saved$nlpar == "top" & !nzchar(saved$coef)] <- "2.1/2.0"
  args <- list(family = validate_family("gaussian"), seed = 720,
               chains = 1, prior = saved)
  arithmetic <- suppressMessages(fit_bayesnec(
    f, d, "nec3param", args, prepare = "init"
  ))
  expect_identical(arithmetic, starts)
  args$prior$ub[args$prior$nlpar == "top" & !nzchar(args$prior$coef)] <- "N"
  expect_error(suppressMessages(fit_bayesnec(
    f, d, "nec3param", args, prepare = "init"
  )), "Supply initial values with init")
})

test_that("sd starts respect the bounds of each grouping factor", {
  d <- nec_data
  d$site <- factor(rep(1:2, length.out = nrow(d)))
  d$batch <- factor(rep(1:3, length.out = nrow(d)))
  f <- bnf(y ~ crf(x, "nec3param") + (beta | site) + (beta | batch))
  bounds <- brms::prior_string("", class = "sd", nlpar = "beta",
                               group = "site", ub = 0.15) +
    brms::prior_string("", class = "sd", nlpar = "beta", group = "batch", lb = 1)
  args <- list(family = validate_family("gaussian"), seed = 11, chains = 1,
               prior = bounds)
  starts <- suppressWarnings(suppressMessages(fit_bayesnec(
    f, d, "nec3param", args, prior_type = "regularizing", prepare = "init"
  )))
  expect_gt(as.numeric(starts[[1]]$sd_1), 1)
  expect_gt(as.numeric(starts[[1]]$sd_2), 0)
  expect_lt(as.numeric(starts[[1]]$sd_2), 0.15)

  args$prior <- brms::prior_string("", class = "sd", nlpar = "beta",
                                   ub = "1.0/20.0")
  starts <- suppressWarnings(suppressMessages(fit_bayesnec(
    f, d, "nec3param", args, prior_type = "regularizing", prepare = "init"
  )))
  expect_equal(as.numeric(starts[[1]]$sd_1), 0.025)
  expect_equal(as.numeric(starts[[1]]$sd_2), 0.025)

  args$prior <- brms::prior_string("normal(0, 0.3)", class = "sd",
                                   nlpar = "beta", group = "site",
                                   ub = "sqrt(4.0)")
  starts <- suppressWarnings(suppressMessages(fit_bayesnec(
    f, d, "nec3param", args, prior_type = "regularizing", prepare = "init"
  )))
  expect_false("sd_2" %in% names(starts[[1]]))
  expect_true("sd_1" %in% names(starts[[1]]))
  expect_equal(starts[[1]]$z_2, matrix(0, nrow = 1, ncol = 2))
})

test_that("sd labels name only the factors that need a default", {
  terms <- data.frame(nlpar = c("beta", "beta", "beta", "top"),
                      group = c("site", "batch", "batch", "site"))
  expect_identical(sd_prior_labels(c("beta", "top"), terms,
                                   c(FALSE, TRUE, TRUE, TRUE)),
                   c("sd(beta) for batch", "sd(top)"))
  expect_identical(sd_prior_labels(character(), NULL, NULL), character())
})

test_that("sub_x_transformation keeps arithmetic inside the crf() call", {
  # Substitute the predictor symbol, not the first argument expression:
  # replacing the latter would discard the + 1 in log(x + 1).
  f <- function(txt) {
    bayesnecformula(stats::as.formula(
      paste0("y ~ crf(", txt, ", model = \"nec3param\")")
    ))
  }
  expect_equal(sub_x_transformation(100, f("log(x)")), log(100))
  expect_equal(sub_x_transformation(100, f("log(x + 1)")), log(101))
  expect_equal(sub_x_transformation(100, f("log(x/2)")), log(50))
  expect_equal(sub_x_transformation(100, f("sqrt(x)")), sqrt(100))
  # A pre-computed column is not a call, so nothing is substituted.
  expect_equal(sub_x_transformation(100, f("log_x")), 100)
  # Vectorised, and NA-preserving, because a draw with no crossing is NA.
  expect_equal(sub_x_transformation(c(1, NA, 3), f("log(x + 1)")),
               log(c(1, NA, 3) + 1))
})


test_that("zero_crossings finds the roots of the interpolated series", {
  zero_crossings <- bayesnec:::zero_crossings
  # A root at a sampled position is found exactly.
  expect_identical(zero_crossings(seq(1, -1, length.out = 101)), 51)
  expect_equal(zero_crossings(c(1, -1)), 1.5, tolerance = 1e-4)
  expect_equal(zero_crossings(seq(2, -1, length.out = 500)),
               1 + 499 * 2 / 3, tolerance = 1e-4)
  # Every root, in order of the search.
  expect_equal(zero_crossings(c(1, -1, 1)), c(1.5, 2.5), tolerance = 1e-4)
  expect_identical(zero_crossings(c(1, 2, 3)), NA)
  # Missing values are interpolated over.
  expect_equal(zero_crossings(c(1, NA, -1)), 2, tolerance = 1e-4)
})

test_that("censored draw warnings retain their class and name the reference", {
  raised <- NULL
  withCallingHandlers(
    bayesnec:::warn_censored_draws(c(NA_real_, 1), estimate = "ECx"),
    warning = function(w) {
      raised <<- w
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(raised, "bayesnec_censored")
  expect_match(conditionMessage(raised),
               "reach the reference anywhere in the predictor range")
})

test_that("crossing_x interpolates, and returns NA where there is no crossing", {
  x <- seq(0, 10, length.out = 11)
  y <- 10 - x                       # crosses 5.5 at x = 4.5 exactly
  expect_equal(crossing_x(y, 5.5, x), 4.5, tolerance = 1e-8)
  # Interpolated rather than snapped to the nearer grid point, which would
  # give 4 or 5 on this grid.
  expect_false(crossing_x(y, 5.5, x) %in% x)
  # A reference never reached must return NA, not the nearest grid endpoint.
  expect_true(is.na(crossing_x(y, -5, x)))
  # x_start must not replace a failed search that begins above the reference.
  expect_true(is.na(crossing_x(y, -5, x, x_start = x[1])))
  # A curve already at or below its reference takes x_start, including equality.
  # ECx leaves the default NA; NSEC callers can supply the control
  # concentration.
  expect_true(is.na(crossing_x(y, 10, x)))
  expect_equal(crossing_x(y, 10, x, x_start = x[1]), x[1])
  expect_equal(crossing_x(y, 12, x, x_start = x[1]), x[1])
  expect_equal(crossing_x(y, 12, x, x_start = -1), -1)
  # A single grid point has no interval for a sign change to fall in.
  # Reachable where x_range leaves one point at or above the control. Two
  # points are enough.
  expect_true(is.na(crossing_x(y[1], 5.5, x[1])))
  expect_true(is.na(crossing_x(y[1], 5.5, x[1], x_start = x[1])))
  expect_equal(crossing_x(y[1], 10, x[1], x_start = x[1]), x[1])
  expect_equal(crossing_x(c(10, 0), 5, c(0, 1)), 0.5, tolerance = 1e-8)
  expect_true(is.na(crossing_x(rep(NA_real_, 11), 5, x)))
  expect_true(is.na(crossing_x(y, NA_real_, x)))
  # A hormetic curve: the reference is below the control, so the rising limb
  # cannot cross it and the first crossing is the one on the descending limb.
  horme <- c(10, 12, 14, 13, 11, 9, 7, 5, 3, 2, 1)
  expect_gt(crossing_x(horme, 9, x), x[which.max(horme)])
})

test_that("family_has_lower_bound separates gaussian from the rest", {
  expect_false(family_has_lower_bound(stats::gaussian()))
  expect_true(family_has_lower_bound(stats::binomial()))
  expect_true(family_has_lower_bound(stats::Gamma()))
  expect_true(family_has_lower_bound(stats::poisson()))
})


test_that("to_axis_scale brings an estimate onto the axis scale", {
  raw <- seq(1, 100, length.out = 100)
  f_plain <- bayesnecformula(y ~ crf(x, model = "nec3param"))
  f_log <- bayesnecformula(y ~ crf(log(x), model = "nec3param"))
  d <- data.frame(x = raw, y = runif(100))
  b_plain <- stats::model.frame(f_plain, data = d)
  b_log <- stats::model.frame(f_log, data = d)
  # Predictor untransformed: the estimate is already on the recorded scale and
  # xform applies to it exactly as it applies to the axis.
  expect_equal(to_axis_scale(50, b_plain, f_plain, raw), 50)
  expect_equal(to_axis_scale(50, b_plain, f_plain, raw, function(z) z * 2), 100)
  # With no xform, invert the fitted-scale estimate onto the recorded axis.
  expect_equal(to_axis_scale(log(50), b_log, f_log, raw), 50, tolerance = 1e-8)
  # Predictor transformed and xform supplied: that is what xform is for, and
  # it is used rather than the numerical inverse.
  expect_equal(to_axis_scale(log(50), b_log, f_log, raw, exp), 50,
               tolerance = 1e-8)
})



test_that("sub_x_transformation refuses a crf() term with two variables", {
  # Require a single predictor variable: choosing the first in log(offset + x)
  # would substitute into offset and silently change the transformation.
  f <- bayesnecformula(y ~ crf(log(offset + x), model = "nec3param"))
  expect_error(sub_x_transformation(100, f), "names 2 variables")
})


test_that("plot_ecx asks for range under gaussian and the default otherwise", {
  skip_on_cran()
  # Both plotting methods must use the control-to-minimum range for Gaussian
  # fits unless the caller explicitly selects another ECx type.
  expect_equal(plot_ecx(nec4param, "gaussian"),
               ecx(nec4param, type = "range"))
  expect_equal(plot_ecx(nec4param, "beta"), ecx(nec4param))
  # The caller's explicit type takes precedence.
  expect_equal(plot_ecx(nec4param, "gaussian", list(type = "absolute")),
               ecx(nec4param, type = "absolute"))
})


test_that("to_axis_scale carries the estimate's attributes through", {
  raw <- seq(1, 100, length.out = 100)
  # asinh() has no closed-form inverse in x_inverse_text(), so this is the
  # branch that interpolates on the grid.
  f_tr <- bayesnecformula(y ~ crf(asinh(x), model = "nec3param"))
  b_tr <- stats::model.frame(f_tr, data = data.frame(x = raw, y = runif(100)))
  v <- structure(asinh(c(50, 40, 60)), ecx_val = 10,
                 toxicity_estimate = "ecx")
  # bind_ecx() reads attr(., "ecx_val") and assigns it into a data frame, so a
  # stripped vector is an error there rather than a missing label.
  out <- to_axis_scale(v, b_tr, f_tr, raw)
  expect_equal(attr(out, "ecx_val"), 10)
  expect_equal(attr(out, "toxicity_estimate"), "ecx")
  expect_equal(as.numeric(out), c(50, 40, 60), tolerance = 1e-3)
  # An unidentified draw stays NA rather than being interpolated to an endpoint.
  expect_true(is.na(to_axis_scale(c(asinh(50), NA), b_tr, f_tr, raw)[2]))
})


# Use 101 draws so these type-1 quantiles avoid exact rank boundaries and
# reflect symmetrically. Thirty censored upper draws make reversal detectable;
# compare summary remapping with the per-draw reference.
reversal_probs <- c(0.5, 0.025, 0.975)
reversal_draws <- c(seq(40, 99, length.out = 71), rep(NA_real_, 30))
reversal_cens <- bayesnec:::censoring_record(100, 1, is.na(reversal_draws),
                                             logical(101))
negate <- function(z) -z
# The summary of the same draws on the scale negate() takes them to, built per
# draw: the answer a summary-level remapping has to reproduce.
reversal_summary <- function(map = identity) {
  bayesnec:::summarise_censored(map(reversal_draws), reversal_probs,
                                bayesnec:::xform_censoring(reversal_cens, map))
}

expect_same_summary <- function(object, expected) {
  expect_equal(as.numeric(object), as.numeric(expected), tolerance = 1e-8)
  got <- attr(object, "censored_summary")
  want <- attr(expected, "censored_summary")
  expect_identical(got$bound, want$bound)
  expect_equal(got$upper, want$upper, tolerance = 1e-8)
  expect_equal(got$lower, want$lower, tolerance = 1e-8)
  expect_identical(got$n_above, want$n_above)
  expect_identical(got$n_below, want$n_below)
  expect_identical(got$n_draws, want$n_draws)
}

test_that("a decreasing xform reverses the marks and the interval", {
  raw <- seq(1, 100, length.out = 100)
  f_plain <- bayesnecformula(y ~ crf(x, model = "nec3param"))
  b_plain <- stats::model.frame(f_plain,
                                data = data.frame(x = raw, y = seq_len(100)))
  on_recorded <- reversal_summary()
  expect_identical(attr(on_recorded, "censored_summary")$bound,
                   c("", "", ">="))
  out <- to_axis_scale(on_recorded, b_plain, f_plain, raw, negate)
  # A decreasing map turns the upper censoring bound into the lower bound.
  # Reorder the interval and reverse the bound direction together.
  expect_identical(attr(out, "censored_summary")$bound, c("", "<=", ""))
  expect_lt(out[[2]], out[[3]])
  expect_same_summary(out, reversal_summary(negate))
  # The names stay with the positions, so "Q2.5" still names the lower limit.
  expect_identical(names(out), names(on_recorded))
})

test_that("the inverse of a decreasing crf() term reverses them as well", {
  raw <- seq(1, 100, length.out = 100)
  # I(-x) rather than -x: inside a formula a bare minus is the operator that
  # removes a term, so model.frame() keeps x untransformed and the predictor is
  # not reported as transformed at all.
  f_neg <- bayesnecformula(y ~ crf(I(-x), model = "nec3param"))
  b_neg <- stats::model.frame(f_neg,
                              data = data.frame(x = raw, y = seq_len(100)))
  on_fitted <- reversal_summary(negate)
  # No xform: the estimate is inverted on the grid. The linear grid inverts
  # -x exactly, so the result is the per-draw summary on the recorded scale.
  expect_same_summary(to_axis_scale(on_fitted, b_neg, f_neg, raw),
                      reversal_summary())
  # An xform supplied as the inverse takes the other branch to the same place.
  expect_same_summary(to_axis_scale(on_fitted, b_neg, f_neg, raw, negate),
                      reversal_summary())
})

test_that("identity and increasing maps keep the order and the marks", {
  raw <- seq(1, 100, length.out = 100)
  f_plain <- bayesnecformula(y ~ crf(x, model = "nec3param"))
  f_log <- bayesnecformula(y ~ crf(log(x), model = "nec3param"))
  d <- data.frame(x = raw, y = seq_len(100))
  b_plain <- stats::model.frame(f_plain, data = d)
  b_log <- stats::model.frame(f_log, data = d)
  on_recorded <- reversal_summary()
  expect_same_summary(to_axis_scale(on_recorded, b_plain, f_plain, raw),
                      on_recorded)
  doubled <- function(z) z * 2
  expect_same_summary(
    to_axis_scale(on_recorded, b_plain, f_plain, raw, doubled),
    reversal_summary(doubled)
  )
  # The automatic inverse of an increasing crf() term, here the closed form.
  out <- to_axis_scale(reversal_summary(log), b_log, f_log, raw)
  expect_identical(attr(out, "censored_summary")$bound, c("", "", ">="))
  expect_equal(as.numeric(out), as.numeric(on_recorded), tolerance = 1e-8)
})

test_that("an uncensored interval is put in order and gains no record", {
  raw <- seq(1, 100, length.out = 100)
  f_plain <- bayesnecformula(y ~ crf(x, model = "nec3param"))
  b_plain <- stats::model.frame(f_plain,
                                data = data.frame(x = raw, y = seq_len(100)))
  v <- c(Estimate = 50, Q2.5 = 40, Q97.5 = 60)
  out <- to_axis_scale(v, b_plain, f_plain, raw, negate)
  expect_identical(out, c(Estimate = -50, Q2.5 = -60, Q97.5 = -40))
  expect_null(attr(out, "censored_summary"))
  # A single value has no interval to reorder.
  expect_identical(to_axis_scale(50, b_plain, f_plain, raw, negate), -50)
})

test_that("the direction of a map is read off the ends of the grid", {
  grid <- c(0, 1, 5, 10)
  expect_true(bayesnec:::map_is_decreasing(negate, grid))
  expect_false(bayesnec:::map_is_decreasing(identity, grid))
  # An end the map sends to an infinity still orders the pair.
  expect_true(bayesnec:::map_is_decreasing(function(z) 1 / z, grid))
  expect_false(bayesnec:::map_is_decreasing(log, grid))
  # Fewer than two finite points leave the summary as it arrived.
  expect_false(bayesnec:::map_is_decreasing(negate, c(1, NA, Inf)))
})

test_that("recorded_x_map inverts the crf() term on the grid", {
  raw <- seq(1, 100, length.out = 100)
  map_for <- function(f, grid = raw) {
    tr <- bayesnec:::inline_x_transform(list(bayesnecformula = f))
    bayesnec:::recorded_x_map(f, grid, tr)
  }
  f_neg <- bayesnecformula(y ~ crf(I(-x), model = "nec3param"))
  inverse <- map_for(f_neg)
  expect_false(is.null(attr(inverse, "grid_inverse")))
  expect_equal(inverse(c(-50, -20)), c(50, 20))
  # Beyond the grid there is nothing to read, so the value is NA, not clamped.
  expect_true(is.na(inverse(-150)))
  # The function returned serves xform_censoring() as well, which is how an
  # estimator moves its censoring record onto the recorded scale.
  moved <- bayesnec:::xform_censoring(
    bayesnec:::censoring_record(-1, -100, c(FALSE, TRUE), c(TRUE, FALSE)),
    inverse
  )
  expect_equal(c(moved$upper, moved$lower), c(100, 1))
  expect_identical(moved$above, c(TRUE, FALSE))
  # A closed form is returned as the base function, with no grid attached.
  f_log <- bayesnecformula(y ~ crf(log(x), model = "nec3param"))
  expect_identical(map_for(f_log), exp)
  expect_identical(map_for(f_log, c(0, 5)), exp)
  # -log(x) has no closed form here, and log(0) is not finite, so only one
  # grid point is usable and there is nothing to interpolate between.
  f_nlog <- bayesnecformula(y ~ crf(I(-log(x)), model = "nec3param"))
  expect_error(map_for(f_nlog, c(0, 5)), "fewer than two points")
})

test_that("the marks agree with the per-draw path where n times p is whole", {
  # Forty draws put these probabilities exactly on type-1 rank boundaries.
  # Reflection can change which endpoint is censored, so compare marks with
  # the per-draw result instead of reversing their positions.
  raw <- seq(1, 100, length.out = 100)
  f_plain <- bayesnecformula(y ~ crf(x, model = "nec3param"))
  b_plain <- stats::model.frame(f_plain,
                                data = data.frame(x = raw, y = seq_len(100)))
  finite <- seq(10, 90, length.out = 39)
  one_end <- c(logical(39), TRUE)
  cases <- list(
    above = list(draws = c(finite, NA_real_),
                 cens = bayesnec:::censoring_record(100, 1, one_end,
                                                    logical(40))),
    below = list(draws = c(NA_real_, finite),
                 cens = bayesnec:::censoring_record(100, 1, logical(40),
                                                    rev(one_end)))
  )
  for (case in cases) {
    on_recorded <- bayesnec:::summarise_censored(case$draws, reversal_probs,
                                                 case$cens)
    out <- to_axis_scale(on_recorded, b_plain, f_plain, raw, negate)
    per_draw <- bayesnec:::summarise_censored(
      negate(case$draws), reversal_probs,
      bayesnec:::xform_censoring(case$cens, negate)
    )
    expect_identical(attr(out, "censored_summary")$bound,
                     attr(per_draw, "censored_summary")$bound)
    # A marked entry is the bound on both paths. An unmarked one may be the
    # neighbouring order statistic, which is what remapping a summary rather
    # than its draws gives up.
    marked <- nzchar(attr(per_draw, "censored_summary")$bound)
    expect_equal(as.numeric(out)[marked], as.numeric(per_draw)[marked])
  }
  # The reflected lower limit must carry the censoring mark.
  above <- cases$above
  out <- to_axis_scale(
    bayesnec:::summarise_censored(above$draws, reversal_probs, above$cens),
    b_plain, f_plain, raw, negate
  )
  expect_identical(attr(out, "censored_summary")$bound, c("", "<=", ""))
  expect_equal(out[[2]], -100)
})

test_that("summary_probs reads the probabilities from the names", {
  expect_equal(bayesnec:::summary_probs(c(Estimate = 1, Q2.5 = 2, Q97.5 = 3)),
               c(0.5, 0.025, 0.975))
  expect_equal(bayesnec:::summary_probs(c(Q50 = 1, Q10 = 2, Q90 = 3)),
               c(0.5, 0.1, 0.9))
  expect_equal(bayesnec:::summary_probs(c(`50%` = 1, `2.5%` = 2)),
               c(0.5, 0.025))
  # Without a name of one of those forms there is no probability to read, and
  # the marks are reversed where they stand instead.
  expect_null(bayesnec:::summary_probs(c(1, 2, 3)))
  expect_null(bayesnec:::summary_probs(c(a = 1, Q2.5 = 2)))
})

test_that("define_loo_controls always names a weighting method", {
  # Always name the package's pseudo-BMA default; omitting it lets loo
  # choose stacking.
  expect_equal(bayesnec:::define_loo_controls(family_str = "gaussian"),
               list(fitting = list(), weights = list(method = "pseudobma"),
                    leave_out = "group", refit = FALSE, report_k = TRUE))
  expect_equal(
    bayesnec:::define_loo_controls(list(), "gaussian")$weights$method,
    "pseudobma"
  )
  expect_equal(
    bayesnec:::define_loo_controls(list(weights = list()),
                                   "gaussian")$weights$method,
    "pseudobma"
  )
  # Treat an explicit NULL as unspecified instead of forwarding it to loo's
  # match.arg() default.
  expect_equal(
    bayesnec:::define_loo_controls(list(weights = list(method = NULL)),
                                   "gaussian")$weights$method,
    "pseudobma"
  )
  # An explicit request is never overridden.
  expect_equal(
    bayesnec:::define_loo_controls(list(weights = list(method = "stacking")),
                                   "gaussian")$weights$method,
    "stacking"
  )
  # Other elements of weights survive alongside the injected method.
  ctrl <- bayesnec:::define_loo_controls(
    list(fitting = list(pointwise = FALSE), weights = list(BB = FALSE)),
    "gaussian"
  )
  expect_equal(ctrl$weights, list(BB = FALSE, method = "pseudobma"))
  expect_equal(ctrl$fitting, list(pointwise = FALSE))
})

test_that("weights_controls distinguishes an unknown method from a named one", {
  expect_equal(bayesnec:::weights_controls(NULL), list())
  expect_equal(bayesnec:::weights_controls("stacking"),
               list(method = "stacking"))
})

test_that("fit_weights_method reads only what a fit records", {
  expect_equal(bayesnec:::fit_weights_method(manec_example), "pseudobma")
  # A bayesnecfit has no weights, so it records no method. NULL means unknown,
  # not pseudo-BMA, which is why the callers pass it through
  # weights_controls().
  expect_null(bayesnec:::fit_weights_method(nec4param))
  stripped <- manec_example
  attr(stripped$mod_stats$wi, "method") <- NULL
  expect_null(bayesnec:::fit_weights_method(stripped))
})

test_that("model selection expands groups in fitted-set order", {
  resolve <- bayesnec:::resolve_model_average
  chosen <- resolve(manec_example, c("ecx", "nec4param"), FALSE)
  expect_identical(chosen$model, manec_example$success_models)
  expect_false(chosen$average)
  expect_true(chosen$equations)
  expect_null(chosen$fit)
  expect_identical(resolve(manec_example, NULL, FALSE)$model,
                   manec_example$success_models)
  expect_identical(resolve(manec_example, "all", FALSE)$model,
                   manec_example$success_models)
  messages <- character()
  chosen <- withCallingHandlers(
    resolve(manec_example, c("nec", "ecxlin"), FALSE),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(chosen$model, "nec4param")
  expect_length(messages, 1)
  expect_match(messages, "failed_models()", fixed = TRUE)
  expect_error(resolve(manec_example, "ecxlin", FALSE),
               "No selected equation")
  expect_error(resolve(manec_example, "unknown", FALSE),
               "Unknown model equation or group")
  expect_error(resolve(manec_example, NULL, "yes"),
               "must be TRUE, FALSE or")
})



test_that("sub_x_transformation resolves a locally defined function", {
  # A local predictor function must resolve in the formula environment.
  # Tests using globally available log() or sqrt() cannot detect this failure.
  build <- function() {
    squared <- function(z) z^2
    sub_x_transformation(4, bnf(y ~ crf(squared(x), "nec3param")))
  }
  expect_equal(build(), 16)
})

test_that("an estimate is back-transformed through a local function", {
  # Exercise the local-function lookup through an estimator on a stored fit.
  build <- function() {
    squared <- function(z) z^2
    fit <- suppressMessages(suppressWarnings(
      pull_out(manec_example, model = "nec4param")
    ))
    fit$bayesnecformula <- bnf(y ~ crf(squared(x), "nec4param"))
    ecx(fit, ecx_val = 10)
  }
  expect_length(build(), 3)
})

# Check the RNG-state helper directly as well as through its callers.

test_that("with_preserved_rng_state puts the stream back", {
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  first <- runif(1)
  bayesnec:::with_preserved_rng_state({
    set.seed(1234)
    runif(10)
  })
  expect_equal(c(first, runif(2)), expected)
})

test_that("with_preserved_rng_state restores after an error", {
  # Restore the RNG state even when the wrapped computation errors.
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  first <- runif(1)
  expect_error(bayesnec:::with_preserved_rng_state({
    set.seed(1234)
    runif(10)
    stop("failed partway")
  }), "failed partway")
  expect_equal(c(first, runif(2)), expected)
})

test_that("with_preserved_rng_state restores the generator kind", {
  old_kind <- RNGkind()
  on.exit(suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3])),
          add = TRUE)
  suppressWarnings(RNGkind(sample.kind = "Rounding"))
  bayesnec:::with_preserved_rng_state(set.seed(11, sample.kind = "Rejection"))
  expect_identical(RNGkind()[3], "Rounding")
})

test_that("with_preserved_rng_state leaves an unused session without a seed", {
  # A session with no .Random.seed must still lack it after the call.
  # Simulate that state by removing the object and restore the original state.
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
  old_kind <- RNGkind()
  # Restore RNG kinds before the seed: RNGkind() can rewrite .Random.seed.
  # Use one handler to preserve that order.
  on.exit({
    suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3]))
    if (is.null(old_seed)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  }, add = TRUE)
  suppressWarnings(RNGkind(sample.kind = "Rounding"))
  suppressWarnings(rm(".Random.seed", envir = globalenv()))
  bayesnec:::with_preserved_rng_state({
    set.seed(1234, sample.kind = "Rejection")
    runif(10)
  })
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  # Restore sample.kind even when there is no seed to restore.
  expect_identical(RNGkind()[3], "Rounding")
})

test_that("with_preserved_rng_state nests", {
  # summary() reaches dispersion() once per equation, and each call wraps, so
  # an inner restore must not disturb an outer one.
  set.seed(99)
  expected <- runif(3)
  set.seed(99)
  first <- runif(1)
  bayesnec:::with_preserved_rng_state({
    set.seed(5)
    runif(2)
    bayesnec:::with_preserved_rng_state({
      set.seed(7)
      runif(4)
    })
    runif(3)
  })
  expect_equal(c(first, runif(2)), expected)
})

test_that("with_preserved_rng_state evaluates in the calling frame", {
  # Evaluate in the calling frame so assignments inside the braces survive.
  f <- function() {
    bayesnec:::with_preserved_rng_state({
      z <- 42
    })
    z
  }
  expect_equal(f(), 42)
})

test_that("subset_draws keeps the censoring record of the draws it takes", {
  # Ordinary [ drops the censoring record. Preserve and reorder the selected
  # entries so censored draws remain distinguishable from missing draws.
  x <- c(1, NA, 3, NA)
  attr(x, "censored") <- bayesnec:::censoring_record(
    upper = 5, lower = 0, above = c(FALSE, TRUE, FALSE, FALSE),
    below = c(FALSE, FALSE, FALSE, TRUE)
  )
  out <- bayesnec:::subset_draws(x, c(4, 2, 1))
  expect_identical(as.numeric(out), c(NA, NA, 1))
  cens <- attr(out, "censored")
  expect_identical(cens$above, c(FALSE, TRUE, FALSE))
  expect_identical(cens$below, c(TRUE, FALSE, FALSE))
  expect_identical(c(cens$upper, cens$lower), c(5, 0))
  # Without a record the subset is exactly what `[` returns.
  expect_identical(bayesnec:::subset_draws(c(4, 5, 6), c(3, 1)), c(6, 4))
})

test_that("retrieve_var names a role the formula does not include (#442)", {
  # Check for a missing role before indexing bnec_pop by that role.
  mf <- model.frame(bayesnecformula(count ~ crf(x, "nec3param")),
                    data = nec_data)
  expect_error(retrieve_var(mf, "trials_var", error = TRUE),
               "The formula has no trials() term", fixed = TRUE)
  expect_error(retrieve_var(mf, "rate_var", error = TRUE),
               "The formula has no rate() term", fixed = TRUE)
  expect_error(retrieve_var(mf, "cens_var", error = TRUE),
               "The formula has no cens() term", fixed = TRUE)
  # A name that is no role is quoted as given.
  expect_error(retrieve_var(mf, "other_var", error = TRUE),
               "The formula has no \"other_var\"", fixed = TRUE)
  # Keep NULL for an absent role unless error = TRUE.
  expect_null(retrieve_var(mf, "trials_var"))
  expect_identical(retrieve_var(mf, "y_var", error = TRUE), nec_data$count)
})

# ---- the control of one level of a joint refit -------------------------------

# Every nec draw of nec4param lies above both levels' lowest concentrations,
# so the control value is the same at either. Record the concentration instead.
record_control_x <- function(env = parent.frame()) {
  seen <- new.env()
  seen$x <- numeric()
  real <- control_newdata
  local_mocked_bindings(
    control_newdata = function(object, newdata, x_at = NULL) {
      nd <- real(object, newdata, x_at)
      seen$x <- c(seen$x, nd$x)
      nd
    },
    .env = env
  )
  seen
}

test_that("each level of a joint refit reads its control at its own lowest x", {
  skip_on_cran()
  j <- joint_split()
  lowest <- vapply(j$levels, function(lev) min(j$data$x[j$data$site == lev]),
                   numeric(1))
  seen <- record_control_x()
  # One control prediction per level, in level order.
  calls <- list(
    ecx = function() ecx(j, resolution = 50),
    nsec = function() nsec(j, resolution = 50),
    ecnsec = function() ecnsec(j, resolution = 50,
                               x_range = range(j$data$x))
  )
  for (what in names(calls)) {
    seen$x <- numeric()
    suppressMessages(suppressWarnings(calls[[what]]()))
    expect_equal(seen$x, unname(lowest), label = what)
  }
  expect_gt(lowest[["high"]], min(j$data$x))
})

test_that("nsec on a joint level searches from the concentration of its reference", {
  skip_on_cran()
  lvl <- joint_level_fit(joint_split(), "high")
  seen <- record_control_x()
  start <- NULL
  real <- nsec_from_posterior
  local_mocked_bindings(
    nsec_from_posterior = function(post, reference, x_vec, x_control,
                                   control) {
      start <<- x_control
      real(post, reference, x_vec, x_control, control)
    }
  )
  # A grid that reaches below the level's data changes neither concentration.
  for (x_range in list(NA, range(nec4param$fit$data$x))) {
    seen$x <- numeric()
    suppressMessages(suppressWarnings(
      nsec(lvl, resolution = 50, x_range = x_range)
    ))
    expect_equal(start, seen$x)
    expect_equal(start, min(lvl$level_x))
  }
})

test_that("a joint refit whose levels share their lowest x keeps its estimates", {
  skip_on_cran()
  j <- joint_split()
  d <- nec4param$fit$data
  j$data <- rbind(cbind(d, site = "low"), cbind(d, site = "high"))
  seen <- record_control_x()
  quiet <- function(e) suppressMessages(suppressWarnings(e))
  for (lev in j$levels) {
    lvl <- joint_level_fit(j, lev)
    expect_equal(control_x(lvl), min(d$x))
    for (est in list(ecx, nsec)) {
      expect_equal(quiet(est(lvl, resolution = 50)),
                   quiet(est(nec4param, resolution = 50)),
                   ignore_attr = TRUE)
    }
    expect_equal(quiet(ecnsec(lvl, resolution = 50)),
                 quiet(ecnsec(nec4param, resolution = 50)),
                 ignore_attr = TRUE)
  }
  expect_length(seen$x, 12)
  expect_equal(unique(seen$x), min(d$x))
})
