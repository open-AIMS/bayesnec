skip_unless_full_suite()

observed_fit_data <- function() {
  set.seed(554)
  d <- expand.grid(x = c(0.05, 0.15, 0.4, 0.8, 1.5, 3),
                   plate = paste0("p", 1:3), replicate = 1:3)
  d <- d[!(d$plate == "p3" & d$x == 0.05), , drop = FALSE]
  d <- rbind(d, data.frame(x = rep(1, 3), plate = "p4",
                           replicate = 1:3))
  gain <- c(p1 = 0.85, p2 = 1, p3 = 1.2, p4 = 1.1)
  d$y <- 3 * gain[as.character(d$plate)] *
    exp(-0.35 * pmax(d$x - 0.6, 0)) + stats::rnorm(nrow(d), 0, 0.12)
  d$plate <- as.character(d$plate)
  d
}

observed_fit_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      d <- observed_fit_data()
      cached <<- suppressWarnings(suppressMessages(bnec(
        y ~ crf(x, c("nec3param", "ecx4param")) + ogl(plate),
        data = d, family = "gaussian", sig_val = 0.2,
        iter = 300, warmup = 150, chains = 2, seed = 554,
        refresh = 0, resolution = 40
      )))
    }
    cached
  }
})

logged_fit_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- suppressWarnings(suppressMessages(bnec(
        y ~ crf(log(x), "ecx4param") + ogl(plate),
        data = observed_fit_data(), family = "gaussian",
        sig_val = 0.2, iter = 300, warmup = 150,
        chains = 2, seed = 557, refresh = 0, resolution = 40
      )))
    }
    cached
  }
})

hurdle_fit_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      d <- observed_fit_data()
      d$y[d$x == 3 & d$replicate <= 2] <- 0
      d$y[d$x == 1.5 & d$replicate == 1] <- 0
      cached <<- suppressWarnings(suppressMessages(bnec(
        y ~ crf(x, c("nec3param", "ecx4param"), survival = "nec3param") + pgl(plate), data = d,
        iter = 300, warmup = 150, chains = 2, seed = 555,
        refresh = 0, resolution = 40, factorise = TRUE
      )))
    }
    cached
  }
})

# A hormesis equation with plates p1 and p2 tested from 1 and p3 from 2.
# Below each level's control the curve lies under its ECx target.
hormesis_fit_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      set.seed(592)
      d <- expand.grid(x = c(1, 2, 4, 6, 8, 12, 16),
                       plate = paste0("p", 1:3), replicate = 1:2)
      d <- d[!(d$plate == "p3" & d$x == 1), , drop = FALSE]
      gain <- c(p1 = 0.9, p2 = 1, p3 = 1.1)[as.character(d$plate)]
      d$plate <- as.character(d$plate)
      d$y <- gain * (10 + 2 * d$x) * exp(-0.25 * pmax(d$x - 4, 0)) +
        stats::rnorm(nrow(d), 0, 0.7)
      cached <<- suppressWarnings(suppressMessages(bnec(
        y ~ crf(x, "nechorme") + ogl(plate), data = d, family = "gaussian",
        iter = 500, warmup = 250, chains = 2, seed = 5922, refresh = 0,
        resolution = 40
      )))
    }
    cached
  }
})

joint_fit_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      cached <<- suppressWarnings(suppressMessages(refit_joint(
        hurdle_fit_cache(),
        formula = y ~ crf(x, "nec3param", survival = "nec3param") + pgl(plate),
        iter = 300, warmup = 150,
        chains = 2, seed = 556, refresh = 0, resolution = 40
      )))
    }
    cached
  }
})

# Two toxicants, each tested on three plates of its own, refitted jointly with
# a plate term for each toxicant, as the copper and zinc fits of example8 are.
toxicant_joint_cache <- local({
  cached <- NULL
  function(return_grouped = FALSE) {
    if (is.null(cached)) {
      d <- observed_fit_data()
      d <- d[d$plate != "p4", , drop = FALSE]
      d_b <- d
      d_b$y <- d_b$y * 0.7
      d$tox <- "a"
      d_b$tox <- "b"
      d$plate <- paste0("a", d$plate)
      d_b$plate <- paste0("b", d_b$plate)
      d <- rbind(d, d_b)
      d$tox <- factor(d$tox)
      grouped <- suppressWarnings(suppressMessages(bnec(
        y ~ crf(x, "ecx4param", by = tox) + ogl(plate), data = d,
        family = "gaussian", iter = 300, warmup = 150, chains = 2,
        seed = 558, refresh = 0, resolution = 40, factorise = TRUE
      )))
      joint <- suppressWarnings(suppressMessages(refit_joint(
        grouped,
        formula = y ~ crf(x, "ecx4param") + ogl(gr(plate, by = tox)),
        iter = 300, warmup = 150, chains = 2, seed = 558, refresh = 0
      )))
      cached <<- list(grouped = grouped, joint = joint)
    }
    if (return_grouped) cached$grouped else cached$joint
  }
})

test_that("mean curves use the plate range in grouped and joint fits", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  for (fit in list(toxicant_joint_cache(TRUE), toxicant_joint_cache())) {
    for (estimate in list(nsec, ecx)) {
      base <- suppressMessages(estimate(fit, pool = "mean_curve",
                                        posterior = TRUE, resolution = 30))
      stated <- suppressMessages(estimate(fit, pool = "mean_curve",
                                          posterior = TRUE, resolution = 30,
                                          x_range = c(0.15, 3)))
      expect_equal(attr(base, "censored")$lower, 0.15)
      expect_identical(base, stated)
      if (identical(estimate, nsec)) {
        expect_true(any(attr(base, "censored")$below))
      }
    }
    effect <- suppressMessages(ecnsec(fit, pool = "mean_curve",
                                      posterior = TRUE, resolution = 30))
    effect_at_range <- suppressMessages(ecnsec(
      fit, pool = "mean_curve", posterior = TRUE, resolution = 30,
      x_range = c(0.15, 3)
    ))
    expect_identical(effect, effect_at_range)
    expect_error(epx(fit, x = 0.1, pool = "mean_curve", resolution = 30),
                 "range")
  }
})

different_plate_controls_cache <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      set.seed(7)
      x <- c(0.02, 0.05, 0.1, 0.2, 0.4, 0.8, 1.6, 3.2)
      d <- expand.grid(x = x, plate = c("p1", "p2", "p3"),
                       replicate = 1:2, stringsAsFactors = FALSE)
      a <- d
      a$y <- 3 * c(p1 = 0.9, p2 = 1, p3 = 1.1)[a$plate] * exp(-1.5 * a$x)
      b <- d[!(d$plate == "p3" & d$x < 0.4), ]
      b$y <- 3 * c(p1 = 0.9, p2 = 1, p3 = 1.1)[b$plate] *
        exp(-0.6 * pmax(b$x - 0.5, 0))
      a$tox <- "a"
      b$tox <- "b"
      dat <- rbind(a, b)
      dat$y <- dat$y + stats::rnorm(nrow(dat), 0, 0.1)
      dat$plate <- paste0(dat$tox, dat$plate)
      dat$tox <- factor(dat$tox)
      cached <<- suppressWarnings(suppressMessages(bnec(
        y ~ crf(x, "ecx4param", by = tox) + ogl(plate), data = dat,
        family = "gaussian", iter = 200, warmup = 100, chains = 2, seed = 11,
        refresh = 0, factorise = TRUE
      )))
    }
    cached
  }
})

test_that("group pools respect a level with a later plate control", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- different_plate_controls_cache()
  for (pool in c("mixture", "mean_estimate")) {
    pooled <- suppressMessages(ecx(fit, pool = pool, posterior = TRUE))
    expect_equal(attr(pooled, "censored")$lower, 0.4)
    expect_false(any(is.finite(pooled) & pooled < 0.4))
    expect_true(any(attr(pooled, "censored")$below))
  }
})

test_that("joint and model-set mixtures keep their plate bounds", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  joint <- suppressMessages(ecx(toxicant_joint_cache(), pool = "mixture",
                                posterior = TRUE, resolution = 30))
  expect_equal(attr(joint, "censored")$lower, 0.15)
  set <- suppressMessages(ecx(observed_fit_cache(), pool = "mixture",
                              posterior = TRUE, resolution = 30))
  expect_equal(attr(set, "censored")$lower, 0.15)
})

test_that("curve estimates agree across observed-level prediction blocks", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- suppressMessages(pull_out(observed_fit_cache(), model = "ecx4param"))
  counter <- new.env(parent = emptyenv())
  counter$n <- 0L
  old_counter <- options(bayesnec.test_epred_counter = counter)
  on.exit(options(old_counter), add = TRUE)
  trace("posterior_epred", tracer = quote({
    counter <- getOption("bayesnec.test_epred_counter")
    counter$n <- counter$n + 1L
  }), print = FALSE, where = asNamespace("brms"))
  on.exit(untrace("posterior_epred",
                  where = asNamespace("brms")), add = TRUE)

  run <- function(max_elements, expr) {
    old <- options(bayesnec.epred_max_elements = max_elements)
    on.exit(options(old), add = TRUE)
    counter$n <- 0L
    set.seed(640)
    value <- suppressWarnings(suppressMessages(force(expr)))
    list(value = value, rng = .Random.seed, calls = counter$n)
  }
  for (expr in list(
    quote(ecx(fit, posterior = TRUE, resolution = 30)),
    quote(nsec(fit, posterior = TRUE, resolution = 30)),
    quote(ggbnec_data(fit, add_ecx = TRUE, add_nsec = TRUE,
                     resolution = 30))
  )) {
    own <- run(1, eval(expr))
    all <- run(Inf, eval(expr))
    expect_identical(own$value, all$value)
    expect_identical(own$rng, all$rng)
    expect_gt(own$calls, all$calls)
  }
})

test_that("fitted spanning levels exclude one-concentration levels", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- observed_fit_cache()
  spec <- bayesnec:::observed_level_spec(fit)
  expect_equal(spec$excluded, "plate=p4")
  expect_equal(nrow(spec$combinations), 3L)
  expect_equal(sum(spec$n), nrow(fit$mod_fits[[1]]$fit$data) - 3L)

  per <- suppressMessages(ecx(fit, pool = "none", resolution = 30))
  expect_equal(nrow(per), 3L)
  effects <- suppressWarnings(suppressMessages(epx(
    fit, x = 2, pool = "none", resolution = 30
  )))
  expect_equal(nrow(effects), 3L)
  expect_identical(attr(effects, "x_control"), attr(per, "x_control"))
  for (pool in c("mixture", "mean_estimate", "mean_curve")) {
    effect <- suppressWarnings(suppressMessages(epx(
      fit, x = 2, pool = pool, resolution = 30
    )))
    expect_length(effect, 3L)
    expect_true(all(is.finite(effect)))
  }
  expect_false(any(grepl("p4", per$level)))
  shared <- suppressWarnings(suppressMessages(ecx(
    fit, pool = "none", x_control = "shared", resolution = 30
  )))
  expect_equal(unname(attr(per, "x_control")["plate=p3"]), 0.15)
  expect_equal(unname(attr(shared, "x_control")["plate=p3"]), 0.05)
  mix <- suppressMessages(ecx(fit, posterior = TRUE, resolution = 30))
  cens <- attr(mix, "censored")
  identified <- if (is.null(cens)) rep(TRUE, length(mix)) else
    !cens$above & !cens$below
  expect_true(all(is.finite(mix[identified & !is.na(mix)])))
  expect_equal(length(mix), fit$sample_size)
  expect_null(names(mix))
  expect_true(all(is.finite(suppressMessages(nsec(fit, resolution = 30)))))
  expect_equal(nrow(suppressMessages(ecnsec(
    fit, pool = "none", resolution = 30
  ))), 3L)
  expect_equal(nrow(suppressWarnings(suppressMessages(
    nec(fit, pool = "none")
  ))), 3L)
  expect_true(is.finite(unname(suppressMessages(ecx(
    fit, pool = "mean_estimate", resolution = 30
  ))[1])))
  expect_true(is.finite(unname(suppressMessages(ecx(
    fit, pool = "mean_curve", resolution = 30
  ))[1])))
})

test_that("a pooled estimate holds each level's own draw at its position", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- suppressMessages(pull_out(observed_fit_cache(), model = "ecx4param"))
  per_level <- suppressMessages(ecx(fit, pool = "none", posterior = TRUE,
                                    resolution = 30))
  pooled <- suppressMessages(ecx(fit, posterior = TRUE, resolution = 30))
  level <- attr(pooled, "level")
  own <- vapply(seq_along(pooled), function(d) {
    as.numeric(per_level[[level[d]]][d])
  }, numeric(1))
  expect_equal(as.numeric(pooled), own)

  spec <- bayesnec:::observed_level_spec(fit)
  nd <- bayesnec:::newdata_eval(fit, resolution = 5, x_range = NA)$newdata
  band <- bayesnec:::observed_grid_posterior(fit$fit, fit$bayesnecformula, nd,
                                             spec)
  n <- brms::ndraws(fit$fit)
  owner <- bayesnec:::observed_assignment(spec, n)
  expect_equal(spec$combinations$plate[owner],
               sub("^plate=", "", attr(pooled, "level")))
  for (i in seq_len(nrow(spec$combinations))) {
    nd_i <- nd
    nd_i$plate <- spec$combinations$plate[i]
    full <- brms::posterior_epred(fit$fit, newdata = nd_i,
                                  re_formula = spec$re_formula)
    take <- owner == i
    expect_equal(band[take, ], full[take, ])
  }
  # Row k holds draw_ids[k], although brms returns draw_ids in sorted order.
  ids <- c(40L, 3L, 17L, 3L)
  full <- brms::posterior_epred(fit$fit, newdata = nd, re_formula = NA)
  expect_equal(unname(bayesnec:::block_epred(fit$fit, fit$bayesnecformula, nd,
                                             draw_ids = ids)),
               unname(full[ids, ]))
  some <- bayesnec:::observed_grid_posterior(fit$fit, fit$bayesnecformula, nd,
                                             spec, draw_ids = ids)
  expect_equal(some, band[ids, ])
})

test_that("the toxicant mixtures of a joint refit pair by posterior draw", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- toxicant_joint_cache()
  pooled <- suppressMessages(ecx(fit, posterior = TRUE, resolution = 30))
  expect_named(pooled, c("a", "b"))
  n <- brms::ndraws(fit$fit)
  expect_equal(attr(pooled$a, "draw_id"), seq_len(n))
  expect_equal(attr(pooled$b, "draw_id"), seq_len(n))
  for (tox in c("a", "b")) {
    level <- bayesnec:::joint_level_fit(fit, tox)
    per_plate <- suppressMessages(ecx(level, pool = "none", posterior = TRUE,
                                      resolution = 30))
    plate <- attr(pooled[[tox]], "level")
    own <- vapply(seq_len(n), function(d) {
      as.numeric(per_plate[[plate[d]]][d])
    }, numeric(1))
    # Position d holds draw d of the plate it was given to.
    expect_equal(as.numeric(pooled[[tox]]), own)
  }
  # Each toxicant's plates are given draws independently of the other's, so
  # the first plate of one is not paired with the first plate of the other.
  rank_a <- as.integer(factor(attr(pooled$a, "level")))
  rank_b <- as.integer(factor(attr(pooled$b, "level")))
  expect_lt(mean(rank_a == rank_b), 0.6)

  comparison <- suppressMessages(compare_posterior(
    fit, comparison = "ecx", resolution = 30
  ))
  expect_equal(comparison$posterior_list, pooled)
  expect_equal(comparison$diff_list[["a-b"]],
               bayesnec:::difference_sign(pooled$a, pooled$b)$diff)
  no_effect <- suppressMessages(compare_posterior(
    fit, comparison = "n(s)ec", resolution = 30
  ))
  direct_nsec <- suppressMessages(nsec(fit, posterior = TRUE,
                                       resolution = 30))
  expect_equal(no_effect$posterior_list$a, direct_nsec$a)
  expect_equal(no_effect$posterior_list$b, direct_nsec$b)
  fitted <- compare_posterior(fit, comparison = "fitted", resolution = 5)
  expect_equal(fitted$diff_list[["a-b"]],
               fitted$posterior_list$a - fitted$posterior_list$b)
  # The plotted band is the population curve; the fitted comparison reads
  # the plates.
  x_range <- range(unlist(lapply(fit$levels, function(l) {
    bayesnec:::joint_level_x(fit, l)
  })))
  for (tox in fit$levels) {
    curve <- bayesnec:::joint_level_curve(fit, tox, resolution = 5,
                                          x_range = x_range)
    grid <- bayesnec:::prediction_grid(
      fit$fit, fit$bayesnecformula, x_range = x_range, resolution = 5,
      level_spec = bayesnec:::joint_level_spec(fit, tox)
    )
    population <- brms::posterior_epred(fit$fit, newdata = grid$newdata,
                                        re_formula = NA)
    expect_equal(curve$Estimate,
                 unname(apply(population, 2, stats::median)), label = tox)
    expect_false(isTRUE(all.equal(
      unname(apply(fitted$posterior_list[[tox]], 2, stats::median)),
      curve$Estimate
    )), label = tox)
  }
})

test_that("stored smooth no-effect draws use the recorded significance", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- observed_fit_cache()
  smooth <- suppressMessages(pull_out(fit, model = "ecx4param"))
  direct <- suppressMessages(nsec(smooth, sig_val = 0.2,
                                  resolution = 40, posterior = TRUE,
                                  x_scale = "fitted"))
  expect_equal(as.numeric(smooth$ne_posterior), as.numeric(direct),
               tolerance = 1e-6)
  other <- suppressMessages(nsec(smooth, sig_val = 0.01,
                                 resolution = 40, posterior = TRUE,
                                 x_scale = "fitted"))
  expect_false(isTRUE(all.equal(as.numeric(direct), as.numeric(other))))
  expect_true(isTRUE(smooth$pred_vals$observed_levels))
  expect_identical(smooth$pred_vals$band, "population")
  # The stored band is the population curve, with the plate deviations at zero.
  grid <- bayesnec:::prediction_grid(smooth$fit, smooth$bayesnecformula,
                                     resolution = nrow(smooth$pred_vals$data))
  population <- stats::fitted(smooth$fit, newdata = grid$newdata,
                              robust = TRUE, re_formula = NA,
                              scale = "response")
  expect_equal(smooth$pred_vals$data$Q2.5, unname(population[, "Q2.5"]))
  expect_equal(smooth$pred_vals$data$Q97.5, unname(population[, "Q97.5"]))
  mixture <- suppressMessages(ecx(smooth, posterior = TRUE,
                                  resolution = 30))
  shares <- table(attr(mixture, "level")) / length(mixture)
  spec <- bayesnec:::observed_level_spec(smooth)
  expect_equal(as.numeric(shares), spec$n / sum(spec$n),
               tolerance = 1 / length(mixture))
  stale <- smooth
  stale$pred_vals$observed_levels <- NULL
  stale$pred_vals$band <- NULL
  expect_false(bayesnec:::needs_observed_rebuild(smooth))
  expect_true(bayesnec:::needs_observed_rebuild(stale))
  expect_warning(summary(stale), "no-effect summary describes the population")
  # A fit saved with a band mixing the observed levels is stale as well.
  mixed_band <- smooth
  mixed_band$pred_vals$band <- NULL
  expect_true(bayesnec:::needs_observed_rebuild(mixed_band))
  expect_warning(summary(mixed_band), "band mixes the curves")
  rebuilt <- suppressWarnings(suppressMessages(amend(
    stale, resolution = 40
  )))
  expect_true(isTRUE(rebuilt$pred_vals$observed_levels))
  expect_identical(rebuilt$pred_vals$band, "population")
  expect_false(bayesnec:::needs_observed_rebuild(rebuilt))
  # amend() with no other argument rebuilds the stale values as well.
  rebuilt_plain <- suppressWarnings(suppressMessages(amend(stale)))
  expect_false(bayesnec:::needs_observed_rebuild(rebuilt_plain))
})

test_that("a saved observed-level hormesis fit reads each level's NSEC", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- suppressMessages(pull_out(observed_fit_cache(), model = "nec3param"))
  # Relabel the threshold fit as a hormesis equation saved before the change,
  # whose stored type is NEC.
  stale <- fit
  stale$model <- "nechorme"
  current <- stale
  current$ne_type <- "NSEC"
  expect_true(bayesnec:::needs_ne_rebuild(stale))
  expect_equal(suppressWarnings(suppressMessages(nec(stale, pool = "none"))),
               suppressWarnings(suppressMessages(nec(current, pool = "none"))))
  expect_false(isTRUE(all.equal(
    suppressWarnings(suppressMessages(nec(stale, pool = "none"))),
    suppressWarnings(suppressMessages(nec(fit, pool = "none")))
  )))
  label <- function(object, ...) {
    attr(suppressWarnings(suppressMessages(nec(object, ...))),
         "toxicity_estimate")
  }
  for (pool in c("none", "mixture")) {
    expect_identical(label(fit, pool = pool), "nec")
    expect_identical(label(current, pool = pool), "nsec")
    expect_identical(label(stale, pool = pool), "nsec")
  }
  # The set holds nec3param and ecx4param.
  expect_identical(label(observed_fit_cache()), "n(s)ec")
})

test_that("logged predictors store no-effect draws on the fitted scale", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- logged_fit_cache()
  fitted <- suppressMessages(nsec(fit, sig_val = 0.2,
                                   posterior = TRUE, x_scale = "fitted",
                                   resolution = 40))
  recorded <- suppressMessages(nsec(fit, sig_val = 0.2,
                                     posterior = TRUE, resolution = 40))
  expect_equal(as.numeric(fit$ne_posterior), as.numeric(fitted),
               tolerance = 1e-6)
  cens <- attr(recorded, "censored")
  identified <- !cens$above & !cens$below
  expect_identical(attr(fitted, "censored")$above, cens$above)
  expect_identical(attr(fitted, "censored")$below, cens$below)
  expect_equal(exp(as.numeric(fitted)[identified]),
               as.numeric(recorded)[identified], tolerance = 1e-6)
  expect_equal(as.numeric(fitted)[!identified],
               as.numeric(recorded)[!identified])
  warnings <- character()
  error <- withCallingHandlers(
    tryCatch(ecx(fit, x_control = 0, resolution = 20),
             error = conditionMessage),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_match(error, "not finite under the crf\\(\\) predictor transformation")
  expect_length(warnings, 0L)
})

test_that("hurdle endpoints and band read observed levels", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- hurdle_fit_cache()
  spec <- bayesnec:::observed_level_spec(fit)
  expect_equal(spec$excluded, "plate=p4")
  expect_equal(nrow(spec$combinations), 3L)
  for (fun in list(
    function() ecx(fit, pool = "none", resolution = 25),
    function() nsec(fit, pool = "none", resolution = 25),
    function() ecnsec(fit, pool = "none", resolution = 25),
    function() nec(fit, pool = "none")
  )) {
    expect_equal(nrow(suppressWarnings(suppressMessages(fun()))), 3L)
  }
  mixed <- suppressWarnings(suppressMessages(ecx(
    fit, posterior = TRUE, resolution = 25
  )))
  cens <- attr(mixed, "censored")
  identified <- if (is.null(cens)) rep(TRUE, length(mixed)) else
    !cens$above & !cens$below
  expect_true(all(is.finite(mixed[identified & !is.na(mixed)])))
  expect_true(is.finite(unname(suppressWarnings(suppressMessages(ecx(
    fit, pool = "mean_estimate", resolution = 25
  )))[1])))
  shared <- suppressWarnings(suppressMessages(ecx(
    fit, pool = "none", x_control = "shared", resolution = 25
  )))
  expect_equal(unname(attr(shared, "x_control")["plate=p3"]), 0.05)
  band <- bayesnec:::hurdle_component_preds(fit, resolution = 12)
  expect_equal(dim(band$combined)[2], 12L)
  expect_equal(band$combined, band$growth * band$survival)
  level <- bayesnec:::observed_level_fit(fit, spec, 1)
  level_band <- bayesnec:::hurdle_component_preds(level, resolution = 12)
  expect_false(isTRUE(all.equal(band$combined, level_band$combined)))
  # The plotted panels use the population curves.
  population <- bayesnec:::hurdle_component_preds(fit, resolution = 12,
                                                  levels = FALSE)
  nd <- bayesnec:::newdata_eval(fit$growth, resolution = 12,
                                x_range = range(population$x))$newdata
  growth <- brms::posterior_epred(fit$growth, newdata = nd, re_formula = NA)
  expect_equal(population$growth,
               growth[seq_len(nrow(population$growth)), , drop = FALSE])
  panel <- bayesnec:::hurdle_panel(fit, "combined", 12, NA)
  expect_equal(unname(panel$est),
               unname(apply(population$combined, 2, stats::median)))
  expect_true(is.finite(unname(suppressWarnings(suppressMessages(ecx(
    fit, pool = "mean_curve", resolution = 25
  )))[1])))
})

test_that("a hurdle level's NSEC from nec() uses the recorded resolution", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  q <- function(expr) suppressWarnings(suppressMessages(expr))
  fit <- hurdle_fit_cache()
  draws <- function(x) lapply(x, as.numeric)
  growth <- function(...) {
    draws(q(nec(fit, which = "growth", pool = "none", posterior = TRUE, ...)))
  }
  expect_equal(growth(), growth(resolution = 40))
  fit$growth <- q(pull_out(fit$growth, "ecx4param"))
  expect_identical(
    bayesnec:::recorded_expand_args(list(fit$growth))$resolution, 40
  )
  expect_equal(growth(),
               draws(q(nsec(fit, which = "growth", pool = "none",
                            posterior = TRUE, resolution = 40))))
  expect_equal(growth(sig_val = 0.2, resolution = 30),
               draws(q(nsec(fit, which = "growth", pool = "none",
                            posterior = TRUE, resolution = 30,
                            sig_val = 0.2))))
  expect_error(growth(resolution = NA), "resolution")
  expect_error(growth(sig_val = NA), "sig_val")
})

test_that("the block panels of a joint refit draw the population curves", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- joint_fit_cache()
  spec <- bayesnec:::observed_level_spec(fit)
  d <- suppressWarnings(suppressMessages(ggbnec_data(fit, which = "all")))
  grid <- fit$pred_vals$data$x
  nd <- bnec_newdata(fit, resolution = length(grid), x_range = range(grid))
  band <- function(dpar) {
    bayesnec:::block_epred(fit$fit, fit$bayesnecformula, nd, re_formula = NA,
                           dpar = dpar)
  }
  growth <- band("mu")
  survival <- band("hu")
  expect_equal(growth * survival, band(NULL))
  drawn <- function(name) d$y_e[d$panel == name & !is.na(d$y_e)]
  medians <- function(draws) unname(apply(draws, 2, stats::median))
  expect_equal(drawn("Response of survivors"), medians(growth))
  expect_equal(drawn("Probability of survival"), medians(survival))
  expect_equal(drawn("Response per individual exposed"),
               fit$pred_vals$data$Estimate)
  expect_equal(fit$pred_vals$data$Estimate, medians(band(NULL)))
  observed <- bayesnec:::observed_grid_posterior(fit$fit, fit$bayesnecformula,
                                                 nd, spec, dpar = "mu")
  expect_false(isTRUE(all.equal(drawn("Response of survivors"),
                                medians(observed))))

  # Both blocks are threshold equations, so the stored combined NEC is the
  # smaller of the two block NECs, level by level and draw by draw.
  mu_ne <- bayesnec:::joint_block_ne(fit, "mu")
  hu_ne <- bayesnec:::joint_block_ne(fit, "hu")
  expect_equal(pmin(as.numeric(mu_ne), as.numeric(hu_ne)),
               as.numeric(fit$ne_posterior))
  lines <- function(name) {
    d$nec_vals[d$panel == name & !is.na(d$nec_vals)]
  }
  expect_equal(lines("Probability of survival"),
               unname(as.numeric(bayesnec:::estimates_summary(hu_ne))))
  expect_equal(lines("Response of survivors"),
               unname(as.numeric(bayesnec:::estimates_summary(mu_ne))))

  # With group, the survival panel draws the proportion alive in each level.
  grouped <- suppressWarnings(suppressMessages(
    ggbnec_data(fit, which = "all", add_nec = FALSE, group = "plate")
  ))
  expect_true(attr(grouped, "group_fitted"))
  alive <- grouped[grouped$panel == "Probability of survival" &
                     !is.na(grouped$y_r), , drop = FALSE]
  obs <- fit$fit$data
  expected <- do.call(rbind, lapply(split(obs, obs$plate), function(part) {
    s <- bayesnec:::survival_by_x(part$x, part$y)
    data.frame(plate = part$plate[1], x = s$x, y = s$y)
  }))
  expect_equal(as.character(alive$group), expected$plate)
  expect_equal(alive$x_r, expected$x)
  expect_equal(alive$y_r, expected$y)
  survivors <- grouped[grouped$panel == "Response of survivors" &
                         !is.na(grouped$y_r), , drop = FALSE]
  expect_equal(nrow(survivors), sum(obs$y > 0))
  p <- suppressWarnings(suppressMessages(
    autoplot(fit, which = "all", group = "plate")
  ))
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("a joint refit reads its spanning group levels", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- joint_fit_cache()
  spec <- bayesnec:::observed_level_spec(fit)
  expect_equal(spec$excluded, "plate=p4")
  expect_equal(nrow(spec$combinations), 3L)
  expect_equal(nrow(suppressWarnings(suppressMessages(ecx(
    fit, pool = "none", resolution = 25
  )))), 3L)
  expect_equal(nrow(suppressWarnings(suppressMessages(nsec(
    fit, pool = "none", resolution = 25
  )))), 3L)
  expect_equal(nrow(suppressWarnings(suppressMessages(nec(
    fit, pool = "none"
  )))), 3L)
  # nec() reads the plates at the draws the stored summary was built from.
  direct <- suppressWarnings(suppressMessages(nec(fit, posterior = TRUE,
                                                  x_scale = "fitted")))
  expect_equal(as.numeric(direct), as.numeric(fit$ne_posterior))
  level <- bayesnec:::observed_level_fit(fit, spec, 1, with_ne = TRUE)
  nd <- bayesnec:::newdata_eval(level, 2, NA)$newdata[1, , drop = FALSE]
  mu <- brms::posterior_linpred(
    fit$fit, newdata = nd, nlpar = "nec",
    re_formula = spec$re_formula, transform = TRUE
  )[, 1]
  hu <- brms::posterior_linpred(
    fit$fit, newdata = nd,
    nlpar = paste0(bayesnec:::hurdle_dpar(fit$fit$family), "nec"),
    re_formula = spec$re_formula, transform = TRUE
  )[, 1]
  expect_equal(as.numeric(level$ne_posterior), as.numeric(pmin(mu, hu)))
})

lower_limit_notes <- function(expr) {
  notes <- character()
  value <- withCallingHandlers(
    suppressWarnings(expr),
    message = function(m) {
      if (grepl("cannot begin below", conditionMessage(m))) {
        notes <<- c(notes, conditionMessage(m))
      }
      invokeRestart("muffleMessage")
    }
  )
  list(value = value, notes = notes)
}

test_that("an ECx inside the data is unchanged by a limit beyond it", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- hormesis_fit_cache()
  read <- function(...) {
    lower_limit_notes(ecx(fit, posterior = TRUE, resolution = 50, ...))
  }
  base <- read(pool = "none")$value
  # A pair reaching below every control, and an upper limit alone, which
  # extended plate p3 below its own control at 2.
  pair <- read(pool = "none", extrapolate = c(0.1, 30))
  upper <- read(pool = "none", extrapolate = 30)
  for (level in names(base)) {
    expect_identical(as.numeric(pair$value[[level]]),
                     as.numeric(base[[level]]))
    expect_identical(as.numeric(upper$value[[level]]),
                     as.numeric(base[[level]]))
  }
  expect_true(all(is.finite(base[["plate=p3"]])))
  expect_length(upper$notes, 0L)
  expect_length(pair$notes, 2L)
  expect_match(pair$notes, "lowest observed concentration", all = TRUE)
  ranged <- read(pool = "none", type = "range")$value
  ranged_far <- read(pool = "none", type = "range", extrapolate = 30)$value
  expect_identical(as.numeric(ranged_far[["plate=p3"]]),
                   as.numeric(ranged[["plate=p3"]]))
  mixed <- read(extrapolate = c(0.1, 30))
  expect_identical(as.numeric(mixed$value), as.numeric(read()$value))
  expect_length(mixed$notes, 2L)
  curve <- read(pool = "mean_curve", extrapolate = c(0.1, 30))
  expect_identical(as.numeric(curve$value),
                   as.numeric(read(pool = "mean_curve")$value))
  expect_length(curve$notes, 1L)
  expect_match(curve$notes, "highest of the levels' lowest observed")
})

test_that("a level is extended from its own control", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- hormesis_fit_cache()
  upper <- lower_limit_notes(nsec(fit, pool = "none", posterior = TRUE,
                                  resolution = 50, extrapolate = 30))
  expect_length(upper$notes, 0L)
  expect_equal(attr(upper$value[["plate=p3"]], "censored")$lower, 2)
  pooled <- lower_limit_notes(nsec(fit, pool = "mean_curve", resolution = 50,
                                   extrapolate = c(0.1, 30)))
  expect_length(pooled$notes, 1L)
  expect_match(pooled$notes, "cannot begin below 2,")
  expect_equal(as.numeric(pooled$value),
               as.numeric(suppressMessages(nsec(fit, pool = "mean_curve",
                                                resolution = 50))))
  necs <- lower_limit_notes(nec(fit, pool = "none", extrapolate = 30))
  expect_length(necs$notes, 0L)

  set <- observed_fit_cache()
  set_upper <- lower_limit_notes(nsec(set, resolution = 30, extrapolate = 5))
  expect_length(set_upper$notes, 0L)
  # Plates p1 and p2 start at 0.05 and p3 at 0.15: one note for each control,
  # not one for each equation.
  set_pair <- lower_limit_notes(nsec(set, resolution = 30,
                                     extrapolate = c(0.01, 5)))
  expect_length(set_pair$notes, 2L)

  hurdle <- hurdle_fit_cache()
  for (estimate in list(nsec, ecx)) {
    out <- lower_limit_notes(estimate(hurdle, pool = "none", resolution = 25,
                                      posterior = TRUE, extrapolate = 6))
    expect_length(out$notes, 0L)
  }
  hurdle_nsec <- lower_limit_notes(nsec(hurdle, pool = "none", resolution = 25,
                                        posterior = TRUE, extrapolate = 6))
  expect_equal(attr(hurdle_nsec$value[["plate=p3"]], "censored")$lower, 0.15)
})

test_that("limits on a crf(log(x)) fit are checked on the recorded scale", {
  skip_on_cran()
  skip_if_not_installed("rstan")
  fit <- logged_fit_cache()
  spec <- bayesnec:::observed_level_spec(fit)
  level <- bayesnec:::observed_level_fit(fit, spec, 1)
  base <- bayesnec:::extended_newdata_eval(level, 21, NA, NULL)
  lims <- bayesnec:::curve_extrapolate_limits(10, level, NA, "own", "ECx")
  extended <- bayesnec:::extended_newdata_eval(level, 21, NA, lims)
  at <- match(base$x_vec, extended$x_vec)
  expect_identical(extended$x_vec[at], base$x_vec)
  expect_identical(extended$newdata$x[at], base$newdata$x)
  expect_true(all(extended$original[at]))
  expect_equal(max(extended$x_vec), 10)
  inside <- suppressMessages(ecx(fit, pool = "none", posterior = TRUE,
                                 resolution = 30))
  beyond <- suppressWarnings(suppressMessages(ecx(
    fit, pool = "none", posterior = TRUE, resolution = 30, extrapolate = 10
  )))
  found <- is.finite(inside[["plate=p1"]])
  expect_true(any(found))
  expect_identical(as.numeric(beyond[["plate=p1"]])[found],
                   as.numeric(inside[["plate=p1"]])[found])
  for (pool in c("none", "mean_curve")) {
    expect_error(suppressMessages(ecx(fit, pool = pool, resolution = 30,
                                      extrapolate = c(0, 4))),
                 "domain of the crf")
  }
})
