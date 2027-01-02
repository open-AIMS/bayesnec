# The rows alternate and the factor order differs from the order in the list.
direct_joint_data <- function() {
  d <- expand.grid(metal = c("Zn", "Cu"), x = c(0.25, 0.5, 1, 2, 4, 8),
                   batch = c("a", "b", "c"), plate = c("p", "q"))
  d$y <- ifelse(d$metal == "Cu", 2, 20) / (1 + d$x)
  d$y <- d$y * ifelse(d$plate == "p", 0.9, 1.1) *
    c(1.02, 0.96, 1)[as.integer(d$batch)]
  d
}

# Keep the exact call sent to brm(), including the data and adjusted links.
mock_direct_sampler <- function(env = parent.frame()) {
  local_mocked_bindings(
    brm = function(formula, data, family, prior, init, ...) {
      structure(list(formula = formula, data = data, family = family,
                     prior = prior, init = init), class = "brmsfit")
    },
    are_chains_correct = function(...) TRUE,
    .package = "bayesnec", .env = env
  )
}

test_that("a direct joint fit uses the priors of the individual levels", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  fit <- suppressMessages(bnec(f, d, family = "Gamma", chains = 2, seed = 37,
                               resolution = 60, sig_val = 0.05,
                               x_range = c(0.25, 10)))
  expect_s3_class(fit, "bayesnecjointfit")
  expect_identical(fit$levels, c("Zn", "Cu"))
  expect_identical(fit$model, "nec3param")
  expect_true(fit$disp_by_level)
  expect_identical(fit$fit$family$link_shape, "identity")
  args <- recorded_expand_args(list(fit))
  expect_equal(args$resolution, 60)
  expect_equal(args$sig_val, 0.05)
  expect_equal(args$x_range, c(0.25, 10))
  prior <- get_priors(f, d, family = "Gamma")
  expect_s3_class(prior, "brmsprior")
  expect_identical(rownames(prior), as.character(seq_len(nrow(prior))))
  expect_equal(as.data.frame(prior), as.data.frame(fit$fit$prior),
               ignore_attr = "row.names")
  expect_equal(get_priors(fit)$prior, prior$prior)
  for (level in fit$levels) {
    own <- get_priors(y ~ crf(x, "nec3param"),
                      d[d$metal == level, ], family = "Gamma")
    for (par in c("top", "nec", "beta")) {
      target <- prior$nlpar == par & prior$coef == paste0("metal", level)
      expect_identical(prior$prior[target], own$prior[own$nlpar == par])
    }
  }
  expect_false(identical(fit$init[[1]]$b_top[1], fit$init[[1]]$b_top[2]))
  bf <- make_brmsformula(f, d, family = "Gamma")
  expect_named(bf, "joint")
  shown <- capture.output(print(bf))
  expect_lt(length(shown), 15L)
  expect_false(any(grepl("attr(,\"data\")", shown, fixed = TRUE)))
  code <- brms::make_stancode(bf$joint, attr(bf, "data"),
                              family = attr(bf, "family"), prior = prior)
  expect_match(code, "vector<lower=0>[K_shape] b_shape", fixed = TRUE)
  expect_false(grepl("shape = exp(shape)", code, fixed = TRUE))
})

test_that("reused joint priors bound the starts for every level", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  prior <- get_priors(f, d, family = "Gamma", prior_type = "regularizing")
  bound <- prior$nlpar == "beta" & !nzchar(prior$coef)
  ub <- as.numeric(prior$ub[bound])
  expect_equal(ub, log(log(9) / (0.1 * 0.25)))
  # The fitted prior has the bound on the vector, with no distribution
  # on that row. Each level's distribution is on a separate row.
  search <- bayesnec:::make_good_inits
  upper <- numeric()
  local_mocked_bindings(
    make_good_inits = function(..., priors) {
      upper <<- c(upper, as.numeric(priors$ub[priors$nlpar == "beta"]))
      search(..., priors = priors)
    },
    .package = "bayesnec"
  )
  fit <- suppressMessages(bnec(f, d, family = "Gamma", prior = prior,
                               chains = 2, seed = 37))
  expect_equal(upper, rep(ub, 2))
  expect_equal(get_priors(fit)$prior, prior$prior)
})

test_that("a single override uses the fitted bound across different gaps", {
  mock_direct_sampler()
  d <- direct_joint_data()
  d$x[d$metal == "Cu"] <- d$x[d$metal == "Cu"] * 1000
  f <- y ~ crf(x, "nec3param", by = metal)
  p <- get_priors(f, d, family = "gaussian", prior_type = "regularizing")
  bound <- p[p$nlpar == "beta" & !nzchar(p$coef), ]
  # The Cu bound alone is below -2. The fitted bound permits both sites.
  cu <- brms::prior_string("uniform(-2, 2)", nlpar = "beta", coef = "metalCu")
  fit <- function(prior) {
    suppressWarnings(suppressMessages(bnec(
      f, d, family = "gaussian", prior = prior, prior_type = "regularizing",
      chains = 1, seed = 706)))
  }
  implicit <- fit(cu)
  expect_identical(implicit$init, fit(bound + cu)$init)
  expect_true(abs(implicit$init[[1]]$b_beta[2]) < 2)
})

test_that("overriding a shared constant retains free starting values", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  p <- get_priors(f, d, family = "gaussian", prior_type = "regularizing")
  beta <- p$nlpar == "beta"
  p$prior[beta & !nzchar(p$coef)] <- "constant(-0.5)"
  p$prior[beta & p$coef == "metalZn"] <- "uniform(-8, -7)"
  starts <- function(prior) {
    fit <- suppressMessages(bnec(f, d, family = "gaussian", prior = prior,
                                  prior_type = "regularizing", chains = 1,
                                  seed = 235))
    fit$init[[1L]]
  }
  # brms declares a scalar when only one coefficient is free.
  one <- starts(p[!(beta & p$coef == "metalCu"), ])
  expect_false("b_beta" %in% names(one))
  expect_true(one$par_b_beta_1 > -8 && one$par_b_beta_1 < -7)
  both <- starts(p)
  expect_length(both$b_beta, 2)
  expect_true(both$b_beta[1] > -8 && both$b_beta[1] < -7)
  neither <- starts(p[!(beta & nzchar(p$coef)), ])
  expect_false(any(grepl("b_beta", names(neither))))
})

test_that("a tagged Intercept overrides the general prior after reuse", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, list(Zn = "ecxll4", Cu = "nec3param"), by = metal)
  p <- get_priors(f, d, family = "gaussian", prior_type = "regularizing")
  target <- grep("^betaZn", p$nlpar, value = TRUE)
  p$prior[p$nlpar == target] <- "constant(-0.5)"
  p <- p + brms::prior_string("normal(-7, 0.2)", nlpar = target,
                              coef = "Intercept")
  fit <- function(prior) {
    suppressMessages(bnec(f, d, family = "gaussian", prior = prior,
                          prior_type = "regularizing", chains = 1, seed = 235,
                          sample_prior = "yes"))
  }
  z <- fit(p)
  key <- paste0("b_", target)
  expect_lt(z$init[[1]][[key]], -5)
  z$fit$prior <- suppressWarnings(brms::validate_prior(
    z$fit$prior, z$fit$formula, z$fit$data, family = z$fit$family))
  saved <- get_priors(z)
  expect_identical(saved$nlpar[saved$coef == "Intercept"], target)
  expect_identical(fit(saved)$init, z$init)
  draws <- sample_priors(saved, n_samples = 100, plot = NA)
  expect_equal(sum(names(draws) == key), 1L)
  expect_true(all(draws[[key]] < -5))
  # Only the Intercept distribution generates Stan prior draws.
  saved$prior[saved$nlpar == target & !nzchar(saved$coef)] <- "normal(20, 1)"
  expect_identical(fit(saved)$init, z$init)
})

test_that("a bound alone retains the tagged level's distribution", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, list(Zn = "ecxll4", Cu = "nec3param"), by = metal)
  p <- get_priors(f, d, family = "gaussian", prior_type = "regularizing")
  target <- grep("^betaZn", p$nlpar, value = TRUE)
  expected <- p$prior[p$nlpar == target]
  p$prior[p$nlpar == target] <- ""
  p$ub[p$nlpar == target] <- 2
  expect_warning(
    fit <- suppressMessages(bnec(f, d, family = "gaussian", prior = p,
                                 prior_type = "regularizing", chains = 1,
                                 seed = 235)),
    paste0('at level "Zn" has no entry for ', target, "."), fixed = TRUE
  )
  actual <- get_priors(fit)
  expect_identical(actual$prior[actual$nlpar == target], expected)
  expect_equal(as.numeric(actual$ub[actual$nlpar == target]), 2)
  expect_lt(fit$init[[1]][[paste0("b_", target)]], 2)
})

test_that("a shared bound still allows missing level priors to be filled", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  p <- get_priors(f, d, family = "Gamma", prior_type = "regularizing")
  p$ub[p$nlpar == "beta" & !nzchar(p$coef)] <- "2"
  p$prior[p$nlpar == "beta" & p$coef == "metalZn"] <- "normal(0, 2)"
  omit <- p$coef == "metalCu" & (p$nlpar == "beta" | p$dpar == "shape")
  warning <- 'at level "Cu" has no entry for beta.'
  expect_warning(
    fit <- suppressMessages(bnec(f, d, family = "Gamma", prior = p[!omit, ],
                                 prior_type = "regularizing", chains = 1, init = 0)),
    warning, fixed = TRUE
  )
  actual <- get_priors(fit)
  key <- function(pr) paste(pr$nlpar, pr$dpar, pr$coef)
  expect_setequal(key(actual), key(p))
  expect_equal(nrow(actual), nrow(p))
  expect_identical(actual$prior[match(key(p), key(actual))], p$prior)
  expect_equal(as.numeric(actual$ub[actual$nlpar == "beta" &
                                      !nzchar(actual$coef)]), 2)
  # Leaving the rows in a prior template but clearing their distributions
  # has the same effect as omitting those rows.
  p$prior[omit] <- ""
  expect_warning(
    empty <- suppressMessages(bnec(f, d, family = "Gamma", prior = p,
                                   prior_type = "regularizing", chains = 1,
                                   init = 0)),
    warning, fixed = TRUE
  )
  expect_equal(get_priors(empty), actual)
})

test_that("only distributions applied to a level can prevent prior draws", {
  mock_direct_sampler()
  d <- direct_joint_data()
  d$x <- d$x * 1e6
  f <- y ~ crf(x, "nec3param", by = metal)
  p <- get_priors(f, d, family = "Gamma", prior_type = "regularizing")
  p$prior[p$nlpar == "beta" & !nzchar(p$coef)] <- "normal(0, 1)"
  fit <- function(prior) {
    suppressMessages(bnec(f, d, family = "Gamma", prior = prior, chains = 1,
                          init = 0, sample_prior = "yes"))
  }
  expect_s3_class(fit(p), "bayesnecjointfit")
  # With only one override the other level still uses the narrow prior.
  p <- p[!(p$nlpar == "beta" & p$coef == "metalCu"), ]
  expect_error(fit(p), "one in a million")
})

test_that("each level uses its own positive observations to correct zeros", {
  mock_direct_sampler()
  d <- direct_joint_data()
  d$y[d$x == 8] <- 0
  f <- y ~ crf(x, list(Cu = "nec4param", Zn = "ecxll4"), by = metal)
  fit <- suppressMessages(bnec(f, d, family = "Gamma", chains = 1, seed = 37))
  bf <- suppressMessages(make_brmsformula(f, d, family = "Gamma"))
  expect_equal(attr(bf, "data")$y, fit$fit$data$y)
  record <- bnec_record(fit)$substitutions
  expect_identical(record$level, fit$levels)
  prior <- get_priors(fit)
  for (metal in fit$levels) {
    rows <- d$metal == metal
    y <- d$y[rows]
    replacement <- min(y[y > 0]) / 10
    expect_equal(record$to[record$level == metal], replacement)
    expect_equal(fit$fit$data$y[rows], ifelse(y == 0, replacement, y))
    eq <- fit$models[[metal]]
    own <- suppressMessages(get_priors(y ~ crf(x, eq), d[rows, ],
                                        family = "Gamma"))
    tagged <- paste0(own$nlpar, fit$level_spec$tags[[metal]])
    expect_identical(prior$prior[match(tagged, prior$nlpar)], own$prior)
  }
})

test_that("a prior on top supplies an unobserved control for its own level", {
  mock_direct_sampler()
  d <- direct_joint_data()
  for (f in list(y ~ crf(x, "nec3param", by = metal),
                 y ~ crf(x, list(Zn = "ecxll4", Cu = "nec3param"), by = metal))) {
    prior <- get_priors(f, d, family = "Gamma")
    top <- prior[startsWith(prior$nlpar, "top"), ]
    fit <- function(p) suppressWarnings(suppressMessages(bnec(
      f, d, family = "Gamma", prior_type = "regularizing", prior = p,
      x_control = 0.01, chains = 1, seed = 34
    )))
    expect_s3_class(fit(top), "bayesnecjointfit")
    keep <- !grepl("Cu", paste0(top$coef, top$nlpar))
    expect_error(fit(top[keep, ]), 'level "Cu".*x_control')
  }
})

test_that("matching priors and starts give the joint refit and direct model", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  family <- brms::brmsfamily("Gamma", link = "identity")
  grouped <- structure(list(
    formula = bnf(f), data = d, group_var = "metal", family = family,
    levels = levels(d$metal),
    fits = lapply(split(d, d$metal), function(rows) {
      structure(list(model = "nec3param", fit = list(data = rows)),
                class = c("bayesnecfit", "bnecfit"))
    })
  ), class = c("bayesnecgroupfit", "bnecfit"))
  init <- list(list(b_top = as.array(c(20, 2)), b_nec = as.array(c(1, 1)),
                    b_beta = as.array(c(0, 0)), b_shape = as.array(c(5, 5))))
  refit <- suppressMessages(refit_joint(grouped, init = init, chains = 1))
  direct <- suppressMessages(bnec(f, d, family = family, factorise = FALSE,
                                  init = init, chains = 1))
  expect_equal(direct$init, refit$init)
  stan <- function(x) brms::make_stancode(
    x$fit$formula, x$fit$data, family = x$fit$family, prior = x$fit$prior)
  expect_identical(as.character(stan(direct)), as.character(stan(refit)))
})

test_that("a list assigns each level its equation, priors and rows by name", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(log(x), list(Cu = "nec4param", Zn = "ecxll4"), by = metal) +
    hgl(batch) + ogl(plate) + disp("power")
  fit <- suppressMessages(bnec(f, d, family = "Gamma", chains = 2, seed = 17))
  expect_identical(unlist(fit$models), c(Zn = "ecxll4", Cu = "nec4param"))
  expect_identical(joint_row_levels(fit), as.character(d$metal))
  expect_false(fit$disp_by_level)
  level <- structure(list(fit = fit$fit, level = "Cu",
                          level_spec = fit$level_spec),
                     class = "bayesnecjointlevel")
  tag <- fit$level_spec$tags[["Cu"]]
  expect_identical(observed_curve_parameter(level, "nec"),
                   paste0("bnecnec", tag))
  expect_identical(observed_curve_parameter(level, "bot"), paste0("bot", tag))
  prior <- get_priors(f, d, family = "Gamma")
  expect_equal(as.data.frame(prior), as.data.frame(fit$fit$prior),
               ignore_attr = "row.names")
  bf <- make_brmsformula(f, d, family = "Gamma")
  for (metal in fit$levels) {
    rows <- d$metal == metal
    expect_equal(attr(bf, "data")[[fit$level_spec$inds[[metal]]]],
                 as.numeric(rows))
    eq <- fit$models[[metal]]
    own <- get_priors(y ~ crf(log(x), eq), d[rows, ], family = "Gamma")
    tagged <- paste0(own$nlpar, fit$level_spec$tags[[metal]])
    expect_identical(prior$prior[match(tagged, prior$nlpar)], own$prior)
  }
  code <- brms::make_stancode(bf$joint, attr(bf, "data"),
                              family = attr(bf, "family"), prior = prior)
  actual <- brms::make_stancode(fit$fit$formula, fit$fit$data,
                                family = fit$fit$family, prior = fit$fit$prior)
  expect_identical(as.character(code), as.character(actual))
  expect_match(code, "shape[n] = exp(", fixed = TRUE)
  expect_true(all(c("b_c0", "b_c1") %in% names(fit$init[[1]])))
})

test_that("the flatness check pools a gaussian dispersion as the fit does", {
  mock_direct_sampler()
  pooled <- logical()
  local_mocked_bindings(
    check_response_flattened = function(..., pool_dispersion) {
      pooled <<- c(pooled, pool_dispersion)
      invisible(NULL)
    },
    .package = "bayesnec"
  )
  d <- direct_joint_data()
  for (f in list(y ~ crf(x, "nec4param", by = metal),
                 y ~ crf(x, "nec4param", by = metal) + disp(~x))) {
    suppressMessages(bnec(f, d, family = "gaussian", chains = 1, seed = 5))
  }
  expect_identical(pooled, c(TRUE, FALSE))
})

test_that("a level at a bound is refused before the flatness report", {
  mock_direct_sampler()
  d <- direct_joint_data()
  d$y <- d$y / 25
  d$y[d$metal == "Zn"] <- 1
  f <- y ~ crf(x, list(Cu = "nec4param", Zn = "ecxll4"), by = metal)
  msgs <- capture_messages(expect_error(bnec(f, d, family = "Beta"),
                                        "level \"Zn\".*ecxflat"))
  expect_false(any(grepl("flatten|declining", msgs)))
})

test_that("a family without a dispersion parameter reports none", {
  mock_direct_sampler()
  d <- direct_joint_data()
  d$n <- 20
  d$k <- round(20 * d$y / max(d$y))
  fit <- suppressMessages(bnec(k | trials(n) ~ crf(x, "nec3param", by = metal),
                               d, family = "binomial", chains = 1, seed = 5))
  expect_false(fit$disp_by_level)
  expect_match(paste(capture.output(print(fit)), collapse = "\n"),
               "dispersion        : none", fixed = TRUE)
})

test_that("unsupported joint candidates fail before sampling", {
  local_mocked_bindings(brm = function(...) stop("sampling started"),
                        .package = "bayesnec")
  d <- direct_joint_data()
  for (f in list(y ~ crf(x, "decline", by = metal),
                 y ~ crf(x, c("nec3param", "ecxll4"), by = metal),
                 y ~ crf(x, list(Cu = "nec4param", Zn = "nec"), by = metal))) {
    for (fun in list(bnec, get_priors, make_brmsformula)) {
      expect_error(fun(f, d, family = "Gamma"), "one equation per level")
    }
  }
  f <- y ~ crf(x, "nec3param", by = metal)
  expect_error(bnec(f, d, family = "hurdle_gamma"), "two-block")
  expect_error(bnec(f, d, family = "Gamma", loo_controls = list()),
               "`loo_controls`.*factorise = TRUE")
  expect_error(bnec(f, transform(d, metal = as.numeric(metal))), "numeric")
  d$metal[3] <- NA
  expect_error(bnec(f, d), "missing value")
})

test_that("direct predictions use the per-level concentration parameters", {
  skip_unless_full_suite()
  skip_on_cran()
  d <- direct_joint_data()
  fit <- suppressWarnings(suppressMessages(
    bnec(y ~ crf(x, "nec3param", by = metal), d, family = "Gamma",
         seed = 43, chains = 1, iter = 500, warmup = 300, refresh = 0)
  ))
  out <- nec(fit, posterior = TRUE)
  draws <- brms::as_draws_df(fit$fit)
  prior <- get_priors(fit)
  for (metal in fit$levels) {
    expect_equal(as.numeric(out[[metal]]),
                 draws[[paste0("b_nec_metal", metal)]])
    at <- prior[prior$coef == paste0("metal", metal), ]
    expect_setequal(paste0(at$nlpar, at$dpar), c("top", "beta", "nec", "shape"))
    expect_true(all(nzchar(at$prior)))
  }
  nd <- data.frame(metal = c("Cu", "Zn"), x = 0.25)
  pred <- brms::posterior_epred(fit, newdata = nd)
  expect_equal(unname(pred), cbind(draws$b_top_metalCu, draws$b_top_metalZn))
})

test_that("different equations use one shift, offset and dispersion model", {
  skip_unless_full_suite()
  skip_on_cran()
  d <- direct_joint_data()
  fit <- suppressWarnings(suppressMessages(bnec(
    y ~ crf(log(x), list(Cu = "nec4param", Zn = "ecxll4"), by = metal) +
      hgl(batch) + ogl(plate) + disp("power"),
    d, family = "Gamma", seed = 47, chains = 1, iter = 500, warmup = 300,
    refresh = 0
  )))
  draws <- brms::as_draws_df(fit$fit)
  effects <- brms::ranef(fit$fit, summary = FALSE)
  expect_equal(dim(effects$batch)[3], 1L)
  expect_equal(dim(effects$plate)[3], 1L)
  shift <- effects$batch[, "a", 1]
  offset <- draws$b_ogl_Intercept + effects$plate[, "p", 1]
  nd <- data.frame(metal = c("Cu", "Zn"), x = 2, batch = "a", plate = "p")
  get_par <- function(metal, par) {
    draws[[paste0("b_", par, fit$level_spec$tags[[metal]], "_Intercept")]]
  }
  # Check the equations draw by draw without assuming sampler convergence.
  threshold <- get_par("Cu", "nec") + shift
  cu <- get_par("Cu", "bot") + (get_par("Cu", "top") - get_par("Cu", "bot")) *
    exp(-exp(get_par("Cu", "beta")) * pmax(log(2) - threshold, 0))
  c50 <- get_par("Zn", "ec50") + shift
  zn <- get_par("Zn", "bot") + (get_par("Zn", "top") - get_par("Zn", "bot")) /
    (1 + exp(exp(get_par("Zn", "beta")) * (log(2) - c50)))
  curve <- cbind(cu, zn)
  pred <- brms::posterior_epred(fit, newdata = nd)
  expect_equal(unname(pred), unname(curve * exp(offset)))
  shape <- brms::posterior_epred(fit, newdata = nd, dpar = "shape")
  expected <- draws$b_c0_Intercept + draws$b_c1_Intercept *
    (log(curve) - signif(stats::median(log(d$y)), 6))
  expect_equal(unname(log(shape)), unname(expected))
  level <- joint_level_fit(fit, "Cu")
  spec <- observed_level_spec(level)
  observed <- observed_level_fit(level, spec, 1, with_ne = TRUE)
  expect_equal(as.numeric(observed$ne_posterior), as.numeric(threshold))
  expect_equal(as.numeric(ecx_asymptote(observed, "relative")),
               as.numeric(get_par("Cu", "bot") * exp(offset)))
  ne <- suppressMessages(nec(fit, posterior = TRUE, x_scale = "fitted",
                             extrapolate = TRUE))
  assigned <- observed_assignment(spec, nrow(draws))
  batch <- as.character(spec$combinations$batch[assigned])
  selected <- match(batch, dimnames(effects$batch)[[2]])
  shifts <- effects$batch[cbind(seq_len(nrow(draws)), selected, 1L)]
  expect_equal(as.numeric(ne$Cu), as.numeric(get_par("Cu", "nec") + shifts))
  expect_true(all(is.na(ne$Zn)))
})

test_that("get_priors() with a prior returns the priors of the joint fit", {
  mock_direct_sampler()
  d <- direct_joint_data()
  f <- y ~ crf(x, "nec3param", by = metal)
  own <- suppressMessages(get_priors(f, d, family = "Gamma"))
  own$prior[own$nlpar == "top" & own$coef == "metalCu"] <- "gamma(2, 1)"
  inspected <- suppressMessages(get_priors(f, d, family = "Gamma",
                                           prior = own))
  fit <- suppressMessages(bnec(f, d, family = "Gamma", prior = own,
                               chains = 2, seed = 37, resolution = 60,
                               sig_val = 0.05, x_range = c(0.25, 10)))
  expect_equal(inspected$prior, get_priors(fit)$prior)
  expect_identical(
    inspected$prior[inspected$nlpar == "top" & inspected$coef == "metalCu"],
    "gamma(2, 1)"
  )
})
