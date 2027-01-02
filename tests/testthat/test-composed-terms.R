composed_term_data <- function() {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  d$batch <- factor(rep(letters[1:4], length.out = nrow(d)))
  d$plate <- factor(rep(letters[1:5], length.out = nrow(d)))
  d
}

test_that("an explicit term and a horizontal shift have different targets", {
  family <- validate_family("beta")
  check <- function(f, a = "nec3param", b = "ecxll5") {
    check_joint_terms(bnf(f), c(a = a, b = b), family)
  }
  f <- y ~ crf(x, "nec3param") + hgl(batch)
  expect_identical(check(f), list(nec = c(a = "nec", b = "ec50")))
  expect_identical(check(f, "ecxll5", "nec3param"),
                   list(ec50 = c(a = "ec50", b = "nec")))
  expect_error(make_brmsformula(
    y ~ crf(x, "ecxflat", by = site) + hgl(batch) + ogl(batch),
    composed_term_data(), family = "beta"), "hgl.*ecxflat")
  expect_error(check(f, b = "ecxflat"), 'hgl.*"b".*ecxflat')
  expect_error(check(y ~ crf(x, "nec3param") + pgl(batch)), "pgl")
  expect_error(check(y ~ crf(x, "nec3param") + ogl(batch), b = "nechorme"),
               "offset scale.*nechorme")
  explicit <- y ~ crf(x, "ecxll4") + (ec50 | batch)
  expect_error(check(explicit), 'ec50.*"a".*nec3param')
  expect_identical(check(explicit, "ecxll4"),
                   list(ec50 = c(a = "ec50", b = "ec50")))
  beta <- y ~ crf(x, "nec3param") + (beta | batch)
  expect_error(check(beta), "beta.*different meanings")
  expect_identical(check(beta, b = "nec4param"),
                   list(beta = c(a = "beta", b = "beta")))
  expect_false(compatible_deviation("slope", c("neclin", "nechorme")))
})

test_that("a shared deviation enters both equations and the variance function", {
  d <- composed_term_data()
  f <- y ~ crf(x, list(a = "nec3param", b = "ecxll5"), by = site) +
    hgl(batch) + (top | batch) + ogl(plate) + disp("power")
  set.seed(811)
  before <- .Random.seed
  bf <- suppressMessages(make_brmsformula(f, d, family = "beta"))
  p <- suppressMessages(get_priors(f, d, family = "beta"))
  expect_identical(.Random.seed, before)
  expect_setequal(p$nlpar[p$class == "sd"], c("nec", "topgl", "ogl"))
  code <- brms::make_stancode(bf$joint, attr(bf, "data"),
                              family = attr(bf, "family"), prior = p)
  expect_match(code, "nlp_necaLv1[n] + nlp_nec[n]", fixed = TRUE)
  expect_match(code, "nlp_ec50bLv2[n] + nlp_nec[n]", fixed = TRUE)
  expect_false(grepl("b_nec;", code, fixed = TRUE))
  for (term in c("topaLv1", "topbLv2")) {
    expect_match(code, paste0("nlp_", term, "[n] * exp(nlp_topgl[n])"),
                 fixed = TRUE)
  }
  expect_match(code, "nlp_bnecmu[n] * exp(nlp_ogl[n])", fixed = TRUE)
  expect_match(code, "log((nlp_bnecmu[n]))", fixed = TRUE)
  expect_false("ogl" %in% all.vars(bf$joint$pforms$phi))
})

test_that("an additive offset is excluded from both dispersion formulas", {
  d <- composed_term_data()
  m <- list(a = "ecxll4", b = "ecxll5")
  for (f in list(
    y ~ crf(x, m, by = site) + (ec50 | batch) + ogl(plate) + disp(~x),
    y ~ crf(x, m, by = site) + (ec50 | batch) + ogl(plate) + disp("loglinear")
  )) {
    bf <- suppressMessages(make_brmsformula(f, d, family = "gaussian"))
    p <- suppressMessages(get_priors(f, d, family = "gaussian"))
    expect_true("ogl" %in% all.vars(bf$joint$formula))
    sigma <- all.vars(bf$joint$pforms$sigma)
    expect_false("ogl" %in% sigma)
    code <- brms::make_stancode(bf$joint, attr(bf, "data"),
                                family = attr(bf, "family"), prior = p)
    if ("c1" %in% sigma) {
      expect_true(all(c("bnecec50aLv1", "bnecec50bLv2") %in% sigma))
    } else {
      expect_setequal(sigma, c("sigma", "x"))
      expect_match(code, "b_sigma")
    }
  }
})

test_that("tagged priors and dispersion bounds determine the initial values", {
  d <- composed_term_data()
  f <- y ~ crf(x, list(a = "nec3param", b = "ecxll5"), by = site) +
    (top | batch) + disp("power")
  local_mocked_bindings(
    brm = function(formula, data, family, prior, init, ...) {
      structure(list(formula = formula, data = data, family = family,
                     prior = prior, init = init), class = "brmsfit")
    },
    are_chains_correct = function(...) TRUE, .package = "bayesnec"
  )
  fit <- function(prior) suppressMessages(suppressWarnings(
    bnec(f, d, family = "beta", prior = prior, chains = 2, seed = 23)
  ))
  expect_error(fit(brms::prior(normal(1, 1), nlpar = "top")),
               "tagged curve priors")
  expect_error(fit(brms::prior(normal(0.8, 0.05), nlpar = "topbLv2")),
               "do not bound")
  p <- brms::prior(normal(0.85, 0.01), nlpar = "topbLv2", lb = 0.8, ub = 0.9) +
    brms::prior(constant(0.85), nlpar = "topaLv1", lb = 0, ub = 1) +
    brms::prior(constant(0), nlpar = "c1")
  x <- fit(p)
  expect_identical(x$init, fit(p)$init)
  for (chain in x$init) {
    expect_true(chain$b_topbLv2 > 0.8 && chain$b_topbLv2 < 0.9)
    expect_false("b_topaLv1" %in% names(chain))
    expect_true("b_c0" %in% names(chain))
    expect_false("b_c1" %in% names(chain))
    expect_true(all(chain$z_1 == 0))
  }
  f <- y ~ crf(x, "nec3param", by = site) + (top | batch)
  x <- fit(brms::prior(constant(0.85), nlpar = "top", coef = "sitea"))
  for (chain in x$init) {
    expect_false("b_top" %in% names(chain))
    expect_true(chain$par_b_top_2 > 0 && chain$par_b_top_2 < 1)
  }
})

test_that("curve and dispersion priors use brms names for punctuated levels", {
  d <- composed_term_data()
  levels(d$site) <- c("A / B", "C-D")
  models <- list("A / B" = "nec3param", "C-D" = "ecxll5")
  for (f in list(y ~ crf(x, "nec3param", by = site),
                 y ~ crf(x, models, by = site))) {
    bf <- suppressMessages(make_brmsformula(f, d, family = "beta"))
    p <- suppressMessages(get_priors(f, d, family = "beta"))
    expect_silent(brms::make_stancode(bf$joint, attr(bf, "data"),
                                        family = attr(bf, "family"), prior = p))
  }
})

test_that("the direct fit starts in the predictor range for each level", {
  d <- composed_term_data()
  b <- d$site == "b"
  d$x[b] <- d$x[b] + 20
  family <- validate_family("beta")
  spec <- list(group_var = "site", groups = d$site, levels = levels(d$site),
               models = list(a = "nec3param", b = "nec3param"),
               nlpars = names(bf_nec3param[[2]]), direct = TRUE, disp = TRUE)
  args <- add_level_defaults(list(chains = 2, seed = 542), spec, family, d$y,
                             predictor = d$x)
  for (chain in args$init) {
    expect_true(chain$b_nec[1] < max(d$x[!b]))
    expect_true(chain$b_nec[2] > min(d$x[b]))
    expect_false(identical(chain$b_top[1], chain$b_top[2]))
  }
})

test_that("ranking prior starts retains the closest valid curves", {
  d <- nec_data[order(nec_data$y), ]
  for (family in list(validate_family("Gamma"), gaussian())) {
    p <- define_prior("nec3param", family, d$x, d$y)
    starts <- function(rank) make_good_inits(
      "nec3param", d$x, d$y, family = family, priors = p,
      chains = 2, seed = 353, rank_starts = rank
    )
    original <- starts(FALSE)
    ranked <- starts(TRUE)
    expect_identical(ranked, starts(TRUE))
    loss <- if (family$family == "Gamma") stats::Gamma()$dev.resids else
      stats::gaussian()$dev.resids
    score <- function(inits) vapply(inits, function(init) {
      mu <- do.call(pred_nec3param, c(lapply(init, as.numeric), list(x = d$x)))
      sum(loss(d$y, mu, 1))
    }, numeric(1))
    expect_true(all(score(ranked) <= sort(score(original))))
    expect_lt(sum(score(ranked)), sum(score(original)))
  }
})
