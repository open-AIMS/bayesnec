test_that("prior validation retains the supported default and list paths", {
  supplied <- brms::prior_string("beta(5, 1)", nlpar = "top")
  expect_null(validate_priors(NULL, "nec3param"))
  expect_identical(validate_priors(supplied, "nec3param"), supplied)
  expect_identical(validate_priors(list(nec3param = supplied), "nec3param"),
                   supplied)
  expect_message(
    expect_null(validate_priors(list(nec4param = supplied), "nec3param")),
    "Using bayesnec default priors"
  )
})

test_that("duplicate model names cannot silently discard a prior", {
  first <- brms::prior_string("beta(5, 1)", nlpar = "top")
  second <- brms::prior_string("beta(5, 2)", nlpar = "top")
  duplicate <- list(nec3param = first, nec3param = second)
  expect_error(validate_priors(duplicate, "nec3param"),
               "duplicate model name `nec3param`")
})

test_that("an omitted equation uses the reported prior settings", {
  form <- y ~ crf(x, c("nec4param", "ecx4param"))
  supplied <- get_priors(y ~ crf(x, "nec4param"), data = nec_data)
  expected <- get_priors(y ~ crf(x, "ecx4param"), data = nec_data,
                         prior_type = "regularizing", asymptote_observed = FALSE)
  expect_message(
    out <- get_priors(form, data = nec_data, prior = list(nec4param = supplied),
                      prior_type = "regularizing", asymptote_observed = FALSE),
    'prior_type = "regularizing" and asymptote_observed = FALSE', fixed = TRUE
  )
  expect_identical(out$ecx4param, expected)
  expect_identical(out$nec4param, supplied)
})

test_that("missing survival priors are named in both inspection and fitting", {
  dat <- nec_data
  dat$y[dat$x > 2.5] <- 0
  form <- y ~ crf(x, "nec3param", survival = "ecx4param")
  supplied <- get_priors(y ~ crf(x, "nec3param"), data = nec_data)
  local_mocked_bindings(
    define_prior = function(...) stop("no defaults"),
    .package = "bayesnec"
  )
  for (fam in c("hurdle_gamma", "zero_inflated_beta")) {
    prefix <- if (fam == "hurdle_gamma") "hu" else "zi"
    expected <- paste0(prefix, c("top", "bot", "beta", "ec50"), collapse = ", ")
    inspected <- collect_warnings(get_priors(
      form, data = dat, family = fam, prior = supplied
    ))
    prepared <- collect_warnings(add_brm_defaults(
      list(prior = supplied, init = "random"), "nec3param",
      validate_family(fam), dat$x, dat$y, FALSE, NULL,
      model_survival = "ecx4param"
    ))
    expect_length(inspected$warnings, 1L)
    expect_match(inspected$warnings, paste("sets no prior for", expected))
    expect_identical(prepared$warnings, inspected$warnings)
    expect_identical(inspected$value, supplied)
    expect_identical(prepared$value$prior, supplied)
  }
})

test_that("the fallback names missing variance and offset coefficients", {
  d <- nec_data
  d$tank <- rep(letters[1:4], length.out = nrow(d))
  supplied <- get_priors(y ~ crf(x, "nec4param"), d, family = "Gamma")
  local_mocked_bindings(
    define_prior = function(...) stop("no defaults"),
    .package = "bayesnec"
  )
  expect_warning(
    out <- get_priors(y ~ crf(x, "nec4param") + ogl(tank) + disp("power"),
                      d, family = "Gamma", prior = supplied),
    "sets no prior for c0, c1, ogl.", fixed = TRUE
  )
  expect_identical(out, supplied)
})

test_that("a missing prior uses defaults and a partial prior is filled", {
  x <- nec_data$x
  y <- nec_data$y
  family <- validate_family("Beta")
  defaults <- suppressMessages(add_brm_defaults(
    list(prior = NULL, init = "random"), "nec3param", family, x, y,
    skip_check = FALSE, custom_name = NULL
  ))$prior
  expect_s3_class(defaults, "brmsprior")
  partial <- brms::prior_string("beta(5, 1)", nlpar = "top")
  expect_warning(
    filled <- suppressMessages(add_brm_defaults(
      list(prior = partial, init = "random"), "nec3param", family, x, y,
      skip_check = FALSE, custom_name = NULL,
      prior_type = "regularizing", asymptote_observed = FALSE
    ))$prior,
    'prior_type = "regularizing" and asymptote_observed = FALSE', fixed = TRUE
  )
  expect_true(any(filled$nlpar == "top" & filled$prior == "beta(5, 1)"))
  expect_true(nrow(filled) > nrow(partial))
})

test_that("a non-positive scale, shape or rate is refused and named", {
  for (text in c("normal(10, -1)", "normal(10, 0)")) {
    bad <- brms::prior_string(text, nlpar = "top")
    expect_error(check_prior_input(bad),
                 paste0("The prior \"", text, "\" supplied for \"top\" has a",
                        " scale of"), fixed = TRUE)
    expect_error(
      check_prior_input(list(nec3param = bad)),
      paste0("supplied for \"top\" in model nec3param"), fixed = TRUE
    )
  }
  expect_error(check_prior_input(brms::prior_string("gamma(0, 2)",
                                                    class = "shape")),
               "for class = \"shape\" has a shape of 0", fixed = TRUE)
  expect_error(check_prior_input(brms::prior_string("beta(5, -0.5)",
                                                    nlpar = "bot")),
               "second shape of -0.5", fixed = TRUE)
  expect_error(
    check_prior_input(brms::prior_string("student_t(0, 0, 1)", class = "sd",
                                         nlpar = "top", group = "plate")),
    paste("class = \"sd\", group = \"plate\", nlpar = \"top\" has a degrees",
          "of freedom of 0"),
    fixed = TRUE
  )
  expect_error(check_prior_input(brms::prior_string("normal(0, 1 - 2)",
                                                    nlpar = "top")),
               "scale of -1", fixed = TRUE)
  expect_error(check_prior_input(brms::prior_string("exponential(NA)",
                                                    class = "sigma")),
               "rate of NA", fixed = TRUE)
})

test_that("valid priors and priors the check cannot read are left to brms", {
  ok <- brms::prior_string("normal(10, 1)", nlpar = "top") +
    brms::prior_string("gamma(2, 0.5)", nlpar = "beta") +
    brms::prior_string("beta(1, 5e-1)", nlpar = "bot") +
    brms::prior_string("student_t(3, 0, 2.5)", class = "sigma")
  expect_null(check_prior_input(ok))
  expect_null(check_prior_input(list(nec3param = ok, nec4param = ok)))
  # A Stan variable, an unknown distribution, a missing argument and text
  # that does not parse are not checked.
  unread <- brms::prior_string("normal(0, my_sd)", nlpar = "top") +
    brms::prior_string("uniform(-1, my_upper)", nlpar = "bot") +
    brms::prior_string("normal(0)", nlpar = "beta") +
    brms::prior_string("lkj(0)", class = "cor") +
    brms::prior_string("", class = "b", nlpar = "nec", lb = 0)
  expect_null(check_prior_input(unread))
  expect_error(check_prior_input(brms::prior_string("uniform(-1, -2)",
                                                     nlpar = "bot")),
               "finite, increasing limits")
})

test_that("uniform limits use the arithmetic Stan will receive", {
  expect_error(check_prior_input(brms::prior_string("uniform(1/2, 1)",
                                                    nlpar = "top")),
               "integer division.*0.5.*prior_string")
  expect_null(check_prior_input(brms::prior(uniform(0.5, 1), nlpar = "top")))
  expect_null(check_prior_input(brms::prior_string("uniform(1.0/2.0, 1)",
                                                   nlpar = "top")))
})

test_that("bnec() refuses a non-positive scale before any model is fitted", {
  bad <- brms::prior_string("normal(10, -1)", nlpar = "top")
  expect_error(
    bnec(y ~ crf(x, model = "nec4param"), data = nec_data, prior = bad),
    "The prior \"normal(10, -1)\" supplied for \"top\" has a scale of -1",
    fixed = TRUE
  )
  good <- brms::prior_string("normal(10, 1)", nlpar = "top")
  zero <- brms::prior_string("normal(10, 0)", nlpar = "top")
  expect_error(
    bnec(y ~ crf(x, model = c("nec4param", "ecx4param")), data = nec_data,
         prior = list(nec4param = good, ecx4param = zero)),
    "\"top\" in model ecx4param has a scale of 0",
    fixed = TRUE
  )
})
