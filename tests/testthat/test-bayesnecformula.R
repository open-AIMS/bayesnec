test_that("bayesnecformula is agnostic with respect to the formula structure", {
  expect_identical(bayesnecformula(y ~ crf(x, "nec3param")),
                   bnf(y ~ crf(x, "nec3param")))
  expect_s3_class(bnf(log(y) | trials(tr) ~ crf(sqrt(x), "nec3param")),
                  "bayesnecformula")
  expect_s3_class(bnf(log(y) | trials(tr) ~ crf(sqrt(x), "nec3param")),
                  "formula")
  expect_s3_class(bnf(y ~ x), "formula")
  expect_s3_class(bnf(y ~ x), "bayesnecformula")
  expect_s3_class(bnf(0 ~ x), "bayesnecformula")
  expect_s3_class(bnf("0 ~ x"), "bayesnecformula")
  expect_s3_class(bnf(y ~ crf(scale(x, scale = TRUE), "nec3param")),
                  "bayesnecformula")
})

test_that("bayesnecformula is equivalent to bnf", {
  expect_identical(bayesnecformula(y ~ crf(x, "nec3param")),
                   bnf(y ~ crf(x, "nec3param")))
  expect_identical(bayesnecformula(y ~ crf(x, "nec3param")),
                   bnf('y ~ crf(x, "nec3param")'), ignore_formula_env = TRUE)
})


# A group-level deviation reaches the brms formula.

ogl_fixture <- function() {
  set.seed(1)
  d <- data.frame(x = rep(c(1, 5, 20, 100), each = 8),
                  g = rep(letters[1:4], 8))
  d$y <- pmin(pmax(stats::rnorm(32, 0.9 - 0.8 * (d$x > 5), 0.05), 0.01), 0.99)
  d
}

test_that("a constrained mean gets the deviation multiplicatively (#257)", {
  d <- ogl_fixture()
  f <- bnf(y ~ crf(x, model = "nec3param") + ogl(g))
  bdat <- model.frame(f, data = d, run_par_checks = TRUE)
  bfm <- wrangle_model_formula("nec3param", f, bdat, validate_family("Beta"))
  rhs_txt <- deparse1(bfm$formula[[3]])
  # The curve becomes an intermediate and the deviation multiplies it.
  expect_match(rhs_txt, "bnecmu", fixed = TRUE)
  expect_match(rhs_txt, "exp(ogl)", fixed = TRUE)
  expect_true("bnecmu" %in% names(bfm$pforms))
  # The intermediate is a transformation, not a parameter, so it carries the
  # nl flag brms uses to tell those apart. Without it brms would demand a
  # prior for it and the fit would not build.
  expect_true(isTRUE(attr(bfm$pforms$bnecmu, "nl")))
  # The curve itself is unchanged, just relocated.
  expect_match(deparse1(bfm$pforms$bnecmu[[3]]), "top", fixed = TRUE)
  expect_match(deparse1(bfm$pforms$bnecmu[[3]]), "nec", fixed = TRUE)
  # And the additive form is gone.
  expect_false(grepl("ogl + top", rhs_txt, fixed = TRUE))
})

test_that("an unconstrained mean keeps the additive offset (#257)", {
  # Gaussian has an unconstrained mean, so it keeps the additive deviation.
  d <- ogl_fixture()
  f <- bnf(y ~ crf(x, model = "nec3param") + ogl(g))
  bdat <- model.frame(f, data = d, run_par_checks = TRUE)
  bfm <- wrangle_model_formula("nec3param", f, bdat,
                               validate_family("gaussian"))
  rhs_txt <- deparse1(bfm$formula[[3]])
  expect_match(rhs_txt, "ogl + ", fixed = TRUE)
  expect_false("bnecmu" %in% names(bfm$pforms))
})

test_that("an equation the transform is undefined for keeps the offset", {
  # neclin is unbounded below, so log and logit of its mean are both NaN. This
  # is a blocker rather than a caveat, and the equation keeps the additive
  # offset permanently.
  d <- ogl_fixture()
  f <- bnf(y ~ crf(x, model = "neclin") + ogl(g))
  bdat <- model.frame(f, data = d, run_par_checks = TRUE)
  bfm <- wrangle_model_formula("neclin", f, bdat, validate_family("Beta"))
  expect_match(deparse1(bfm$formula[[3]]), "ogl + ", fixed = TRUE)
  expect_false("bnecmu" %in% names(bfm$pforms))
})

test_that("the transformed model is the current model at zero deviation", {
  # The claim that top, bot, nec and beta keep their meanings rests on this:
  # the deviation is zero-centred and m * exp(0) is m. Evaluated on the two
  # generated expressions rather than argued.
  d <- ogl_fixture()
  f <- bnf(y ~ crf(x, model = "nec3param") + ogl(g))
  bdat <- model.frame(f, data = d, run_par_checks = TRUE)
  tr <- wrangle_model_formula("nec3param", f, bdat, validate_family("Beta"))
  ad <- wrangle_model_formula("nec3param", f, bdat, validate_family("gaussian"))
  env <- list(top = 0.9, beta = -1.2, nec = 5, ogl = 0, x = c(1, 5, 20, 100))
  env$bnecmu <- eval(tr$pforms$bnecmu[[3]], env)
  expect_equal(eval(tr$formula[[3]], env), env$bnecmu)
  expect_equal(eval(ad$formula[[3]], env), env$bnecmu)
})


# Resolve symbols where the formula was written.

# Use function-local bindings: top-level testthat environments can reach
# the global environment and conceal loss of the formula environment.

test_that("a model set held in a variable resolves from inside a function", {
  fit_set <- function() {
    eqs <- c("nec3param", "ecxll3")
    get_model_from_formula(bnf(y ~ crf(x, eqs)))
  }
  expect_identical(fit_set(), c("nec3param", "ecxll3"))
})

test_that("a model set in a variable resolves for a character formula", {
  fit_set <- function() {
    eqs <- c("nec3param", "ecxll3")
    get_model_from_formula(bnf("y ~ crf(x, eqs)"))
  }
  expect_identical(fit_set(), c("nec3param", "ecxll3"))
})

test_that("a model set resolves in an environment off the global chain", {
  # baseenv() as the parent puts the global environment nowhere on the lookup
  # chain, so this fails whenever the variable is found by falling through to
  # the global environment rather than by the formula's own environment.
  env <- new.env(parent = baseenv())
  assign("eqs", c("nec3param", "ecxll3"), envir = env)
  assign("bnf", bnf, envir = env)
  assign("get_model_from_formula", get_model_from_formula, envir = env)
  expect_identical(evalq(get_model_from_formula(bnf(y ~ crf(x, eqs))), env),
                   c("nec3param", "ecxll3"))
})

test_that("a variable model set is accepted named as well as positional", {
  fit_set <- function() {
    eqs <- "nec4param"
    get_model_from_formula(bnf(y ~ crf(x, model = eqs)))
  }
  expect_identical(fit_set(), "nec4param")
})

test_that("a literal model set is unchanged", {
  expect_identical(get_model_from_formula(bnf(y ~ crf(x, "nec3param"))),
                   "nec3param")
  expect_identical(
    get_model_from_formula(bnf(y ~ crf(x, c("nec3param", "ecxll3")))),
    c("nec3param", "ecxll3")
  )
  # A model group name still expands to its members.
  expect_true(all(c("nec3param", "nec4param") %in%
                    get_model_from_formula(bnf(y ~ crf(x, "nec")))))
})

test_that("a model set returned by models() is accepted", {
  expected <- names(models("decline", max_pars = 3))
  expect_identical(
    get_model_from_formula(bnf(y ~ crf(x, models("decline", max_pars = 3)))),
    expected
  )

  invalid_names <- models("all")[1]
  names(invalid_names) <- NA_character_
  expect_error(
    get_model_from_formula(bnf(y ~ crf(x, invalid_names))),
    "must be a character vector"
  )
})

test_that("a model set variable that does not exist is still an error", {
  fit_set <- function() {
    get_model_from_formula(bnf(y ~ crf(x, no_such_object)))
  }
  expect_error(fit_set(), "no_such_object")
})

test_that("a locally defined predictor transformation resolves on the R side", {
  # The same defect on the other half of the crf() term: the reduced formula
  # model.frame() is given lost the user's environment, so a function defined
  # in the caller was found only at the console.
  build <- function() {
    squared <- function(z) z^2
    model.frame(bnf(y ~ crf(squared(x), "nec3param")), data = nec_data)
  }
  bdat <- build()
  expect_equal(bdat[["squared(x)"]], nec_data$x^2)
})

test_that("get_priors resolves a variable model set from inside a function", {
  build <- function() {
    eqs <- "nec3param"
    get_priors(bnf(y ~ crf(x, eqs)), data = nec_data, family = gaussian())
  }
  expect_s3_class(build(), "brmsprior")
})

test_that("the brms formula is built from a locally defined transformation", {
  # Preserve the environment through both per-model formula builders after
  # model.frame(). The builders check this before brm(), without sampling.
  build <- function() {
    # square() is defined here for R's model frame and is also a Stan built-in.
    # An arbitrary R helper would still need a Stan definition at fit time.
    square <- function(z) z^2
    eqs <- "nec3param"
    f <- bnf(y ~ crf(square(x), eqs))
    single_form <- single_model_formula(f, get_model_from_formula(f))
    make_brmsformula(single_form, nec_data)
  }
  expect_s3_class(build()$nec3param, "brmsformula")
})

test_that("the hurdle component formulas keep the user's environment", {
  # A factorised hurdle fit splits one formula into two by rebuilding the
  # right-hand side from its deparsed text, which drops the environment unless
  # it is carried over.
  build <- function() {
    eqs <- c("nec3param", "ecxll3")
    get_model_from_formula(swap_response(bnf(y ~ crf(x, eqs)), "y_surv"))
  }
  expect_identical(build(), c("nec3param", "ecxll3"))
})

test_that("crf() resolves the survival equation from its formula environment", {
  build <- function() {
    growth <- "ecx4param"
    survival <- c("nec3param", "nec4param")
    f <- bnf(y ~ crf(log(x), growth, survival = survival))
    expect_identical(bayesnec:::get_model_from_formula(f), growth)
    expect_identical(bayesnec:::get_survival_from_formula(f), survival)
    expect_identical(bayesnec:::get_survival_from_formula(
      bayesnec:::swap_crf_model(f, "ecxexp")),
                     survival)
    expect_null(bayesnec:::get_survival_from_formula(
      bayesnec:::drop_crf_survival(f)))
  }
  build()
})

test_that("the fitting entry points resolve a character formula", {
  # The fitting and prior entry points pass their caller frame. Exercise
  # get_priors(), which returns a result without sampling.
  build <- function() {
    eqs <- "nec3param"
    get_priors("y ~ crf(x, eqs)", data = nec_data, family = gaussian())
  }
  expect_s3_class(build(), "brmsprior")
})

test_that("env must be an environment", {
  # environment(formula) <- NULL is legal, so an unchecked NULL would pass and
  # silently restore the global-environment-only behaviour.
  expect_error(bnf("y ~ crf(x, \"nec3param\")", env = NULL),
               "must be an environment")
  expect_error(bayesnecformula("y ~ crf(x, \"nec3param\")", env = "globalenv"),
               "must be an environment")
})

test_that("env is ignored when a formula already carries an environment", {
  f <- y ~ crf(x, "nec3param")
  out <- bnf(f, env = NULL)
  expect_s3_class(out, "bayesnecformula")
  expect_identical(environment(out), environment(f))
})

test_that("a model argument that is not character is named as the cause", {
  # The symbol now resolves in more environments than it did, so a name bound
  # to something else in the caller reaches expand_model_set(), which reported
  # "'match' requires vector arguments".
  build <- function() {
    get_model_from_formula(bnf(y ~ crf(x, models)))
  }
  expect_error(build(), "must be a character vector")
})

test_that("the model frame resolves trials() off the global chain", {
  # trials() must resolve under an installed package as well as load_all().
  # Use baseenv() as parent to exclude global and package namespace fallback;
  # load_all() exporting internals would otherwise conceal the failure.
  d <- nec_data
  d$tr <- 100L
  d$count <- as.integer(round(d$y * 20))
  env <- new.env(parent = baseenv())
  assign("d", d, envir = env)
  assign("bnf", bnf, envir = env)
  assign("model.frame", model.frame, envir = env)
  bdat <- evalq(
    model.frame(bnf(count | trials(tr) ~ crf(x, "nec3param")), data = d), env
  )
  expect_identical(bdat[["trials(tr)"]], d$tr)
})

test_that("a formula whose environment was stripped still builds", {
  # NULL and emptyenv() are the two ways an environment is stripped, and
  # emptyenv() is the worse to pass on: nothing resolves through it, base
  # included.
  f_null <- y ~ crf(x, "nec3param")
  environment(f_null) <- NULL
  expect_s3_class(model.frame(bnf(f_null), data = nec_data), "data.frame")
  f_empty <- y ~ crf(x, "nec3param")
  environment(f_empty) <- emptyenv()
  expect_s3_class(model.frame(bnf(f_empty), data = nec_data), "data.frame")
})

test_that("a knitted chunk resolves a variable model set", {
  # Knit inside a function so chunk variables belong to its frame, matching
  # the precompile workflow rather than falling back to the global environment.
  skip_if_not_installed("knitr")
  # Suppress echoed code so equation names must come from the chunk result. Also
  # reject rendered errors: knitr can include failures as text and continue.
  txt <- c("```{r echo = FALSE}", "eqs <- c(\"nec3param\", \"ecxll3\")",
           "bayesnec:::get_model_from_formula(bayesnec::bnf(y ~ crf(x, eqs)))",
           "```")
  knit_one <- function(text) {
    knitr::knit(text = text, quiet = TRUE)
  }
  out <- knit_one(txt)
  expect_match(out, "ecxll3")
  expect_false(grepl("Error", out, fixed = TRUE))
})


# ---- nested and interaction groupings inside ogl() and pgl() ----------------

# Two factors with b's levels repeated across a's, so that a term on b alone and
# a term on b within a are different groupings.
nested_fixture <- function() {
  set.seed(1)
  d <- data.frame(x = rep(c(1, 5, 20, 100), each = 12),
                  a = factor(rep(c("p", "q", "r"), 16)),
                  b = factor(rep(c("u", "v"), each = 3, length.out = 48)))
  d$y <- pmin(pmax(stats::rnorm(48, 0.9 - 0.8 * (d$x > 5), 0.05), 0.01), 0.99)
  d
}

nested_pforms <- function(f, d = nested_fixture()) {
  make_brmsformula(bnf(f), data = d, family = Beta(link = "identity"))[[1]]
}

test_that("ogl() fits a nested grouping rather than its variables", {
  # Every version up to this one reduced the argument with all.vars(), so
  # ogl(a/b) and ogl(a:b) both became (1 | a) + (1 | b) without a message.
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a/b))
  expect_identical(deparse1(bfm$pforms$ogl), "ogl ~ 1 + (1 | a) + (1 | a:b)")
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a:b))
  expect_identical(deparse1(bfm$pforms$ogl), "ogl ~ 1 + (1 | a:b)")
})

test_that("ogl(a + b) remains two separate terms", {
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a + b))
  expect_identical(deparse1(bfm$pforms$ogl), "ogl ~ 1 + (1 | a) + (1 | b)")
})

test_that("a grouping repeated across ogl() terms is fitted once", {
  # Passed to brms unexpanded, ogl(a/b) + ogl(a) is (1 | a/b) + (1 | a), which
  # brms refuses as a duplicated group-level effect.
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a/b) + ogl(a))
  expect_identical(deparse1(bfm$pforms$ogl), "ogl ~ 1 + (1 | a) + (1 | a:b)")
})

test_that("formula operators expand before repeated groupings are removed", {
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a*b) + ogl(a))
  expect_identical(deparse1(bfm$pforms$ogl),
                   "ogl ~ 1 + (1 | a) + (1 | b) + (1 | a:b)")
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a:(b + c)) +
                         ogl(a:b), transform(nested_fixture(), c = a))
  expect_identical(deparse1(bfm$pforms$ogl),
                   "ogl ~ 1 + (1 | a:b) + (1 | a:c)")
})

test_that("pgl() puts a nested grouping on every parameter", {
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + pgl(a/b))
  # top is bounded by a Beta mean, so its deviation is declared on topgl.
  for (p in c("topgl", "nec", "beta")) {
    rhs_txt <- deparse1(bfm$pforms[[p]][[3]])
    expect_match(rhs_txt, "(1 | a) + (1 | a:b)", fixed = TRUE)
    expect_false(grepl("(1 | b)", rhs_txt, fixed = TRUE))
  }
})

test_that("brms reads the expanded ogl() terms as the nested grouping", {
  d <- nested_fixture()
  bfm <- nested_pforms(y ~ crf(x, "nec3param") + ogl(a/b), d)
  gp <- as.data.frame(brms::get_prior(bfm, data = d,
                                      family = Beta(link = "identity")))
  groups <- unique(gp$group[gp$class == "sd" & gp$nlpar == "ogl" &
                              gp$group != ""])
  expect_setequal(groups, c("a", "a:b"))
})


# Equations that keep no group-level term on a variable.

test_that("an equation with no term on a grouping variable is excluded (#470)", {
  # ecxexp has neither nec nor ec50, so both terms on batch are left out of it
  # and it would be fitted as one curve pooled over the batches.
  f <- bnf(y ~ crf(x, "all") + (nec | batch) + (ec50 | batch))
  out <- group_term_exclusions(f, c("nec3param", "ecxll3", "ecxexp"))
  expect_identical(out$model, "ecxexp")
  expect_match(out$reason, "keeps no group-level term on \"batch\"",
               fixed = TRUE)
  expect_match(out$reason, "(nec | batch), (ec50 | batch)", fixed = TRUE)
})

test_that("an equation that keeps one of the terms is fitted (#470)", {
  # The partial drop stays: nec3param keeps the term on nec and ecxll3 the
  # term on ec50, so neither is excluded.
  f <- bnf(y ~ crf(x, "all") + (nec | batch) + (ec50 | batch))
  expect_identical(nrow(group_term_exclusions(f, c("nec3param", "ecxll3"))),
                   0L)
  # A term naming two parameters counts where the equation has either.
  f2 <- bnf(y ~ crf(x, "all") + (nec + ec50 | batch))
  expect_identical(group_term_exclusions(f2, c("ecxll3", "ecxexp"))$model,
                   "ecxexp")
})

test_that("an ogl() or pgl() term on the variable counts (#470)", {
  for (gl in c("ogl(g)", "pgl(g)")) {
    f <- bnf(paste0("y ~ crf(x, \"ecxexp\") + (nec | g) + ", gl))
    expect_identical(nrow(group_term_exclusions(f, "ecxexp")), 0L, info = gl)
  }
  # A term on another variable does not.
  f <- bnf(y ~ crf(x, "ecxexp") + (nec | g) + ogl(h))
  expect_identical(group_term_exclusions(f, "ecxexp")$model, "ecxexp")
})

test_that("each variable of a nested grouping is read separately (#470)", {
  # ecxll3 keeps (ec50 | a), which names a alone, so b is held only by the
  # term on nec, which it leaves out.
  f <- bnf(y ~ crf(x, "all") + (nec | a/b) + (ec50 | a))
  out <- group_term_exclusions(f, c("nec3param", "ecxll3"))
  expect_identical(out$model, "ecxll3")
  expect_match(out$reason, "on \"b\"", fixed = TRUE)
  expect_false(grepl("on \"a\"", out$reason, fixed = TRUE))
})

test_that("a formula with no (par | group) term excludes nothing (#470)", {
  f <- bnf(y ~ crf(x, "all") + ogl(g) + disp(~x))
  expect_identical(nrow(group_term_exclusions(f, c("ecxexp", "nec3param"))),
                   0L)
})

test_that("get_priors drops the equations bnec excludes for hgl() (#690)", {
  dat <- nec_data
  dat$cell <- factor(rep(letters[1:4], length.out = nrow(dat)))
  form <- y ~ crf(x, model = c("nec4param", "ecxexp", "ecxflat")) + hgl(cell)
  expect_message(
    out <- get_priors(form, data = dat, family = Beta()),
    "Dropping the model\\(s\\) ecxexp, ecxflat"
  )
  # One equation remains, so a single brmsprior is returned, not a list.
  expect_s3_class(out, "brmsprior")
  expect_setequal(out$nlpar, c("top", "bot", "beta", "nec"))
})

test_that("get_priors drops the equations bnec excludes for (par | group) (#690)", {
  dat <- nec_data
  dat$cell <- factor(rep(letters[1:4], length.out = nrow(dat)))
  form <- y ~ crf(x, model = c("nec3param", "ecxexp")) + (nec | cell)
  msgs <- character()
  out <- withCallingHandlers(
    get_priors(form, data = dat, family = Beta()),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("Dropping the model(s) ecxexp", msgs, fixed = TRUE)))
  expect_s3_class(out, "brmsprior")
  expect_setequal(out$nlpar, c("top", "beta", "nec"))
})

test_that("get_priors refuses a set hgl() empties as bnec does (#690)", {
  dat <- nec_data
  dat$cell <- factor(rep(letters[1:4], length.out = nrow(dat)))
  form <- y ~ crf(x, model = "ecxexp") + hgl(cell)
  err <- tryCatch(get_priors(form, data = dat, family = Beta()),
                  error = conditionMessage)
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("fit reached"),
    .package = "bayesnec"
  )
  bnec_err <- tryCatch(suppressMessages(bnec(form, data = dat,
                                             family = Beta())),
                       error = conditionMessage)
  expect_match(err, "No equation requested can be fitted", fixed = TRUE)
  expect_identical(err, bnec_err)
})

test_that("crf() records `by`, and the formula functions read or remove it", {
  f <- bnf(y ~ crf(log(x), c("nec3param", "ecx4param"), by = site) +
             ogl(tank))
  expect_identical(bayesnec:::get_by_from_formula(f), "site")
  expect_null(bayesnec:::get_by_from_formula(bnf(y ~ crf(x, "nec3param"))))
  stripped <- bayesnec:::strip_by_from_formula(f)
  plain <- bnf(y ~ crf(log(x), c("nec3param", "ecx4param")) + ogl(tank))
  expect_identical(deparse1(stripped), deparse1(plain))
  expect_s3_class(stripped, "bayesnecformula")
  expect_identical(environment(stripped), environment(f))
  expect_identical(names(attributes(stripped)), names(attributes(f)))
  expect_null(bayesnec:::get_by_from_formula(stripped))
})

test_that("`by` must be a bare name of a categorical column", {
  d <- data.frame(x = rep(1:5, 4), y = seq(0.9, 0.1, length.out = 20),
                  site = rep(c("a", "b"), each = 10), num = rep(1:2, 10))
  for (f in list(y ~ crf(x, "nec3param", by = "site"),
                 y ~ crf(x, "nec3param", by = interaction(site, num)))) {
    expect_error(check_formula(bnf(f), d), "must be a bare column name")
  }
  expect_error(check_formula(bnf(y ~ crf(x, "nec3param", by = num)), d),
               "is numeric")
  expect_error(check_formula(bnf(y ~ crf(x, "nec3param", by = nope)), d),
               "is not a column of `data`")
  f <- bnf(y ~ crf(x, "nec3param", by = site))
  expect_identical(check_formula(f, d), f)
  expect_false("site" %in% names(model.frame(f, d)))
})

test_that("a formula with `by` is refused where one model is built", {
  d <- data.frame(x = rep(1:5, 4), y = seq(0.9, 0.1, length.out = 20),
                  site = rep(c("a", "b"), each = 10))
  f <- y ~ crf(x, "nec3param", by = site)
  expect_error(make_brmsformula(f, data = d), "`by`", fixed = TRUE)
  expect_error(get_priors(f, data = d), "`by`", fixed = TRUE)
  expect_error(get_priors(bnf(f), data = d), "`by`", fixed = TRUE)
})

test_that("bnec() refuses `by` without factorise, naming both routes", {
  d <- data.frame(x = rep(1:5, 4), y = seq(0.9, 0.1, length.out = 20),
                  site = rep(c("a", "b"), each = 10), tank = rep(1:4, 5))
  err <- expect_error(bnec(y ~ crf(x, "nec3param", by = site), data = d))
  expect_match(conditionMessage(err), "factorise = TRUE", fixed = TRUE)
  expect_match(conditionMessage(err), "refit_joint()", fixed = TRUE)
  # A term on the `by` column has nothing to estimate within a level.
  for (f in list(y ~ crf(x, "nec3param", by = site) + ogl(site),
                 y ~ crf(x, "nec3param", by = site) + (nec | site),
                 y ~ crf(x, "nec3param", by = site) + disp(~site))) {
    expect_error(bnec(f, data = d, factorise = TRUE),
                 "the `by` column of crf()", fixed = TRUE)
  }
})

test_that("bnec() refuses the arguments of the removed functions", {
  d <- data.frame(x = rep(1:5, 4), y = seq(0.9, 0.1, length.out = 20),
                  site = rep(c("a", "b"), each = 10))
  expect_error(bnec(y ~ crf(x, "nec3param"), data = d, group_var = "site"),
               "by = site", fixed = TRUE)
  expect_error(bnec(y ~ crf(x, "nec3param"), data = d, group = "site"),
               "has no `group_var` argument", fixed = TRUE)
  expect_error(bnec(y ~ crf(x, "nec3param"), data = d,
                    family_growth = Gamma()),
               "family = hurdle_gamma(), factorise = TRUE", fixed = TRUE)
  expect_error(bnec(y ~ crf(x, "nec3param"), data = d, factorise = "yes"),
               "factorise")
})
