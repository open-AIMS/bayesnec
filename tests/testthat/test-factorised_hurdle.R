skip_unless_full_suite()

test_that("hurdle_response_var accepts a plain response", {
  expect_equal(
    bayesnec:::hurdle_response_var(bnf(y ~ crf(x, "nec3param"))), "y"
  )
})

test_that("hurdle_response_var rejects a transformed response", {
  # A transformed response makes the zero-as-death convention ambiguous:
  # log(0) is not a death, it is -Inf.
  expect_error(
    bayesnec:::hurdle_response_var(bnf(log(y) ~ crf(x, "nec3param"))),
    "plain, untransformed response"
  )
  expect_error(
    bayesnec:::hurdle_response_var(bnf(sqrt(y) ~ crf(x, "nec3param"))),
    "plain, untransformed response"
  )
})

test_that("hurdle_response_var reads the response past an aterm", {
  # A factorised hurdle fit needs a bare *response*, not a bare left-hand side:
  # an aterm alongside it does not make the zero-as-death convention
  # ambiguous.
  expect_equal(
    bayesnec:::hurdle_response_var(bnf(y | cens(cens) ~ crf(x, "nec3param"))),
    "y"
  )
  expect_equal(
    bayesnec:::hurdle_response_var(
      bnf(y | cens(cens, ub) ~ crf(x, "nec3param"))
    ),
    "y"
  )
  expect_equal(
    bayesnec:::hurdle_response_var(
      bnf(y | trials(n) + cens(cens) ~ crf(x, "nec3param"))
    ),
    "y"
  )
  # A transformed response is still rejected, and the message names the
  # response rather than the whole left-hand side.
  expect_error(
    bayesnec:::hurdle_response_var(bnf(log(y) | cens(cens) ~ crf(x, "n"))),
    "You supplied \"log\\(y\\)\""
  )
})

test_that("check_hurdle_aterms accepts cens and rejects everything else", {
  expect_length(
    bayesnec:::check_hurdle_aterms(bnf(y ~ crf(x, "nec3param"))), 0
  )
  expect_named(
    bayesnec:::check_hurdle_aterms(bnf(y | cens(cens) ~ crf(x, "nec3param"))),
    "cens"
  )
  expect_named(
    bayesnec:::check_hurdle_aterms(
      bnf(y | cens(cens, ub) ~ crf(x, "nec3param"))
    ),
    "cens"
  )
  # Each rejected aterm is named, with the reason it cannot apply.
  expect_error(
    bayesnec:::check_hurdle_aterms(bnf(y | weights(w) ~ crf(x, "nec3param"))),
    "\"weights\\(\\)\".*modelling decision"
  )
  expect_error(
    bayesnec:::check_hurdle_aterms(bnf(y | trials(n) ~ crf(x, "nec3param"))),
    "\"trials\\(\\)\".*Bernoulli trial per individual"
  )
  # An unrecognised aterm still gets named rather than falling through.
  expect_error(
    bayesnec:::check_hurdle_aterms(bnf(y | se(sigma) ~ crf(x, "nec3param"))),
    "\"se\\(\\)\""
  ) |>
    suppressMessages()
  # Rejected alongside an accepted one.
  expect_error(
    bayesnec:::check_hurdle_aterms(
      bnf(y | cens(cens) + weights(w) ~ crf(x, "nec3param"))
    ),
    "\"weights\\(\\)\""
  )
  # A namespace-qualified aterm is the same aterm. The rest of the package
  # matches on the bare name, so accepting brms::cens() keeps the factorised
  # hurdle fit in step with what bnec() already takes.
  expect_named(
    bayesnec:::check_hurdle_aterms(
      bnf(y | brms::cens(cens) ~ crf(x, "nec3param"))
    ),
    "cens"
  )
  expect_error(
    bayesnec:::check_hurdle_aterms(
      bnf(y | brms::weights(w) ~ crf(x, "nec3param"))
    ),
    "\"weights\\(\\)\".*modelling decision"
  )
})

test_that("check_hurdle_cens separates structural from censored zeros", {
  dat <- data.frame(x = rep(1:4, each = 5), y = c(rep(2, 15), rep(0, 5)))
  dat$cens <- "none"
  aterms <- bayesnec:::check_hurdle_aterms(
    bnf(y | cens(cens) ~ crf(x, "nec3param"))
  )
  # A left-censored survivor is fine: it is an observation of the growth
  # component, known only to lie at or below a bound.
  ok <- dat
  ok$y[1:2] <- 0.05
  ok$cens[1:2] <- "left"
  expect_null(bayesnec:::check_hurdle_cens(aterms, ok, ok$y, "y"))
  # A row that is both zero and censored is refused: it claims to be both kinds
  # of zero at once, which is what the hurdle exists to tell apart.
  bad <- dat
  bad$cens[bad$y == 0][1:2] <- "left"
  expect_error(
    bayesnec:::check_hurdle_cens(aterms, bad, bad$y, "y"),
    "zero and also carry a censoring code"
  )
  # A recycled literal declares every row censored, zeros included.
  lit <- bayesnec:::check_hurdle_aterms(
    bnf(y | cens("left") ~ crf(x, "nec3param"))
  )
  expect_error(
    bayesnec:::check_hurdle_cens(lit, dat, dat$y, "y"),
    "zero and also carry a censoring code"
  )
  # No cens() term at all is a no-op.
  expect_null(
    bayesnec:::check_hurdle_cens(list(), dat, dat$y, "y")
  )
  # An empty cens() has no indicator to check against, and should say so
  # rather than fall over indexing an empty argument list.
  empty <- bayesnec:::check_hurdle_aterms(
    bnf(y | cens() ~ crf(x, "nec3param"))
  )
  expect_error(
    bayesnec:::check_hurdle_cens(empty, dat, dat$y, "y"),
    "cens\\(\\) was supplied with no arguments"
  )
})

test_that("a factorised hurdle fit rejects a censored structural zero", {
  dat <- data.frame(x = rep(1:4, each = 5), y = c(rep(2, 15), rep(0, 5)),
                    cens = "none")
  dat$cens[dat$y == 0][1] <- "left"
  expect_error(
    bnec(y | cens(cens) ~ crf(x, "nec3param"), data = dat, factorise = TRUE),
    "zero and also carry a censoring code"
  )
  expect_error(
    bnec(y | weights(x) ~ crf(x, "nec3param"), data = dat, factorise = TRUE),
    "only the cens\\(\\) aterm"
  )
})

test_that("a factorised hurdle fit refuses a binomial family before fitting (#459)", {
  # Neither has a two-block form. Left to the growth fit, the call announced
  # the growth component and then asked for a trials() term.
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = as.integer(c(rep(3, 15), rep(0, 5))))
  for (fam in list(binomial(), "beta_binomial")) {
    msgs <- testthat::capture_messages(
      err <- expect_error(
        bnec(y ~ crf(x, "nec3param"), data = dat, family = fam,
             factorise = TRUE),
        "(beta_)?binomial has one block"
      )
    )
    expect_false(any(grepl("Fitting the growth component", msgs)))
  }
})

test_that("a factorised hurdle fit validates the full predictor before either fit (#317)", {
  dat <- data.frame(x = c(1, 2, -1, -2), y = c(2, 1, 0, 0))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit should not start")
    },
    .package = "bayesnec"
  )

  expect_error(
    bnec_unmocked(y ~ crf(x, "nec3param"), data = dat,
                  predictor_scale = "concentration", factorise = TRUE),
    "requires a non-negative predictor"
  )
  expect_equal(calls, 0L)
})

test_that("a factorised hurdle fit passes a prior with x_control to the component fits", {
  set.seed(1)
  x <- rep(c(0.1, 0.5, 1, 2, 4, 8), each = 4)
  dat <- data.frame(x = x, y = exp(1 - 0.3 * x + stats::rnorm(24, 0, 0.2)))
  dat$y[x == 8][1:2] <- 0
  local_mocked_bindings(
    bnec = function(...) stop("reached the component fit"),
    .package = "bayesnec"
  )
  # A prior is not read as prior_type, which would stop before either fit.
  expect_error(suppressMessages(bnec_unmocked(
    y ~ crf(x, "nec3param"), data = dat, prior = list(), x_control = 0.5,
    factorise = TRUE
  )), "reached the component fit")
})

test_that("a factorised hurdle fit expands hgl() in both components", {
  dat <- nec_data
  dat$y[dat$x == max(dat$x)] <- 0
  dat$tank <- factor(rep(c("a", "b"), length.out = nrow(dat)))
  calls <- list()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      calls[[length(calls) + 1L]] <<- list(formula = formula, data = data,
                                         family = family)
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  for (survival in c("nec3param", "ecx4param")) {
    calls <- list()
    f <- bnf(paste0('y ~ crf(x, "nec3param", survival = "',
                    survival, '") + hgl(tank)'))
    suppressMessages(bnec_unmocked(f, data = dat, family = zero_inflated_beta(),
                                   factorise = TRUE))
    expect_length(calls, 2L)
    growth <- make_brmsformula(calls[[1]]$formula, calls[[1]]$data,
                               family = calls[[1]]$family)[[1]]
    survival_bf <- make_brmsformula(calls[[2]]$formula, calls[[2]]$data,
                                    family = calls[[2]]$family)[[1]]
    expect_match(deparse1(growth$pforms$nec), "(1 | tank)", fixed = TRUE)
    par <- if (survival == "nec3param") "nec" else "ec50"
    expect_match(deparse1(survival_bf$pforms[[par]]),
                 "(1 | tank)", fixed = TRUE)
  }
})

test_that("a factorised hurdle fit refuses a component with no equation left (#470)", {
  # Each component's bnec() call excludes such an equation. A survival set
  # with none left would otherwise be refused only after the growth component
  # had been fitted.
  dat <- data.frame(x = rep(1:4, each = 6),
                    y = c(seq(1, 3, length.out = 18), rep(0, 6)),
                    tank = rep(c("a", "b", "c"), 8))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  expect_error(
    suppressMessages(bnec_unmocked(y ~ crf(x, "nec3param",
                                           survival = "ecxexp") +
                                   (nec | tank), data = dat, factorise = TRUE)),
    "ecxexp keeps no group-level term on \"tank\"", fixed = TRUE
  )
  expect_identical(calls, 0L)
})

test_that("hurdle preflight checks the survival set after family exclusions (#470)", {
  # Bernoulli drops neclin, which has nec. The remaining ecxexp has no nec,
  # so the survival component must be refused before the growth fit starts.
  # Gamma drops neclin as well, so the growth component fits nec3param.
  dat <- data.frame(x = rep(1:4, each = 6),
                    y = c(seq(1, 3, length.out = 18), rep(0, 6)),
                    tank = rep(c("a", "b", "c"), 8))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit should not start")
    },
    .package = "bayesnec"
  )
  expect_error(
    suppressMessages(bnec_unmocked(
      y ~ crf(x, "nec3param", survival = c("neclin", "ecxexp")) + (nec | tank),
      data = dat, family = hurdle_gamma(), factorise = TRUE
    )),
    "ecxexp keeps no group-level term on \"tank\"", fixed = TRUE
  )
  expect_identical(calls, 0L)
})

test_that("a factorised hurdle fit predicts growth over the whole concentration series", {
  # Growth uses survivors, ending at concentration 3 here, but its default
  # x_range must span the full series to 4. A supplied range reaches both fits.
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1, 3, length.out = 15), rep(0, 5)))
  calls <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      calls[[length(calls) + 1]] <<- list(...)
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  suppressMessages(bnec_unmocked(y ~ crf(x, "nec3param"), data = dat,
                                 factorise = TRUE))
  expect_length(calls, 2)
  expect_equal(calls[[1]]$x_range, c(1, 4))
  expect_null(calls[[2]]$x_range)
  calls <- list()
  suppressMessages(bnec_unmocked(y ~ crf(x, "nec3param"), data = dat,
                                 x_range = c(0.5, 6), factorise = TRUE))
  expect_equal(calls[[1]]$x_range, c(0.5, 6))
  expect_equal(calls[[2]]$x_range, c(0.5, 6))
})

test_that("a factorised hurdle fit bounds growth's threshold by the whole series (#483)", {
  # The survivors stop at 3 while the series runs to 4. The growth formula
  # records the series on the fitted scale, whatever x_range says.
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1, 3, length.out = 15), rep(0, 5)))
  forms <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      forms[[length(forms) + 1]] <<- formula
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  suppressMessages(bnec_unmocked(y ~ crf(log(x), "nec3param"), data = dat,
                                 factorise = TRUE))
  expect_equal(attr(forms[[1]], "bayesnec_tested_range"), log(c(1, 4)))
  expect_null(attr(forms[[2]], "bayesnec_tested_range"))
  forms <- list()
  suppressMessages(bnec_unmocked(y ~ crf(log(x), "nec3param"), data = dat,
                                 x_range = c(0.5, 6), factorise = TRUE))
  expect_equal(attr(forms[[1]], "bayesnec_tested_range"), log(c(1, 4)))
})

test_that("a factorised hurdle fit routes a censored response correctly", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  set.seed(17)
  dat <- nec_data
  dat$y[dat$x > 2.5] <- 0
  dat$cens <- "none"
  # Left-censored *survivors*: real observations of the growth component, known
  # only to lie at or below the recording limit. They must not be routed to the
  # hurdle block.
  lod <- unname(quantile(dat$y[dat$y > 0], 0.15))
  is_lo <- dat$y > 0 & dat$y < lod
  dat$y[is_lo] <- lod
  dat$cens[is_lo] <- "left"
  expect_gt(sum(is_lo), 0)
  fit <- bnec(y | cens(cens) ~ crf(x, "nec3param"), data = dat,
              iter = 400, warmup = 200, chains = 2, seed = 17,
              refresh = 0, factorise = TRUE) |>
    suppressMessages() |>
    suppressWarnings()
  expect_s3_class(fit, "bayesnechurdlefit")
  expect_identical(fit$growth$model, "nec3param")
  expect_identical(fit$survival$model, "nec3param")
  # Every survivor, censored or not, is in the growth component.
  expect_equal(nrow(fit$growth$fit$data), sum(dat$y > 0))
  expect_equal(sum(fit$survival$fit$data$.alive), sum(dat$y > 0))
  # The censoring term reached the growth block and only the growth block.
  expect_true("cens" %in% names(fit$growth$fit$data))
  expect_false(is.null(standata(fit$growth$fit)$cens))
  expect_true(is.null(standata(fit$survival$fit)$cens))
})

test_that("swap_response drops an aterm from the survival component", {
  # The Bernoulli response is alive/dead, observed exactly, so there is nothing
  # for a censoring declaration to bound. Incidental in the original
  # implementation; asserted here so it stays deliberate.
  out <- bayesnec:::swap_response(
    bnf(y | cens(cens) ~ crf(x, "nec3param")), ".alive"
  )
  expect_false(grepl("cens(", deparse1(out), fixed = TRUE))
  expect_equal(bayesnec:::hurdle_response_var(out), ".alive")
})

test_that("swap_response replaces the lhs and keeps the rhs", {
  out <- bayesnec:::swap_response(bnf(y ~ crf(x, "nec3param")), ".alive")
  expect_s3_class(out, "bayesnecformula")
  expect_equal(bayesnec:::hurdle_response_var(out), ".alive")
  expect_equal(bayesnec:::get_model_from_formula(out), "nec3param")
})

test_that("swap_response preserves group-level terms", {
  out <- bayesnec:::swap_response(
    bnf(y ~ crf(x, "nec3param") + pgl(tank)), ".alive"
  )
  expect_true(grepl("pgl(tank)", deparse1(out), fixed = TRUE))
})

# disp() models growth dispersion; remove it from Bernoulli survival, which
# has no dispersion parameter, before the growth fit starts.

test_that("drop_disp_term removes the disp() term and keeps the rest (#410)", {
  f <- bnf(y ~ crf(x, "nec3param") + (nec | tank) + disp(~x) + pgl(tank))
  out <- bayesnec:::drop_disp_term(f)
  expect_s3_class(out, "bayesnecformula")
  expect_null(bayesnec:::parse_disp_term(out))
  # The other terms are kept in the order they were written.
  expect_equal(deparse1(out),
               "y ~ crf(x, \"nec3param\") + (nec | tank) + pgl(tank)")
  expect_identical(environment(out), environment(f))
  expect_null(bayesnec:::parse_disp_term(
    bayesnec:::drop_disp_term(bnf(y ~ crf(x, "nec3param") + disp("power")))
  ))
  # A formula without the term is returned as it was.
  f0 <- bnf(y ~ crf(x, "nec3param"))
  expect_identical(bayesnec:::drop_disp_term(f0), f0)
})

test_that("a factorised hurdle fit passes a disp() term to the growth fit only (#410)", {
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1.1, 3.9, length.out = 15), rep(0, 5)))
  seen <- list()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      seen[[length(seen) + 1]] <<- list(formula = formula,
                                        family = family$family)
      structure(list(model = "nec3param"), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  for (term in c("disp(\"power\")", "disp(~x)")) {
    seen <- list()
    f <- stats::as.formula(paste("y ~ crf(x, \"nec3param\") +", term))
    out <- suppressMessages(bnec_unmocked(f, data = dat, factorise = TRUE))
    expect_length(seen, 2)
    expect_equal(seen[[1]]$family, "Gamma")
    expect_equal(bayesnec:::parse_disp_term(seen[[1]]$formula),
                 bayesnec:::parse_disp_term(bnf(f)))
    expect_equal(seen[[2]]$family, "bernoulli")
    expect_null(bayesnec:::parse_disp_term(seen[[2]]$formula))
    # The stored formula is the one the user wrote, term included.
    expect_false(is.null(bayesnec:::parse_disp_term(out$formula)))
  }
})

test_that("a disp() term the growth family cannot take is refused first (#410)", {
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1.1, 3.9, length.out = 15), rep(0, 5)))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit should not start")
    },
    .package = "bayesnec"
  )
  # poisson has no dispersion parameter. Refused ahead of the count-truncation
  # check, which would otherwise answer first on a brms without the fix.
  expect_error(
    bnec_unmocked(y ~ crf(x, "nec3param") + disp("power"), data = dat,
                  family = hurdle_poisson(), factorise = TRUE),
    "Family poisson has no free dispersion parameter"
  )
  # A variance function outside the ones the growth family takes.
  expect_error(
    bnec_unmocked(y ~ crf(x, "nec3param") + disp("twosided"), data = dat,
                  factorise = TRUE),
    "not valid for the Gamma family"
  )
  expect_equal(calls, 0L)
})

# Share this fit because each call compiles two Stan programs. Simulate
# shape increasing with the mean so disp("power") has a trend to estimate.
disp_hurdle_fixture <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      set.seed(410)
      x <- rep(seq(0, 5, length.out = 15), each = 6)
      alive <- stats::rbinom(length(x), 1, 1 / (1 + exp(-(2.5 - 0.9 * x))))
      mu <- pmax(3 - 0.35 * x, 0.3)
      shape <- 2 * mu^1.5
      g <- stats::rgamma(length(x), shape = shape, rate = shape / mu)
      dat <- data.frame(x = x, y = ifelse(alive == 1, g, 0))
      fit <- suppressWarnings(suppressMessages(
        bnec(y ~ crf(x, "nec3param", survival = "ecxexp") +
                      disp("power"), data = dat,
             iter = 400, warmup = 200, chains = 2, seed = 410,
             refresh = 0, factorise = TRUE)
      ))
      cached <<- list(dat = dat, fit = fit)
    }
    cached
  }
})

test_that("a disp() term is fitted in the growth component only (#410)", {
  skip_on_cran()
  fit <- disp_hurdle_fixture()$fit
  expect_s3_class(fit, "bayesnechurdlefit")
  expect_identical(fit$growth$model, "nec3param")
  expect_identical(fit$survival$model, "ecxexp")
  expect_identical(bayesnec:::get_model_from_formula(
    fit$survival$bayesnecformula), "ecxexp")
  expect_true("shape" %in% names(fit$growth$fit$formula$pforms))
  expect_true(all(c("b_c0_Intercept", "b_c1_Intercept") %in%
                    brms::variables(fit$growth$fit)))
  expect_false("shape" %in% names(fit$survival$fit$formula$pforms))
  expect_false(any(grepl("^b_c[01]_", brms::variables(fit$survival$fit))))
  expect_null(bayesnec:::parse_disp_term(fit$survival$bayesnecformula))
  # The growth predictions read the sub-model: the shape differs across the
  # range, where a constant-dispersion fit would return one value.
  shp <- brms::posterior_epred(fit$growth$fit, dpar = "shape",
                               newdata = data.frame(x = c(0, 5)))
  expect_false(isTRUE(all.equal(shp[, 1], shp[, 2])))
})

test_that("the hurdle methods run on a growth disp() term (#410)", {
  skip_on_cran()
  f <- disp_hurdle_fixture()
  fit <- f$fit
  res <- suppressWarnings(check_fit(fit))
  expect_named(res, c("growth", "survival", "combined"))
  expect_equal(sum(as.data.frame(res$combined)$n), nrow(f$dat))
  for (w in c("combined", "growth", "survival")) {
    pp <- posterior_predict(fit, which = w, resolution = 10)
    expect_equal(ncol(pp), 10)
    expect_true(all(is.finite(pp)))
    fv <- fitted(fit, which = w, resolution = 10)
    expect_equal(nrow(fv), 10)
    expect_true(all(is.finite(fv)))
  }
  # dispersion() computes its statistic for poisson and binomial only, so for
  # a Gamma growth component and a bernoulli survival one it returns no draws.
  d <- dispersion(fit)
  expect_named(d, c("growth", "survival"))
  expect_length(d$growth, 0)
  expect_true(all(is.finite(nec(fit))))
  expect_s3_class(autoplot(fit), "ggplot")
})

test_that("hurdle predictions forward draw and newdata settings", {
  skip_on_cran()
  fit <- disp_hurdle_fixture()$fit
  nd <- bnec_newdata(fit, resolution = 6)
  for (which in c("combined", "growth", "survival")) {
    expect_equal(dim(posterior_epred(fit, which = which, ndraws = 4,
                                     resolution = 6)), c(4L, 6L))
    expect_equal(dim(posterior_epred(fit, which = which, ndraws = 4,
                                     newdata = nd)), c(4L, 6L))
    expect_equal(dim(posterior_predict(fit, which = which, ndraws = 4,
                                       newdata = nd)), c(4L, 6L))
    expect_equal(dim(fitted(fit, which = which, summary = FALSE,
                            ndraws = 4, newdata = nd)), c(4L, 6L))
    expect_equal(dim(predict(fit, which = which, summary = FALSE,
                             ndraws = 4, newdata = nd)), c(4L, 6L))
  }
  expect_equal(posterior_epred(fit, which = "growth", newdata = nd,
                               draw_ids = 1:4),
               posterior_epred(fit$growth, newdata = nd,
                               re_formula = NA, draw_ids = 1:4))
  formulas <- formula(fit)
  expect_named(formulas, c("growth", "survival"))
  expect_s3_class(formulas$growth, "bayesnecformula")
  expect_s3_class(formulas$survival, "bayesnecformula")
})

test_that("refit_joint builds the growth disp() term into the joint model (#410)", {
  skip_on_cran()
  # Mock bnec() so the joint refit builds without sampling. Its shape formula
  # must match growth, including the centring literal computed from survivors.
  f <- disp_hurdle_fixture()
  captured <- NULL
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      captured <<- list(formula = formula, data = data, family = family)
      invisible(NULL)
    },
    .package = "bayesnec"
  )
  suppressMessages(refit_joint(f$fit))
  # The joint family keeps the growth fit's mean and shape links. A family
  # converted from stats::Gamma() records no link_shape; brms uses its default.
  growth_family <- pull_brmsfit(f$fit$growth)$family
  shape_link <- growth_family$link_shape
  if (is.null(shape_link)) {
    shape_link <- brms::brmsfamily(growth_family$family)$link_shape
  }
  expect_s3_class(captured$family, "brmsfamily")
  expect_identical(captured$family$family, "hurdle_gamma")
  expect_identical(captured$family$link, growth_family$link)
  expect_identical(captured$family$link_shape, shape_link)
  expect_identical(captured$family$link_hu, "identity")
  joint <- make_brmsformula(captured$formula, captured$data,
                            family = validate_family("hurdle_gamma"))[[1]]
  expect_identical(deparse1(joint$pforms$shape[[3]]),
                   deparse1(f$fit$growth$fit$formula$pforms$shape[[3]]))
  # the hu block gains no dispersion term
  hu_rhs <- vapply(joint$pforms[grep("^hu", names(joint$pforms))], deparse1,
                   character(1))
  expect_false(any(grepl("c0|c1|shape", hu_rhs)))
})

test_that("swap_crf_model swaps a single model and a model group", {
  f <- bnf(y ~ crf(x, "nec3param"))
  expect_equal(
    bayesnec:::get_model_from_formula(bayesnec:::swap_crf_model(f, "ecxexp")),
    "ecxexp"
  )
  expect_setequal(
    bayesnec:::get_model_from_formula(bayesnec:::swap_crf_model(f, "nec")),
    models()$nec
  )
  expect_setequal(
    bayesnec:::get_model_from_formula(
      bayesnec:::swap_crf_model(f, c("nec3param", "ecxexp"))
    ),
    c("nec3param", "ecxexp")
  )
})

test_that("swap_crf_model preserves a transformed predictor", {
  f <- bnf(y ~ crf(log(x), "nec3param"))
  out <- bayesnec:::swap_crf_model(f, "ecxexp")
  expect_true(grepl("log(x)", deparse1(out), fixed = TRUE))
  expect_true(grepl("crf(log(x), model = \"ecxexp\")", deparse1(out),
                    fixed = TRUE))
})

test_that("dropping an absent survival equation preserves the formula", {
  f <- bnf(y ~ crf(log(x), "nec3param"))
  expect_identical(bayesnec:::drop_crf_survival(f), f)
})

test_that("survival replacement uses formula update even when update is masked", {
  local_mocked_bindings(update = function(object, ...) object,
                        .package = "bayesnec")
  f <- bnf(y ~ crf(x, "ecx4param"))
  rewritten <- bayesnec:::swap_crf_survival(f, "nec3param")
  expect_identical(bayesnec:::get_survival_from_formula(rewritten),
                   "nec3param")
})

test_that("survival replacement retains fitting metadata", {
  f <- bnf(y ~ crf(x, "nec3param"))
  attr(f, "bayesnec_survivor_cens") <- list(rows = 1L)
  attr(f, "bayesnec_tested_range") <- c(0, 4)
  rewritten <- bayesnec:::swap_crf_survival(f, "ecx4param")
  expect_identical(attr(rewritten, "bayesnec_survivor_cens"), list(rows = 1L))
  expect_identical(attr(rewritten, "bayesnec_tested_range"), c(0, 4))
})

test_that("a factorised hurdle fit rejects inputs that break the zero-as-death convention", {
  dat <- data.frame(x = rep(1:4, each = 5), y = c(rep(1, 15), rep(0, 5)))
  # no zeros: nothing died, so there is no survival component to fit
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = transform(dat, y = 1),
         factorise = TRUE),
    "no zeros"
  )
  # all zeros
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = transform(dat, y = 0),
         factorise = TRUE),
    "Every value"
  )
  # NA cannot be distinguished from a death
  na_dat <- dat; na_dat$y[1] <- NA
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = na_dat,
         factorise = TRUE), "contains NA"
  )
  # negatives cannot be represented by a zero-bounded growth component
  neg_dat <- dat; neg_dat$y[1] <- -3
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = neg_dat,
         factorise = TRUE), "negative values"
  )
  # response absent from data
  expect_error(
    bnec(z ~ crf(x, "nec3param"), data = dat, factorise = TRUE), "not a column"
  )
  # non-numeric response
  chr_dat <- dat; chr_dat$y <- as.character(chr_dat$y)
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = chr_dat,
         factorise = TRUE), "must be numeric"
  )
})

test_that("a growth component at a bound is named as that component (#400)", {
  # Survivors are all one, although the full response also contains deaths.
  # A refusal must identify the constant growth component.
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(1, 15), rep(0, 5)))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit should not start")
    },
    .package = "bayesnec"
  )
  err <- expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "nec3param"), data = dat, factorise = TRUE)
  ))
  expect_match(conditionMessage(err),
               paste0("The growth component of the response \"y\" (its 15",
                      " non-zero values) is at the upper bound of a beta",
                      " response in every observation: every value is 1."),
               fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("ecxflat named for the growth component is let through (#419)", {
  # A factorised hurdle fit was not given bnec()'s substitution, so a growth
  # set holding a curve equation is still refused, and the message now names
  # ecxflat. Named alone, ecxflat is fitted to the survivors.
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(1, 15), rep(0, 5)))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit reached")
    },
    .package = "bayesnec"
  )
  expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "nec3param"), data = dat, factorise = TRUE)
  ), "The constant equation ecxflat", fixed = TRUE)
  expect_identical(calls, 0L)
  expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "ecxflat"), data = dat, factorise = TRUE)
  ), "component fit reached", fixed = TRUE)
  expect_identical(calls, 1L)
})

test_that("a group name reaches both components, ecxflat included (#485)", {
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1, 3, length.out = 15), rep(0, 5)))
  sets <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      sets[[length(sets) + 1L]] <<- get_model_from_formula(formula)
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  suppressMessages(bnec_unmocked(y ~ crf(x, "decline"), data = dat,
                                 factorise = TRUE))
  expect_length(sets, 2)
  for (set in sets) {
    expect_identical(set, mod_groups$decline)
  }
  # A growth component at a bound is still refused for a group: the group
  # holds curve equations beside ecxflat.
  at_bound <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                         y = c(rep(1, 15), rep(0, 5)))
  sets <- list()
  expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "decline"), data = at_bound, factorise = TRUE)
  ), "The constant equation ecxflat", fixed = TRUE)
  expect_length(sets, 0)
})

test_that("a missing predictor is refused before the growth bound (#400)", {
  # model.frame() drops the row, so read after it the survivors were all 1 and
  # the call was refused as a growth component at the bound.
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(1, 14), 0.6, rep(0, 5)))
  dat$x[15] <- NA
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("component fit should not start")
    },
    .package = "bayesnec"
  )
  err <- expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "nec3param"), data = dat, factorise = TRUE)
  ))
  expect_match(conditionMessage(err), "row\\(s\\) with missing values")
  expect_match(conditionMessage(err), "at row\\(s\\) 15")
  expect_false(grepl("upper bound", conditionMessage(err)))
  expect_identical(calls, 0L)
})

test_that("crossed_weights is the outer product of component weights", {
  # Mock two model-averaged fits: crossed_weights only reads mod_stats.
  mock_manec <- function(w) {
    structure(list(mod_stats = data.frame(wi = w, row.names = names(w))),
              class = "bayesmanecfit")
  }
  obj <- structure(
    list(growth = mock_manec(c(nec3param = 0.7, nec4param = 0.3)),
         survival = mock_manec(c(ecxexp = 0.25, ecxll3 = 0.75))),
    class = c("bayesnechurdlefit", "bnecfit")
  )
  w <- crossed_weights(obj)
  expect_equal(dim(w), c(2L, 2L))
  expect_equal(sum(w), 1)
  expect_equal(unname(w["nec3param", "ecxll3"]), 0.7 * 0.75)
  expect_equal(unname(w["nec4param", "ecxexp"]), 0.3 * 0.25)
  expect_equal(dimnames(w),
               list(growth = c("nec3param", "nec4param"),
                    survival = c("ecxexp", "ecxll3")))
})

test_that("crossed_weights handles single-model components", {
  obj <- structure(
    list(growth = structure(list(model = "nec3param"), class = "bayesnecfit"),
         survival = structure(list(model = "ecxexp"), class = "bayesnecfit")),
    class = c("bayesnechurdlefit", "bnecfit")
  )
  w <- crossed_weights(obj)
  expect_equal(unname(w), matrix(1, 1, 1))
  expect_equal(dimnames(w), list(growth = "nec3param", survival = "ecxexp"))
})

test_that("crossed_weights refuses two model sets not weighted by pseudo-BMA", {
  mock_manec <- function(w, method) {
    ms <- data.frame(wi = w, row.names = names(w))
    attr(ms$wi, "method") <- method
    structure(list(mod_stats = ms), class = "bayesmanecfit")
  }
  hurdle <- function(growth, survival) {
    structure(list(growth = growth, survival = survival),
              class = c("bayesnechurdlefit", "bnecfit"))
  }
  g <- c(nec3param = 0.7, nec4param = 0.3)
  s <- c(ecxexp = 0.25, ecxll3 = 0.75)
  stacked <- hurdle(mock_manec(g, "stacking"), mock_manec(s, "stacking"))
  expect_error(crossed_weights(stacked), "pseudo-BMA weights only")
  expect_error(crossed_weights(stacked), "\"stacking\"")
  mixed <- hurdle(mock_manec(g, "pseudobma"), mock_manec(s, "stacking"))
  expect_error(crossed_weights(mixed), "different methods")
  # With one block a single equation, the table is the other block's weights.
  single <- hurdle(mock_manec(g, "stacking"),
                   structure(list(model = "ecxexp"), class = "bayesnecfit"))
  expect_equal(unname(crossed_weights(single)[, "ecxexp"]), unname(g))
  pseudo <- hurdle(mock_manec(g, "pseudobma"), mock_manec(s, "pseudobma"))
  expect_equal(unname(crossed_weights(pseudo)["nec3param", "ecxll3"]),
               0.7 * 0.75)
})

test_that("crossed_weights rejects other classes", {
  expect_error(crossed_weights(list()), "bayesnechurdlefit")
})

test_that("nec and ecx generics accept extra arguments", {
  # The bayesnechurdlefit methods add a `which` argument, which requires the
  # generics to carry `...`. Guards against that being removed.
  expect_true("..." %in% names(formals(nec)))
  expect_true("..." %in% names(formals(ecx)))
})
