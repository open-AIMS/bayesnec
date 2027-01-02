skip_unless_full_suite()

test_that("Check for data when using formula syntax", {
  expect_error(bnec(y ~ crf(x, "ecxlin")), "argument \"data\" is missing")
})

test_that("survival in crf() is refused for single-block and multi-survival bnec fits", {
  expect_error(
    bnec(y ~ crf(x, "nec3param", survival = "nec4param"),
         data = nec_data, family = gaussian()),
    "only applies to the two-block families"
  )
  d <- data.frame(x = nec_data$x, y = nec_data$y * 10)
  d$y[d$x > 2.5] <- 0
  expect_error(
    bnec(y ~ crf(x, "nec3param", survival = c("nec3param", "nec4param")),
         data = d, family = "hurdle_gamma"),
    "must name a single equation in bnec\\(\\)"
  )
})

test_that("the removed survival argument is refused before fitting", {
  removed <- paste0("model_", "survival")
  d <- data.frame(x = nec_data$x, y = nec_data$y, site = rep(c("a", "b"),
                                                             length.out = nrow(nec_data)))
  args <- list(formula = y ~ crf(x, "nec3param"), data = d)
  for (name in c(removed, "model_s")) {
    args[[name]] <- "nec4param"
    expect_error(do.call(bnec, args), "Name the survival equation in crf")
    expect_error(do.call(bnec, c(args, factorise = TRUE)),
                 "Name the survival equation in crf")
    by_args <- args
    by_args$formula <- y ~ crf(x, "nec3param", by = site)
    expect_error(do.call(bnec, c(by_args, factorise = TRUE)),
                 "Name the survival equation in crf")
    args[[name]] <- NULL
  }
})

test_that("user-supplied `prior` is not captured by partial matching to `prior_type`", {
  # The brms prior argument must match its explicit formal, not prior_type.
  # Reaching the missing-data error shows matching succeeded.
  mp <- brms::prior_string("beta(5, 1)", nlpar = "top")
  expect_true("prior" %in% names(formals(bnec)))
  expect_error(bnec(y ~ crf(x, "nec3param"), prior = mp),
               "argument \"data\" is missing")
})

test_that("bnec refuses malformed priors before fitting a model set", {
  good <- brms::prior_string("beta(5, 1)", nlpar = "top")
  inputs <- list("beta(5, 1)", data.frame(top = 1),
                 list(nec3param = good, nec4param = 1))
  for (prior in inputs) {
    msg <- tryCatch(
      bnec(y ~ crf(x, model = c("nec3param", "nec4param")),
           data = nec_data, prior = prior),
      error = conditionMessage
    )
    expect_match(msg, "Argument `prior` must be")
    expect_false(grepl("None of the models fit successfully", msg))
  }
  expect_error(bnec(y ~ crf(x, model = "nec3param"), data = nec_data,
                    prior = list(nec3param = 1)),
               "element `nec3param` of class numeric")
})

test_that("predictor_scale is an explicit bnec argument (#317)", {
  expect_true("predictor_scale" %in% names(formals(bnec)))
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = nec_data,
         predictor_scale = "unknown"),
    "arg.*one of"
  )
  expect_error(
    bnec(y ~ crf(log_x, c("nec3param", "nec4param")), data = nec_data,
         predictor_scale = "concentration"),
    "requires a non-negative predictor"
  )
})

test_that("a model set states the missing-value refusal once, from bnec()", {
  # Reject missing data before the model loop: per-model try() would otherwise
  # repeat the refusal and end with generic all-models-failed advice.
  d <- nec_data
  d$y[3] <- NA
  msg <- tryCatch(bnec(y ~ crf(x, model = c("nec3param", "nec4param")),
                       data = d, family = Beta(link = "identity")),
                  error = conditionMessage)
  expect_match(msg, "1 row\\(s\\) with missing values")
  expect_false(grepl("None of the models fit successfully", msg))
})

test_that("the refusal precedes the family choice, so nothing is read off a subset", {
  # Validate immediately after building the frame, before family selection
  # uses a reduced sample. Its absent message checks that ordering.
  d <- nec_data
  d$y[3] <- NA
  msgs <- capture.output(
    msg <- tryCatch(bnec(y ~ crf(x, model = "nec3param"), data = d),
                    error = conditionMessage),
    type = "message"
  )
  expect_match(msg, "1 row\\(s\\) with missing values")
  expect_length(msgs, 0)
})

test_that("Check models inappropriate for negative x are dropped", {
  # Give Gamma explicitly so family screening retains nechorme4pwr and the
  # negative-predictor rule is reached; the bounded response would exclude it.
  bnec(y ~ crf(log_x, "nechorme4pwr"), data = nec_data,
       family = Gamma(link = "identity")) |>
    expect_message("Dropping the model\\(s\\) nechorme4pwr as they are not valid for data with negative predictor \\(x\\) values\\.") |>
    expect_error("No valid models have been supplied for this data type.")
})


test_that("bnec refuses a resolution below 2 before fitting anything", {
  # Validate this call-wide setting before fitting; grid-based no-effect
  # estimation would otherwise report the error only after sampling every model.
  expect_error(
    bnec(y ~ crf(x, model = "nec3param"), data = nec_data, resolution = 1),
    "must be at least 2"
  )
})

test_that("a response at one bound is fitted as ecxflat alone (#400, #419)", {
  # A response at one bound throughout is fitted as ecxflat alone, before the
  # model loop. bnec() refuses beta at 0, which has no positive value to shift
  # a zero by, and zero_inflated_beta at 0, whose beta block has no data.
  loop_calls <- 0L
  fitted <- character(0)
  local_mocked_bindings(
    bnec_parallel_lapply = function(...) {
      loop_calls <<- loop_calls + 1L
      stop("reached the model loop")
    },
    fit_bayesnec = function(..., model) {
      fitted <<- c(fitted, model)
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  cases <- at_bound_cases()
  for (nm in names(cases)) {
    cs <- cases[[nm]]
    msgs <- character(0)
    err <- tryCatch(
      withCallingHandlers(
        bnec(cs$formula, data = cs$data, family = cs$family),
        message = function(m) {
          msgs <<- c(msgs, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      ),
      error = conditionMessage
    )
    if (nm %in% at_bound_refused) {
      expect_match(err, paste0("The response \"", cs$column, "\" is at the ",
                               cs$bound, " bound"), fixed = TRUE, info = nm)
      expect_match(err, "the constant equation ecxflat included",
                   fixed = TRUE, info = nm)
      # Refuse before reporting on the response.
      expect_length(msgs, 0)
      next
    }
    expect_identical(err, "fit reached", info = nm)
    expect_match(msgs[1], paste0("The response \"", cs$column, "\" is at the ",
                                 cs$bound, " bound"), fixed = TRUE, info = nm)
    expect_match(msgs[1], paste("fitted with the constant equation ecxflat",
                                "alone, and the 2 other equation(s) requested",
                                "are not fitted"), fixed = TRUE, info = nm)
  }
  expect_identical(fitted, rep("ecxflat",
                               length(cases) - length(at_bound_refused)))
  expect_identical(loop_calls, 0L)
})

test_that("ecxflat named alone at a bound fits without the report (#419)", {
  # Nothing was set aside, so there is nothing to say why.
  fitted <- character(0)
  local_mocked_bindings(
    fit_bayesnec = function(..., model) {
      fitted <<- c(fitted, model)
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  cs <- at_bound_cases()$bernoulli_one
  msgs <- character(0)
  err <- tryCatch(
    withCallingHandlers(
      bnec(alive ~ crf(x, "ecxflat"), data = cs$data, family = cs$family),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    error = conditionMessage
  )
  expect_identical(err, "fit reached")
  expect_identical(fitted, "ecxflat")
  expect_false(any(grepl("ecxflat alone", msgs, fixed = TRUE)))
})

test_that("one observation off the bound reaches the model loop (#400)", {
  local_mocked_bindings(
    bnec_parallel_lapply = function(...) stop("reached the model loop"),
    .package = "bayesnec"
  )
  cases <- at_bound_cases()
  for (nm in names(cases)) {
    cs <- cases[[nm]]
    expect_error(
      suppressWarnings(suppressMessages(
        bnec(cs$formula, data = cs$near, family = cs$family)
      )),
      "reached the model loop", info = nm
    )
  }
})

test_that("zero_inflated_beta at 1 takes the path beta does (#441)", {
  # A response of ones dispatches to ecxflat. Compare the equation and messages
  # with beta on the same data, allowing for the family name.
  fitted <- list()
  local_mocked_bindings(
    fit_bayesnec = function(..., model) {
      fitted[[length(fitted) + 1L]] <<- model
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  run <- function(family) {
    msgs <- character(0)
    err <- tryCatch(
      withCallingHandlers(
        bnec(cover ~ crf(x, c("nec3param", "ecx4param")),
             data = at_bound_cases()$zib_one$data, family = family),
        message = function(m) {
          msgs <<- c(msgs, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      ),
      error = conditionMessage
    )
    list(err = err, msgs = msgs)
  }
  zib <- run("zero_inflated_beta")
  beta <- run("Beta")
  expect_identical(zib$err, "fit reached")
  expect_identical(fitted, list("ecxflat", "ecxflat"))
  expect_length(zib$msgs, 2)
  expect_match(zib$msgs[1], "upper bound of a zero_inflated_beta response",
               fixed = TRUE)
  expect_match(zib$msgs[2], "They have been shifted to 0.999", fixed = TRUE)
  expect_identical(sub("zero_inflated_beta", "beta", zib$msgs, fixed = TRUE),
                   beta$msgs)
})

test_that("zero_inflated_beta at 0 is refused once, before any fit (#441)", {
  # A model set, because bnec() wraps each model's fit in try(): the call
  # reached the model loop, and every equation failed there.
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  zz <- at_bound_cases()$zib_zero
  msgs <- character(0)
  err <- NULL
  expect_no_warning(
    err <- tryCatch(
      withCallingHandlers(
        bnec(zz$formula, data = zz$data, family = zz$family),
        message = function(m) {
          msgs <<- c(msgs, conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      ),
      error = conditionMessage
    )
  )
  expect_match(err, paste0("The response \"cover\" is at the lower bound of",
                           " a zero_inflated_beta response"), fixed = TRUE)
  expect_match(err, "no observation of this response is above zero",
               fixed = TRUE)
  expect_false(grepl("None of the models fit successfully", err, fixed = TRUE))
  expect_length(msgs, 0)
  expect_identical(calls, 0L)
})

# The constant equation, fitted.

# Share four fits to limit Stan compilation: constant Bernoulli, Gaussian
# with no effect, a declining set amended with ecxflat, and constant Bernoulli
# on a logged predictor. Short chains check draw locations, not precision.
flat_fixtures <- local({
  cache <- list()
  keep_messages <- function(expr) {
    msgs <- character(0)
    value <- withCallingHandlers(
      suppressWarnings(expr),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    list(fit = value, messages = msgs)
  }
  function(which) {
    if (is.null(cache[[which]])) {
      x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
      cache[[which]] <<- switch(
        which,
        at_bound = keep_messages(
          bnec(alive ~ crf(x, model = "all"),
               data = data.frame(x = x, alive = 1L), family = "bernoulli",
               chains = 2, iter = 300, warmup = 200, seed = 419, refresh = 0)
        ),
        no_effect = keep_messages({
          set.seed(419)
          flat <- data.frame(x = rep(c(0, 0.25, 0.5, 1, 2, 4), each = 6))
          flat$y <- stats::rnorm(nrow(flat), 2, 0.3)
          bnec(y ~ crf(x, c("ecxflat", "nec3param")), data = flat,
               family = gaussian(), chains = 2, iter = 300, warmup = 200,
               seed = 419, refresh = 0)
        }),
        effect = keep_messages(amend(manec_example, add = "ecxflat")),
        # A grid reaching zero under log(x) starts at -Inf. top + 0 * x would
        # produce NaN there and fail the NSEC search after sampling.
        log_range = keep_messages(
          bnec(alive ~ crf(log(x), model = "all"),
               data = data.frame(x = x, alive = 1L), family = "bernoulli",
               x_range = c(0, 30), chains = 2, iter = 300, warmup = 200,
               seed = 419, refresh = 0)
        )
      )
    }
    cache[[which]]
  }
})

# Every draw of an ECx censored above the upper end of the grid, for each type
# the family admits: "relative" needs a lower bound to measure towards, which
# a gaussian response does not have.
expect_ecx_all_above <- function(fit, types) {
  for (type in types) {
    e <- suppressWarnings(ecx(fit, posterior = TRUE, type = type))
    cens <- attr(e, "censored")
    expect_true(all(e == Inf), info = type)
    expect_true(all(cens$above), info = type)
    expect_false(any(cens$below), info = type)
    est <- suppressWarnings(ecx(fit, type = type))
    expect_identical(attr(est, "censored_summary")$bound, rep(">=", 3),
                     info = type)
  }
}

# A constant draw above the reference never crosses it and is censored above.
# A draw at or below the reference takes its control, equal to its own top.
# The latter draws have top at or below the sig_val quantile of top.
expect_nsec_above_but_control <- function(fit, sig_val = 0.01) {
  ns <- suppressWarnings(nsec(fit, posterior = TRUE, sig_val = sig_val))
  cens <- attr(ns, "censored")
  top <- brms::as_draws_df(fit$fit)$b_top_Intercept
  at_control <- !cens$above & !cens$below & !is.na(ns)
  expect_identical(sum(at_control),
                   sum(top <= stats::quantile(top, sig_val)))
  expect_true(all(ns[at_control] == min(fit$fit$data$x)))
  expect_identical(sum(cens$above), length(ns) - sum(at_control))
  expect_false(any(cens$below))
}

test_that("a bernoulli response of 1 throughout is fitted as ecxflat (#419)", {
  skip_on_cran()
  fx <- flat_fixtures("at_bound")
  fit <- fx$fit
  expect_s3_class(fit, "bayesnecfit")
  expect_identical(fit$model, "ecxflat")
  expect_true(any(grepl(
    "fitted with the constant equation ecxflat alone, and the 23 other",
    fx$messages, fixed = TRUE
  )))
  # The set asked for, the equation fitted and why the rest were not.
  rec <- bnec_record(fit)
  expect_setequal(rec$requested, names(models("all")))
  expect_identical(rec$attempted, "ecxflat")
  expect_setequal(rec$excluded$model,
                  setdiff(names(models("all")), "ecxflat"))
  expect_true(all(grepl("upper bound of a bernoulli response",
                        rec$excluded$reason, fixed = TRUE)))
  # Its only curve parameter is the level of the response, which sits near 1.
  expect_identical(bayesnec:::equation_par_names(fit$model), "top")
  expect_gt(unname(fit$top["Estimate"]), 0.8)
  expect_identical(fit$ne_type, "NSEC")
})

test_that("every ECx of ecxflat is censored above, with or without an effect (#419)", {
  skip_on_cran()
  expect_ecx_all_above(flat_fixtures("at_bound")$fit,
                       c("absolute", "relative", "range"))
  no_effect <- suppressMessages(
    pull_out(flat_fixtures("no_effect")$fit, model = "ecxflat")
  )
  expect_ecx_all_above(no_effect, c("absolute", "range"))
  effect <- suppressMessages(
    pull_out(flat_fixtures("effect")$fit, model = "ecxflat")
  )
  expect_ecx_all_above(effect, c("absolute", "range"))
})

test_that("the NSEC of ecxflat is censored above but for the control share (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("at_bound")$fit
  expect_nsec_above_but_control(fit)
  expect_nsec_above_but_control(fit, sig_val = 0.05)
  # The stored no-effect estimate is that NSEC, read on the fit's own grid, and
  # at the default sig_val every entry of its summary is the bound.
  cens <- attr(fit$ne_posterior, "censored")
  expect_true(all(fit$ne_posterior[cens$above] == Inf))
  expect_identical(sum(cens$above) + sum(is.finite(fit$ne_posterior)),
                   length(fit$ne_posterior))
  expect_identical(attr(fit$ne, "censored_summary")$bound, rep(">=", 3))
  effect <- suppressMessages(
    pull_out(flat_fixtures("effect")$fit, model = "ecxflat")
  )
  expect_nsec_above_but_control(effect)
})

test_that("nec() refuses a single ecxflat fit, and summary() labels an NSEC (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("at_bound")$fit
  expect_error(nec(fit), "has no nec parameter")
  s <- summary(fit)
  expect_true(s$is_ecx)
  expect_identical(rownames(s$nec_vals), "NSEC")
})

test_that("a set holding ecxflat mixes its NSEC draws into the N(S)EC (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("no_effect")$fit
  expect_s3_class(fit, "bayesmanecfit")
  expect_identical(fit$ne_type, "N(S)EC")
  # On a response with no effect ecxflat takes appreciable weight, so the
  # mixture holds its draws: the first of the two segments, in the order of
  # success_models.
  expect_identical(fit$success_models, c("ecxflat", "nec3param"))
  seg <- seq_along(fit$w_draw_index$ecxflat)
  expect_gt(length(seg), 0)
  vals <- as.numeric(fit$w_ne_posterior)[seg]
  above <- attr(fit$w_ne_posterior, "censored")$above[seg]
  control <- min(fit$mod_fits$ecxflat$fit$data$x)
  expect_true(all(vals[above] == Inf))
  expect_true(all(above | vals == control))
  expect_gt(sum(above), 0)
  msgs <- character(0)
  withCallingHandlers(
    suppressWarnings(nec(fit)),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("combines sampled NEC and curve-read NSEC",
                        msgs, fixed = TRUE)))
  expect_identical(summary(fit, check_fit = FALSE)$ecx_mods, "ecxflat")
  # Its segment of the model-averaged ECx is censored above in every draw, so
  # the share censored is at least its share of the draws.
  e <- suppressWarnings(suppressMessages(ecx(fit, posterior = TRUE)))
  e_above <- attr(e, "censored")$above
  expect_true(all(e_above[seg]))
  expect_gte(sum(e_above), length(seg))
})

test_that("ecxflat added to a declining response takes almost no weight (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("effect")$fit
  expect_setequal(fit$success_models, c("nec4param", "ecx4param", "ecxflat"))
  expect_lt(fit$mod_stats["ecxflat", "wi"], 0.01)
  # Read off each fit's parameters: two smooth equations and one threshold.
  expect_identical(fit$ne_type, "N(S)EC")
})

test_that("ecxflat plots as a horizontal line with bound labels (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("at_bound")$fit
  g <- suppressMessages(ggbnec_data(fit))
  expect_length(unique(g$y_e[!is.na(g$y_e)]), 1)
  labs <- g[!is.na(g$nec_labs), c("nec_labs", "nec_labs_l", "nec_labs_u")]
  expect_true(all(startsWith(unlist(labs), ">=")))
  expect_s3_class(suppressMessages(autoplot(fit)), "ggplot")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(plot(fit))
})

test_that("ecxflat estimates take the recorded scale and exceedance() (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("at_bound")$fit
  # Relabelled with an inline log, as test-fitted_scale.R relabels its
  # fixtures. The stored fit was not fitted with it, so only the scale of the
  # result is compared.
  logged <- fit
  logged$bayesnecformula <- bnf(alive ~ crf(log(x), model = "ecxflat"))
  q <- function(expr) suppressWarnings(suppressMessages(expr))
  expect_equal(q(ecx(logged)), q(ecx(logged, xform = exp,
                                       x_scale = "fitted")))
  expect_equal(q(nsec(logged)), q(nsec(logged, xform = exp,
                                         x_scale = "fitted")))
  # Inside the range every ECx draw is censored above, so it exceeds the
  # threshold and the probability is exact. At or above the top of the range
  # the record does not decide those draws, and the interval is reported.
  inside <- suppressWarnings(exceedance(fit, 3, estimate = "ecx"))
  expect_identical(inside$prob, 1)
  expect_equal(inside$n_above, inside$n_draws)
  beyond <- suppressWarnings(exceedance(fit, 100, estimate = "ecx"))
  expect_true(is.na(beyond$prob))
  expect_equal(c(beyond$prob_lower, beyond$prob_upper), c(0, 1))
  # The NSEC differs by the draws at the control, which exceed no threshold
  # above it.
  ns <- suppressWarnings(exceedance(fit, 100, estimate = "nsec"))
  expect_equal(ns$prob_upper, ns$n_above / ns$n_draws)
  # The default estimate is the NEC, which nec() refuses for a single fit
  # without a nec parameter.
  expect_error(exceedance(fit, 3), "has no nec parameter")
})

test_that("ecxflat is fitted on a grid reaching -Inf under crf(log(x)) (#419)", {
  skip_on_cran()
  fit <- flat_fixtures("log_range")$fit
  expect_identical(fit$model, "ecxflat")
  # The mean is finite, and exactly top, at every grid point, the foot at
  # log(0) included, so the curve is still one horizontal line.
  expect_identical(min(fit$pred_vals$data$x), 0)
  expect_true(all(is.finite(fit$pred_vals$data$Estimate)))
  expect_length(unique(fit$pred_vals$data$Estimate), 1)
  expect_false(any(is.nan(fit$ne_posterior)))
  expect_identical(attr(fit$ne, "censored_summary")$bound, rep(">=", 3))
  e <- suppressWarnings(suppressMessages(
    ecx(fit, x_range = c(0, 30), posterior = TRUE)
  ))
  expect_true(all(attr(e, "censored")$above))
})

test_that("a misspelt equation at a bound is refused, not set aside (#419)", {
  # The set is replaced by ecxflat before check_models() sees it, so the name
  # is checked first; otherwise it was recorded as excluded for the bound and
  # the fit went on.
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("fit reached"),
    .package = "bayesnec"
  )
  cs <- at_bound_cases()$bernoulli_one
  expect_error(
    suppressMessages(bnec(alive ~ crf(x, c("nec4param", "bogus")),
                          data = cs$data, family = cs$family)),
    "\"bogus\" is not an equation that bayesnec fits", fixed = TRUE
  )
})

test_that("a model set states a disp() refusal once, from bnec() (#410)", {
  # Reject the term before per-equation try() repeats it and ends on generic
  # all-models-failed advice. Mock fit_bayesnec() to check no fit starts.
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  d <- nec_data[, c("x", "y")]
  d$n <- as.integer(round(d$y * 20))
  d$n[d$x > 1.8] <- 0L
  d$z <- factor(rep(c("a", "b"), length.out = nrow(d)))
  cases <- list(
    list(f = n ~ crf(x, c("nec3param", "ecx4param")) + disp(~z),
         family = "hurdle_negbinomial",
         msg = "\"z\" cannot be fitted on the two-block family"),
    list(f = n ~ crf(x, c("nec3param", "ecx4param")) + disp("power"),
         family = "hurdle_poisson",
         msg = "hurdle_poisson has no free dispersion parameter"),
    # Two single-block families: the refusal is the one the loop raised.
    list(f = n ~ crf(x, c("nec3param", "ecx4param")) + disp("power"),
         family = "poisson", msg = "poisson has no free dispersion parameter"),
    list(f = y ~ crf(x, c("nec3param", "ecx4param")) + disp("twosided"),
         family = "gaussian", msg = "not valid for the gaussian family")
  )
  for (cs in cases) {
    msg <- tryCatch(suppressWarnings(suppressMessages(
      bnec(cs$f, data = d, family = cs$family)
    )), error = conditionMessage)
    expect_match(msg, cs$msg)
    expect_false(grepl("None of the models fit successfully", msg))
  }
  expect_equal(calls, 0L)
})

# A binomial formula without trials().

test_that("a binomial formula with no trials() term is refused once (#442)", {
  # Reject missing trials before per-equation try() repeats an indexing error.
  # Mock fit_bayesnec() to check no fit starts. setup.R supplies the count and
  # trials columns in nec_data.
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  for (fam in c("binomial", "beta_binomial")) {
    printed <- capture.output(
      msg <- tryCatch(
        bnec(count ~ crf(x, c("nec3param", "nec4param")), data = nec_data,
             family = fam),
        error = conditionMessage
      ),
      type = "message"
    )
    expect_match(msg, paste("The", fam, "family needs the number of trials"),
                 fixed = TRUE, info = fam)
    expect_match(msg, "count | trials(n) ~ crf(x, \"nec3param\")",
                 fixed = TRUE, info = fam)
    expect_false(grepl("subscript out of bounds", msg), info = fam)
    expect_false(grepl("None of the models fit successfully", msg), info = fam)
    # Nothing is printed before it: no per-equation error, and no report on a
    # response that cannot be read without its trials.
    expect_length(printed, 0)
  }
  expect_identical(calls, 0L)
})

test_that("the same call with a trials() term reaches the model loop (#442)", {
  local_mocked_bindings(
    bnec_parallel_lapply = function(...) stop("reached the model loop"),
    .package = "bayesnec"
  )
  for (fam in c("binomial", "beta_binomial")) {
    expect_error(
      suppressWarnings(suppressMessages(
        bnec(count | trials(trials) ~ crf(x, c("nec3param", "nec4param")),
             data = nec_data, family = fam)
      )),
      "reached the model loop", info = fam
    )
  }
})


# Equations that keep no group-level term on a variable.

gamma_group_data <- function() {
  set.seed(1)
  d <- data.frame(x = rep(c(0.1, 1, 3, 10), each = 6),
                  g = factor(rep(c("a", "b", "c"), 8)))
  d$y <- 5 * exp(-0.3 * d$x) * stats::rgamma(24, shape = 20, rate = 20)
  d
}

test_that("bnec() refuses a call naming only an excluded equation (#470)", {
  # Refuse before sampling a fit whose prediction grid cannot be built.
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  expect_error(
    suppressMessages(bnec(y ~ crf(x, "ecxexp") + (nec | g) + (ec50 | g),
                          data = gamma_group_data(),
                          family = Gamma(link = "identity"))),
    "ecxexp keeps no group-level term on \"g\"", fixed = TRUE
  )
  expect_identical(calls, 0L)
})

test_that("bnec() refuses a set from which every equation is excluded (#470)", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  err <- tryCatch(
    suppressMessages(bnec(y ~ crf(x, c("ecxexp", "ecxsigm")) + (nec | g),
                          data = gamma_group_data(),
                          family = Gamma(link = "identity"))),
    error = conditionMessage
  )
  expect_match(err, "No equation requested can be fitted", fixed = TRUE)
  expect_match(err, "ecxexp keeps no", fixed = TRUE)
  expect_match(err, "ecxsigm keeps no", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("bnec() records an excluded equation with its reason (#470)", {
  # The fit and its expansion are replaced, so that what is asserted is which
  # equations reach the loop and what reaches the record, with nothing
  # sampled. One equation is left, so this is the single-equation route.
  fitted <- character(0)
  seen <- NULL
  local_mocked_bindings(
    fit_bayesnec = function(..., model) {
      fitted <<- c(fitted, model)
      list(model = model)
    },
    expand_nec = function(object, ...) object,
    attach_bnec_record = function(out, requested, attempted, excluded,
                                  substitutions) {
      seen <<- list(requested = requested, attempted = attempted,
                    excluded = excluded)
      stop("record reached")
    },
    .package = "bayesnec"
  )
  msgs <- character(0)
  expect_error(
    withCallingHandlers(
      bnec(y ~ crf(x, c("ecxexp", "ecxll3")) + (nec | g) + (ec50 | g),
           data = gamma_group_data(), family = Gamma(link = "identity")),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    "record reached", fixed = TRUE
  )
  expect_identical(fitted, "ecxll3")
  expect_setequal(seen$requested, c("ecxexp", "ecxll3"))
  expect_identical(seen$attempted, "ecxll3")
  expect_identical(seen$excluded$model, "ecxexp")
  expect_match(seen$excluded$reason, "keeps no group-level term on \"g\"",
               fixed = TRUE)
  # Reported once, by message, as the exclusions for the family are.
  expect_length(grep("Dropping the model(s) ecxexp", msgs, fixed = TRUE), 1)
})

test_that("terms every equation keeps exclude nothing (#470)", {
  fitted <- character(0)
  local_mocked_bindings(
    fit_bayesnec = function(..., model) {
      fitted <<- c(fitted, model)
      stop("fit reached")
    },
    .package = "bayesnec"
  )
  msgs <- character(0)
  try(withCallingHandlers(
    bnec(y ~ crf(x, c("nec3param", "ecxll3")) + (nec | g) + (ec50 | g),
         data = gamma_group_data(), family = Gamma(link = "identity")),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  ), silent = TRUE)
  expect_identical(fitted, c("nec3param", "ecxll3"))
  expect_false(any(grepl("Dropping the model(s)", msgs, fixed = TRUE)))
})

test_that("a sig_val outside (0, 1) is refused once, before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  for (bad in list(-1, 0, 1, 2, c(0.01, 0.02), NA_real_)) {
    msg <- tryCatch(suppressMessages(
      bnec(y ~ crf(x, c("nec3param", "nec4param")), data = nec_data,
           sig_val = bad)
    ), error = conditionMessage)
    expect_match(msg, "`sig_val` must be one number strictly between 0 and 1",
                 fixed = TRUE)
  }
  expect_identical(calls, 0L)
})

test_that("a weights argument the method does not read is refused before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  msg <- tryCatch(suppressMessages(
    bnec(y ~ crf(x, c("nec3param", "nec4param")), data = nec_data,
         loo_controls = list(weights = list(method = "stacking", BB = FALSE)))
  ), error = conditionMessage)
  expect_match(msg, "BB apply to pseudobma weights", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("degenerate data are refused once, before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  set <- c("nec3param", "nec4param")
  run <- function(d, f = y ~ crf(x, c("nec3param", "nec4param")), ...) {
    msg <- tryCatch(suppressWarnings(suppressMessages(bnec(f, data = d, ...))),
                    error = conditionMessage)
    expect_no_match(msg, "None of the models")
    msg
  }
  d <- nec_data
  inf_x <- d
  inf_x$x[3] <- Inf
  expect_match(run(inf_x),
               "predictor column contains values that are not finite, in x at row(s) 3",
               fixed = TRUE)
  inf_y <- d
  inf_y$y[c(3, 5)] <- c(Inf, -Inf)
  expect_match(run(inf_y),
               "response column contains values that are not finite, in y at row(s) 3, 5",
               fixed = TRUE)
  zero <- d
  zero$x[1:2] <- 0
  expect_match(run(zero, y ~ crf(log(x), c("nec3param", "nec4param"))),
               "such as a zero under log(), is the usual cause", fixed = TRUE)
  expect_match(run(d[0, ]), "Your data have no rows", fixed = TRUE)
  expect_match(run(d[1, ]), "takes the single value", fixed = TRUE)
  const <- d
  const$x <- 1
  expect_match(run(const),
               "takes the single value 1 in 100 observations. A concentration-response curve needs observations at two or more",
               fixed = TRUE)
  low <- d
  low$trials[2] <- low$count[2] - 1L
  low$trials[4] <- 0L
  for (fam in c("binomial", "beta_binomial")) {
    msg <- run(low, count | trials(trials) ~ crf(x, c("nec3param",
                                                      "nec4param")),
               family = fam)
    expect_match(msg,
                 "The trials column \"trials\" must hold a positive whole number, and does not at row(s) 4",
                 fixed = TRUE, info = fam)
    expect_match(msg,
                 "The response \"count\" exceeds the trials column \"trials\" at row(s) 2",
                 fixed = TRUE, info = fam)
  }
  expect_identical(calls, 0L)
})

test_that("a rate() denominator of zero or less is refused once, before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  d <- data.frame(x = rep(c(0.1, 1, 10, 100), each = 5),
                  y = as.integer(rep(c(20, 15, 8, 2), each = 5)),
                  n = rep(2, 20))
  d$n[c(3, 7)] <- c(0, -1)
  msg <- tryCatch(
    suppressWarnings(suppressMessages(
      bnec(y | rate(n) ~ crf(x, c("nec3param", "nec4param")), data = d,
           family = poisson(link = "identity"))
    )),
    error = conditionMessage
  )
  expect_match(msg, "rate() denominator n is zero or negative at row(s) 3, 7",
               fixed = TRUE)
  expect_no_match(msg, "None of the models")
  expect_identical(calls, 0L)
})

test_that("an x_range that is not NA or an increasing pair is refused before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  for (bad in list(c(0.1, NA), c(NA, 2), c(2, 0.1), c(0.1, 1, 2), c(0, Inf),
                   "a")) {
    msg <- tryCatch(suppressMessages(
      bnec(y ~ crf(x, c("nec3param", "nec4param")), data = nec_data,
           x_range = bad)
    ), error = conditionMessage)
    expect_match(msg, "`x_range` must be NA, or two finite numbers in",
                 fixed = TRUE, info = deparse1(bad))
  }
  expect_identical(calls, 0L)
})

test_that("a timeout without R.utils is refused once, before any model", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    has_r_utils = function() FALSE,
    .package = "bayesnec"
  )
  msg <- tryCatch(suppressMessages(
    bnec(y ~ crf(x, c("nec3param", "nec4param")), data = nec_data,
         timeout = 60)
  ), error = conditionMessage)
  expect_match(msg, "Package \"R.utils\" is required to use the `timeout`",
               fixed = TRUE)
  expect_identical(calls, 0L)
  # amend() refuses it before fitting an added model.
  expect_error(amend(manec_example, add = "ecxlin", timeout = 60),
               "R.utils", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("the arguments removed in version 2.0 are refused, not ignored", {
  calls <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      calls <<- calls + 1L
      stop("the model loop should not start")
    },
    .package = "bayesnec"
  )
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = nec_data, model = "nec4param"),
    "Argument(s) `model` of bnec() were removed in version 2.0", fixed = TRUE
  )
  expect_error(
    bnec(y ~ crf(x, "nec3param"), data = nec_data, x_var = "x", y_var = "y"),
    "`x_var`, `y_var`", fixed = TRUE
  )
  expect_identical(calls, 0L)
})
