skip_unless_full_suite()

# Check the contrast between the two highest tested concentrations before
# fitting. Decline from the control measures effect size, not flattening.
# These tests compile no Stan programs.

set.seed(390)

# Helper: build the model frame the check expects, as bnec() does.
flat_bdat <- function(formula, data) {
  model.frame(bayesnecformula(formula), data = data, run_par_checks = TRUE)
}

flat_x <- rep(c(0, 1, 2, 4), each = 4)
# The two highest levels differ: the response has not flattened.
declining_y <- c(1.02, 0.98, 1.01, 0.99,
                 0.90, 0.92, 0.88, 0.91,
                 0.80, 0.83, 0.78, 0.81,
                 0.60, 0.62, 0.58, 0.61)
# The two highest levels agree: the response has flattened.
flattened_y <- c(1.02, 0.98, 1.01, 0.99,
                 0.90, 0.92, 0.88, 0.91,
                 0.80, 0.83, 0.78, 0.81,
                 0.79, 0.82, 0.80, 0.81)

declining_counts <- c(40, 42, 38, 41,
                      30, 32, 28, 31,
                      20, 22, 19, 21,
                      8, 10, 7, 9)
flattened_counts <- c(40, 42, 38, 41,
                      30, 32, 28, 31,
                      20, 22, 19, 21,
                      21, 19, 22, 20)

declining_successes <- c(19, 20, 19, 20,
                         16, 15, 17, 16,
                         11, 10, 12, 11,
                         4, 5, 3, 4)
flattened_successes <- c(19, 20, 19, 20,
                         16, 15, 17, 16,
                         11, 10, 12, 11,
                         12, 10, 11, 11)

still_declining <- "is still declining at the top of the series"

test_that("a gaussian response is reported where its top two levels differ", {
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = flat_x, y = declining_y))
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    still_declining
  )
  # The means and the levels compared are named, so that the report can be
  # checked against the data without recomputing it.
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    "falls from 0.805 to 0.602 as x rises from 2 to 4"
  )
  # Pin what the report says about the threshold priors. It is the one claim
  # about the priors rather than the data, and it must follow the declaration.
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    "priors are bounded to the tested range, so they exclude a threshold"
  )
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity"),
                             asymptote_observed = FALSE),
    "put a threshold above the tested range in their tail"
  )
  flat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = flat_x, y = flattened_y))
  expect_silent(check_response_flattened(flat, gaussian(link = "identity")))
})

test_that("a decline close to zero retains its contrast without asymptote advice", {
  set.seed(42)
  conc <- c(0, 0.5, 1, 2, 4, 8, 16, 32)
  p <- c(1, 0.98, 0.9, 0.5, 0.1, 0.02, 0.02, 0.005)
  d <- data.frame(conc = rep(conc, each = 6), n = 100)
  d$surv <- rbinom(nrow(d), d$n, rep(p, each = 6))
  bdat <- flat_bdat(surv | trials(n) ~ crf(conc, "nec4param"), d)
  msg <- capture_messages(check_response_flattened(
    bdat, binomial(link = "identity")
  ))
  expect_length(msg, 1)
  expect_match(msg, still_declining, fixed = TRUE)
  expect_match(msg, "0.333% of the control mean", fixed = TRUE)
  expect_false(grepl("lower asymptote may not be identified", msg,
                     fixed = TRUE))
  expect_false(grepl("asymptote_observed = FALSE", msg, fixed = TRUE))

  declared <- capture_messages(check_response_flattened(
    bdat, binomial(link = "identity"), asymptote_observed = FALSE
  ))
  expect_match(declared, still_declining, fixed = TRUE)
  expect_match(declared,
               "The lower asymptote may not be identified by this design",
               fixed = TRUE)
  expect_match(declared, "put a threshold above the tested range in their tail",
               fixed = TRUE)
  expect_false(grepl("declare it with asymptote_observed = FALSE", declared,
                     fixed = TRUE))

  d$surv[d$conc == 16] <- c(28, 30, 32, 29, 31, 30)
  d$surv[d$conc == 32] <- c(8, 9, 10, 11, 12, 10)
  bdat <- flat_bdat(surv | trials(n) ~ crf(conc, "nec4param"), d)
  msg <- capture_messages(check_response_flattened(
    bdat, binomial(link = "identity")
  ))
  expect_match(msg, "10% of the control mean", fixed = TRUE)
  expect_match(msg, "The lower asymptote may not be identified", fixed = TRUE)
  expect_match(msg, "asymptote_observed = FALSE", fixed = TRUE)
})

test_that("the five-percent gate includes its boundary and signed Gaussian means", {
  x <- rep(c(0, 1, 2, 4), each = 4)
  y <- c(100.1, 99.9, 100.1, 99.9,
         50.1, 49.9, 50.1, 49.9,
         10.1, 9.9, 10.1, 9.9,
         5.1, 4.9, 5.1, 4.9)
  report <- function(response) {
    bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                      data.frame(x = x, y = response))
    capture_messages(check_response_flattened(
      bdat, gaussian(link = "identity")
    ))
  }
  at_boundary <- report(y)
  expect_match(at_boundary, "5% of the control mean", fixed = TRUE)
  expect_false(grepl("lower asymptote may not be identified", at_boundary,
                     fixed = TRUE))
  above <- report(replace(y, 13:16, y[13:16] + 0.1))
  expect_match(above, "The lower asymptote may not be identified", fixed = TRUE)

  near_negative <- report(replace(y, 13:16, -y[13:16] / 10))
  expect_match(near_negative, "-0.5% of the control mean", fixed = TRUE)
  expect_false(grepl("lower asymptote may not be identified", near_negative,
                     fixed = TRUE))
  far_negative <- report(replace(y, 13:16, -y[13:16] * 4))
  expect_match(far_negative, "The lower asymptote may not be identified",
               fixed = TRUE)
})

test_that("a non-positive control mean leaves the advisory available", {
  y <- c(-0.1, 0.1, -0.1, 0.1,
         1.01, 0.99, 1.01, 0.99,
         0.81, 0.79, 0.81, 0.79,
         0.61, 0.59, 0.61, 0.59)
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = flat_x, y = y))
  msg <- capture_messages(check_response_flattened(
    bdat, gaussian(link = "identity")
  ))
  expect_match(msg, "A control-relative percentage is unavailable", fixed = TRUE)
  expect_match(msg, "The lower asymptote may not be identified", fixed = TRUE)
})

test_that("control means use each block's fitted response scale", {
  binomial_block <- list(
    x = c(0, 0, 1), successes = c(1, 1, 1), trials = c(1, 9, 10),
    spec = flatness_spec("binomial")
  )
  expect_equal(flatness_level_mean(binomial_block, 0), 0.2)
  expect_true(is.na(flatness_level_mean(binomial_block, 2)))

  rate_block <- list(
    x = c(0, 0, 1), y = c(1, 3, 2), denominator = c(1, 9, 10),
    spec = flatness_spec("poisson")
  )
  expect_equal(flatness_level_mean(rate_block, 0), 0.4)
})

test_that("a high lower asymptote is not reported", {
  # A sublethal response that falls by a fifth and then flattens is complete;
  # effect size alone must not trigger the report.
  y <- c(1.02, 0.98, 1.01, 0.99,
         0.90, 0.92, 0.88, 0.91,
         0.81, 0.83, 0.80, 0.82,
         0.80, 0.82, 0.81, 0.81)
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), data.frame(x = flat_x, y = y))
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
})

test_that("a response that rises at the top is not reported", {
  y <- rev(declining_y)
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), data.frame(x = flat_x, y = y))
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
})

test_that("the Gamma row is fitted on the log link", {
  # stats::Gamma() defaults to the inverse link, which reverses the sign of the
  # contrast and would report a declining response as a rising one.
  expect_identical(flatness_spec("Gamma")$family$link, "log")
  expect_identical(flatness_spec("poisson")$family$link, "log")
  expect_identical(flatness_spec("negbinomial")$family$family, "quasipoisson")
  bdat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = declining_y * 10))
  expect_message(
    check_response_flattened(bdat, Gamma(link = "identity")),
    still_declining
  )
  flat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = flattened_y * 10))
  expect_silent(check_response_flattened(flat, Gamma(link = "identity")))
})

test_that("the count families are assessed under a quasipoisson variance", {
  bdat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = declining_counts))
  flat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = flattened_counts))
  for (family in list(poisson(link = "identity"),
                      brms::negbinomial(link = "identity"))) {
    expect_message(check_response_flattened(bdat, family), still_declining)
    expect_silent(check_response_flattened(flat, family))
  }
})

test_that("a zero count at the highest concentration marks the response floor", {
  d <- data.frame(x = flat_x,
                  y = c(declining_counts[1:12], rep(0, 4)))
  d_positive <- d
  d_positive$y[13:16] <- c(0, 0, 0, 1)
  for (family in list(poisson(link = "identity"),
                      brms::negbinomial(link = "identity"),
                      brms::zero_inflated_poisson(link = "identity"),
                      brms::zero_inflated_negbinomial(link = "identity"))) {
    frame <- function(data) flat_bdat(y ~ crf(x, "nec3param"), data)
    expect_silent(check_response_flattened(frame(d), family))
    expect_message(check_response_flattened(frame(d_positive), family),
                   still_declining)
  }
})

test_that("the zero-inflated count families are assessed whole", {
  # They are not two-block families here: zi is held constant and no curve is
  # fitted on it, so the check runs on the whole response.
  zi_y <- declining_counts
  zi_y[c(2, 7)] <- 0
  bdat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = zi_y))
  blocks <- flatness_blocks(flat_x, zi_y, NULL, NULL,
                            "zero_inflated_poisson")
  expect_named(blocks, "response")
  expect_message(
    check_response_flattened(
      bdat, brms::zero_inflated_poisson(link = "identity")
    ),
    still_declining
  )
})

test_that("a binomial response is assessed on its counts", {
  d <- data.frame(x = flat_x, succ = declining_successes, tr = 20)
  bdat <- flat_bdat(succ | trials(tr) ~ crf(x, "nec3param"), d)
  d_flat <- data.frame(x = flat_x, succ = flattened_successes, tr = 20)
  flat <- flat_bdat(succ | trials(tr) ~ crf(x, "nec3param"), d_flat)
  for (family in list(binomial(link = "identity"),
                      brms::beta_binomial(link = "identity"))) {
    expect_message(check_response_flattened(bdat, family), still_declining)
    expect_silent(check_response_flattened(flat, family))
  }
  # The proportion is reported, not the count.
  expect_message(
    check_response_flattened(bdat, binomial(link = "identity")),
    "the mean proportion falls from 0.55 to 0.2 as x rises from 2 to 4"
  )
})

test_that("zero survivors at the highest concentration mark the response floor", {
  d <- data.frame(
    conc = c(0, 6.218, 12.437, 25.074, 50.148, 80.236, 100.295),
    y = c(179, 187, 193, 186, 172, 41, 0),
    n = 200
  )
  d_positive <- d
  d_positive$y[7] <- 10
  d_flat <- d
  d_flat$y[6] <- 0
  for (family in list(binomial(link = "identity"),
                      brms::beta_binomial(link = "identity"))) {
    frame <- function(data) {
      flat_bdat(y | trials(n) ~ crf(conc, "nec3param"), data)
    }
    expect_silent(check_response_flattened(frame(d), family))
    expect_message(check_response_flattened(frame(d_positive), family),
                   still_declining)
    expect_silent(check_response_flattened(frame(d_flat), family))
  }
})

test_that("a bernoulli response is assessed with the dispersion fixed", {
  # One trial per observation leaves no dispersion to estimate.
  expect_identical(flatness_spec("bernoulli")$family$family, "binomial")
  x <- rep(c(0, 1, 2, 4), each = 10)
  y <- c(rep(1, 10), c(rep(1, 8), 0, 0), c(rep(1, 5), rep(0, 5)),
         c(1, rep(0, 9)))
  bdat <- flat_bdat(y ~ crf(x, "nec3param"), data.frame(x = x, y = y))
  expect_message(
    check_response_flattened(bdat, brms::bernoulli(link = "identity")),
    still_declining
  )
  y_flat <- c(rep(1, 10), c(rep(1, 8), 0, 0), c(rep(1, 5), rep(0, 5)),
              c(rep(1, 5), rep(0, 5)))
  flat <- flat_bdat(y ~ crf(x, "nec3param"), data.frame(x = x, y = y_flat))
  expect_silent(
    check_response_flattened(flat, brms::bernoulli(link = "identity"))
  )
  y_floor <- y
  y_floor[x == 4] <- 0
  floor <- flat_bdat(y ~ crf(x, "nec3param"),
                     data.frame(x = x, y = y_floor))
  expect_silent(check_response_flattened(floor,
                                         brms::bernoulli(link = "identity")))
})

test_that("a beta response is assessed under a quasibinomial variance", {
  # Var = mu (1 - mu) / (1 + phi) is mu (1 - mu) times a constant, which is
  # what quasibinomial fits, so no beta regression is needed.
  expect_identical(flatness_spec("beta")$family$family, "quasibinomial")
  expect_identical(flatness_spec("beta")$kind, "plain")
  bdat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = declining_y * 0.9))
  expect_message(
    check_response_flattened(bdat, brms::Beta(link = "identity")),
    still_declining
  )
  flat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = flattened_y * 0.9))
  expect_silent(
    check_response_flattened(flat, brms::Beta(link = "identity"))
  )
})

test_that("a rate() contrast is taken on the rate scale", {
  # The counts rise at the highest concentration and the rate falls, because
  # the exposure doubled. The denominator enters as offset(log(denominator)),
  # so the contrast follows the rate.
  d <- data.frame(
    x = flat_x,
    count = c(100, 110, 95, 105, 80, 85, 75, 82, 30, 28, 32, 30,
              30, 34, 28, 32),
    expo = c(rep(10, 12), rep(20, 4))
  )
  bdat <- flat_bdat(count | rate(expo) ~ crf(x, "nec3param"), d)
  expect_message(
    check_response_flattened(bdat, poisson(link = "identity")),
    "the mean rate falls from 3 to 1.55 as x rises from 2 to 4"
  )
  # The same counts with the denominator held at 1 are rising, so the contrast
  # would report nothing. The difference is the offset and nothing else.
  d_flat <- d
  d_flat$expo <- 1
  bdat_flat <- flat_bdat(count | rate(expo) ~ crf(x, "nec3param"), d_flat)
  expect_silent(
    check_response_flattened(bdat_flat, poisson(link = "identity"))
  )
})

test_that("a hormesis design is assessed against the top of its own series", {
  # The response rises above the control before it falls. The rule never reads
  # the control, so the peak cannot be mistaken for it.
  y <- c(1.00, 1.02, 0.98, 1.01,
         1.38, 1.42, 1.40, 1.39,
         0.30, 0.32, 0.28, 0.31,
         0.29, 0.31, 0.30, 0.30)
  bdat <- flat_bdat(y ~ crf(x, "nechorme"), data.frame(x = flat_x, y = y))
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
  y[13:16] <- c(0.18, 0.20, 0.17, 0.19)
  bdat <- flat_bdat(y ~ crf(x, "nechorme"), data.frame(x = flat_x, y = y))
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    still_declining
  )
})

test_that("a response with a non-positive control mean is still assessed", {
  # A log-ratio or centred response must not be skipped because a ratio to
  # the control would be undefined.
  y <- declining_y - 1
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), data.frame(x = flat_x, y = y))
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    still_declining
  )
})

# ---- the two blocks of a hurdle fit ----------------------------------------

hurdle_frame <- function(x, y) {
  flat_bdat(y ~ crf(x, "nec3param"), data.frame(x = x, y = y))
}

hurdle_family <- brms::hurdle_gamma(link = "identity", link_hu = "identity")

test_that("a hurdle survival block still falling is reported by name", {
  # The commonest incomplete design there is: a dilution series whose survival
  # is still falling at the undiluted end. There is one proportion per
  # concentration, so no rule built on replication within a level applies.
  x <- rep(c(0, 1, 2, 4), each = 12)
  alive <- c(rep(1, 12), c(rep(1, 11), 0), c(rep(1, 8), rep(0, 4)),
             c(rep(1, 2), rep(0, 10)))
  y <- ifelse(alive == 1, rep(c(5.0, 5.2, 4.9, 5.1), length.out = 48), 0)
  bdat <- hurdle_frame(x, y)
  msg <- capture_messages(check_response_flattened(bdat, hurdle_family))
  expect_length(grep("The survival block is still declining", msg), 1)
  expect_length(grep("The response block is still declining", msg), 0)
})

test_that("a hurdle response block still falling is reported by name", {
  x <- rep(c(0, 1, 2, 4), each = 12)
  alive <- rep(c(rep(1, 8), rep(0, 4)), 4)
  y <- numeric(length(x))
  y[alive == 1] <- rep(c(10.0, 10.4, 9.8, 10.2, 8.0, 8.3, 7.8, 8.1,
                         6.0, 6.2, 5.8, 6.1, 3.0, 3.2, 2.8, 3.1),
                       length.out = sum(alive))
  bdat <- hurdle_frame(x, y)
  msg <- capture_messages(check_response_flattened(bdat, hurdle_family))
  expect_length(grep("The response block is still declining", msg), 1)
  expect_length(grep("The survival block is still declining", msg), 0)
})

test_that("hurdle blocks receive control-relative advice separately", {
  x <- rep(c(0, 1, 2, 4), each = 100)
  alive <- c(rep(1, 100), rep(c(1, 0), c(70, 30)),
             rep(c(1, 0), c(20, 80)), rep(c(1, 0), c(2, 98)))
  y <- numeric(length(x))
  for (i in seq_along(c(0, 1, 2, 4))) {
    at <- which(x == c(0, 1, 2, 4)[i] & alive == 1)
    y[at] <- c(10, 8, 5, 3)[i] + rep(c(-0.1, 0.1), length.out = length(at))
  }
  bdat <- hurdle_frame(x, y)
  msg <- capture_messages(check_response_flattened(bdat, hurdle_family))
  expect_match(msg, "The survival block is still declining", fixed = TRUE)
  expect_match(msg, "The response block is still declining", fixed = TRUE)
  expect_match(msg, "2% of the control mean", fixed = TRUE)
  expect_match(msg, "30% of the control mean", fixed = TRUE)
  expect_match(msg, "identified for the response block", fixed = TRUE)
  expect_false(grepl("identified for the survival block", msg, fixed = TRUE))
})

test_that("a hurdle response block is assessed against its own two levels", {
  # Nothing survived the highest concentration, so the response block has no
  # observations there and its two highest levels are not the design's.
  x <- rep(c(0, 1, 2, 4), each = 10)
  alive <- c(rep(1, 30), rep(0, 10))
  y <- numeric(length(x))
  y[1:10] <- c(10.0, 10.4, 9.8, 10.2, 10.1, 9.9, 10.3, 9.7, 10.0, 10.2)
  y[11:20] <- c(8.0, 8.3, 7.8, 8.1, 8.2, 7.9, 8.4, 7.7, 8.0, 8.1)
  y[21:30] <- c(3.0, 3.2, 2.8, 3.1, 3.3, 2.9, 3.4, 2.7, 3.0, 3.1)
  bdat <- hurdle_frame(x, y)
  msg <- capture_messages(check_response_flattened(bdat, hurdle_family))
  # The levels named for the response block are 1 and 2, not 2 and 4.
  expect_length(grep("The response block .*rises from 1 to 2", msg), 1)
  expect_length(grep("The survival block", msg), 0)
})

test_that("the hurdle survival block reads the raw counts", {
  # survival_by_x() clamps its proportions to [eps, 1 - eps] so that Stan can
  # fit them under an identity link, and those values are not the observed
  # proportions where any were 0 or 1.
  x <- rep(c(0, 1, 2, 4), each = 10)
  y <- c(rep(2, 10), rep(2, 10), rep(2, 10), rep(0, 10))
  blocks <- flatness_blocks(x, y, NULL, NULL, hurdle_family)
  expect_identical(blocks$survival$successes, c(10, 10, 10, 0))
  expect_identical(blocks$survival$trials, c(10, 10, 10, 10))
  observed <- blocks$survival$successes / blocks$survival$trials
  expect_false(any(observed %in% survival_by_x(x, y)$y))
  # An observed zero floor does not need a contrast, even when the raw counts
  # separate the two highest concentrations completely.
  result <- flatness_contrast(blocks$survival)
  expect_identical(result$status, "skipped")
  bdat <- hurdle_frame(x, y)
  msg <- capture_messages(check_response_flattened(bdat, hurdle_family))
  expect_length(grep("The survival block", msg), 0)
})

# ---- edge cases -------------------------------------------------------------

test_that("fewer than two predictor levels is passed over in silence", {
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = rep(1, 8), y = declining_y[1:8]))
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
})

test_that("a design with no replication is passed over in silence", {
  # One observation per predictor value gives a saturated factor fit with no
  # contrast. Skip this ordinary continuous-predictor layout, otherwise every
  # fit of the package example data would receive an advisory.
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = c(0, 1, 2, 4),
                               y = c(1, 0.9, 0.8, 0.6)))
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
  expect_silent(
    check_response_flattened(bdat, gaussian(link = "identity"),
                             pool_dispersion = FALSE)
  )
})

test_that("nec_data, which every vignette fits, is passed over", {
  # 100 rows at 100 distinct predictor values.
  bdat <- flat_bdat(y ~ crf(x, "nec3param"), nec_data)
  expect_silent(
    check_response_flattened(bdat, brms::Beta(link = "identity"))
  )
})

test_that("an unreplicated binomial design falls back to a fixed dispersion", {
  # One composite sample of twenty individuals per dilution has no replicate
  # vessels to estimate quasibinomial dispersion. Test individuals, as the
  # hurdle survival block does for the same counts.
  d <- data.frame(x = c(0, 1, 2, 4), succ = c(20, 16, 11, 2), tr = 20)
  bdat <- flat_bdat(succ | trials(tr) ~ crf(x, "nec3param"), d)
  for (family in list(binomial(link = "identity"),
                      brms::beta_binomial(link = "identity"))) {
    expect_message(check_response_flattened(bdat, family), still_declining)
  }
  # The same counts as a hurdle survival block give the same p-value, which is
  # the agreement the fallback exists for.
  survival <- list(x = d$x, successes = d$succ, trials = rep(20, 4),
                   spec = list(family = binomial(), kind = "matrix",
                               offset = FALSE))
  as_binomial <- flatness_contrast(
    list(x = d$x, successes = d$succ, trials = rep(20, 4),
         spec = flatness_spec("binomial"))
  )
  expect_identical(as_binomial$status, "tested")
  expect_equal(as_binomial$p_value, flatness_contrast(survival)$p_value)
  # Replicate vessels support quasibinomial dispersion. Assert the p-value: both
  # routes report "tested", which alone cannot detect an incorrect fallback.
  replicated <- list(x = rep(c(2, 4), each = 3),
                     successes = c(11, 10, 12, 4, 5, 3),
                     trials = rep(20, 6), spec = flatness_spec("binomial"))
  kept <- flatness_contrast(replicated)
  expect_identical(kept$status, "tested")
  forced <- replicated
  forced$spec$family <- binomial()
  expect_gt(kept$p_value, 10 * flatness_contrast(forced)$p_value)
})

test_that("a binomial block with one individual per level is passed over", {
  # With fixed dispersion, information comes from individuals. One trial at each
  # level gives deviance p = 0.048 for (1, 0), but exact conditional p = 0.5; do
  # not treat that pair as sufficient information.
  x <- seq_len(30)
  y <- rep(c(1, 0), length.out = 30)
  bdat <- flat_bdat(y ~ crf(x, "nec3param"), data.frame(x = x, y = y))
  expect_silent(
    check_response_flattened(bdat, brms::bernoulli(link = "identity"))
  )
  survival <- list(x = x, successes = y, trials = rep(1, 30),
                   spec = list(family = binomial(), kind = "matrix",
                               offset = FALSE))
  expect_identical(flatness_contrast(survival)$status, "skipped")
  # Twenty individuals at one observation per level is informative, and is
  # assessed.
  informative <- list(x = c(0, 1, 2, 4), successes = c(20, 16, 11, 2),
                      trials = rep(20, 4),
                      spec = list(family = binomial(), kind = "matrix",
                                  offset = FALSE))
  expect_identical(flatness_contrast(informative)$status, "tested")
})

test_that("a replicated response with no variation reports that it could not", {
  y <- rep(c(1, 0.9, 0.8, 0.8), each = 4)
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = flat_x, y = y))
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity"),
                             pool_dispersion = FALSE),
    "could not"
  )
})

test_that("a gaussian dispersion is pooled or local as the fit's own is", {
  # bnec() fits a single sigma across the series unless a disp() term is
  # supplied, so pooling is the assumption the fit itself makes. With a disp()
  # term the two levels supply their own.
  y <- declining_y
  y[1:8] <- c(1.30, 0.70, 1.25, 0.75, 1.20, 0.60, 1.15, 0.65)
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), data.frame(x = flat_x, y = y))
  blocks <- flatness_blocks(flat_x, y, NULL, NULL, gaussian())
  pooled <- flatness_contrast(blocks$response, pool_dispersion = TRUE)
  local <- flatness_contrast(blocks$response, pool_dispersion = FALSE)
  # The low levels are noisy and the top two are not, so pooling their variance
  # gives the larger p-value of the two.
  expect_gt(pooled$p_value, local$p_value)
  expect_silent(check_response_flattened(bdat, gaussian(link = "identity")))
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity"),
                             pool_dispersion = FALSE),
    still_declining
  )
})

test_that("a family with no row is passed over", {
  expect_null(flatness_spec("weibull"))
  expect_identical(flatness_blocks(flat_x, declining_y, NULL, NULL, "weibull"),
                   list())
})

test_that("a binomial family with no trials term is passed over", {
  # Entry points reject missing trials before this report. A direct call must
  # remain silent rather than assess a contrast without its denominators.
  expect_identical(
    flatness_blocks(flat_x, declining_successes, NULL, NULL,
                    binomial(link = "identity")),
    list()
  )
  bdat <- flat_bdat(y ~ crf(x, "nec3param"),
                    data.frame(x = flat_x, y = declining_successes))
  expect_silent(
    check_response_flattened(bdat, binomial(link = "identity"))
  )
})

test_that("the predictor is named as the formula wrote it", {
  # The model frame holds the predictor transformed, so a fit on log
  # concentrations reports log concentrations. Naming the expression is what
  # stops one being read as the other.
  d <- data.frame(x = exp(flat_x), y = declining_y)
  bdat <- flat_bdat(y ~ crf(log(x), "nec4param"), d)
  expect_message(
    check_response_flattened(bdat, gaussian(link = "identity")),
    "as log\\(x\\) rises from 2 to 4"
  )
})

# ---- the grouped route ------------------------------------------------------

test_that("each level of a grouped call is assessed on its own", {
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_y, flattened_y),
    site = rep(c("incomplete", "complete"), each = 16)
  )
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), d)
  msg <- capture_messages(
    check_response_flattened(bdat, gaussian(link = "identity"),
                             group = d$site)
  )
  expect_length(grep("level \"incomplete\"", msg), 1)
  expect_length(grep("level \"complete\"", msg), 0)
})

test_that("a near-zero group does not suppress advice for another group", {
  near <- c(1.01, 0.99, 1.01, 0.99,
            0.50, 0.49, 0.51, 0.50,
            0.021, 0.019, 0.021, 0.019,
            0.0041, 0.0039, 0.0041, 0.0039)
  d <- data.frame(x = rep(flat_x, 2),
                  y = c(near, declining_y),
                  site = rep(c("near", "high"), each = 16))
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), d)
  msg <- capture_messages(check_response_flattened(
    bdat, gaussian(link = "identity"), group = d$site
  ))
  expect_match(msg, 'the response of level "near" is still declining',
               ignore.case = TRUE)
  expect_match(msg, 'the response of level "high" is still declining',
               ignore.case = TRUE)
  expect_match(msg, '0.4% of the control mean', fixed = TRUE)
  expect_match(msg, 'The lower asymptote may not be identified for the response of level "high"',
               fixed = TRUE)
  expect_false(grepl('identified for the response of level "near"', msg,
                     fixed = TRUE))
})

test_that("an unset group label does not enter a control mean", {
  d <- data.frame(x = flat_x, y = declining_y,
                  site = rep("one", length(flat_x)))
  d$site[1] <- NA_character_
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), d)
  msg <- capture_messages(check_response_flattened(
    bdat, gaussian(link = "identity"), group = d$site
  ))
  expect_match(msg, 'the response of level "one" is still declining',
               ignore.case = TRUE)
})

test_that("a grouped count response skips only levels with a zero floor", {
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_counts[1:12], rep(0, 4), declining_counts),
    site = rep(c("zero floor", "positive end"), each = length(flat_x))
  )
  bdat <- flat_bdat(y ~ crf(x, "nec3param"), d)
  msg <- capture_messages(check_response_flattened(
    bdat, poisson(link = "identity"), group = d$site
  ))
  expect_length(grep("level \"zero floor\"", msg), 0)
  expect_length(grep("level \"positive end\"", msg), 1)
})

test_that("a per-level block list is honoured", {
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_y, declining_y),
    site = rep(c("a", "b"), each = 16)
  )
  bdat <- flat_bdat(y ~ crf(x, "nec4param"), d)
  msg <- capture_messages(
    check_response_flattened(
      bdat, gaussian(link = "identity"), group = d$site,
      blocks = list(a = "response", b = character(0))
    )
  )
  expect_length(grep("level \"a\"", msg), 1)
  expect_length(grep("level \"b\"", msg), 0)
})

# ---- the priors that make the report relevant -------------------------------

test_that("a complete prior for every sensitive row silences the report", {
  nec_prior <- brms::prior_string("normal(1, 1)", nlpar = "nec")
  bot_prior <- brms::prior_string("normal(0, 1)", nlpar = "bot")
  expect_identical(
    uses_response_range_defaults(NULL, "nec4param",
                                 gaussian(link = "identity")),
    c(response = TRUE)
  )
  expect_identical(
    uses_response_range_defaults(nec_prior + bot_prior, "nec4param",
                                 gaussian(link = "identity")),
    c(response = FALSE)
  )
  # A partial prior does not silence it: fill_missing_priors() fills the
  # omitted rows from the same defaults.
  expect_identical(
    uses_response_range_defaults(nec_prior, "nec4param",
                                 gaussian(link = "identity")),
    c(response = TRUE)
  )
  # An equation estimating none of bot, nec or ec50 is not sensitive.
  expect_identical(
    uses_response_range_defaults(NULL, c("ecxlin", "ecxexp", "ecxsigm"),
                                 gaussian(link = "identity")),
    c(response = FALSE)
  )
})

test_that("ecxflat in a set neither raises nor silences the report (#485)", {
  # It estimates none of bot, nec or ec50, so it adds no sensitive row, and a
  # prior complete for the other equations still silences the report.
  fam <- gaussian(link = "identity")
  expect_identical(uses_response_range_defaults(NULL, "ecxflat", fam),
                   c(response = FALSE))
  nec_prior <- brms::prior_string("normal(1, 1)", nlpar = "nec")
  bot_prior <- brms::prior_string("normal(0, 1)", nlpar = "bot")
  for (p in list(NULL, nec_prior, nec_prior + bot_prior)) {
    expect_identical(
      uses_response_range_defaults(p, c("nec4param", "ecxflat"), fam),
      uses_response_range_defaults(p, "nec4param", fam)
    )
  }
  for (grp in c("all", "ecx", "decline")) {
    expect_identical(
      uses_response_range_defaults(NULL, mod_groups[[grp]], hurdle_family),
      uses_response_range_defaults(NULL, setdiff(mod_groups[[grp]], "ecxflat"),
                                   hurdle_family),
      info = grp
    )
  }
})

test_that("the two blocks of a hurdle fit are silenced separately", {
  response_prior <- brms::prior_string("normal(1, 1)", nlpar = "nec")
  survival_prior <- brms::prior_string("normal(1, 1)", nlpar = "hunec")
  expect_identical(
    uses_response_range_defaults(response_prior, "nec3param", hurdle_family),
    c(response = FALSE, survival = TRUE)
  )
  expect_identical(
    uses_response_range_defaults(survival_prior, "nec3param", hurdle_family),
    c(response = TRUE, survival = FALSE)
  )
})

test_that("a survival block with none of bot, nec or ec50 is not sensitive", {
  # paste0() returns the bare prefix "hu" for an empty set of rows, which no
  # supplied prior can name, so the block was always reported as sensitive.
  for (m in c("ecxlin", "ecxexp", "ecxsigm", "ecxflat")) {
    expect_identical(uses_response_range_defaults(NULL, m, hurdle_family),
                     c(response = FALSE, survival = FALSE), info = m)
    expect_identical(
      uses_response_range_defaults(NULL, m, hurdle_family, affected = "bot"),
      c(response = FALSE, survival = FALSE), info = m
    )
  }
  expect_identical(
    uses_response_range_defaults(NULL, "nec4param", hurdle_family,
                                 model_survival = "ecxexp"),
    c(response = TRUE, survival = FALSE)
  )
  expect_identical(
    uses_response_range_defaults(NULL, "ecxexp", hurdle_family,
                                 model_survival = "nec4param"),
    c(response = FALSE, survival = TRUE)
  )
})

# A hurdle response whose survival falls between the two highest
# concentrations while the survivors' response stays flat.
declining_survival <- function() {
  x <- rep(c(0, 1, 2, 4), each = 12)
  alive <- c(rep(1, 12), c(rep(1, 11), 0), c(rep(1, 8), rep(0, 4)),
             c(rep(1, 2), rep(0, 10)))
  data.frame(x = x,
             y = ifelse(alive == 1, rep(c(5.0, 5.2, 4.9, 5.1), 12), 0))
}

test_that("bnec() reports no survival block whose equation has no bot", {
  d <- declining_survival()
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("mock fit"),
    .package = "bayesnec"
  )
  survival_report <- "The survival block is still declining"
  report_of <- function(...) {
    msg <- capture_messages(try(bnec(..., data = d, family = hurdle_family),
                                silent = TRUE))
    length(grep(survival_report, msg))
  }
  # The survival block of a curve with bot and nec is reported, so the data
  # do raise the report.
  expect_identical(report_of(y ~ crf(x, "nec4param")), 1L)
  for (m in c("ecxexp", "ecxsigm", "ecxflat")) {
    expect_identical(report_of(stats::as.formula(
      paste0("y ~ crf(x, \"", m, "\")")
    )), 0L, info = m)
  }
  expect_identical(
    report_of(y ~ crf(x, "nec4param", survival = "ecxexp")), 0L
  )
  # A grouped fit reads the same function for each level.
  d2 <- rbind(transform(d, site = "a"), transform(d, site = "b"))
  msg <- capture_messages(try(
    bnec(y ~ crf(x, "ecxexp", by = site), data = d2,
         family = hurdle_family, factorise = TRUE),
    silent = TRUE
  ))
  expect_length(grep("still declining", msg), 0)
})

test_that("the declaration needs no floor where no equation estimates bot", {
  # Under a log link the mu block has no floor. An ecxexp survival block has no
  # bot, so a bot prior for the response block is all the declaration needs.
  d <- declining_survival()
  # Unvalidated: validate_family() without a link source assigns identity.
  log_family <- brms::hurdle_gamma(link = "log", link_hu = "identity")
  bdat <- flat_bdat(y ~ crf(x, "ecxexp"), d)
  expect_silent(bayesnec:::check_asymptote_declaration(
    bdat, log_family, "ecxexp", asymptote_observed = FALSE
  ))
  bot_prior <- brms::prior_string("gamma(2, 1)", nlpar = "bot")
  expect_silent(bayesnec:::check_asymptote_declaration(
    bdat, log_family, "nec4param", asymptote_observed = FALSE,
    prior = bot_prior, model_survival = "ecxexp"
  ))
  # Without the bot prior the response block still has no floor.
  expect_error(
    bayesnec:::check_asymptote_declaration(
      bdat, log_family, "nec4param", asymptote_observed = FALSE,
      model_survival = "ecxexp"
    ),
    "\"log\" link", fixed = TRUE
  )
})

# ---- placement --------------------------------------------------------------

test_that("the report is raised once per bnec() call, not once per equation", {
  d <- data.frame(x = flat_x, y = declining_y)
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("mock fit"),
    .package = "bayesnec"
  )
  msg <- capture_messages(
    expect_error(
      bnec(y ~ crf(x, c("nec3param", "nec4param", "necsigm")), d,
           family = gaussian(link = "identity")),
      "None of the model"
    )
  )
  expect_length(grep(still_declining, msg), 1)
})

test_that("a complete prior for every equation silences the bnec() report", {
  d <- data.frame(x = flat_x, y = declining_y)
  nec_prior <- brms::prior_string("normal(1, 1)", nlpar = "nec")
  bot_prior <- brms::prior_string("normal(0, 1)", nlpar = "bot")
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("mock fit"),
    .package = "bayesnec"
  )
  msg <- capture_messages(
    expect_error(
      bnec(y ~ crf(x, "nec4param"), d, family = gaussian(link = "identity"),
           prior = nec_prior + bot_prior),
      "mock fit"
    )
  )
  expect_length(grep(still_declining, msg), 0)
})

test_that("a grouped fit reports every level once and marks the inner calls", {
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_y, declining_y),
    site = rep(c("a", "b"), each = 16)
  )
  marked <- logical(0)
  local_mocked_bindings(
    bnec = function(...) {
      marked <<- c(marked, isTRUE(list(...)[[".bayesnec_flatness_checked"]]))
      list()
    },
    .package = "bayesnec"
  )
  msg <- capture_messages(
    bnec_unmocked(y ~ crf(x, "nec4param", by = site), d,
                  family = gaussian(link = "identity"), factorise = TRUE)
  )
  # Both levels are named, in one message raised before either was fitted.
  expect_length(grep(still_declining, msg), 1)
  expect_length(grep("level \"a\".*\n.*level \"b\"", msg), 1)
  expect_identical(marked, c(TRUE, TRUE))
})

# ---- a call that sets asymptote_observed = FALSE ---------------------------

# Part of the sentence that advises setting asymptote_observed = FALSE.
declare_advice <- "declare it with asymptote_observed = FALSE"

test_that("a declared call is not advised to declare (#449)", {
  # The advice to set asymptote_observed = FALSE is dropped, and the sentence
  # on the threshold priors describes the priors the declaration builds.
  bdat <- flat_bdat(y ~ crf(x, "nec4param"),
                    data.frame(x = flat_x, y = declining_y))
  fam <- gaussian(link = "identity")
  undeclared <- capture_messages(check_response_flattened(bdat, fam))
  declared <- capture_messages(
    check_response_flattened(bdat, fam, asymptote_observed = FALSE)
  )
  expect_length(undeclared, 1)
  expect_length(declared, 1)
  expect_match(undeclared, declare_advice, fixed = TRUE)
  expect_match(declared, still_declining, fixed = TRUE)
  expect_false(grepl(declare_advice, declared, fixed = TRUE))
  advice <- bayesnec:::declaration_advice(fam, declining_y)
  expect_true(nzchar(advice))
  expect_match(advice, "removes the upper bound of the nec and ec50 priors",
               fixed = TRUE)
  expect_false(grepl(advice, declared, fixed = TRUE))
  expect_match(declared, "where information beyond the design is available.\n",
               fixed = TRUE)
  expect_identical(
    bayesnec:::declaration_advice(fam, declining_y, asymptote_observed = FALSE),
    ""
  )
})

test_that("bnec passes the declaration to the report (#449)", {
  d <- data.frame(x = flat_x, y = declining_y)
  local_mocked_bindings(
    fit_bayesnec = function(...) stop("mock fit"),
    .package = "bayesnec"
  )
  report <- function(declared) {
    msg <- capture_messages(
      expect_error(
        bnec(y ~ crf(x, "nec4param"), d, family = gaussian(link = "identity"),
             asymptote_observed = declared),
        "mock fit"
      )
    )
    msg[grepl(still_declining, msg, fixed = TRUE)]
  }
  undeclared <- report(TRUE)
  declared <- report(FALSE)
  expect_length(undeclared, 1)
  expect_length(declared, 1)
  expect_match(undeclared, declare_advice, fixed = TRUE)
  expect_false(grepl(declare_advice, declared, fixed = TRUE))
})

test_that("a grouped fit passes the declaration to the report (#449)", {
  # Covers the abbreviation `asymptote = FALSE` as well as the full name.
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_y, declining_y),
    site = rep(c("a", "b"), each = 16)
  )
  local_mocked_bindings(
    bnec = function(...) list(),
    .package = "bayesnec"
  )
  report <- function(...) {
    msg <- capture_messages(
      bnec_unmocked(y ~ crf(x, "nec4param", by = site), d,
                    family = gaussian(link = "identity"), ..., factorise = TRUE)
    )
    msg[grepl(still_declining, msg, fixed = TRUE)]
  }
  undeclared <- report()
  expect_length(undeclared, 1)
  expect_match(undeclared, declare_advice, fixed = TRUE)
  for (declared in list(report(asymptote_observed = FALSE),
                        report(asymptote = FALSE))) {
    expect_length(declared, 1)
    expect_match(declared, "level \"b\"", fixed = TRUE)
    expect_false(grepl(declare_advice, declared, fixed = TRUE))
  }
})

test_that("a grouped fit refuses an invalid declaration before any report (#449)", {
  # With family = NULL the first message would name the family chosen. An
  # invalid value must be refused before that message is printed.
  d <- data.frame(
    x = rep(flat_x, 2),
    y = c(declining_y, declining_y),
    site = rep(c("a", "b"), each = 16)
  )
  local_mocked_bindings(
    bnec = function(...) stop("bnec() reached"),
    .package = "bayesnec"
  )
  msg <- capture_messages(
    expect_error(
      bnec_unmocked(y ~ crf(x, "nec4param", by = site), d,
                    asymptote_observed = NA, factorise = TRUE),
      "asymptote_observed", fixed = TRUE
    )
  )
  expect_identical(msg, character(0))
})

# ---- calibration ------------------------------------------------------------

test_that("the report rate on a flat top is near the stated alpha", {
  # On a flat top, the null contrast is zero. Check that the realised reporting
  # rate is near alpha across these simulated replicates.
  skip_on_cran()
  set.seed(3901)
  reps <- 500
  x <- rep(c(0, 1, 2, 4, 8), each = 4)
  mu <- rep(c(1, 0.7, 0.4, 0.25, 0.25), each = 4)
  spec <- flatness_spec("gaussian")
  rate <- function(generate, pool) {
    mean(vapply(seq_len(reps), function(i) {
      result <- flatness_contrast(generate(), alpha = 0.05,
                                  pool_dispersion = pool)
      isTRUE(result$declining)
    }, logical(1)))
  }
  gaussian_block <- function() {
    list(x = x, y = rnorm(length(x), mu, 0.1), spec = spec)
  }
  # Two standard errors of a 500-replicate proportion at 0.05 is 0.019.
  expect_lt(rate(gaussian_block, TRUE), 0.1)
  expect_lt(rate(gaussian_block, FALSE), 0.1)
  p <- c(1, 0.7, 0.4, 0.25, 0.25)
  survival_block <- function() {
    list(x = c(0, 1, 2, 4, 8), successes = rbinom(5, 20, p),
         trials = rep(20, 5),
         spec = list(family = binomial(), kind = "matrix", offset = FALSE))
  }
  expect_lt(rate(survival_block, TRUE), 0.1)
  # And the rule has power where the top is genuinely still falling.
  mu_declining <- rep(c(1, 0.7, 0.5, 0.35, 0.2), each = 4)
  declining_block <- function() {
    list(x = x, y = rnorm(length(x), mu_declining, 0.1), spec = spec)
  }
  expect_gt(rate(declining_block, TRUE), 0.5)
})

test_that("a non-finite control level is not replaced by the lowest finite one", {
  d <- data.frame(x = rep(c(0, 1, 2, 4), each = 4), y = declining_y)
  bdat <- flat_bdat(y ~ crf(log(x), "nec3param"), d)
  msg <- paste(capture_messages(
    check_response_flattened(bdat, gaussian(link = "identity"))
  ), collapse = "")
  expect_match(msg, still_declining)
  expect_match(msg, "control-relative percentage is unavailable", fixed = TRUE)
  expect_match(msg, "is not finite", fixed = TRUE)
  expect_false(grepl("of the control mean", msg, fixed = TRUE))
  # The advice is kept although the lowest finite level is far above the top.
  expect_match(msg, "default nec and ec50 priors", fixed = TRUE)
})
