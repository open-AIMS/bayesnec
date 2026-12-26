# Use fixed posterior draws and censoring records so probabilities can be
# counted without sampling. Tests that evaluate packaged fitted curves keep
# their skip_on_cran() guards.

# A threshold fit whose stored nec posterior is the one given. nec() reads the
# stored posterior and its record, applies xform to both, and returns them, so
# this reproduces a fitted posterior with draws beyond the range.
with_ne_posterior <- function(fit, values, above = logical(length(values)),
                              below = logical(length(values)), upper = 10,
                              lower = 1) {
  attr(values, "censored") <- bayesnec:::censoring_record(upper, lower, above,
                                                          below)
  fit$ne_posterior <- values
  fit
}

# Eight draws on a prediction range of 1 to 10: five identified (2, 4, 6, 8,
# 9), two sampled above the range and marked censored above (12, 15), and one
# marked censored below (0.5).
eight_draws <- function(fit = nec4param) {
  with_ne_posterior(
    fit, c(2, 4, 6, 8, 9, 12, 15, 0.5),
    above = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE),
    below = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
}

quiet_exceedance <- function(...) {
  suppressWarnings(suppressMessages(exceedance(...)))
}

test_that("the result is one row with the documented columns", {
  out <- quiet_exceedance(eight_draws(), threshold = 5)
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 1)
  expect_equal(names(out), c("threshold", "prob", "prob_lower", "prob_upper",
                             "n_above", "n_below", "n_draws"))
  expect_equal(out$threshold, 5)
  expect_equal(out$n_above, 2)
  expect_equal(out$n_below, 1)
  expect_equal(out$n_draws, 8)
})

test_that("a threshold inside the range is decided by the record", {
  # Inside the range every draw is decided: 6, 8 and 9 exceed 5, the two draws
  # censored above exceed it whatever their value, and the draw censored below
  # 1 does not. 5 of 8.
  out <- quiet_exceedance(eight_draws(), threshold = 5)
  expect_equal(out$prob, 5 / 8)
  expect_equal(out$prob_lower, 5 / 8)
  expect_equal(out$prob_upper, 5 / 8)
  # At the lower bound the draw censored below lies at or below it, so it does
  # not exceed it, and the answer is still exact: every other draw exceeds 1.
  at_lower <- quiet_exceedance(eight_draws(), threshold = 1)
  expect_equal(at_lower$prob, 7 / 8)
  expect_equal(at_lower$prob_lower, at_lower$prob_upper)
})

test_that("a threshold beyond the upper end is reported as an interval", {
  # The record reports only >= 10, so neither censored draw is decidable
  # against 12. Their sampled values must not determine the probability.
  out <- quiet_exceedance(eight_draws(), threshold = 12)
  expect_true(is.na(out$prob))
  expect_equal(out$prob_lower, 0)
  expect_equal(out$prob_upper, 2 / 8)
  expect_equal(out$n_above, 2)
  # A threshold equal to the upper bound leaves the draws censored above open,
  # because the record states them as at or above the bound.
  at_upper <- quiet_exceedance(eight_draws(), threshold = 10)
  expect_true(is.na(at_upper$prob))
  expect_equal(c(at_upper$prob_lower, at_upper$prob_upper), c(0, 2 / 8))
  # Where nothing is censored above, a threshold beyond the upper end is
  # decided: no draw exceeds it.
  none_above <- with_ne_posterior(nec4param, c(2, 4, 6))
  beyond <- quiet_exceedance(none_above, threshold = 12)
  expect_equal(beyond$prob, 0)
  expect_equal(beyond$prob_lower, beyond$prob_upper)
})

test_that("a threshold below the lower end leaves the draws below it open", {
  # Every identified draw and both draws censored above exceed 0.5; the draw
  # censored below 1 may lie on either side of it.
  out <- quiet_exceedance(eight_draws(), threshold = 0.5)
  expect_true(is.na(out$prob))
  expect_equal(out$prob_lower, 7 / 8)
  expect_equal(out$prob_upper, 1)
})

test_that("a draw the record does not account for is left out", {
  # An NA that is censored at neither end could not be computed, and is left
  # out of both probabilities and of the count they are taken over.
  fit <- with_ne_posterior(
    nec4param, c(2, 6, NA, 12),
    above = c(FALSE, FALSE, FALSE, TRUE)
  )
  out <- quiet_exceedance(fit, threshold = 5)
  expect_equal(out$n_draws, 3)
  expect_equal(out$prob, 2 / 3)
  # With no draw left the probability is not defined.
  empty <- with_ne_posterior(nec4param, c(NA_real_, NA_real_))
  none <- quiet_exceedance(empty, threshold = 5)
  expect_equal(none$n_draws, 0)
  expect_true(is.na(none$prob))
  expect_true(is.na(none$prob_lower))
  expect_true(is.na(none$prob_upper))
})

test_that("a posterior without a record is compared by its values", {
  # A fit saved before records were kept has none, and every draw is then
  # compared by value.
  unrecorded <- manec_example
  attr(unrecorded$w_ne_posterior, "censored") <- NULL
  post <- suppressMessages(nec(unrecorded, posterior = TRUE))
  expect_null(attr(post, "censored"))
  out <- quiet_exceedance(unrecorded, threshold = 1.5)
  expect_equal(out$prob, mean(as.numeric(post) > 1.5))
  expect_equal(c(out$n_above, out$n_below, out$n_draws),
               c(0, 0, length(post)))
})

test_that("the EC50 of nec4param on a capped range counts its censored draws", {
  skip_on_cran()
  # With the range capped at 1.67, draws censored above it still exceed 1.65.
  # The probability must match the uncensored calculation on the full range.
  # The fractions are those of the release's fit, reproduced within Monte
  # Carlo error by the refitted one.
  x_min <- min(nec4param$fit$data$x)
  capped <- quiet_exceedance(nec4param, threshold = 1.65, estimate = "ecx",
                             ecx_val = 50, x_range = c(x_min, 1.67))
  expect_equal(capped$prob, 0.83, tolerance = 0.05)
  expect_equal(capped$prob_lower, capped$prob_upper)
  expect_equal(capped$n_above / capped$n_draws, 0.57, tolerance = 0.1)
  full <- quiet_exceedance(nec4param, threshold = 1.65, estimate = "ecx",
                           ecx_val = 50)
  expect_equal(full$n_above, 0)
  expect_equal(capped$prob, full$prob)
  # Beyond the cap the same draws are open.
  beyond <- quiet_exceedance(nec4param, threshold = 1.7, estimate = "ecx",
                             ecx_val = 50, x_range = c(x_min, 1.67))
  expect_true(is.na(beyond$prob))
  expect_equal(c(beyond$prob_lower, beyond$prob_upper), c(0, 0.57),
               tolerance = 0.1)
})

test_that("the estimator's own report is raised, not muffled", {
  skip_on_cran()
  x_min <- min(nec4param$fit$data$x)
  n <- length(nec4param$ne_posterior)
  expect_warning(
    exceedance(nec4param, threshold = 1.65, estimate = "ecx", ecx_val = 50,
               x_range = c(x_min, 1.67)),
    paste0("[0-9]+ of ", n, " draws")
  )
})

test_that("each estimate is read from its estimator's posterior", {
  skip_on_cran()
  # The draws compared are exactly the ones the estimator returns, so a
  # probability recomputed from that posterior is the one reported.
  post <- suppressMessages(nsec(ecx4param, posterior = TRUE))
  out <- quiet_exceedance(ecx4param, threshold = 1, estimate = "nsec")
  # No draw of this posterior is censored, so each is compared by its value.
  expect_equal(c(out$n_above, out$n_below), c(0, 0))
  expect_equal(out$prob, mean(as.numeric(post) > 1))
  expect_equal(out$n_draws, length(post))
  # nec() refuses a single smooth equation, and so does the default here.
  expect_error(exceedance(ecx4param, threshold = 1),
               "has no nec parameter")
})

test_that("a model set is compared through its model-averaged posterior", {
  # The model-averaged no-effect posterior of a set, with a record, as
  # expand_manec() writes it. The same eight draws, so the same counts.
  manec <- manec_example
  post <- eight_draws()$ne_posterior
  manec$w_ne_posterior <- post
  out <- quiet_exceedance(manec, threshold = 5)
  expect_equal(out$prob, 5 / 8)
  beyond <- quiet_exceedance(manec, threshold = 12)
  expect_equal(c(beyond$prob_lower, beyond$prob_upper), c(0, 2 / 8))
  # The mixed-set report of nec() comes through, because the estimate compared
  # is the N(S)EC it describes.
  expect_message(suppressWarnings(exceedance(manec, threshold = 5)),
                 "model-averaged N\\(S\\)EC")
})

test_that("a model set's ECx is compared with its censored draws counted", {
  skip_on_cran()
  x_min <- min(nec4param$fit$data$x)
  post <- suppressWarnings(ecx(manec_example, ecx_val = 50, posterior = TRUE,
                               x_range = c(x_min, 1.67)))
  cens <- attr(post, "censored")
  expect_true(any(cens$above))
  out <- quiet_exceedance(manec_example, threshold = 1, estimate = "ecx",
                          ecx_val = 50, x_range = c(x_min, 1.67))
  expected <- mean(cens$above | (!cens$above & as.numeric(post) > 1))
  expect_equal(out$prob, expected)
  expect_equal(out$n_above, sum(cens$above))
  expect_equal(out$prob_lower, out$prob_upper)
})

test_that("a hurdle fit is compared through its combined threshold", {
  # The combined threshold is the per-draw minimum. With equal component
  # ranges, it is censored above only when both components are; lower
  # censoring in either component also constrains the minimum.
  growth <- with_ne_posterior(
    nec4param, c(2, 4, 12, 15, 6, 9, 3, 8),
    above = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
  survival <- with_ne_posterior(
    nec4param, c(5, 3, 14, 7, 11, 2, 12, 0.5),
    above = c(FALSE, FALSE, TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
    below = c(FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE)
  )
  hurdle <- structure(list(growth = growth, survival = survival),
                      class = c("bayesnechurdlefit", "bnecfit"))
  # Combined per draw on the range 1 to 10: 2, 3, >=10, 7, 6, 2, 3, <=1.
  # 7 and 6 exceed 5, as does the draw censored above; 3 of 8.
  out <- quiet_exceedance(hurdle, threshold = 5)
  expect_equal(out$prob, 3 / 8)
  expect_equal(c(out$n_above, out$n_below, out$n_draws), c(1, 1, 8))
  beyond <- quiet_exceedance(hurdle, threshold = 12)
  expect_true(is.na(beyond$prob))
  expect_equal(c(beyond$prob_lower, beyond$prob_upper), c(0, 1 / 8))
  # which reaches a component, as it does in nec(): growth has 6, 9 and 8 above
  # 5 and two draws censored above.
  grow <- quiet_exceedance(hurdle, threshold = 5, which = "growth")
  expect_equal(grow$prob, 5 / 8)
  expect_equal(grow$n_above, 2)
})

test_that("a hurdle fit on unequal ranges leaves an unresolved minimum open", {
  # Growth censored at >= 8 and survival identified at 9 leave their minimum
  # known only within [8, 9]. Report it as censored above 8 rather than as an
  # identified 9, which would falsely decide exceedance of 8.5.
  growth <- with_ne_posterior(
    nec4param, c(2, 9, 5, 9),
    above = c(FALSE, TRUE, FALSE, TRUE), upper = 8
  )
  survival <- with_ne_posterior(
    nec4param, c(6, 9, 3, 12),
    above = c(FALSE, FALSE, FALSE, TRUE), upper = 10
  )
  hurdle <- structure(list(growth = growth, survival = survival),
                      class = c("bayesnechurdlefit", "bnecfit"))
  # 8.5 is inside survival's range and beyond the combined one, so neither
  # draw censored above 8 is decided: the result is an interval.
  out <- quiet_exceedance(hurdle, threshold = 8.5)
  expect_true(is.na(out$prob))
  expect_equal(c(out$prob_lower, out$prob_upper), c(0, 2 / 4))
  expect_equal(out$n_above, 2)
  # Below 8 both are decided: each lies at or above 8 and so exceeds 7.
  inside <- quiet_exceedance(hurdle, threshold = 7)
  expect_equal(inside$prob, 2 / 4)
  expect_equal(inside$prob_lower, inside$prob_upper)
})

test_that("the threshold is read on the scale xform returns", {
  # An increasing xform: the threshold is given on the transformed scale.
  plain <- quiet_exceedance(eight_draws(), threshold = 5)
  logged <- quiet_exceedance(eight_draws(), threshold = log(5), xform = log)
  expect_equal(logged[, -1], plain[, -1])
})

test_that("a decreasing xform reverses the direction of exceedance", {
  # Under xform = -x the draws are -2, -4, -6, -8, -9; the two censored above
  # 10 on the fitted scale are censored below -10, and the one censored below 1
  # is censored above -1, as xform_censoring() remaps them.
  neg <- function(x) -x
  out <- quiet_exceedance(eight_draws(), threshold = -5, xform = neg)
  # -2 and -4 exceed -5, and so does the draw at or above -1; the draws at or
  # below -10 do not. 3 of 8, which is the share of fitted-scale draws known to
  # lie below 5.
  expect_equal(out$prob, 3 / 8)
  expect_equal(out$prob_lower, out$prob_upper)
  expect_equal(c(out$n_above, out$n_below), c(1, 2))
  # Beyond the foot of the transformed range the draws censored below -10 are
  # open: every other draw exceeds -12.
  beyond <- quiet_exceedance(eight_draws(), threshold = -12, xform = neg)
  expect_true(is.na(beyond$prob))
  expect_equal(c(beyond$prob_lower, beyond$prob_upper), c(6 / 8, 1))
})

group_of <- function(fits, n = c(4L, 4L)) {
  bayesnec:::allot_class(
    list(fits = fits, group_var = "site", levels = names(fits), n = n),
    c("bayesnecgroupfit", "bnecfit")
  )
}

test_that("a group fit is compared level by level", {
  fits <- list(a = manec_example, b = manec_example)
  fits$b$w_ne_posterior <- eight_draws()$ne_posterior
  group <- group_of(fits)
  out <- quiet_exceedance(group, threshold = 5)
  expect_equal(out$level, c("a", "b"))
  expect_equal(names(out), c("level", "threshold", "prob", "prob_lower",
                             "prob_upper", "n_above", "n_below", "n_draws"))
  expect_equal(out[1, -1], quiet_exceedance(manec_example, threshold = 5),
               ignore_attr = TRUE)
  expect_equal(out$prob[2], 5 / 8)
  expect_equal(rownames(out), c("1", "2"))
  # Arguments are refused before any level is read.
  expect_error(exceedance(group, threshold = 5, ecx_val = 50),
               "ecx_val applies only")
})

# Two observed levels of a group-level term on one fit, so that the real
# pool = "none" machinery runs without sampling. observed_level_fit() must set
# observed_group, or each level's own estimator call finds the specification
# again and recurses.
observed_levels_of <- function(parts) {
  spec <- list(combinations = data.frame(plate = c("p1", "p2")),
               x = list(c(1, 2, 4), c(1, 2, 4)), n = c(3L, 3L),
               re_formula = NA)
  list(spec = spec, fit = function(object, spec, i, with_ne = FALSE) {
    part <- parts[[i]]
    part$observed_group <- spec$combinations[i, , drop = FALSE]
    part$level_x <- spec$x[[i]]
    part
  })
}

test_that("pool = \"none\" gives one row per group level (#725)", {
  case <- observed_levels_of(list(eight_draws(),
                                  with_ne_posterior(nec4param, c(2, 4, 6))))
  # Read the single-fit result before the mocks, which make every fit grouped.
  single <- quiet_exceedance(eight_draws(), threshold = 5)
  local_mocked_bindings(observed_level_spec = function(object) case$spec,
                        observed_level_fit = case$fit, .package = "bayesnec")
  out <- quiet_exceedance(nec4param, threshold = 5, pool = "none")
  expect_equal(out$level, c("plate=p1", "plate=p2"))
  expect_equal(names(out), c("level", "threshold", "prob", "prob_lower",
                             "prob_upper", "n_above", "n_below", "n_draws"))
  expect_equal(rownames(out), c("1", "2"))
  # Each row compares the draws nec() reports for that level, record included.
  expect_equal(out[1, -1], single, ignore_attr = TRUE)
  expect_equal(out$prob, c(5 / 8, 1 / 3))
  expect_equal(out$n_draws, c(8, 3))
  # Pooling is unchanged: the mixture of the two levels is one row.
  mixed <- quiet_exceedance(nec4param, threshold = 5, pool = "mixture")
  expect_equal(nrow(mixed), 1)
  expect_equal(names(mixed), names(out)[-1])
})

test_that("distinct combinations can have the same printed label", {
  case <- observed_levels_of(list(eight_draws(),
                                  with_ne_posterior(nec4param, c(2, 4, 6))))
  case$spec$combinations <- data.frame(plate = c("p1, lab=X", "p1"),
                                       lab = c("Y", "X, lab=Y"))
  local_mocked_bindings(observed_level_spec = function(object) case$spec,
                        observed_level_fit = case$fit, .package = "bayesnec")
  out <- quiet_exceedance(nec4param, threshold = 5, pool = "none")
  expect_equal(out$level, rep("plate=p1, lab=X, lab=Y", 2))
  expect_equal(out$prob, c(5 / 8, 1 / 3))
  expect_equal(out$n_above, c(2, 0))
  expect_equal(out$n_draws, c(8, 3))

  # Matching the same labels across equations would be ambiguous.
  local_mocked_bindings(
    pull_draw_index = function(...) list(nec4param = 1:2, ecx4param = 1:2),
    pull_equation = function(object, model) nec4param,
    .package = "bayesnec"
  )
  expect_error(quiet_exceedance(manec_example, threshold = 5, pool = "none"),
               "distinct labels for the observed groups")
})

test_that("pool on a grouped fit applies to the by column", {
  case <- observed_levels_of(list(eight_draws(),
                                  with_ne_posterior(nec4param, c(2, 4, 6))))
  local_mocked_bindings(observed_level_spec = function(object) case$spec,
                        observed_level_fit = case$fit, .package = "bayesnec")
  group <- group_of(list(a = nec4param, b = ecx4param), n = c(6L, 6L))
  # Each site has two plates. nec() mixes them within the site.
  out <- quiet_exceedance(group, threshold = 5, pool = "none")
  expect_equal(out$level, c("a", "b"))
  expect_equal(out, quiet_exceedance(group, threshold = 5))
  expect_equal(out[1, -1], quiet_exceedance(nec4param, threshold = 5))
  expect_true(is.na(out$prob[2]))
  expect_equal(out$n_draws[2], 0)
  expect_error(exceedance(group, threshold = 5, pool = "mixture"),
               "Pooling NEC values needs a nec parameter at every level")
})

test_that("a group whose draws are all censored keeps its bounds (#725)", {
  # Every draw of the second level lies at or above the upper bound of 10.
  censored <- with_ne_posterior(nec4param, c(12, 15, 20),
                                above = rep(TRUE, 3))
  case <- observed_levels_of(list(eight_draws(), censored))
  local_mocked_bindings(observed_level_spec = function(object) case$spec,
                        observed_level_fit = case$fit, .package = "bayesnec")
  # Inside the range every censored draw is known to exceed the threshold.
  inside <- quiet_exceedance(nec4param, threshold = 5, pool = "none")
  expect_equal(inside$prob[2], 1)
  expect_equal(inside$prob_lower[2], inside$prob_upper[2])
  expect_equal(c(inside$n_above[2], inside$n_draws[2]), c(3, 3))
  # Beyond the bound none of them is decidable, so the row is the full
  # interval rather than a probability read off the sampled values.
  beyond <- quiet_exceedance(nec4param, threshold = 12, pool = "none")
  expect_true(is.na(beyond$prob[2]))
  expect_equal(c(beyond$prob_lower[2], beyond$prob_upper[2]), c(0, 1))
  expect_equal(beyond$n_draws[2], 3)
})

test_that("pool = \"none\" reads nsec and ecx per level as well (#725)", {
  skip_on_cran()
  case <- observed_levels_of(list(nec4param, nec4param))
  local_mocked_bindings(observed_level_spec = function(object) case$spec,
                        observed_level_fit = case$fit, .package = "bayesnec")
  for (estimate in c("nsec", "ecx")) {
    args <- list(nec4param, threshold = 1.5, estimate = estimate,
                 pool = "none")
    if (estimate == "ecx") args$ecx_val <- 50
    out <- do.call(quiet_exceedance, args)
    expect_equal(out$level, c("plate=p1", "plate=p2"))
    # The probabilities are those of the draws the estimator reports for each
    # level, which is what exceedance() is defined to compare.
    post <- suppressWarnings(suppressMessages(do.call(
      if (estimate == "nsec") nsec else ecx,
      c(args[-(2:3)], list(posterior = TRUE))
    )))
    for (i in seq_along(out$level)) {
      expect_equal(out[i, -1],
                   bayesnec:::exceedance_from_draws(post[[i]], 1.5),
                   ignore_attr = TRUE)
    }
    # Every other pool returns one vector of draws, and so one row.
    for (pool in c("mixture", "mean_curve")) {
      args$pool <- pool
      pooled <- do.call(quiet_exceedance, args)
      expect_equal(nrow(pooled), 1)
      expect_false("level" %in% names(pooled))
    }
  }
})

# Mock each joint level with a packaged fit so estimator dispatch runs
# without sampling. The joint object's brmsfit supplies only a draw count;
# it is not a fitted posterior for these synthetic levels.
joint_of <- function(models = list(a = "nec4param", b = "ecx4param")) {
  bayesnec:::allot_class(
    list(fit = nec4param$fit, group_var = "site", levels = names(models),
         models = models, model = NA_character_,
         bayesnecformula = nec4param$bayesnecformula,
         level_spec = list(composed = TRUE)),
    c("bayesnecjointfit", "bnecfit")
  )
}

test_that("pooled grouped and joint fits give one probability", {
  fits <- list(a = with_ne_posterior(nec4param, c(2, 3, 4, 5)),
               b = with_ne_posterior(nec4param, c(6, 7, 8, 12),
                                     above = c(FALSE, FALSE, FALSE, TRUE)))
  group <- group_of(fits)
  joint <- joint_of(list(a = "nec4param", b = "nec4param"))
  local_mocked_bindings(
    joint_level_fit = function(object, level) fits[[level]],
    joint_row_levels = function(x) rep(x$levels, each = 4),
    .package = "bayesnec"
  )
  for (fit in list(group, joint)) {
    for (pool in c("mixture", "mean_estimate")) {
      draws <- suppressWarnings(suppressMessages(
        nec(fit, pool = pool, posterior = TRUE)
      ))
      out <- quiet_exceedance(fit, threshold = 5, pool = pool)
      expect_false("level" %in% names(out))
      expect_equal(out$n_draws, 4)
      expect_equal(out$prob, mean(draws > 5))
      expect_equal(out$n_above, sum(attr(draws, "censored")$above))
    }
  }
})

test_that("a mean curve accepts zero as a direct response target", {
  skip_on_cran()
  group <- group_of(list(a = nec4param, b = nec4param))
  joint <- joint_of(list(a = "nec4param", b = "nec4param"))
  local_mocked_bindings(
    joint_level_fit = function(object, level) nec4param,
    joint_row_levels = function(x) rep(x$levels, each = 4),
    .package = "bayesnec"
  )
  for (fit in list(group, joint)) {
    post <- suppressWarnings(ecx(fit, ecx_val = 0, type = "direct",
                                 pool = "mean_curve", resolution = 25,
                                 posterior = TRUE))
    out <- quiet_exceedance(fit, 1.5, estimate = "ecx", ecx_val = 0,
                            type = "direct", pool = "mean_curve", resolution = 25)
    expect_equal(out, bayesnec:::exceedance_from_draws(post, 1.5))
  }
})

test_that("grouped and joint fits refuse unused arguments before pooling", {
  group <- group_of(list(a = nec4param, b = nec4param))
  for (fit in list(group, joint_of())) {
    mean_ecx <- function(...) {
      exceedance(fit, 1.5, estimate = "ecx", pool = "mean_curve", ...)
    }
    expect_error(exceedance(fit, 1.5, nsec = FALSE),
                 "exceedance() does not use `nsec`", fixed = TRUE)
    expect_error(mean_ecx(which = "growth"), "`which` selects a component")
    expect_error(mean_ecx(hormesis_def = "max"), "hormesis_def has been removed")
    expect_error(mean_ecx(foo = 1), "exceedance() does not use `foo`", fixed = TRUE)
    expect_error(mean_ecx(resolution = 1), "must be at least 2")
    expect_error(mean_ecx(type = "units"), "type must be one of")
    expect_error(mean_ecx(ecx_val = -1), "greater than 0")
    expect_error(exceedance(fit, 1.5, estimate = "nsec", pool = "mean_curve",
                            which = "growth"), "`which` selects a component")
  }
})

test_that("a joint refit is compared level by level (#388)", {
  local_mocked_bindings(
    joint_level_fit = function(object, level) eight_draws(),
    .package = "bayesnec"
  )
  j <- joint_of()
  out <- quiet_exceedance(j, threshold = 5)
  expect_equal(out$level, c("a", "b"))
  expect_equal(names(out), c("level", "threshold", "prob", "prob_lower",
                             "prob_upper", "n_above", "n_below", "n_draws"))
  expect_equal(rownames(out), c("1", "2"))
  # The threshold level is compared on the draws the refit's nec() returns for
  # it, which are those of the single fit behind it, record included.
  expect_equal(out[1, -1], quiet_exceedance(eight_draws(), threshold = 5),
               ignore_attr = TRUE)
  expect_equal(out$prob[1], 5 / 8)
  # nec() returns NA draws where the level's equation has no nec parameter, and
  # says so. No probability is reported for a quantity nec() does not report.
  expect_message(suppressWarnings(exceedance(j, threshold = 5)),
                 "No NEC is defined at \"b\" \\(ecx4param\\)")
  expect_true(all(is.na(out[2, c("prob", "prob_lower", "prob_upper")])))
  expect_equal(out$n_draws[2], 0)
  # xform reaches each level's estimate and its censoring record.
  beyond <- quiet_exceedance(j, threshold = -12, xform = function(x) -x)
  expect_equal(beyond[1, -1],
               quiet_exceedance(eight_draws(), threshold = -12,
                                xform = function(x) -x),
               ignore_attr = TRUE)
  # Arguments are refused before any level is read.
  expect_error(exceedance(j, threshold = 5, ecx_val = 50),
               "ecx_val applies only")
  expect_error(exceedance(j, threshold = 5, posterior = TRUE),
               "posterior is not an argument")
  expect_error(exceedance(j, threshold = Inf), "finite")
})

test_that("a joint refit reads nsec, ecx and no_effect through its methods", {
  skip_on_cran()
  local_mocked_bindings(
    joint_level_fit = function(object, level) nec4param,
    .package = "bayesnec"
  )
  j <- joint_of()
  single_nsec <- quiet_exceedance(nec4param, threshold = 1.5,
                                  estimate = "nsec")
  out <- quiet_exceedance(j, threshold = 1.5, estimate = "nsec")
  expect_equal(out[1, -1], single_nsec, ignore_attr = TRUE)
  expect_equal(out[2, -1], single_nsec, ignore_attr = TRUE)
  ecx50 <- quiet_exceedance(j, threshold = 1.5, estimate = "ecx",
                            ecx_val = 50)
  expect_equal(ecx50[2, -1],
               quiet_exceedance(nec4param, threshold = 1.5, estimate = "ecx",
                                ecx_val = 50),
               ignore_attr = TRUE)
  # no_effect = TRUE is passed on to the refit's nec(), which then reads the
  # NSEC off the smooth level's curve and the nec parameter at the other.
  ne <- quiet_exceedance(j, threshold = 1.5, no_effect = TRUE)
  expect_equal(ne[1, -1], quiet_exceedance(nec4param, threshold = 1.5),
               ignore_attr = TRUE)
  expect_equal(ne[2, -1], single_nsec, ignore_attr = TRUE)
})

test_that("the arguments are validated", {
  fit <- eight_draws()
  expect_error(exceedance(fit, threshold = "a"), "threshold")
  expect_error(exceedance(fit, threshold = c(1, 2)), "threshold")
  expect_error(exceedance(fit, threshold = NA_real_), "threshold")
  expect_error(exceedance(fit, threshold = Inf), "finite")
  expect_error(exceedance(fit, threshold = 5, estimate = "ec50"),
               "should be one of")
  # An effect level with a no-effect estimate would otherwise be ignored.
  expect_error(exceedance(fit, threshold = 5, ecx_val = 50),
               "ecx_val applies only to estimate = \"ecx\"")
  expect_error(exceedance(fit, threshold = 5, estimate = "ecx",
                          ecx_val = c(10, 50)), "ecx_val")
  expect_error(exceedance(fit, threshold = 5, posterior = TRUE),
               "posterior is not an argument")
  expect_error(exceedance(data.frame(x = 1), threshold = 5),
               "no applicable method")
  # Refuse no_effect under a non-NEC estimate instead of ignoring it.
  expect_error(exceedance(fit, threshold = 5, estimate = "nsec",
                          no_effect = TRUE),
               "no_effect applies only to estimate = \"nec\"")
  expect_error(exceedance(fit, threshold = 5, estimate = "ecx", ecx_val = 50,
                          no_effect = TRUE),
               "no_effect applies only to estimate = \"nec\"")
  check <- bayesnec:::check_exceedance_args
  expect_invisible(check(5, "nsec", 10, FALSE, list(no_effect = FALSE)))
  expect_invisible(check(5, "nec", 10, FALSE, list(no_effect = TRUE)))
})

test_that("exceedance names itself when refusing an unused argument", {
  expect_error(exceedance(nec4param, 1, foo = 1),
               "exceedance() does not use `foo`", fixed = TRUE)
})
