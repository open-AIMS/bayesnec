skip_unless_full_suite()

# Levels are fitted independently and model-averaged within level.
# Use manec_example as each fitted level to check validation, dispatch and
# crossed weights without repeated sampling.

fake_group_fit <- function(fits = list(a = manec_example, b = manec_example)) {
  out <- list(fits = fits, group_var = "site", levels = names(fits),
              formula = manec_example$bayesnecformula,
              data = manec_example$mod_fits[[1]]$fit$data,
              family = manec_example$mod_fits[[1]]$fit$family,
              n = rep(50L, length(fits)))
  bayesnec:::allot_class(out, c("bayesnecgroupfit", "bnecfit"))
}

test_that("a by column must exist, be categorical, and have >1 level", {
  d <- data.frame(x = 1:20, y = runif(20), site = rep(c("a", "b"), 10),
                  one = "only", num = rep(1:2, 10))
  expect_error(bnec(y ~ crf(x, "nec3param", by = nope), d, factorise = TRUE),
               "not a column")
  # A numeric column is almost always a predictor that belongs in crf(), so
  # treating it as a factor would hide the mistake.
  expect_error(bnec(y ~ crf(x, "nec3param", by = num), d, factorise = TRUE),
               "numeric")
  expect_error(bnec(y ~ crf(x, "nec3param", by = one), d, factorise = TRUE),
               "nothing to compare")
  expect_error(bnec(y ~ crf(x, "nec3param", by = c("a", "b")), d,
                    factorise = TRUE),
               "must be a bare column name")
})

test_that("a level too small to support a fit is refused", {
  # Each level is a complete concentration-response model in its own right.
  d <- data.frame(x = 1:20, y = runif(20),
                  site = c(rep("a", 18), "b", "b"))
  expect_error(
    bnec(y ~ crf(x, "nec3param", by = site), d, factorise = TRUE),
    "fewer than 4 observations"
  )
})

test_that("a missing value is refused before the first level is fitted", {
  # Validate the whole data frame before any level compiles or samples.
  # Report the original row number, not its position within a level.
  d <- data.frame(x = rep(1:10, 2), y = rep(seq(0.9, 0.1, length = 10), 2),
                  site = rep(c("a", "b"), each = 10))
  d$y[14] <- NA
  msgs <- capture.output(
    msg <- tryCatch(bnec(y ~ crf(x, "nec3param", by = site), d,
                         factorise = TRUE),
                    error = conditionMessage),
    type = "message"
  )
  expect_match(msg, "1 row\\(s\\) with missing values")
  expect_match(msg, "at row\\(s\\) 14")
  # Nothing was fitted: a grouped fit announces every level it starts, so the
  # absence of that message is what says the loop was never entered.
  expect_false(any(grepl("Fitting level", msgs)))
})

test_that("crossed_group_weights requires the right class", {
  expect_error(crossed_group_weights(manec_example), "bayesnecgroupfit")
})

test_that("crossed weights are the outer product of the per-level weights", {
  # The identity stage 1 rests on: levels partition the data disjointly and
  # share no parameters, so elpd is additive and under pseudo-BMA the crossed
  # weight of a combination is the product of its per-level weights.
  gf <- fake_group_fit()
  cw <- crossed_group_weights(gf)
  expect_named(cw$per_level, c("a", "b"))
  w <- manec_example$mod_stats$wi
  names(w) <- rownames(manec_example$mod_stats)
  expect_equal(cw$per_level$a, w)
  # best combination is the per-level argmax, and its weight the product
  expect_equal(unname(cw$best_combination),
               rep(names(w)[which.max(w)], 2))
  expect_equal(cw$best_weight, max(w)^2)
})

test_that("the diagonal is over models common to every level and sums to 1", {
  # The diagonal answers a different question from the unrestricted maximum:
  # which single equation best describes every level.
  gf <- fake_group_fit()
  cw <- crossed_group_weights(gf)
  expect_setequal(cw$common_models, rownames(manec_example$mod_stats))
  expect_equal(sum(cw$diagonal), 1)
  # sorted decreasing, so the first entry is the best common form
  expect_false(is.unsorted(rev(cw$diagonal)))
})

test_that("the diagonal only covers models every level actually fitted", {
  # A model dropped from one level by check_models() cannot be the common form.
  one_model <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  gf <- fake_group_fit(list(a = manec_example, b = one_model))
  cw <- crossed_group_weights(gf)
  expect_equal(cw$common_models, "nec4param")
  expect_equal(names(cw$diagonal), "nec4param")
})

test_that("crossed holds every combination's weight, named by level", {
  gf <- fake_group_fit()
  cw <- crossed_group_weights(gf)
  w <- cw$per_level
  expect_equal(unname(cw$crossed), outer(as.vector(w$a), as.vector(w$b)))
  expect_equal(dimnames(cw$crossed), list(a = names(w$a), b = names(w$b)))
  expect_equal(max(cw$crossed), cw$best_weight)
  # diagonal is the same-equation cells of the table, rescaled
  same <- vapply(cw$common_models, function(m) cw$crossed[m, m], numeric(1))
  expect_equal(cw$diagonal, sort(same / sum(same), decreasing = TRUE))
})

test_that("crossed has one dimension per level beyond two levels", {
  one_model <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  gf <- fake_group_fit(list(a = manec_example, b = manec_example,
                            c = one_model))
  cw <- crossed_group_weights(gf)
  w <- cw$per_level$a
  expect_equal(dim(cw$crossed), c(length(w), length(w), 1L))
  expect_named(dimnames(cw$crossed), c("a", "b", "c"))
  m <- names(w)
  expect_equal(cw$crossed[m[1], m[2], "nec4param"], w[[1]] * w[[2]])
})

test_that("a crossed table over one million cells is not built", {
  n <- nrow(manec_example$mod_stats)
  k <- ceiling(6 / log10(n)) + 1
  fits <- stats::setNames(rep(list(manec_example), k), paste0("l", seq_len(k)))
  expect_message(cw <- crossed_group_weights(fake_group_fit(fits)),
                 "crossed is NULL")
  expect_true("crossed" %in% names(cw))
  expect_null(cw$crossed)
  expect_equal(cw$best_weight, max(cw$per_level[[1]])^k)
})

test_that("a single-model level contributes a weight of exactly 1", {
  one_model <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  gf <- fake_group_fit(list(a = one_model, b = one_model))
  cw <- crossed_group_weights(gf)
  expect_equal(unname(cw$per_level$a), 1)
  expect_equal(cw$best_weight, 1)
})

test_that("per-level estimates come back as one row per level", {
  skip_if(Sys.getenv("NOT_CRAN") == "")
  gf <- fake_group_fit()
  out <- nec(gf)
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 2)
  expect_setequal(out$level, c("a", "b"))
  # Read estimate columns by name: posterior draws and custom quantiles change
  # the returned shape. Append censoring marks after the numeric columns.
  expect_equal(names(out), c("level", "Q50", "Q2.5", "Q97.5",
                             "bound_Q50", "bound_Q2.5", "bound_Q97.5"))
  # the same fit at both levels must give the same numbers -- the map must not
  # be reordering or recycling anything
  expect_equal(out$Q50[1], out$Q50[2])
  # manec_example is identified inside its own grid, so nothing is a bound.
  expect_true(all(unlist(out[c("bound_Q50", "bound_Q2.5", "bound_Q97.5")]) ==
                    ""))
})

# Forwarded posterior and prob_vals arguments must not turn draws or
# truncated quantile vectors into apparently valid estimate tables.

test_that("posterior = TRUE returns each level with its censoring record", {
  skip_if(Sys.getenv("NOT_CRAN") == "")
  gf <- fake_group_fit()
  out <- nec(gf, posterior = TRUE)
  expect_named(out, gf$levels)
  expect_equal(out$a, nec(gf$fits$a, posterior = TRUE))
  expect_identical(attr(out$a, "censored"),
                   attr(nec(gf$fits$a, posterior = TRUE), "censored"))
  ecx_draws <- ecx(gf, posterior = TRUE)
  expect_named(ecx_draws, gf$levels)
  expect_equal(attr(ecx_draws, "x_control"),
               setNames(rep(bayesnec:::control_x(gf$fits$a), 2), gf$levels))
  expect_named(nsec(gf, posterior = TRUE), gf$levels)
  expect_named(ecnsec(gf, posterior = TRUE), gf$levels)
})

test_that("grouped absolute effects match the pooled NSEC draws", {
  skip_on_cran()
  gf <- fake_group_fit()
  for (pool in c("none", "mixture", "mean_estimate", "mean_curve")) {
    ns <- suppressWarnings(suppressMessages(nsec(
      gf, posterior = TRUE, pool = pool, resolution = 30
    )))
    effect <- suppressWarnings(suppressMessages(ecnsec(
      gf, posterior = TRUE, pool = pool, resolution = 30
    )))
    if (identical(pool, "none")) {
      for (level in names(ns)) {
        expect_identical(effect[[level]],
                         attr(ns[[level]], "ecnsec_relativeP"))
      }
    } else {
      expect_identical(as.numeric(effect),
                       as.numeric(attr(ns, "ecnsec_relativeP")))
    }
  }
})

test_that("shared controls find the upper grid bound of model-set levels", {
  gf <- fake_group_fit()
  controls <- bayesnec:::shared_level_control(
    gf$fits, list(x_control = "shared")
  )
  expect_equal(controls$x_range,
               range(manec_example$mod_fits[[1]]$fit$data$x))
})

test_that("mixture weighting and common bounds survive grouped pooling", {
  a <- c(1, 2, NA_real_, 4)
  b <- c(5, 6, 7, 8)
  attr(a, "censored") <- bayesnec:::censoring_record(
    3, 0, c(FALSE, FALSE, TRUE, FALSE), rep(FALSE, 4))
  attr(b, "censored") <- bayesnec:::censoring_record(
    8, 0, rep(FALSE, 4), rep(FALSE, 4))
  out <- bayesnec:::pool_estimate_draws(list(a = a, b = b), c(1, 3),
                                        "mixture", seed = 1)
  expect_length(out, 4)
  expect_equal(as.integer(table(attr(out, "level"))), c(1L, 3L))
  expect_true(all(attr(out, "censored")$above[out > 3]))
  expect_equal(attr(out, "censored")$upper, 3)
})

test_that("a non-default prob_vals is carried through, not truncated", {
  skip_if(Sys.getenv("NOT_CRAN") == "")
  gf <- fake_group_fit()
  # Five quantiles, in nec()'s required central/lower/upper order. Reading
  # positions 1:3 dropped the last two without a word.
  out <- nec(gf, prob_vals = c(0.5, 0.05, 0.95, 0.25, 0.75))
  q <- c("Q50", "Q5", "Q95", "Q25", "Q75")
  expect_equal(names(out), c("level", q, paste0("bound_", q)))
  expect_equal(nrow(out), 2)
})

# Use manec_example on a grid ending inside its posterior to test censoring
# marks without sampling. Expand once because every equation is predicted.
censored_level <- local({
  fit <- NULL
  function() {
    if (is.null(fit)) {
      fs <- manec_example$mod_fits
      forms <- lapply(fs, function(z) z$bayesnecformula)
      x_range <- c(min(fs[["ecx4param"]]$fit$data$x), 0.9)
      fit <<- bayesnec:::allot_class(
        suppressMessages(suppressWarnings(bayesnec:::expand_manec(
          fs, formula = forms, x_range = x_range, resolution = 50
        ))),
        c("bayesmanecfit", "bnecfit")
      )
    }
    fit
  }
})

# The number and the mark a level's own fit reports, in the form the group
# table holds them: the numbers as they were, and "" where there is no record.
own_estimate <- function(e) {
  bound <- attr(e, "censored_summary")$bound
  list(values = unname(as.numeric(e)), names = names(e),
       bound = if (is.null(bound)) rep("", length(e)) else bound)
}

expect_level_agrees <- function(out, row, e) {
  own <- own_estimate(e)
  expect_identical(unname(unlist(out[row, own$names])), own$values)
  expect_identical(unname(unlist(out[row, paste0("bound_", own$names)])),
                   own$bound)
}

test_that("the table marks a censored level as its own fit does", {
  skip_if(Sys.getenv("NOT_CRAN") == "")
  cens <- censored_level()
  gf <- fake_group_fit(list(a = cens, b = manec_example))
  out <- suppressMessages(suppressWarnings(nec(gf)))
  own_a <- suppressMessages(suppressWarnings(nec(cens)))
  own_b <- suppressMessages(suppressWarnings(nec(manec_example)))
  # The fixture must be censored above, or every mark checked here is empty.
  expect_true(any(attr(own_a, "censored_summary")$bound == ">="))
  expect_level_agrees(out, 1, own_a)
  # An uncensored level is unchanged: its numbers are its own nec(), and none
  # of its entries is marked.
  expect_null(attr(own_b, "censored_summary"))
  expect_level_agrees(out, 2, own_b)
  # A column survives the subsetting and stacking that would drop an attribute.
  expect_identical(out[1, "bound_Q50"],
                   attr(own_a, "censored_summary")$bound[1])
  expect_identical(rbind(out, out)$bound_Q97.5, rep(out$bound_Q97.5, 2))
})

test_that("nsec() and ecx() on the group agree with each level's own fit", {
  skip_if(Sys.getenv("NOT_CRAN") == "")
  cens <- censored_level()
  gf <- fake_group_fit(list(a = cens, b = manec_example))
  # Above: an ECx50 the curves do not reach before 0.9.
  x_top <- c(min(manec_example$mod_fits[[1]]$fit$data$x), 0.9)
  out <- suppressWarnings(ecx(gf, ecx_val = 50, x_range = x_top))
  for (i in 1:2) {
    own <- suppressWarnings(ecx(gf$fits[[i]], ecx_val = 50, x_range = x_top))
    expect_level_agrees(out, i, own)
  }
  expect_true(any(out$bound_Q50 == ">="))
  # Below: a grid starting at 2.5 leaves the crossings before its foot, so
  # the marks are "<=" rather than ">=".
  out <- suppressWarnings(nsec(gf, x_range = c(2.5, 3.2), resolution = 50))
  for (i in 1:2) {
    own <- suppressWarnings(nsec(gf$fits[[i]], x_range = c(2.5, 3.2),
                                 resolution = 50))
    expect_level_agrees(out, i, own)
  }
  expect_true(any(out$bound_Q50 == "<="))
  expect_false(any(unlist(out[grep("^bound_", names(out))]) == ">="))
})

test_that("the marks are each record's bound vector, and empty without one", {
  plain <- c(Q50 = 1.2, Q2.5 = 0.5, Q97.5 = 1.4)
  marked <- c(Q50 = 0.9, Q2.5 = 0.5, Q97.5 = 0.9)
  attr(marked, "censored_summary") <- list(bound = c(">=", "", ">="))
  out <- bayesnec:::estimate_marks(list(marked, plain), names(plain),
                                   c("a", "b"), "nec")
  expect_identical(names(out), c("bound_Q50", "bound_Q2.5", "bound_Q97.5"))
  expect_identical(unlist(out[1, ], use.names = FALSE), c(">=", "", ">="))
  expect_identical(unlist(out[2, ], use.names = FALSE), rep("", 3))
  expect_type(out$bound_Q50, "character")
})

test_that("a record that cannot be aligned with the entries is refused", {
  # summarise_censored() writes one mark per entry, so this is a guard against a
  # record built elsewhere, not a path a fit reaches.
  e <- c(Q50 = 0.9, Q2.5 = 0.5, Q97.5 = 0.9)
  attr(e, "censored_summary") <- list(bound = c(">=", ""))
  expect_error(
    bayesnec:::estimate_marks(list(e), names(e), "a", "nec"),
    "marks 2 entries and its nec estimate has 3"
  )
})

test_that("printing reports the shared family and the per-level model sets", {
  gf <- fake_group_fit()
  out <- capture.output(print(gf))
  expect_true(any(grepl("bayesnecgroupfit", out)))
  expect_true(any(grepl("site", out)))
  # the family is shared, so it is reported once rather than per level
  expect_equal(sum(grepl("family", out)), 1)
})

test_that("plot() of a group fit gives the all_models warning once (#120)", {
  # Each level maps deprecated all_models onto its own set, but the caller
  # should receive one warning. Mock legend() to check every panel and equation.
  skip_on_cran()
  gf <- fake_group_fit(list(a = manec_example, b = manec_example,
                            c = manec_example))
  labels <- character()
  local_mocked_bindings(
    legend = function(..., legend = NULL) {
      labels <<- c(labels, as.character(legend))
    },
    .package = "bayesnec"
  )
  pdf(NULL)
  on.exit(dev.off(), add = TRUE)
  first <- collect_warnings(plot(gf, all_models = TRUE))
  expect_length(first$warnings, 1)
  expect_match(first$warnings, "`all_models` is deprecated", fixed = TRUE)
  for (m in manec_example$success_models) {
    expect_equal(sum(labels == m), 3)
  }
  # The muffling lasts one call: the next call warns again, once.
  second <- collect_warnings(plot(gf, all_models = FALSE))
  expect_length(second$warnings, 1)
  # And the replacement arguments reach every level without a warning.
  labels <- character()
  expect_silent(plot(gf, model = "nec4param", average = FALSE))
  expect_equal(sum(labels == "nec4param"), 3)
})

# The crossed-weight product requires pseudo-BMA. loo_controls reaches
# bnec() through dots, so stacking must be rejected before building the table.

test_that("crossed_group_weights refuses a non-pseudo-BMA fit", {
  # Built directly rather than fitted: the check is on what the object records,
  # and fitting a group set twice to exercise an error is not worth the minutes.
  fake <- structure(
    list(fits = list(), group_var = "site", levels = c("a", "b"),
         weights_method = "stacking"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  expect_error(crossed_group_weights(fake), "pseudo-BMA weights only")
  expect_error(crossed_group_weights(fake), "stacking")
})

test_that("an absent weights_method is treated as the default", {
  # A hand-built object without the method field may reach the calculation. Its
  # missing fits can still fail later; assert only that method checking passes.
  fake <- structure(
    list(fits = list(), group_var = "site", levels = c("a", "b")),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  msg <- tryCatch({
    crossed_group_weights(fake)
    ""
  }, error = function(e) conditionMessage(e))
  expect_false(grepl("pseudo-BMA", msg, fixed = TRUE))
})

test_that("the method is read off the fits where they still carry it", {
  # expand_manec() records the method on mod_stats$wi. The attribute survives
  # cbind but not row-subsetting, so cross-check it where present and keep the
  # method captured at fit time as well.
  expect_equal(attr(manec_example$mod_stats$wi, "method"), "pseudobma")
  stacked <- manec_example
  attr(stacked$mod_stats$wi, "method") <- "stacking"
  # weights_method says pseudobma; the fits say otherwise, and the fits win
  gf <- fake_group_fit(list(a = stacked, b = stacked))
  gf$weights_method <- "pseudobma"
  expect_error(crossed_group_weights(gf), "pseudo-BMA weights only")
})

test_that("levels weighted by different methods are refused", {
  # Their weights are not on a common footing, so there is no table to return.
  stacked <- manec_example
  attr(stacked$mod_stats$wi, "method") <- "stacking"
  gf <- fake_group_fit(list(a = manec_example, b = stacked))
  expect_error(crossed_group_weights(gf), "different methods")
})

test_that("a missing value in the grouping column is refused", {
  # data[grp == lev, ] is logical indexing with NA present, which puts an
  # all-NA row into *every* level's subset.
  d <- data.frame(x = 1:20, y = runif(20),
                  site = c(rep("a", 9), NA, rep("b", 10)))
  expect_error(
    bnec(y ~ crf(x, "nec3param", by = site), d, factorise = TRUE),
    "missing value"
  )
})

test_that("the pooled comparison is on the same observations", {
  # A pooled fit scores the same observations while ignoring the factor,
  # so its LOOIC can be compared with the grouped fit.
  gf <- fake_group_fit()
  cw <- crossed_group_weights(gf, pooled = manec_example)
  ms <- manec_example$mod_stats
  best <- rownames(ms)[which.max(ms$wi)]
  l <- manec_example$mod_fits[[best]]$fit$criteria$loo
  l <- l$estimates["looic", "Estimate"]
  expect_identical(cw$pooled$criterion, "looic")
  expect_identical(cw$pooled$group, "observation")
  expect_equal(cw$pooled$looic_grouped, 2 * l)
  expect_equal(cw$pooled$looic_pooled, l)
  expect_equal(cw$pooled$diff, l - 2 * l)
  expect_equal(cw$pooled$pooled_model, best)
  # Both levels are the whole of manec_example, so no pooled observation pairs
  # with a grouped one and the SE is NA.
  expect_true(is.na(cw$pooled$se_diff))
  expect_true(is.na(cw$pooled$n_obs))
})

test_that("the pooled fit must be a bnec fit", {
  gf <- fake_group_fit()
  expect_error(crossed_group_weights(gf, pooled = 1:10),
               "bayesnecfit or bayesmanecfit")
})

test_that("no pooled argument leaves the result as it was", {
  gf <- fake_group_fit()
  expect_null(crossed_group_weights(gf)$pooled)
  expect_named(crossed_group_weights(gf),
               c("per_level", "crossed", "best_combination", "best_weight",
                 "common_models", "diagonal"))
})

# Each level is fitted independently, so compare_posterior() can use its
# random-permutation pairing on the named list of fits. That pairing does not
# apply to dependent levels within one fit.

test_that("compare_posterior is a generic with a default and a group method", {
  expect_true(is.function(compare_posterior))
  expect_false(is.null(getS3method("compare_posterior", "default",
                                   optional = TRUE)))
  expect_false(is.null(getS3method("compare_posterior", "bayesnecgroupfit",
                                   optional = TRUE)))
})

test_that("the default path is unchanged for a named list", {
  # compare_posterior() was a plain function before; making it generic must not
  # move the behaviour every existing caller and vignette depends on.
  skip_on_cran()
  l <- list(a = suppressMessages(pull_out(manec_example, model = "nec4param")),
            b = suppressMessages(pull_out(manec_example, model = "ecx4param")))
  r <- suppressWarnings(suppressMessages(
    compare_posterior(l, comparison = "n(s)ec")
  ))
  expect_named(r, c("posterior_list", "posterior_data", "diff_list",
                    "diff_data", "prob_diff"))
  expect_setequal(names(r$posterior_list), c("a", "b"))
})

test_that("an estimator error on one level names that level", {
  g <- fake_group_fit(list(
    a = suppressMessages(pull_out(manec_example, model = "nec4param")),
    b = suppressMessages(pull_out(manec_example, model = "ecx4param"))
  ))
  # A level with no nec parameter does not refuse nec(): see below. Another
  # refusal still names the level.
  expect_error(nec(g, extrapolate = "x"), "extrapolate")
  expect_error(suppressMessages(nsec(g, prob_vals = c(0.5, 0.7))),
               "central, lower and upper")
})

test_that("nec() gives NA for a level with no nec parameter and says so", {
  skip_on_cran()
  nec4 <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  ecx4 <- suppressMessages(pull_out(manec_example, model = "ecx4param"))
  g <- fake_group_fit(list(a = nec4, b = ecx4))
  expect_message(n <- nec(g), "No NEC is defined at \"b\" \\(ecx4param\\)")
  expect_message(nec(g), "nsec\\(\\)")
  expect_equal(n$level, c("a", "b"))
  expect_false(anyNA(unlist(n[1, c("Q50", "Q2.5", "Q97.5")])))
  expect_true(all(is.na(unlist(n[2, c("Q50", "Q2.5", "Q97.5")]))))
  expect_true(all(unlist(n[, c("bound_Q50", "bound_Q2.5", "bound_Q97.5")][2, ])
                  == ""))
  # The level that has a nec parameter is what nec() on it alone returns.
  expect_equal(as.numeric(unlist(n[1, c("Q50", "Q2.5", "Q97.5")])),
               as.numeric(nec(nec4)))
  # prob_vals names the columns of the NA row.
  n2 <- suppressMessages(nec(g, prob_vals = c(0.5, 0.3, 0.7)))
  expect_equal(names(n2)[2:4], c("Q50", "Q30", "Q70"))
  expect_error(nec(g, prob_vals = c(0.5, 0.7)), "central, lower and upper")
  # One NA vector of the right length per such level, never zeros.
  p <- suppressMessages(nec(g, posterior = TRUE))
  expect_named(p, c("a", "b"))
  expect_true(all(is.na(p$b)))
  expect_false(anyNA(p$a))
  expect_equal(length(p$b), brms::ndraws(ecx4$fit))
  # Pooling needs a nec parameter at every level.
  expect_error(suppressWarnings(nec(g, pool = "mixture")),
               "Pooling NEC values needs a nec parameter at every level")
  # no_effect is a joint-refit argument.
  expect_error(nec(g, no_effect = TRUE), "no_effect")
})

test_that("nec() messages list levels with their equations in number", {
  expect_equal(level_model_list("a", "ecx4param"), "\"a\" (ecx4param)")
  expect_equal(level_model_list(c("a", "b", "c"), c("m1", "m2", "m3")),
               "\"a\" (m1), \"b\" (m2) and \"c\" (m3)")
  expect_error(refuse_every_level_lacks_nec("a", "ecx4param"),
               "the equation fitted at \"a\" \\(ecx4param\\) has no nec")
  expect_error(refuse_every_level_lacks_nec(c("a", "b"), c("m1", "m2"),
                                            no_effect = TRUE),
               "the equations fitted at .* have no nec.*no_effect = TRUE")
})

test_that("nec() refuses a group in which no level has a nec parameter", {
  skip_on_cran()
  ecx4 <- suppressMessages(pull_out(manec_example, model = "ecx4param"))
  g <- fake_group_fit(list(a = ecx4, b = ecx4))
  expect_error(nec(g), "nec\\(\\) is not defined at any level")
  expect_error(nec(g), paste0("the equations fitted at \"a\" \\(ecx4param\\) ",
                              "and \"b\" \\(ecx4param\\) have no nec parameter"))
  expect_error(nec(g), "nsec\\(\\)")
  # The estimators that exist for every equation still return a row each.
  expect_equal(suppressWarnings(suppressMessages(nsec(g)))$level, c("a", "b"))
})

test_that("a level holding a model set still returns its estimate", {
  skip_on_cran()
  ecx4 <- suppressMessages(pull_out(manec_example, model = "ecx4param"))
  g <- fake_group_fit(list(a = manec_example, b = ecx4))
  n <- suppressMessages(nec(g))
  expect_equal(n$level, c("a", "b"))
  expect_false(anyNA(unlist(n[1, c("Q50", "Q2.5", "Q97.5")])))
  expect_true(all(is.na(unlist(n[2, c("Q50", "Q2.5", "Q97.5")]))))
  # A group whose levels all hold sets raises no message about a nec parameter.
  g2 <- fake_group_fit(list(a = manec_example, b = manec_example))
  expect_no_message(nec(g2), message = "No NEC is defined")
})

test_that("exceedance() gives NA for a level with no nec parameter", {
  skip_on_cran()
  nec4 <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  ecx4 <- suppressMessages(pull_out(manec_example, model = "ecx4param"))
  g <- fake_group_fit(list(a = nec4, b = ecx4))
  expect_message(out <- suppressWarnings(exceedance(g, 1.5)),
                 "No NEC is defined at \"b\" \\(ecx4param\\)")
  expect_equal(out$level, c("a", "b"))
  expect_false(is.na(out$prob[1]))
  expect_true(is.na(out$prob[2]))
  expect_equal(out$n_draws[2], 0)
  # The other estimates have a value at every level.
  expect_false(anyNA(suppressWarnings(suppressMessages(
    exceedance(g, 1.5, estimate = "nsec")))$prob))
  g2 <- fake_group_fit(list(a = ecx4, b = ecx4))
  expect_error(exceedance(g2, 1.5), "nec\\(\\) is not defined at any level")
})

test_that("the default still refuses input that is not a named list", {
  expect_error(compare_posterior(list(1, 2)), "named list")
  expect_error(compare_posterior("not a list"), "named list")
})

test_that("the group method passes the per-level fits through", {
  # Asserted on the method body rather than by fitting a group set twice: the
  # method is a one-line delegation and fitting to prove it costs minutes.
  m <- getS3method("compare_posterior", "bayesnecgroupfit")
  expect_match(paste(deparse(body(m)), collapse = " "), "x\\$fits")
})

# Pair pointwise LOOIC values by original observation when comparing grouped
# and pooled fits. Synthetic values isolate ordering errors without sampling.

fake_loo_fit <- function(looic) {
  structure(
    list(model = "m",
         fit = structure(
           list(criteria = list(loo = list(
             pointwise = cbind(elpd_loo = -looic / 2)))),
           class = "brmsfit")),
    class = c("bayesnecfit", "bnecfit")
  )
}

# The same, as a model set of one equation weighted with each observation left
# out.
fake_loo_set <- function(looic) {
  ms <- data.frame(wi = 1, row.names = "m")
  attr(ms$wi, "leave_out") <- "observation"
  structure(list(mod_stats = ms,
                 mod_fits = list(m = list(fit = list(criteria = list(
                   loo = list(pointwise = cbind(elpd_loo = -looic / 2))
                 ))))),
            class = c("bayesmanecfit", "bnecfit"))
}

test_that("the pooled SE pairs observations across differently ordered data", {
  # site is deliberately NOT in level order, which is the case that would go
  # wrong if the grouped values were simply concatenated against the pooled.
  d <- data.frame(site = rep(c("b", "a"), each = 10))
  grp <- factor(d$site, levels = c("a", "b"))
  pooled_pw <- as.numeric(seq_len(20))
  # every "a" row differs by 1, every "b" row by 2
  lvl_a <- pooled_pw[grp == "a"] - 1
  lvl_b <- pooled_pw[grp == "b"] - 2
  gf <- structure(
    list(fits = list(a = fake_loo_fit(lvl_a), b = fake_loo_fit(lvl_b)),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(10L, 10L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  res <- crossed_group_weights(gf, pooled = fake_loo_fit(pooled_pw))$pooled
  expect_equal(res$looic_grouped, sum(lvl_a) + sum(lvl_b))
  expect_equal(res$looic_pooled, sum(pooled_pw))
  expect_equal(res$diff, sum(pooled_pw) - sum(lvl_a) - sum(lvl_b))
  expect_equal(res$n_obs, 20L)
  # the paired differences are 1 for every a row and 2 for every b row, which
  # they only are if the reordering is right
  expect_equal(res$se_diff, sqrt(20) * sd(c(rep(1, 10), rep(2, 10))))
})

test_that("a pooled fit on different observations leaves the SE NA", {
  d <- data.frame(site = rep(c("a", "b"), each = 10))
  gf <- structure(
    list(fits = list(a = fake_loo_fit(as.numeric(1:10)),
                     b = fake_loo_fit(as.numeric(11:20))),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(10L, 10L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  # 19 pooled observations against 20 grouped ones: the point estimates are
  # still returned, the SE is not invented.
  res <- crossed_group_weights(gf,
                               pooled = fake_loo_fit(as.numeric(1:19)))$pooled
  expect_false(is.na(res$diff))
  expect_true(is.na(res$se_diff))
  expect_true(is.na(res$n_obs))
})

test_that("levels and a pooled fit that are model sets give an SE", {
  # Every equation of a model set stores its pointwise LOO.
  expect_false(is.null(manec_example$mod_fits[[1]]$fit$criteria$loo$pointwise))
  d <- data.frame(site = rep(c("a", "b"), each = 10))
  pooled_pw <- as.numeric(seq_len(20))
  gf <- structure(
    list(fits = list(a = fake_loo_set(pooled_pw[1:10] - 1),
                     b = fake_loo_set(pooled_pw[11:20] - 2)),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(10L, 10L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  res <- crossed_group_weights(gf, pooled = fake_loo_set(pooled_pw))$pooled
  expect_identical(res$group, "observation")
  expect_equal(res$diff, 30)
  expect_equal(res$n_obs, 20L)
  expect_equal(res$se_diff, sqrt(20) * sd(c(rep(1, 10), rep(2, 10))))
})

test_that("a pooled model set that stores no LOO criterion is refused", {
  old <- manec_example
  for (m in names(old$mod_fits)) {
    old$mod_fits[[m]]$fit$criteria <- NULL
  }
  expect_error(crossed_group_weights(fake_group_fit(), pooled = old),
               "stores no LOO criterion")
})

test_that("the asymptote declaration is refused before any level (#394)", {
  # Validate the whole response before the level loop, so no earlier level
  # samples before a later refusal and the message can name the remedy.
  set.seed(394)
  x <- rep(c(0, 1, 2, 4, 8, 16), each = 4)
  mu <- 0.9 - 0.4 * (x / max(x))
  d <- data.frame(
    x = rep(x, 2),
    y = c(stats::rnorm(length(mu), mu, 0.03) - 1.5,
          stats::rnorm(length(mu), mu, 0.03) - 1.5),
    site = rep(c("a", "b"), each = length(x))
  )
  err <- expect_error(suppressWarnings(suppressMessages(bnec(
    y ~ crf(x, c("nec3param", "nec4param"), by = site), d,
    asymptote_observed = FALSE, chains = 1, iter = 10, factorise = TRUE))))
  expect_match(conditionMessage(err), "`prior` argument", fixed = TRUE)
})

test_that("a grouped fit reads an abbreviated declaration (#394)", {
  # do.call() partially matches asymptote_observed. A grouped fit checks it
  # before the level loop and must read the abbreviation before setting its
  # checked marker, or a refusal can fall into each level's model loop.
  set.seed(394)
  x <- rep(c(0, 1, 2, 4, 8, 16), each = 4)
  mu <- 0.9 - 0.4 * (x / max(x))
  d <- data.frame(
    x = rep(x, 2),
    y = c(stats::rnorm(length(mu), mu, 0.03) - 1.5,
          stats::rnorm(length(mu), mu, 0.03) - 1.5),
    site = rep(c("a", "b"), each = length(x))
  )
  err <- expect_error(suppressWarnings(suppressMessages(bnec(
    y ~ crf(x, "nec4param", by = site), d,
    asymptote = FALSE, chains = 1, iter = 10, factorise = TRUE))))
  expect_match(conditionMessage(err), "`prior` argument", fixed = TRUE)
})

test_that("a grouped fit validates the declaration before any level (#394)", {
  # Read here before bnec() sees it, so an invalid value would otherwise raise
  # the floor refusal or the mixed-set report rather than naming what is wrong.
  set.seed(394)
  x <- rep(c(0, 1, 2, 4, 8, 16), each = 4)
  mu <- 0.9 - 0.4 * (x / max(x))
  d <- data.frame(
    x = rep(x, 2),
    y = c(stats::rnorm(length(mu), mu, 0.03),
          stats::rnorm(length(mu), mu, 0.03)),
    site = rep(c("a", "b"), each = length(x))
  )
  expect_error(suppressWarnings(suppressMessages(bnec(
    y ~ crf(x, "nec4param", by = site), d,
    asymptote_observed = NA, chains = 1, iter = 10, factorise = TRUE))),
    "asymptote_observed", fixed = TRUE)
})

test_that("a grouped fit resolves a dot argument the way do.call will (#394)", {
  # dots_arg() must match the value do.call() forwards for an unambiguous
  # abbreviation.
  dots <- list(asymptote = FALSE, prior_type = "x")
  expect_false(bayesnec:::dots_arg(dots, "asymptote_observed", TRUE))
  expect_null(bayesnec:::dots_arg(dots, "prior"))
  # An exact name wins over an abbreviation of the same formal.
  both <- list(asymptote = TRUE, asymptote_observed = FALSE)
  expect_false(bayesnec:::dots_arg(both, "asymptote_observed", TRUE))
  # Nothing supplied gives the default, and an empty list does not error.
  expect_true(bayesnec:::dots_arg(list(), "asymptote_observed", TRUE))
  expect_true(bayesnec:::dots_arg(list(chains = 2), "asymptote_observed",
                                  TRUE))
})

test_that("dots_arg does not read a formal as a longer formal it prefixes", {
  # prior and random are formals of bnec() in their own right, so neither
  # abbreviates prior_type or random_vars.
  expect_null(bayesnec:::dots_arg(list(prior = "p"), "prior_type"))
  expect_identical(bayesnec:::dots_arg(list(prior = "p"), "prior_type", "u"),
                   "u")
  expect_null(bayesnec:::dots_arg(list(random = "r"), "random_vars"))
  expect_identical(bayesnec:::dots_arg(list(prior = "p"), "prior"), "p")
  # An abbreviation of two formals matches neither, as in R's own matching.
  expect_null(bayesnec:::dots_arg(list(x_ = 1), "x_control"))
})

test_that("a grouped fit passes a prior with x_control to the level fits", {
  set.seed(1)
  d <- data.frame(x = rep(c(0.1, 0.5, 1, 2, 4, 8), 4),
                  site = rep(c("a", "b"), each = 12))
  d$y <- exp(1 - 0.3 * d$x + stats::rnorm(24, 0, 0.2))
  f <- y ~ crf(x, "nec3param")
  pr <- suppressMessages(get_priors(f, data = d[d$site == "a", ],
                                    family = Gamma(link = "identity")))
  local_mocked_bindings(bnec = function(...) stop("reached the level fit"))
  expect_error(suppressMessages(bnec_unmocked(
    y ~ crf(x, "nec3param", by = site), d, family = Gamma(link = "identity"),
    prior = pr, x_control = 0.5, factorise = TRUE
  )), "reached the level fit")
})

test_that("a level at a bound is fitted with ecxflat, the others as asked (#419)", {
  # A level at one bound throughout gets ecxflat; other levels keep their set.
  # Report each substitution once, before fitting; level calls do not repeat it.
  # Mocked fits check dispatch; test-bnec.R checks the fitted substitution.
  x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
  a <- rep(1L, length(x))
  a[x == max(x)] <- c(0L, 0L, 1L, 0L, 1L)
  d <- data.frame(x = rep(x, 2), alive = c(a, rep(1L, length(x))),
                  site = rep(c("a", "b"), each = length(x)))
  seen <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      seen[[length(seen) + 1L]] <<- list(
        rows = nrow(data), all_one = all(data$alive == 1L),
        reported = isTRUE(list(...)[[".bayesnec_bound_reported"]])
      )
      manec_example
    },
    .package = "bayesnec"
  )
  msgs <- character(0)
  fit <- withCallingHandlers(
    bnec_unmocked(alive ~ crf(x, c("nec3param", "ecx4param"), by = site), d,
                  family = "bernoulli", factorise = TRUE),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_s3_class(fit, "bayesnecgroupfit")
  expect_length(seen, 2)
  expect_false(seen[[1]]$all_one)
  expect_true(seen[[2]]$all_one)
  expect_true(all(vapply(seen, `[[`, logical(1), "reported")))
  report <- grep("fitted with the constant equation ecxflat alone", msgs,
                 fixed = TRUE, value = TRUE)
  expect_length(report, 1)
  expect_match(report, "1 level(s) of \"site\": \"b\" (the upper bound)",
               fixed = TRUE)
  # Said before the first level is fitted.
  expect_lt(which(msgs == report),
            min(grep("Fitting level", msgs, fixed = TRUE)))
})

test_that("a group name reaches each level, ecxflat included (#485)", {
  # The level that does not vary is fitted with ecxflat alone; the other is
  # given the whole group, ecxflat included. The level fits are mocked.
  x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
  a <- rep(1L, length(x))
  a[x == max(x)] <- c(0L, 0L, 1L, 0L, 1L)
  d <- data.frame(x = rep(x, 2), alive = c(a, rep(1L, length(x))),
                  site = rep(c("a", "b"), each = length(x)))
  sets <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      sets[[length(sets) + 1L]] <<-
        bayesnec:::get_model_from_formula(formula)
      manec_example
    },
    .package = "bayesnec"
  )
  msgs <- character(0)
  withCallingHandlers(
    bnec_unmocked(alive ~ crf(x, "decline", by = site), d,
                  family = "bernoulli", factorise = TRUE),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(sets, 2)
  expect_identical(sets[[1]], bayesnec:::mod_groups$decline)
  expect_true("ecxflat" %in% sets[[1]])
  # The group named more than ecxflat, so the level at a bound is reported.
  expect_length(grep("fitted with the constant equation ecxflat alone", msgs,
                     fixed = TRUE), 1)
})

test_that("a beta level at 0 still refuses the whole call before any level (#419)", {
  # A beta response of zero throughout has no positive value to define its
  # boundary shift. Refuse the whole call before fitting any level.
  x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
  d <- data.frame(x = rep(x, 2),
                  cover = c(seq(0.9, 0.2, length.out = length(x)),
                            rep(0, length(x))),
                  site = rep(c("a", "b"), each = length(x)))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("level fit should not start")
    },
    .package = "bayesnec"
  )
  err <- tryCatch(
    suppressMessages(
      bnec_unmocked(cover ~ crf(x, c("nec3param", "ecx4param"), by = site), d,
                    family = "Beta", factorise = TRUE)
    ),
    error = conditionMessage
  )
  expect_match(err, "1 level(s) of \"site\": \"b\", where every value is 0",
               fixed = TRUE)
  expect_match(err, "Remove that level from `data`", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("a zero_inflated_beta level at a bound follows beta (#441)", {
  # A level of ones dispatches to ecxflat; a level of zeros has no beta-block
  # data and refuses the whole call before fitting.
  x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
  varying <- seq(0.9, 0.2, length.out = length(x))
  varying[x == max(x)] <- c(0, 0, 0.2, 0, 0.1)
  seen <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      seen[[length(seen) + 1L]] <<- list(
        all_one = all(data$cover == 1),
        reported = isTRUE(list(...)[[".bayesnec_bound_reported"]])
      )
      manec_example
    },
    .package = "bayesnec"
  )
  one <- data.frame(x = rep(x, 2), cover = c(varying, rep(1, length(x))),
                    site = rep(c("a", "b"), each = length(x)))
  msgs <- character(0)
  withCallingHandlers(
    bnec_unmocked(cover ~ crf(x, c("nec3param", "ecx4param"), by = site), one,
                  family = "zero_inflated_beta", factorise = TRUE),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_length(seen, 2)
  expect_identical(vapply(seen, `[[`, logical(1), "all_one"), c(FALSE, TRUE))
  report <- grep("fitted with the constant equation ecxflat alone", msgs,
                 fixed = TRUE, value = TRUE)
  expect_length(report, 1)
  expect_match(report, "zero_inflated_beta response in every observation of 1",
               fixed = TRUE)
  expect_match(report, "\"b\" (the upper bound)", fixed = TRUE)
  seen <- list()
  zero <- one
  zero$cover[zero$site == "b"] <- 0
  err <- tryCatch(
    suppressMessages(
      bnec_unmocked(cover ~ crf(x, c("nec3param", "ecx4param"), by = site),
                    zero,
                    family = "zero_inflated_beta", factorise = TRUE)
    ),
    error = conditionMessage
  )
  expect_match(err, "1 level(s) of \"site\": \"b\", where every value is 0",
               fixed = TRUE)
  expect_match(err, "so the beta block has no data", fixed = TRUE)
  expect_length(seen, 0)
})

test_that("the group tables hold a level fitted with a single equation (#419)", {
  # A single-equation level has weight one, and common_models is the
  # intersection of the equations each level fitted. ecx4param stands in for
  # that level without sampling; nsec() must still return one row per level.
  g <- fake_group_fit(list(a = manec_example, b = ecx4param))
  cw <- crossed_group_weights(g)
  expect_identical(cw$per_level$b, c(ecx4param = 1))
  expect_identical(cw$common_models, "ecx4param")
  tab <- suppressWarnings(suppressMessages(nsec(g)))
  expect_identical(tab$level, c("a", "b"))
})

test_that("a binomial formula with no trials() term is refused before any level (#442)", {
  # The first level's bnec() call refused it with "subscript out of bounds"
  # from inside its model loop, once per equation. bnec() is replaced so that
  # starting a level fails the test.
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("level fit should not start")
    },
    .package = "bayesnec"
  )
  for (fam in c("binomial", "beta_binomial")) {
    msgs <- capture.output(
      err <- tryCatch(
        bnec_unmocked(count ~ crf(x, c("nec3param", "nec4param"), by = site), d,
                      family = fam, factorise = TRUE),
        error = conditionMessage
      ),
      type = "message"
    )
    expect_match(err, paste("The", fam, "family needs the number of trials"),
                 fixed = TRUE, info = fam)
    expect_false(any(grepl("Fitting level", msgs)), info = fam)
  }
  expect_identical(calls, 0L)
})

test_that("with a trials() term every level is fitted (#442)", {
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      manec_example
    },
    .package = "bayesnec"
  )
  for (fam in c("binomial", "beta_binomial")) {
    fit <- suppressWarnings(suppressMessages(
      bnec_unmocked(count | trials(trials) ~ crf(x, c("nec3param", "nec4param"),
                                        by = site),
                    d, family = fam, factorise = TRUE)
    ))
    expect_s3_class(fit, "bayesnecgroupfit")
  }
  expect_identical(calls, 4L)
})


# Equations that keep no group-level term on a variable.

grouped_levels_data <- function() {
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  d$tank <- rep(c("t1", "t2", "t3"), length.out = nrow(d))
  d
}

test_that("a grouped fit reports the exclusion once, before any level (#470)", {
  # Each level's bnec() call still makes the exclusion and records it; the
  # private marker silences only its report. The level fits are mocked.
  seen <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      seen[[length(seen) + 1L]] <<-
        isTRUE(list(...)[[".bayesnec_group_terms_reported"]])
      manec_example
    },
    .package = "bayesnec"
  )
  msgs <- character(0)
  fit <- withCallingHandlers(
    bnec_unmocked(y ~ crf(x, c("ecxexp", "ecxll3"), by = site) + (ec50 | tank),
                  grouped_levels_data(),
                  family = "gaussian", factorise = TRUE),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_s3_class(fit, "bayesnecgroupfit")
  expect_length(seen, 2)
  expect_true(all(unlist(seen)))
  report <- grep("Dropping the model(s) ecxexp", msgs, fixed = TRUE,
                 value = TRUE)
  expect_length(report, 1)
  expect_lt(which(msgs == report),
            min(grep("Fitting level", msgs, fixed = TRUE)))
})

test_that("a grouped fit passes hgl() to each level", {
  seen <- list()
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      seen[[length(seen) + 1L]] <<- list(formula = formula, data = data)
      manec_example
    },
    .package = "bayesnec"
  )
  fit <- suppressMessages(bnec_unmocked(
    y ~ crf(x, "nec3param", by = site) + hgl(tank), grouped_levels_data(),
    family = "gaussian", factorise = TRUE
  ))
  expect_s3_class(fit, "bayesnecgroupfit")
  expect_length(seen, 2)
  for (level in seen) {
    expect_match(deparse1(level$formula), "hgl(tank)", fixed = TRUE)
    expect_s3_class(check_formula(level$formula, level$data),
                    "bayesnecformula")
  }
})

test_that("a grouped fit refuses a set excluded at every level (#470)", {
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("level fit should not start")
    },
    .package = "bayesnec"
  )
  err <- tryCatch(
    suppressMessages(
      bnec_unmocked(y ~ crf(x, "ecxexp", by = site) + (nec | tank),
                    grouped_levels_data(),
                    family = "gaussian", factorise = TRUE)
    ),
    error = conditionMessage
  )
  expect_match(err, "At level \"a\" of \"site\"", fixed = TRUE)
  expect_match(err, "No equation requested can be fitted", fixed = TRUE)
  expect_identical(calls, 0L)
})

# A model set weighted by leaving out each level of `group`, holding one
# equation whose score per level is `elpd` and per observation is `obs`.
fake_logo_set <- function(levels, elpd, group = "cell",
                          obs = rep(-1, 2 * length(levels))) {
  ms <- data.frame(wi = 1, row.names = "m")
  attr(ms$wi, "leave_out") <- group
  logo <- structure(list(pointwise = cbind(elpd_loo = elpd)), group = group,
                    levels = levels)
  structure(list(mod_stats = ms,
                 mod_fits = list(m = list(fit = list(criteria = list(
                   logo = logo, loo = list(pointwise = cbind(elpd_loo = obs))
                 ))))),
            class = c("bayesmanecfit", "bnecfit"))
}

test_that("the pooled comparison uses the left-out score where all fits hold it", {
  d <- data.frame(site = rep(c("a", "b"), each = 4))
  gf <- structure(
    list(fits = list(a = fake_logo_set(c("a1", "a2"), c(-1, -2)),
                     b = fake_logo_set(c("b1", "b2"), c(-3, -4))),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(4L, 4L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  # The pooled levels are in another order, so pairing must be by name.
  pooled <- fake_logo_set(c("b1", "a1", "b2", "a2"),
                          c(-3.5, -1.25, -4.5, -2.25))
  res <- crossed_group_weights(gf, pooled = pooled)$pooled
  expect_identical(res$criterion, "looic")
  expect_identical(res$group, "cell")
  expect_equal(res$looic_grouped, 20)
  expect_equal(res$looic_pooled, 23)
  expect_equal(res$diff, 3)
  expect_equal(res$n_groups, 4L)
  expect_equal(res$se_diff, sqrt(4) * sd(c(0.5, 0.5, 1, 1)))
  # A pooled fit scored by observation leaves the comparison on that score.
  expect_warning(res <- crossed_group_weights(gf, pooled = manec_example)$pooled,
                 "compared on LOO with each observation left out")
  expect_identical(res$criterion, "looic")
  expect_identical(res$group, "observation")
})

test_that("the pooled comparison requires the same held-out levels", {
  d <- data.frame(site = rep(c("a", "b"), each = 4))
  gf <- structure(
    list(fits = list(a = fake_logo_set(c("a1", "a2"), c(-1, -2)),
                     b = fake_logo_set(c("b1", "b2"), c(-3, -4))),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(4L, 4L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  pooled <- fake_logo_set(c("a1", "a2", "b1", "other"),
                          c(-1, -2, -3, -4))
  expect_warning(res <- crossed_group_weights(gf, pooled = pooled)$pooled,
                 "do not cover the same levels")
  expect_identical(res$group, "observation")
  gf$fits$b <- fake_logo_set(c("a1", "b2"), c(-3, -4))
  pooled <- fake_logo_set(c("a1", "a2", "b2"), c(-1, -2, -4))
  expect_warning(res <- crossed_group_weights(gf, pooled = pooled)$pooled,
                 "do not cover the same levels")
  expect_identical(res$group, "observation")
})

test_that("a grouped fit refuses a sig_val outside (0, 1) before any level", {
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("level fit should not start")
    },
    .package = "bayesnec"
  )
  expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "nec3param", by = site), d, sig = 2,
                  factorise = TRUE)
  ), "`sig_val` must be one number strictly between 0 and 1", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("amend() drops an equation from every level and labels each level", {
  gf <- fake_group_fit()
  msgs <- character(0)
  out <- withCallingHandlers(
    suppressWarnings(amend(gf, drop = "ecx4param")),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_s3_class(out, "bayesnecgroupfit")
  expect_s3_class(out$fits$a, "bayesnecfit")
  expect_s3_class(out$fits$b, "bayesnecfit")
  expect_identical(out$fits$a$model, "nec4param")
  expect_true(length(msgs) > 0)
  expect_true(all(grepl("^Level (a|b): ", msgs)))
  expect_true(any(grepl("^Level b: ", msgs)))
})

test_that("amend() names the level that cannot be amended", {
  single <- suppressMessages(pull_out(manec_example, model = "nec4param"))
  gf <- fake_group_fit(list(a = manec_example, b = single))
  expect_error(suppressWarnings(suppressMessages(
    amend(gf, drop = "ecx4param")
  )), "Could not amend level b: Cannot drop models from a bayesnecfit")
})

test_that("messages from the estimators and summary name their level", {
  # summary() reports only on an unconverged set, so the levels need one.
  gf <- fake_group_fit(list(a = unconverged_manec(), b = unconverged_manec()))
  capture <- function(expr) {
    msgs <- character(0)
    withCallingHandlers(suppressWarnings(expr), message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    msgs
  }
  ne <- capture(nec(gf))
  expect_true(any(grepl("^Level a: This bayesmanecfit", ne)))
  expect_true(any(grepl("^Level b: This bayesmanecfit", ne)))
  sm <- capture(summary(gf))
  expect_true(length(sm) > 0)
  expect_true(all(grepl("^Level (a|b): ", sm)))
})

test_that("degenerate data are refused before any level", {
  calls <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      calls <<- calls + 1L
      stop("level fit should not start")
    },
    .package = "bayesnec"
  )
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  run <- function(d, f = y ~ crf(x, "nec3param", by = site), ...) {
    msgs <- capture.output(
      msg <- tryCatch(suppressWarnings(
        bnec_unmocked(f, d, factorise = TRUE, ...)
      ), error = conditionMessage),
      type = "message"
    )
    expect_false(any(grepl("Fitting level", msgs)))
    msg
  }
  inf_x <- d
  inf_x$x[3] <- Inf
  expect_match(run(inf_x), "not finite, in x at row(s) 3", fixed = TRUE)
  bad_rate <- d
  bad_rate$exposure <- 2
  bad_rate$exposure[3] <- 0
  expect_match(run(bad_rate,
                   count | rate(exposure) ~ crf(x, "nec3param", by = site),
                   family = "poisson"),
               "rate() denominator exposure is zero or negative at row(s) 3",
               fixed = TRUE)
  one <- d
  one$x[one$site == "b"] <- 1
  expect_match(run(one),
               "Level(s) \"b\" of \"site\" have observations at a single concentration",
               fixed = TRUE)
  low <- d
  low$trials[2] <- low$count[2] - 1L
  expect_match(run(low,
                   count | trials(trials) ~ crf(x, "nec3param", by = site),
                   family = "binomial"),
               "exceeds the trials column", fixed = TRUE)
  expect_identical(calls, 0L)
})

test_that("a level at two concentrations is warned of before any level", {
  local_mocked_bindings(
    bnec = function(...) stop("level fit should not start"),
    .package = "bayesnec"
  )
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  d$x[d$site == "b"] <- rep(c(0.5, 2), length.out = sum(d$site == "b"))
  expect_warning(
    expect_error(suppressMessages(
      bnec_unmocked(y ~ crf(x, "nec3param", by = site), d, factorise = TRUE)
    ), "level fit should not start"),
    "Level(s) \"b\" of \"site\" have observations at only two concentrations",
    fixed = TRUE
  )
})

test_that("a grouped fit refuses an x_range with one end missing before any level", {
  d <- nec_data
  d$site <- rep(c("a", "b"), length.out = nrow(d))
  local_mocked_bindings(
    bnec = function(...) stop("level fit should not start"),
    .package = "bayesnec"
  )
  expect_error(suppressMessages(
    bnec_unmocked(y ~ crf(x, "nec3param", by = site), d,
                  x_range = c(0.1, NA), factorise = TRUE)
  ), "`x_range` must be NA, or two finite numbers in", fixed = TRUE)
})

test_that("a pool value that is not one of the four is refused on a grouped fit", {
  gf <- fake_group_fit()
  msg <- "`pool` must be one of 'none', 'mixture', 'mean_estimate', 'mean_curve'."
  expect_error(ecx(gf, pool = "foo"), msg, fixed = TRUE)
  expect_error(nsec(gf, pool = c("none", "mixture")), msg, fixed = TRUE)
})

test_that("grouped methods select levels and preserve result shapes", {
  g <- fake_group_fit(list(a = nec4param, b = nec4param))
  expect_named(fitted(g), g$levels)
  expect_true(is.matrix(fitted(g, level = "a")))
  expect_named(predict(g), g$levels)
  expect_equal(dim(posterior_epred(g, level = "a", ndraws = 3))[1], 3L)
  expect_named(posterior_predict(g, ndraws = 3), g$levels)
  expect_named(pp_check(g, ndraws = 3), g$levels)
  expect_named(rhat(g), g$levels)
  expect_named(get_priors(g), g$levels)
  expect_s3_class(get_priors(g, level = "a"), "brmsprior")
  expect_named(pull_brmsfit(g), g$levels)
  expect_s3_class(pull_brmsfit(g, level = "b"), "brmsfit")
  expect_named(suppressMessages(pull_best(g)), g$levels)
  expect_s3_class(formula(g, level = "a"), "bayesnecformula")
  expect_named(formula(g), g$levels)
  frame <- model.frame(g)
  expect_s3_class(frame, "data.frame")
  expect_equal(unique(frame$level), g$levels)
  grid <- bnec_newdata(g, resolution = 5)
  expect_s3_class(grid, "data.frame")
  expect_equal(as.integer(table(grid$level)), c(5L, 5L))
  expect_equal(dim(fitted(g, newdata = grid, level = "a"))[1], 5L)
  expect_error(fitted(g, level = "unknown"), "bayesnecgroupfit")
  expect_error(get_priors(g, level = c("a", "b")), "bayesnecgroupfit")
  expect_error(pull_brmsfit(g, level = NA_character_), "bayesnecgroupfit")
})

test_that("grouped plotting methods return level results", {
  g <- fake_group_fit(list(a = nec4param, b = nec4param))
  grDevices::pdf(NULL)
  device <- grDevices::dev.cur()
  on.exit(if (device %in% grDevices::dev.list()) grDevices::dev.off(device),
          add = TRUE)
  expect_named(check_chains(g), g$levels)
  plots <- check_priors(g, ask = FALSE)
  expect_named(plots, g$levels)
  expect_s3_class(plots$a, "ggplot")
})

test_that("grouped update visits each level and combination checks data", {
  seen <- character()
  local_mocked_bindings(
    update.bayesnecfit = function(object, ...) {
      seen <<- c(seen, object$model)
      object
    }, .package = "bayesnec"
  )
  g <- fake_group_fit(list(a = nec4param, b = nec4param))
  g$weights_method <- "pseudobma"
  g$level_seeds <- c(a = 1L, b = 2L)
  updated <- update(g)
  expect_s3_class(updated, "bayesnecgroupfit")
  expect_identical(updated$weights_method, g$weights_method)
  expect_null(updated$level_seeds)
  expect_length(seen, 2L)
  expect_error(update(g, level = "a"), "refits every level")
  other <- g
  other$group_var <- "other"
  expect_error(c(g, other), "grouping variables")
  other <- g
  other$levels <- rev(g$levels)
  expect_error(g + other, "different levels")
  other <- g
  other$data$x[1] <- other$data$x[1] + 1
  expect_error(c(g, other), "different data")
  expect_error(c(g, nec4param), "bayesnecfit")
  expect_error(g + nec4param, "bayesnecgroupfit with class bayesnecfit")
  expect_error(nec4param + g, "bayesnecgroupfit with class bayesnecfit")
})

test_that("grouped fits combine their models within each level", {
  a <- fake_group_fit(list(a = nec4param, b = nec4param))
  a$level_seeds <- c(a = 1L, b = 2L)
  b <- fake_group_fit(list(a = ecx4param, b = ecx4param))
  combined <- suppressMessages(suppressWarnings(c(a, b)))
  expect_s3_class(combined, "bayesnecgroupfit")
  expect_named(combined$fits, a$levels)
  expect_null(combined$level_seeds)
  expect_true(all(vapply(combined$fits, inherits, logical(1),
                         "bayesmanecfit")))
  plus <- suppressMessages(suppressWarnings(a + b))
  expect_named(plus$fits, a$levels)
})

test_that("grouped print labels each level's stored model type", {
  g <- fake_group_fit(list(a = nec4param, b = manec_example))
  lines <- capture.output(print(g))
  expect_true(any(grepl("a.*nec4param", lines)))
  expect_true(any(grepl("b.*2 models: nec4param, ecx4param", lines)))
})
