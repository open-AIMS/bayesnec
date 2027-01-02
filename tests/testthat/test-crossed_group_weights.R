# Pair pointwise LOOIC values by original observation when comparing grouped
# and pooled fits. Synthetic values isolate ordering errors without sampling.

fake_loo_fit <- function(looic, data = data.frame(x = seq_along(looic))) {
  structure(
    list(model = "m",
         fit = structure(
           list(data = data, criteria = list(loo = list(
             pointwise = cbind(elpd_loo = -looic / 2)))),
           class = "brmsfit")),
    class = c("bayesnecfit", "bnecfit")
  )
}

test_that("the pooled SE pairs observations across differently ordered data", {
  # The levels alternate in the input data.
  d <- data.frame(site = rep(c("b", "a"), 10), x = 1:20)
  grp <- factor(d$site, levels = c("a", "b"))
  pooled_pw <- as.numeric(seq_len(20))
  # every "a" row differs by 1, every "b" row by 2
  lvl_a <- pooled_pw[grp == "a"] - 1
  lvl_b <- pooled_pw[grp == "b"] - 2
  gf <- structure(
    list(fits = list(a = fake_loo_fit(lvl_a, d[grp == "a", ]),
                     b = fake_loo_fit(lvl_b, d[grp == "b", ])),
         group_var = "site", levels = c("a", "b"), data = d,
         n = c(10L, 10L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  res <- crossed_group_weights(gf, pooled = fake_loo_fit(pooled_pw, d))$pooled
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

test_that("the paired SE is invariant to the order of pooled rows", {
  # Partition one stored score so that each pair must agree exactly.
  pooled <- manec_example
  d <- pooled$mod_fits[[1]]$fit$data
  d$site <- rep(c("b", "a"), length.out = nrow(d))
  subset_scores <- function(rows) {
    out <- pooled
    for (m in names(out$mod_fits)) {
      fit <- out$mod_fits[[m]]$fit
      fit$data <- fit$data[rows, , drop = FALSE]
      pw <- fit$criteria$loo$pointwise
      fit$criteria$loo$pointwise <- pw[rows, , drop = FALSE]
      out$mod_fits[[m]]$fit <- fit
    }
    out
  }
  indices <- split(seq_len(nrow(d)), d$site)
  gf <- structure(
    list(fits = lapply(indices, subset_scores), group_var = "site",
         levels = names(indices), data = d, n = lengths(indices)),
    class = c("bayesnecgroupfit", "bnecfit")
  )
  reversed <- subset_scores(rev(seq_len(nrow(d))))
  for (fit in list(pooled, reversed)) {
    res <- crossed_group_weights(gf, pooled = fit)$pooled
    expect_identical(res$group, "observation")
    expect_equal(res$diff, 0)
    expect_equal(res$n_obs, nrow(d))
    expect_equal(res$se_diff, 0)
  }

  # Scoring newdata leaves the training data in their original order.
  scored_on <- function(fit, rows) {
    out <- subset_scores(rows)
    newdata <- out$mod_fits[[1]]$fit$data
    for (m in names(out$mod_fits)) {
      out$mod_fits[[m]]$fit$data <- fit$mod_fits[[m]]$fit$data
    }
    with_expand_record(out, expand_record(fitting = list(newdata = newdata)))
  }
  rescored <- gf
  rescored$fits$a <- scored_on(gf$fits$a, rev(indices$a))
  pooled_new <- scored_on(pooled, rev(seq_len(nrow(d))))
  for (arg in c("newdata", "newd")) {
    names(attr(pooled_new, "bnec_expand_args")$loo_controls$fitting) <- arg
    res <- crossed_group_weights(rescored, pooled_new)
    expect_equal(res$pooled$n_obs, nrow(d))
    expect_equal(res$pooled$se_diff, 0)
  }
  training <- pooled$mod_fits[[1]]$fit$data
  for (nd in list(as.list(training), as.matrix(training))) {
    fit <- with_expand_record(pooled, expand_record(fitting = list(newdata = nd)))
    res <- crossed_group_weights(gf, fit)$pooled
    expect_equal(res$n_obs, nrow(d))
    expect_equal(res$se_diff, 0)
  }

  other <- pooled
  for (m in names(other$mod_fits)) {
    names(other$mod_fits[[m]]$fit$data)[1] <- "other_response"
  }
  expect_true(is.na(crossed_group_weights(gf, other)$pooled$se_diff))

  # Resetting the names masks the change in row order.
  for (m in names(reversed$mod_fits)) {
    rownames(reversed$mod_fits[[m]]$fit$data) <- NULL
  }
  res <- crossed_group_weights(gf, pooled = reversed)$pooled
  expect_true(is.na(res$se_diff))
  expect_true(is.na(res$n_obs))
  expect_equal(res$diff, 0)

  for (m in names(pooled$mod_fits)) {
    gf$fits$b$mod_fits[[m]]$fit$criteria <- NULL
  }
  expect_error(crossed_group_weights(gf, pooled), 'level "b" stores no LOO')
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
  # Reweighting by K-fold leaves the old group scores on the fit.
  kfold <- pooled
  attr(kfold$mod_stats$wi, "leave_out") <- "kfold"
  expect_warning(res <- crossed_group_weights(gf, pooled = kfold)$pooled,
                 "compared on LOO with each observation left out")
  expect_identical(res$group, "observation")
  expect_equal(res$diff, 0)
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
