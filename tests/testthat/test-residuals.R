# Build the group, hurdle and joint objects from the stored fits of
# manec_example, so that no test here samples. test-check_fit.R and
# test-refit_joint.R check the same methods on fitted hurdle and joint objects.

fake_residual_group <- function() {
  structure(list(fits = list(a = manec_example, b = nec4param),
                 group_var = "site", levels = c("a", "b")),
            class = c("bayesnecgroupfit", "bnecfit"))
}

# Read survival as y > 0 and keep only those rows in the growth data, as a
# factorised hurdle fit splits the data. The curves are not a survival model, so
# only the arithmetic is checked.
fake_residual_hurdle <- function() {
  d <- nec4param$fit$data
  alive <- d$y > 0
  growth <- nec4param
  growth$fit$data <- d[alive, , drop = FALSE]
  survival <- ecx4param
  survival$fit$data$y <- as.integer(alive)
  structure(list(growth = growth, survival = survival,
                 data = data.frame(x = d$x, y = ifelse(alive, d$y, 0)),
                 formula = nec4param$bayesnecformula, y_var = "y",
                 n_exposed = nrow(d), n_dead = sum(!alive)),
            class = c("bayesnechurdlefit", "bnecfit"))
}

fake_residual_joint <- function() {
  structure(list(fit = nec4param$fit,
                 bayesnecformula = nec4param$bayesnecformula,
                 group_var = "site", levels = "a",
                 level_spec = list(inds = list())),
            class = c("bayesnecjointfit", "bnecfit"))
}

test_that("residuals of one equation match brms residuals of its expectation", {
  skip_on_cran()
  ours <- residuals(nec4param)
  expect_equal(colnames(ours), c("Estimate", "Est.Error", "Q2.5", "Q97.5"))
  expect_equal(nrow(ours), nrow(nec4param$fit$data))
  expect_equal(
    ours,
    residuals(nec4param$fit, method = "posterior_epred")
  )
  expect_equal(
    residuals(nec4param, draw_ids = 1:20, summary = FALSE),
    residuals(nec4param$fit, method = "posterior_epred", draw_ids = 1:20,
              summary = FALSE)
  )
  expect_equal(
    residuals(nec4param, robust = TRUE, probs = c(0.1, 0.5, 0.9)),
    residuals(nec4param$fit, method = "posterior_epred", robust = TRUE,
              probs = c(0.1, 0.5, 0.9))
  )
})

test_that("residuals of a set are the response minus the model average", {
  skip_on_cran()
  y <- nec4param$fit$data$y
  set.seed(681)
  res <- residuals(manec_example)
  set.seed(681)
  fits <- fitted(manec_example)
  expect_equal(res[, "Estimate"], y - fits[, "Estimate"])
  expect_equal(res[, "Est.Error"], fits[, "Est.Error"])
  expect_equal(res[, "Q2.5"], y - fits[, "Q97.5"])
  set.seed(681)
  draws <- residuals(manec_example, summary = FALSE)
  set.seed(681)
  epred <- posterior_epred(manec_example)
  expect_equal(dim(draws), dim(epred))
  expect_equal(draws, t(y - t(epred)))
  expect_equal(nrow(residuals(manec_example, ndraws = 50, summary = FALSE)),
               50)
})

test_that("residuals of a grouped fit are those of each level", {
  skip_on_cran()
  grp <- fake_residual_group()
  out <- residuals(grp)
  expect_named(out, c("a", "b"))
  expect_equal(out$a, residuals(manec_example))
  expect_equal(out$b, residuals(nec4param))
  expect_equal(residuals(grp, level = "b", summary = FALSE),
               residuals(nec4param, summary = FALSE))
  expect_error(residuals(grp, level = "c"), "must name one of a, b")
  expect_error(residuals(grp, lev = "b"), "Use `level`")
})

test_that("hurdle residuals subtract growth times survival from the response", {
  skip_on_cran()
  h <- fake_residual_hurdle()
  y <- h$data$y
  g <- posterior_epred(h$growth, newdata = h$survival$fit$data)
  s <- posterior_epred(h$survival)
  combined <- residuals(h)
  expect_equal(nrow(combined), h$n_exposed)
  expect_equal(combined[, "Estimate"], y - colMeans(g * s))
  expect_equal(residuals(h, summary = FALSE), t(y - t(g * s)))
  growth <- residuals(h, which = "growth")
  expect_equal(nrow(growth), h$n_exposed - h$n_dead)
  expect_equal(growth, residuals(h$growth))
  survival <- residuals(h, which = "survival")
  expect_equal(survival[, "Estimate"], as.integer(y > 0) - colMeans(s))
  expect_error(residuals(h, which = "all"), "should be one of")
})

test_that("joint residuals cover every row of the refit's data", {
  skip_on_cran()
  j <- fake_residual_joint()
  expect_equal(residuals(j), residuals(nec4param))
  expect_error(residuals(j, level = "a"), "takes no `level`")
  expect_error(residuals(j, lev = "a"), "takes no `level`")
  expect_error(residuals(j, level = "a"), "Column \"site\"", fixed = TRUE)
})

test_that("residuals() refuses newdata, dpar and nlpar for every class", {
  # Each refusal comes before any posterior draw is read.
  nd <- data.frame(x = 1, y = 1)
  fits <- list(nec4param, manec_example, fake_residual_group(),
               fake_residual_hurdle(), fake_residual_joint())
  for (fit in fits) {
    cl <- class(fit)[1]
    expect_error(residuals(fit, newdata = nd), "takes no `newdata`",
                 info = cl)
    expect_error(residuals(fit, newdata = nd), "fitted(object, newdata",
                 fixed = TRUE, info = cl)
    expect_error(residuals(fit, dpar = "mu"), "takes no `dpar`", info = cl)
    expect_error(residuals(fit, dpar = "mu", nlpar = "top"),
                 "takes no `dpar` or `nlpar`", info = cl)
  }
})

test_that("partially matched and unnamed arguments cannot change residuals", {
  nd <- nec4param$fit$data
  nd$x <- rev(nd$x)
  expect_error(residuals(nec4param, newd = nd), "takes no `newdata`")
  expect_error(residuals(nec4param, dp = "mu"), "takes no `dpar`")
  expect_error(residuals(nec4param, nlp = "top"), "takes no `nlpar`")
  expect_error(
    residuals(manec_example, summary = TRUE, robust = FALSE,
              probs = c(0.025, 0.975), nd),
    "must be named"
  )
})

test_that("a censored response has an NA residual", {
  epred <- matrix(c(1, 2, 3, 4, 5, 6), nrow = 2)
  y <- c(2, 4, 6)
  censored <- c(FALSE, TRUE, FALSE)
  draws <- bayesnec:::residual_summary(epred, y, censored, summary = FALSE,
                                       robust = FALSE, probs = 0.5)
  expect_equal(draws[, 1], c(1, 0))
  expect_true(all(is.na(draws[, 2])))
  tab <- bayesnec:::residual_summary(epred, y, censored, summary = TRUE,
                                     robust = FALSE, probs = 0.5)
  expect_equal(colnames(tab), c("Estimate", "Est.Error", "Q50"))
  expect_true(all(is.na(tab[2, ])))
  expect_equal(tab[c(1, 3), "Estimate"], c(0.5, 0.5))
  all_cens <- bayesnec:::residual_summary(epred, y, rep(TRUE, 3),
                                          summary = TRUE, robust = FALSE,
                                          probs = 0.5)
  expect_true(all(is.na(all_cens)))
  expect_error(
    bayesnec:::residual_summary(epred, y[-1], censored[-1], summary = TRUE,
                                robust = FALSE, probs = 0.5),
    "2 values and the expected response 3 columns"
  )
})
