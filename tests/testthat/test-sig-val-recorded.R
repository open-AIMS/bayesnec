test_that("NSEC and ECNSEC inherit the control reference of a model set", {
  skip_on_cran()
  fit <- suppressMessages(suppressWarnings(
    amend(manec_example, sig_val = 0.05)
  ))
  expect_identical(attr(fit, "bnec_expand_args")$sig_val, 0.05)
  inherited <- suppressWarnings(nsec(fit, resolution = 30))
  explicit <- suppressWarnings(nsec(fit, sig_val = 0.05, resolution = 30))
  expect_identical(inherited, explicit)
  expect_identical(attr(inherited, "sig_val"), 0.05)
  expect_identical(
    suppressWarnings(ecnsec(fit, resolution = 30)),
    suppressWarnings(ecnsec(fit, sig_val = 0.05, resolution = 30))
  )
  expect_identical(
    suppressWarnings(ecnsec(fit, resolution = 30, type = "range")),
    suppressWarnings(ecnsec(fit, sig_val = 0.05, resolution = 30,
                            type = "range"))
  )
  expect_identical(attr(nsec(fit, sig_val = 0.01, resolution = 30), "sig_val"),
                   0.01)
})

test_that("an explicit resolution rebuilds a legacy grid at the new default", {
  skip_on_cran()
  q <- function(expr) suppressWarnings(suppressMessages(expr))
  old <- legacy_fit(q(amend(manec_example, resolution = 1000)))
  expect_identical(nrow(old$w_pred_vals$data), 1000L)
  expect_identical(q(pull_out(old, old$success_models)), old)
  rebuilt <- q(pull_out(old, old$success_models, resolution = 500))
  expect_identical(nrow(rebuilt$w_pred_vals$data), 500L)
  expect_identical(attr(rebuilt, "bnec_expand_args")$resolution, 500)
  amended <- q(amend(old, resolution = 500))
  expect_identical(nrow(amended$w_pred_vals$data), 500L)
  expect_identical(attr(amended, "bnec_expand_args")$resolution, 500)
  single <- legacy_fit(q(pull_out(manec_example, "nec4param", resolution = 1000)))
  updated <- q(amend(single, resolution = 500, loo_controls = list()))
  expect_identical(nrow(updated$pred_vals$data), 500L)
  expect_identical(q(amend(updated, resolution = 500)), updated)
})

test_that("single fits and older fits select the recorded or default value", {
  skip_on_cran()
  fit <- with_expand_record(ecx4param)
  expect_identical(nsec(fit, resolution = 30),
                   nsec(fit, sig_val = 0.05, resolution = 30))
  expect_identical(ecnsec(fit, resolution = 30),
                   ecnsec(fit, sig_val = 0.05, resolution = 30))
  expect_identical(nsec(ecx4param, resolution = 30),
                   nsec(ecx4param, sig_val = 0.01, resolution = 30))
  expect_identical(suppressWarnings(nsec(manec_example, resolution = 30)),
                   suppressWarnings(nsec(manec_example, sig_val = 0.01,
                                         resolution = 30)))
  expect_error(nsec(fit, sig_val = 1), "sig_val")
  expect_error(ecnsec(fit, sig_val = 1), "sig_val")
  # An object that records nothing takes the bnec() defaults.
  older <- bayesnec:::recorded_expand_args(list(legacy_fit(ecx4param)))
  expect_identical(older[c("x_range", "resolution", "sig_val")],
                   list(x_range = NA, resolution = 500, sig_val = 0.01))
  no_grid <- ecx4param
  no_grid$pred_vals <- NULL
  expect_identical(bayesnec:::stored_resolution(no_grid), 500)
})

test_that("comparisons use an agreed reference and report disagreement", {
  skip_on_cran()
  fits <- list(a = with_expand_record(ecx4param),
               b = with_expand_record(nec4param))
  inherited <- suppressWarnings(compare_estimates(
    fits, comparison = "nsec", resolution = 25
  ))
  explicit <- suppressWarnings(compare_estimates(
    fits, comparison = "nsec", sig_val = 0.05, resolution = 25
  ))
  expect_identical(inherited, explicit)
  expect_identical(
    suppressWarnings(compare_posterior(fits, comparison = "nsec",
                                       resolution = 25)), explicit
  )
  set_fit <- with_expand_record(manec_example)
  expect_identical(suppressWarnings(compare_posterior(
    set_fit, comparison = "nsec", resolution = 25
  )), suppressWarnings(compare_posterior(
    set_fit, comparison = "nsec", sig_val = 0.05, resolution = 25
  )))
  fits$b <- with_expand_record(nec4param, default_expand_record())
  expect_message(
    different <- suppressWarnings(compare_estimates(
      fits, comparison = "nsec", resolution = 25
    )), "sig_val"
  )
  expect_true(all(vapply(different$posterior_list, function(x) {
    identical(attr(x, "sig_val"), 0.01)
  }, logical(1))))
  expect_message(suppressWarnings(compare_posterior(
    fits, comparison = "nsec", resolution = 25
  )), "sig_val")
  expect_no_message(suppressWarnings(compare_estimates(
    fits, comparison = "nsec", sig_val = 0.05, resolution = 25
  )))
})

test_that("grouped and joint levels retain their own control reference", {
  skip_on_cran()
  group <- structure(list(fits = list(a = with_expand_record(ecx4param),
                                       b = with_expand_record(
                                         nec4param, default_expand_record())),
                          levels = c("a", "b"), n = c(1, 1)),
                     class = c("bayesnecgroupfit", "bnecfit"))
  grouped <- suppressWarnings(nsec(group, resolution = 25, posterior = TRUE))
  expect_identical(attr(grouped$a, "sig_val"), 0.05)
  expect_identical(attr(grouped$b, "sig_val"), 0.01)
  expect_message(suppressWarnings(compare_posterior(
    group, comparison = "nsec", resolution = 25
  )), "sig_val")
  joint <- with_expand_record(joint_split())
  expect_identical(suppressWarnings(nsec(joint, resolution = 25,
                                         posterior = TRUE)),
                   suppressWarnings(nsec(joint, sig_val = 0.05,
                                         resolution = 25, posterior = TRUE)))
  expect_identical(suppressWarnings(ecnsec(joint, resolution = 25,
                                           posterior = TRUE)),
                   suppressWarnings(ecnsec(joint, sig_val = 0.05,
                                           resolution = 25, posterior = TRUE)))
  expect_identical(suppressWarnings(compare_posterior(
    joint, comparison = "nsec", resolution = 25
  )), suppressWarnings(compare_posterior(
    joint, comparison = "nsec", sig_val = 0.05, resolution = 25
  )))
})

test_that("the mean curve of levels reads their recorded control reference", {
  skip_on_cran()
  quiet <- function(x) suppressWarnings(suppressMessages(x))
  levels_of <- function(b_record) {
    structure(list(fits = list(a = with_expand_record(ecx4param),
                               b = with_expand_record(nec4param, b_record)),
                   levels = c("a", "b"), n = c(1, 1)),
              class = c("bayesnecgroupfit", "bnecfit"))
  }
  group <- levels_of(expand_record())
  # joint_split() divides the range at x = 1, which leaves the mean curve no
  # common range; alternate rows give both levels the whole range.
  joint <- with_expand_record(joint_split())
  site <- factor(rep(c("low", "high"), length.out = nrow(joint$data)),
                 levels = c("low", "high"))
  joint$data$site <- site
  joint$fit$data$site <- site
  for (object in list(group, joint)) {
    for (estimator in list(nsec, ecnsec)) {
      inherited <- quiet(estimator(object, pool = "mean_curve",
                                   resolution = 25, posterior = TRUE))
      expect_identical(inherited, quiet(estimator(
        object, pool = "mean_curve", sig_val = 0.05, resolution = 25,
        posterior = TRUE
      )))
      expect_false(identical(inherited, quiet(estimator(
        object, pool = "mean_curve", sig_val = 0.01, resolution = 25,
        posterior = TRUE
      ))))
    }
  }
  different <- levels_of(default_expand_record())
  for (estimator in list(nsec, ecnsec)) {
    expect_error(quiet(estimator(different, pool = "mean_curve",
                                 resolution = 25)),
                 "different `sig_val` values")
    expect_identical(
      quiet(estimator(different, pool = "mean_curve", sig_val = 0.05,
                      resolution = 25)),
      quiet(estimator(group, pool = "mean_curve", resolution = 25))
    )
  }
  expect_error(quiet(nsec(different, pool = "mean_curve", sig_val = 1,
                          resolution = 25)), "sig_val")
})

test_that("hurdle estimators read the component records", {
  part <- structure(list(model = "nec3param"),
                    class = c("bayesnecfit", "bnecfit"))
  part <- with_expand_record(part)
  object <- structure(
    list(growth = part, survival = part,
         data = data.frame(x = 1:4, y = c(2, 1, 0, 0)),
         formula = bnf(y ~ crf(x, "nec3param")),
         y_var = "y", n_exposed = 4L, n_dead = 2L),
    class = c("bayesnechurdlefit", "bnecfit")
  )
  resolved <- NULL
  local_mocked_bindings(check_sig_val = function(value) {
    resolved <<- value
    stop("reference resolved")
  })
  for (estimator in list(nsec, ecnsec)) {
    expect_error(estimator(object), "reference resolved")
    expect_identical(resolved, 0.05)
    expect_error(estimator(object, sig_val = 0.02), "reference resolved")
    expect_identical(resolved, 0.02)
  }
})
