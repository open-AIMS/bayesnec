# The steepness bound of the "regularizing" prior set. Every test but the last
# builds priors or initial values without fitting.

bound_x <- rep(c(0, 0.1, 0.25, 0.5, 1, 2), each = 3)
bound_y <- rep(seq(0.9, 0.1, length.out = 6), each = 3)
bound_gap <- 0.1
bound_rho <- 0.1

regularizing_prior <- function(model, x = bound_x, y = bound_y,
                               family = Beta(link = "identity"), ...) {
  as.data.frame(bayesnec:::define_prior(model, family, x, y,
                                        prior_type = "regularizing", ...))
}

shape_ub <- function(pr, par) {
  as.numeric(pr$ub[pr$class == "b" & pr$nlpar == par])
}

# The 90-to-10% span of a curve on [lo, hi], measured from its peak down to
# its value at hi, which must be on the lower asymptote.
span_90_10 <- function(curve, lo, hi, n = 1e5) {
  grid <- seq(lo, hi, length.out = n)
  values <- curve(grid)
  i <- which.max(values)
  x_peak <- grid[i]
  peak <- values[i]
  if (i > 1 && i < n) {
    refined <- optimise(curve, grid[c(i - 1, i + 1)], maximum = TRUE)
    x_peak <- refined$maximum
    peak <- refined$objective
  }
  floor_value <- curve(hi)
  at <- function(p) {
    uniroot(function(x) curve(x) - (floor_value + p * (peak - floor_value)),
            c(x_peak, hi), tol = 1e-12)$root
  }
  at(0.1) - at(0.9)
}

test_that("the span constants match the curves they describe", {
  expect_equal(bayesnec:::ecxll5_span_constant(2), 3.237115, tolerance = 1e-6)
  # K(f) falls with f, so f <= 2 keeps the span at or above K(2) / exp(beta).
  f <- seq(-10, 2, by = 0.01)
  expect_true(all(diff(bayesnec:::ecxll5_span_constant(f)) < 0))
  expect_equal(bayesnec:::ecxll5_span_constant(-10), log(9) * exp(10))
  # The hormesis constant is the span of v * exp(-v) past its peak.
  expect_equal(span_90_10(function(v) v * exp(-v), 0, 40),
               bayesnec:::hormesis_span_constant(), tolerance = 1e-6)
})

test_that("each bounded equation has the bound of its own constant", {
  weibull <- log(log(10) / log(10 / 9))
  constants <- c(
    nec3param = log(9), nec4param = log(9), ecxexp = log(9),
    nechorme = log(9), nechorme4 = log(9), nechormepwr = log(9),
    nechorme4pwr = log(9), nechormepwr01 = log(9),
    ecx4param = log(81), ecxll3 = log(81), ecxll4 = log(81),
    ecxwb1 = weibull, ecxwb2 = weibull, ecxwb1p3 = weibull,
    ecxwb2p3 = weibull, ecxll5 = 3.237115,
    ecxhormebc4 = 3.357909, ecxhormebc5 = 3.357909
  )
  for (model in names(constants)) {
    pr <- regularizing_prior(model)
    expect_equal(shape_ub(pr, "beta"),
                 log(constants[[model]] / (bound_rho * bound_gap)),
                 tolerance = 1e-6, info = model)
  }
  # ecxsigm takes its bound on d, from the gaps between the logged positive
  # concentrations, the smallest of which is log(2).
  pr <- regularizing_prior("ecxsigm")
  expect_true(is.na(shape_ub(pr, "beta")))
  expect_equal(shape_ub(pr, "d"), log(weibull / (bound_rho * log(2))))
  expect_equal(shape_ub(regularizing_prior("ecxll5"), "f"), 2)
  for (model in c("necsigm", "neclinhorme")) {
    pr <- regularizing_prior(model)
    expect_true(all(is.na(pr$ub[pr$nlpar %in% c("beta", "d")])), info = model)
  }
  expect_equal(sort(setdiff(bayesnec:::equation_names(),
                            c(names(constants), "ecxsigm", "necsigm",
                              "neclinhorme"))),
               sort(c("neclin", "ecxlin", "ecxflat")))
})

test_that("a curve at the bound falls over one tenth of the smallest gap", {
  rho_g <- bound_rho * bound_gap
  at_bound <- function(model) shape_ub(regularizing_prior(model), "beta")
  curves <- list(
    nec3param = function(b) function(x) {
      bayesnec:::pred_nec3param(b, 1, 1, x)
    },
    nec4param = function(b) function(x) {
      bayesnec:::pred_nec4param(b, 0.2, 1, 1, x)
    },
    ecxexp = function(b) function(x) bayesnec:::pred_ecxexp(1, b, x),
    ecx4param = function(b) function(x) {
      bayesnec:::pred_ecx4param(1, 0.2, 1, b, x)
    },
    ecxll3 = function(b) function(x) bayesnec:::pred_ecxll3(1, b, 1, x),
    ecxll4 = function(b) function(x) bayesnec:::pred_ecxll4(0.2, 1, b, 1, x),
    ecxwb1 = function(b) function(x) bayesnec:::pred_ecxwb1(0.2, 1, b, 1, x),
    ecxwb2 = function(b) function(x) bayesnec:::pred_ecxwb2(0.2, 1, b, 1, x),
    ecxwb1p3 = function(b) function(x) bayesnec:::pred_ecxwb1p3(1, b, 1, x),
    ecxwb2p3 = function(b) function(x) bayesnec:::pred_ecxwb2p3(1, b, 1, x),
    ecxll5 = function(b) function(x) {
      bayesnec:::pred_ecxll5(0.2, 1, b, 1, 2, x)
    }
  )
  for (model in names(curves)) {
    span <- span_90_10(curves[[model]](at_bound(model)), 0, 2)
    expect_equal(span, rho_g, tolerance = 1e-5, info = model)
  }
  # At f < 2 the bound on beta leaves ecxll5 wider than at f = 2.
  b <- at_bound("ecxll5")
  for (f in c(-2, 0, 1)) {
    curve <- function(x) bayesnec:::pred_ecxll5(0.2, 1, b, 1, f, x)
    expect_gt(span_90_10(curve, 0, 2), rho_g)
  }
})

test_that("a hormesis term widens the span at the bound", {
  rho_g <- bound_rho * bound_gap
  at_bound <- function(model) shape_ub(regularizing_prior(model), "beta")
  nec_curves <- list(
    nechorme = function(b, s) function(x) {
      bayesnec:::pred_nechorme(1, s, b, 1, x)
    },
    nechorme4 = function(b, s) function(x) {
      bayesnec:::pred_nechorme4(b, 0.2, s, 1, 1, x)
    },
    nechormepwr = function(b, s) function(x) {
      bayesnec:::pred_nechormepwr(1, s, b, 1, x)
    },
    nechorme4pwr = function(b, s) function(x) {
      bayesnec:::pred_nechorme4pwr(b, 0.2, s, 1, 1, x)
    },
    nechormepwr01 = function(b, s) function(x) {
      bayesnec:::pred_nechormepwr01(0.5, s, b, 1, x)
    }
  )
  for (model in names(nec_curves)) {
    b <- at_bound(model)
    spans <- vapply(c(-2, 0, 2, 4), function(s) {
      span_90_10(nec_curves[[model]](b, s), 0, 2)
    }, numeric(1))
    expect_true(all(spans >= rho_g * (1 - 1e-6)), info = model)
  }
  # Without hormesis the decay after nec is that of nec3param.
  b <- at_bound("nechorme")
  expect_equal(span_90_10(nec_curves$nechorme(b, -30), 0, 2), rho_g,
               tolerance = 1e-5)
  # The logistic equations with hormesis are widest without it and narrowest
  # where the hormesis term dominates, as at a top of 0 with ec50 below the
  # tested range.
  b <- at_bound("ecxhormebc4")
  spans <- vapply(c(-30, -2, 0, 2, 5), function(s) {
    c(span_90_10(function(x) {
      bayesnec:::pred_ecxhormebc4(1, b, 1, s, x)
    }, 0, 2),
    span_90_10(function(x) {
      bayesnec:::pred_ecxhormebc5(0.2, 1, b, 1, s, x)
    }, 0, 2))
  }, numeric(2))
  expect_true(all(spans >= rho_g * (1 - 1e-6)))
  dominated <- span_90_10(function(x) {
    bayesnec:::pred_ecxhormebc4(0, b, -0.5, 0, x)
  }, 0, 0.5)
  expect_equal(dominated, rho_g, tolerance = 1e-3)
})

# The bound on slope. bound_y spans 0.8 on the identity link, so a rate at its
# bound changes the response by 0.8 over one tenth of bound_gap.
slope_ub <- function(model, ...) shape_ub(regularizing_prior(model, ...),
                                          "slope")

test_that("each equation with slope takes the bound of its own rule", {
  rate_models <- c("neclin", "ecxlin", "nechorme", "nechorme4", "neclinhorme",
                   "ecxhormebc4", "ecxhormebc5")
  rate_bound <- log(diff(range(bound_y)) / (bound_rho * bound_gap))
  for (model in rate_models) {
    expect_equal(slope_ub(model), rate_bound, tolerance = 1e-6, info = model)
  }
  # The rise of nechormepwr01 is a logistic in the predictor, so its bound is
  # the span of that logistic and does not read the response.
  expect_equal(slope_ub("nechormepwr01"),
               log(log(81) / (bound_rho * bound_gap)), tolerance = 1e-6)
  # A larger slope flattens an unscaled power term, so no bound limits it.
  for (model in c("nechormepwr", "nechorme4pwr")) {
    expect_true(is.na(slope_ub(model)), info = model)
  }
  # Every equation with slope is covered by one of the three rules above.
  has_slope <- Filter(function(model) {
    "slope" %in% bayesnec:::equation_par_names(model)
  }, bayesnec:::equation_names())
  expect_setequal(unlist(has_slope),
                  c(rate_models, "nechormepwr01", "nechormepwr",
                    "nechorme4pwr"))
})

test_that("a rate at its bound changes the response by its observed range", {
  rho_g <- bound_rho * bound_gap
  # Switch the decline off, so that the change over rho_g is the rate alone.
  # beta of -30 leaves every decay factor within 1e-12 of one, and an ec50 far
  # above the interval leaves the logistic factor at one.
  curves <- list(
    neclin = function(s) function(x) bayesnec:::pred_neclin(s, 0, 1, x),
    ecxlin = function(s) function(x) bayesnec:::pred_ecxlin(1, s, x),
    nechorme = function(s) function(x) {
      bayesnec:::pred_nechorme(1, s, -30, 0, x)
    },
    nechorme4 = function(s) function(x) {
      bayesnec:::pred_nechorme4(-30, 0.2, s, 0, 1, x)
    },
    neclinhorme = function(s) function(x) {
      bayesnec:::pred_neclinhorme(1, s, -30, 0, x)
    },
    ecxhormebc4 = function(s) function(x) {
      bayesnec:::pred_ecxhormebc4(1, 0, 1e6, s, x)
    },
    ecxhormebc5 = function(s) function(x) {
      bayesnec:::pred_ecxhormebc5(0.2, 1, 0, 1e6, s, x)
    }
  )
  for (model in names(curves)) {
    curve <- curves[[model]](slope_ub(model))
    expect_equal(abs(curve(rho_g) - curve(0)), diff(range(bound_y)),
                 tolerance = 1e-6, info = model)
  }
})

test_that("the logistic rise of nechormepwr01 spans the gap at its bound", {
  rho_g <- bound_rho * bound_gap
  s <- slope_ub("nechormepwr01")
  # The rise climbs from top to 1, with the decline switched off as above.
  span <- function(top) {
    rise <- function(x) bayesnec:::pred_nechormepwr01(top, s, -30, 0, x)
    at <- function(p) {
      uniroot(function(x) rise(x) - (top + p * (1 - top)), c(0, 100),
              tol = 1e-12)$root
    }
    at(0.9) - at(0.1)
  }
  # log(81) is the widest span, reached as top approaches zero.
  for (top in c(0.1, 0.5, 0.9)) {
    expect_lt(span(top), rho_g)
  }
  expect_equal(span(1e-8), rho_g, tolerance = 1e-6)
})

test_that("the bound on slope scales with the response and the predictor", {
  # A gaussian response, so that scaling it stays inside the support.
  rate_bound <- log(diff(range(bound_y)) / (bound_rho * bound_gap))
  logistic_bound <- log(log(81) / (bound_rho * bound_gap))
  for (y_scale in c(0.01, 1, 100)) {
    for (x_scale in c(0.001, 1, 1000)) {
      args <- list(x = bound_x * x_scale, y = bound_y * y_scale,
                   family = gaussian())
      rate <- do.call(slope_ub, c(list("nechorme"), args))
      expect_equal(rate, rate_bound + log(y_scale) - log(x_scale),
                   tolerance = 1e-6,
                   info = paste(y_scale, x_scale))
      # The logistic rise is bounded by the predictor scale alone.
      logistic <- do.call(slope_ub, c(list("nechormepwr01"), args))
      expect_equal(logistic, logistic_bound - log(x_scale), tolerance = 1e-6,
                   info = paste(y_scale, x_scale))
    }
  }
})

test_that("the bound on slope reads the response on the link scale", {
  logit <- regularizing_prior("nechorme", family = Beta(link = "logit"))
  expect_equal(shape_ub(logit, "slope"),
               log(diff(range(qlogis(bound_y))) / (bound_rho * bound_gap)),
               tolerance = 1e-6)
  # top and bot are on the link scale, where the range is the wider of the two.
  expect_gt(shape_ub(logit, "slope"), slope_ub("nechorme"))
})

test_that("the bound on slope needs a spread in the response", {
  bounds <- function(model, levels, ...) {
    bayesnec:::steepness_bounds(model, levels, ...)[["slope"]]
  }
  # A response of one value, and a response range that was not measured.
  expect_true(is.na(bounds("nechorme", bound_x, 0)))
  expect_true(is.na(bounds("nechorme", bound_x)))
  expect_true(is.na(bounds("nechorme", rep(1, 5), diff(range(bound_y)))))
  flat <- regularizing_prior("nechorme", y = rep(0.5, length(bound_x)))
  expect_true(is.na(shape_ub(flat, "slope")))
  # nechormepwr01 reads the predictor alone, so a flat response bounds it.
  expect_equal(bounds("nechormepwr01", bound_x, 0),
               log(log(81) / (bound_rho * bound_gap)), tolerance = 1e-6)
})

test_that("initial values are drawn inside the bound on slope", {
  # Concentrations in the hundreds put the bound below zero, where an
  # unbounded draw from normal(0, 5) would usually fall above it.
  x <- rep(c(0, 100, 200, 400, 800), each = 3)
  y <- rep(c(0.9, 0.85, 0.6, 0.2, 0.05), each = 3)
  for (model in c("nechorme", "ecxhormebc4")) {
    pr <- bayesnec:::define_prior(model, Beta(link = "identity"), x, y,
                                  prior_type = "regularizing")
    pr_df <- as.data.frame(pr)
    ub <- shape_ub(pr_df, "slope")
    expect_equal(ub, log(diff(range(y)) / (bound_rho * 100)), info = model)
    expect_lt(ub, 0)
    set.seed(706)
    drawn <- bayesnec:::make_inits(model, paste0("b_", pr_df$nlpar), pr,
                                   chains = 200)
    expect_true(all(vapply(drawn, function(i) i$b_slope < ub, logical(1))),
                info = model)
    searched <- suppressMessages(bayesnec:::make_good_inits(
      model, x, y, family = Beta(link = "identity"), priors = pr,
      chains = 4, seed = 706
    ))
    expect_true(all(vapply(searched, function(i) i$b_slope < ub, logical(1))),
                info = model)
  }
})

test_that("the ecxsigm bound on d holds the span on the log scale", {
  ub_d <- shape_ub(regularizing_prior("ecxsigm"), "d")
  for (b in c(-2, 0, 3)) {
    curve <- function(u) bayesnec:::pred_ecxsigm(1, b, ub_d, exp(u))
    expect_equal(span_90_10(curve, -10, 10), bound_rho * log(2),
                 tolerance = 1e-5, info = b)
  }
})

test_that("the uninformative set bounds no shape parameter", {
  for (model in bayesnec:::equation_names()) {
    pr <- as.data.frame(bayesnec:::define_prior(
      model, Beta(link = "identity"), bound_x, bound_y
    ))
    shape <- pr$nlpar %in% c("beta", "d", "f", "slope")
    expect_true(all(is.na(pr$ub[shape])), info = model)
  }
})

test_that("the smallest gap follows the stated rules", {
  gap <- bayesnec:::smallest_tested_gap
  # The control counts, and replication does not.
  expect_equal(gap(rep(c(0, 0.5, 2, 4), each = 3)), 0.5)
  # A single value has no gap, and leaves beta unbounded.
  expect_true(is.na(gap(rep(1, 5))))
  bounds <- bayesnec:::steepness_bounds("ecxll5", rep(1, 5))
  expect_true(is.na(bounds[["beta"]]))
  expect_equal(bounds[["f"]], 2)
  # Values that are not finite, such as a zero under log(), are dropped.
  expect_equal(gap(log(c(0, 1, 2, 4))), log(2))
  expect_equal(gap(c(-Inf, 0, 1, 3, NA)), 1)
  # Values within rounding error are one value; real near-duplicates are not.
  expect_equal(gap(c(0, 0.3, 0.1 + 0.2, 1)), 0.3)
  expect_equal(gap(c(0, 1, 1.02, 2)), 0.02, tolerance = 1e-12)
  # A list gives the smallest gap over its elements.
  expect_equal(gap(list(c(0, 1, 2, 4), c(0, 1.5, 3, 4.5))), 1)
  # On the log axis the control has no position.
  ub_d <- bayesnec:::steepness_bounds("ecxsigm", c(0, 1, 2))[["d"]]
  expect_equal(ub_d, log(log(log(10) / log(10 / 9)) / (bound_rho * log(2))))
  expect_true(is.na(bayesnec:::steepness_bounds("ecxsigm", c(0, 1))[["d"]]))
})

test_that("the smallest gap is local to the adjacent concentrations", {
  x <- c(0, 1e-9, 1, 2, 4, 8)
  for (scale in c(0.1, 1, 1e6)) {
    rounded <- c(0, 0.3, 0.1 + 0.2, 1) * scale
    expect_equal(bayesnec:::smallest_tested_gap(rounded) / scale, 0.3)
    expect_equal(bayesnec:::smallest_tested_gap(rounded, log_scale = TRUE),
                 -log(0.3))
    pr <- regularizing_prior("ecxll4", x = rep(x * scale, each = 3))
    expect_equal(shape_ub(pr, "beta"), log(log(81) / (0.1 * 1e-9 * scale)))
    gap <- bayesnec:::smallest_tested_gap(c(0, 1, 1 + 1e-9, 2) * scale,
                                          log_scale = TRUE)
    expect_equal(gap / 1e-9, 1, tolerance = 1e-6)
  }
  expect_equal(bayesnec:::smallest_tested_gap(c(-2000000000L, 2000000000L)),
               4e9)
  expect_true(is.finite(bayesnec:::steepness_bounds(
    "ecxll4", c(0, 1e-309, 1e-308))[["beta"]]))
})

test_that("both blocks of a hurdle fit take the gap of the whole design", {
  # The survivors miss the highest concentration, which sets the gap.
  x <- rep(c(0, 1, 2, 3, 3.5), each = 4)
  y <- c(rep(c(10, 8, 6, 3), each = 4), rep(0, 4))
  pr <- regularizing_prior("ecx4param", x = x, y = y,
                           family = validate_family("hurdle_gamma"))
  expected <- log(log(81) / (bound_rho * 0.5))
  expect_equal(shape_ub(pr, "beta"), expected, tolerance = 1e-6)
  expect_equal(shape_ub(pr, "hubeta"), expected, tolerance = 1e-6)
  named <- get_priors(
    y ~ crf(x, "ecx4param", survival = c(block = "ecxll5")),
    data = data.frame(x, y), family = "hurdle_gamma", prior_type = "regularizing"
  )
  expect_equal(shape_ub(as.data.frame(named), "huf"), 2)
})

test_that("a factorised hurdle fit bounds growth using the whole series", {
  dat <- data.frame(x = rep(c(0, 1, 2, 3, 3.5), each = 4),
                    y = c(rep(c(10, 8, 6, 3), each = 4), rep(0, 4)))
  fit <- bnec
  growth <- NULL
  fitted_prior <- NULL
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      if (is.null(growth)) {
        growth <<- list(formula = formula, data = data)
      }
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    brm = function(..., prior) {
      fitted_prior <<- prior
      stop("prior captured")
    },
    .package = "bayesnec"
  )
  suppressMessages(fit(y ~ crf(x, "ecx4param"), data = dat,
                       family = "hurdle_gamma", factorise = TRUE,
                       prior_type = "regularizing"))
  expect_equal(attr(growth$formula, "bayesnec_tested_levels"),
               c(0, 1, 2, 3, 3.5))
  inspected <- suppressMessages(get_priors(
    growth$formula, data = growth$data, family = Gamma(link = "identity"),
    prior_type = "regularizing"
  ))
  expected <- log(log(81) / (bound_rho * 0.5))
  expect_equal(shape_ub(as.data.frame(inspected), "beta"), expected,
               tolerance = 1e-6)
  expect_error(suppressMessages(bayesnec:::fit_bayesnec(
    growth$formula, data = growth$data, model = "ecx4param",
    brm_args = list(family = Gamma(link = "identity"), init = 0),
    prior_type = "regularizing"
  )), "prior captured")
  expect_equal(inspected, fitted_prior)
})

test_that("initial values are drawn inside the steepness bounds", {
  # A wide gap puts the bound on beta below zero, where an unbounded draw
  # from normal(0, 5) would usually fall above it.
  x <- rep(c(0, 100, 200, 400, 800), each = 3)
  y <- rep(c(0.9, 0.85, 0.6, 0.2, 0.05), each = 3)
  for (model in c("ecx4param", "ecxll5", "nec3param")) {
    pr <- bayesnec:::define_prior(model, Beta(link = "identity"), x, y,
                                  prior_type = "regularizing")
    pr_df <- as.data.frame(pr)
    ub_beta <- shape_ub(pr_df, "beta")
    expect_lt(ub_beta, 0)
    set.seed(706)
    fct_args <- paste0("b_", pr_df$nlpar)
    drawn <- bayesnec:::make_inits(model, fct_args, pr, chains = 200)
    expect_true(all(vapply(drawn, function(i) i$b_beta < ub_beta,
                           logical(1))), info = model)
    if (model == "ecxll5") {
      expect_true(all(vapply(drawn, function(i) i$b_f < 2, logical(1))))
    }
    searched <- suppressMessages(bayesnec:::make_good_inits(
      model, x, y, family = Beta(link = "identity"), priors = pr,
      chains = 4, seed = 706
    ))
    expect_true(is.list(searched[[1]]), info = model)
    expect_true(all(vapply(searched, function(i) i$b_beta < ub_beta,
                           logical(1))), info = model)
  }
})

test_that("large concentration units allow direct draws below the beta bound", {
  set.seed(706)
  for (scale in c(1e12, 1e100)) {
    x <- (0:5) * scale
    ub <- bayesnec:::steepness_bounds("nec3param", x)[["beta"]]
    pr <- prior_string("normal(0, 5)", nlpar = "beta", ub = ub)
    drawn <- bayesnec:::make_inits("nec3param", "b_beta", pr, chains = 4,
                                   max_redraws = 2)
    starts <- vapply(drawn, function(i) as.numeric(i$b_beta), numeric(1))
    expect_true(all(is.finite(starts) & starts < ub))
    expect_length(unique(starts), 4)
    init <- list(b_top = 1, b_nec = scale, b_beta = 0)
    refined <- bayesnec:::refine_inits(
      init, x, bayesnec:::pred_nec3param, names(init), limits = c(-1, 2),
      priors = as.data.frame(pr), n_sub = 10
    )
    expect_lt(as.numeric(refined$b_beta), ub)
  }
})

test_that("rare beta draws cannot stall Stan's generated quantities", {
  args <- function(scale, ..., prior_type = "regularizing") {
    bayesnec:::add_brm_defaults(
      list(init = 0, ...), "nec3param", Beta(link = "identity"),
      rep((0:5) * scale, each = 3), bound_y, skip_check = FALSE,
      custom_name = NULL, prior_type = prior_type
    )
  }
  expect_identical(args(1)$sample_prior, "yes")
  expect_message(large <- args(1e12), "one in a million")
  expect_identical(large$sample_prior, "no")
  expect_equal(shape_ub(as.data.frame(large$prior), "beta"),
               log(log(9) / 1e11))
  for (value in list("yes", "ye", "y", TRUE)) {
    expect_error(args(1e12, sample_prior = value), 'sample_prior = "no"')
  }
  prior <- get_priors(
    y ~ crf(x, "nec3param"),
    data = data.frame(x = rep((0:5) * 1e12, each = 3), y = bound_y),
    family = Beta(link = "identity"), prior_type = "regularizing"
  )
  expect_message(reused <- args(1e12, prior = prior,
                                prior_type = "uninformative"), "one in a million")
  expect_identical(reused$sample_prior, "no")
  edited <- args(1e6)$prior
  edited$prior[edited$nlpar == "beta"] <- "normal(0, 1)"
  expect_message(narrow <- args(1e6, prior = edited), "one in a million")
  expect_identical(narrow$sample_prior, "no")
  edited$prior[edited$nlpar == "beta"] <- "normal(-11, 1)"
  expect_identical(args(1e6, prior = edited)$sample_prior, "yes")
  expect_identical(args(1e12, sample_prior = "only")$sample_prior, "only")
  expect_identical(args(1e12, sample_prior = "no")$sample_prior, "no")
  user <- prior_string("normal(0, 5)", nlpar = "beta")
  expect_identical(suppressWarnings(args(1e12, prior = user))$sample_prior, "yes")
  shared <- prior_string("", nlpar = "beta", ub = -25) +
    prior_string("normal(0, 5)", nlpar = "beta", coef = "sitea")
  expect_true(bayesnec:::rare_beta_prior(shared))
  expect_false(bayesnec:::rare_beta_prior(user))
  mixed <- prior_string("normal(0, 5)", nlpar = "beta", ub = -10) +
    prior_string("normal(0, 1)", nlpar = "beta", coef = "sitea")
  expect_true(bayesnec:::rare_beta_prior(mixed))
  draws <- sample_priors(mixed, n_samples = 100, plot = NA)
  expect_length(draws, 2)
  expect_true(all(unlist(draws) < -10))
})

test_that("a joint fit's initial values fall inside the bound of its levels", {
  # The levels interleave, so the pooled series has a gap of 0.5 while each
  # level's smallest gap is 1 or 1.5.
  x_a <- c(0, 1, 2, 4)
  x_b <- c(0, 1.5, 3, 4.5)
  d <- data.frame(x = rep(c(x_a, x_b), each = 3),
                  site = rep(c("a", "b"), each = 12))
  d$y <- 0.9 * exp(-exp(-0.5) * pmax(d$x - 1, 0)) + 0.02
  spec <- list(group_var = "site", levels = c("a", "b"),
               nlpars = c("top", "beta", "nec"), disp = FALSE,
               models = list(a = "nec3param", b = "nec3param"),
               groups = d$site,
               source_priors = list(a = NULL, b = NULL))
  search <- bayesnec:::make_good_inits
  searched_with <- NULL
  local_mocked_bindings(
    make_good_inits = function(...) {
      searched_with <<- list(...)$priors
      search(...)
    },
    .package = "bayesnec"
  )
  out <- suppressMessages(bayesnec:::add_brm_defaults(
    list(chains = 4, seed = 706), "nec3param", Beta(link = "identity"),
    d$x, d$y, skip_check = FALSE, custom_name = NULL,
    prior_type = "regularizing", level_spec = spec
  ))
  pr <- as.data.frame(out$prior)
  ub <- as.numeric(pr$ub[pr$nlpar == "beta" & !nzchar(pr$coef) &
                           !is.na(pr$ub)])
  expect_equal(ub, log(log(9) / (bound_rho * 1)))
  draws <- sample_priors(pr[pr$nlpar == "beta", ], n_samples = 100,
                         plot = NA, seed = 706)
  expect_length(draws, 2)
  expect_true(all(unlist(draws) < ub))
  # The search for initial values used the bound the levels share.
  expect_equal(shape_ub(as.data.frame(searched_with), "beta"), ub)
  starts <- unlist(lapply(out$init, function(i) i$b_beta))
  expect_true(all(starts < ub))

  # brms stores the vector bounds separately from the site distributions.
  # Inspecting the fitted model and reusing its priors must preserve both.
  spec$disp <- TRUE
  fam <- Beta(link = "identity")
  f <- brms::bf(y ~ top * exp(-exp(beta) * (x - nec) * step(x - nec)),
                top + beta + nec ~ 0 + site, phi ~ 0 + site, nl = TRUE)
  original <- bayesnec:::add_level_disp_defaults(
    out, spec, fam, d$y, n_lev = 2L
  )
  stored <- brms::validate_prior(original$prior, f, d, family = fam)
  fit <- structure(list(fit = list(prior = stored)), class = "bayesnecjointfit")
  extracted <- get_priors(fit)
  beta <- extracted[extracted$nlpar == "beta", ]
  expect_setequal(beta$coef, c("", "sitea", "siteb"))
  draws <- sample_priors(beta, n_samples = 100, plot = NA)
  expect_length(draws, 2)
  expect_true(all(unlist(draws) < ub))
  reused <- suppressMessages(bayesnec:::add_brm_defaults(
    list(chains = 4, seed = 706, prior = extracted), "nec3param", fam,
    d$x, d$y, skip_check = FALSE, custom_name = NULL,
    prior_type = "regularizing", level_spec = spec
  ))
  expect_equal(shape_ub(as.data.frame(searched_with), "beta"), ub)
  expect_equal(as.data.frame(brms::validate_prior(reused$prior, f, d, family = fam)),
               as.data.frame(stored))
})

test_that("a supplied beta prior replaces the bound", {
  user <- prior_string("normal(0, 2)", nlpar = "beta")
  out <- suppressWarnings(suppressMessages(bayesnec:::add_brm_defaults(
    list(prior = user, init = "random"), "ecxll5", Beta(link = "identity"),
    bound_x, bound_y, skip_check = FALSE, custom_name = NULL,
    prior_type = "regularizing"
  )))
  pr <- as.data.frame(out$prior)
  expect_identical(pr$prior[pr$nlpar == "beta"], "normal(0, 2)")
  expect_true(is.na(shape_ub(pr, "beta")))
  # The parameters it omits keep their bounds.
  expect_equal(shape_ub(pr, "f"), 2)
})

test_that("a rise well inside its bound leaves the fit unchanged", {
  skip_on_cran()
  skip_unless_full_suite()
  set.seed(706)
  x <- rep(c(0, 0.5, 1, 2, 4, 8), each = 4)
  # A modest rise of 0.02 per unit, which exp(slope) = 0.02 describes, against
  # a bound of log(range(y) / (0.1 * 0.5)) near 3.
  mu <- bayesnec:::pred_nechorme(1, log(0.02), log(0.4), log(1.5), x)
  d <- data.frame(x = x, y = stats::rnorm(length(x), mu, 0.05))
  fits <- lapply(c("bounded", "unbounded"), function(which) {
    prior <- if (which == "unbounded") {
      brms::prior_string("normal(0, 5)", nlpar = "slope")
    } else {
      NULL
    }
    suppressWarnings(suppressMessages(bnec(
      y ~ crf(x, "nechorme"), data = d, family = gaussian(), prior = prior,
      prior_type = "regularizing", chains = 2, iter = 2000, warmup = 1000,
      seed = 706, refresh = 0
    )))
  })
  names(fits) <- c("bounded", "unbounded")
  # brms stores the bound beside the distribution, so read the row that has
  # no coef, as the fitted-bound test below does.
  priors <- lapply(fits, function(f) {
    pr <- as.data.frame(pull_prior(f)[[1]])
    pr[!nzchar(pr$coef), ]
  })
  ub <- shape_ub(priors$bounded, "slope")
  expect_equal(ub, log(diff(range(d$y)) / (bound_rho * 0.5)), tolerance = 1e-6)
  expect_true(is.na(shape_ub(priors$unbounded, "slope")))
  draws <- lapply(fits, function(f) {
    as.data.frame(brms::as_draws_df(pull_brmsfit(f)))
  })
  pars <- paste0("b_", c("top", "beta", "nec", "slope"), "_Intercept")
  # The bound excludes no draw, so the two posteriors differ by Monte Carlo
  # error alone. Compare each mean against the standard error of the
  # difference. min_ess is the smallest effective sample size over the
  # parameters of a fit, so each standard error is an overstatement.
  expect_true(all(draws$bounded[[pars[4]]] < ub))
  ess <- vapply(fits, function(f) check_sampling(f)$min_ess, numeric(1))
  for (par in pars) {
    a <- draws$bounded[[par]]
    b <- draws$unbounded[[par]]
    se <- sqrt(stats::var(a) / ess[["bounded"]] +
                 stats::var(b) / ess[["unbounded"]])
    expect_lt(abs(mean(a) - mean(b)), 4 * se)
  }
})

test_that("a fit under the steepness bound samples inside it", {
  skip_on_cran()
  skip_unless_full_suite()
  set.seed(706)
  d <- data.frame(x = rep(c(0, 0.5, 1, 2, 4, 8), each = 4))
  d$y <- stats::rbeta(nrow(d), 60 * plogis(2 - 1.5 * d$x),
                      60 * (1 - plogis(2 - 1.5 * d$x)))
  fit <- suppressWarnings(suppressMessages(bnec(
    y ~ crf(x, "ecx4param"), data = d, family = Beta(link = "identity"),
    prior_type = "regularizing", chains = 2, iter = 500, warmup = 250,
    seed = 706, refresh = 0
  )))
  pr <- as.data.frame(pull_prior(fit)[[1]])
  ub <- shape_ub(pr[!nzchar(pr$coef), ], "beta")
  expect_equal(ub, log(log(81) / (bound_rho * 0.5)), tolerance = 1e-6)
  draws <- as.numeric(brms::as_draws_df(pull_brmsfit(fit))$b_beta_Intercept)
  expect_true(all(draws < ub))
})
