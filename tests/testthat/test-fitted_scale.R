# Relabel stored formulas without refitting. Compare calls on the same
# posterior; the relabelled fits do not validate numerical estimates.
# The stored predictor is positive, so log(x) stays finite.
logged_x_fit <- function(fit, model, tr = "log(x)") {
  fit$bayesnecformula <- bnf(stats::as.formula(
    paste0("y ~ crf(", tr, ", model = \"", model, "\")")
  ))
  fit
}

logged_x_set <- function(manec, tr = "log(x)") {
  for (m in names(manec$mod_fits)) {
    manec$mod_fits[[m]] <- logged_x_fit(manec$mod_fits[[m]], m, tr)
  }
  manec
}

unknown <- function(x) log(x)

fake_scale_group <- function(fits) {
  structure(list(fits = fits, group_var = "site", levels = names(fits),
                 formula = fits[[1]]$bayesnecformula,
                 data = nec4param$fit$data, family = nec4param$fit$family,
                 n = rep(50L, length(fits))),
            class = c("bayesnecgroupfit", "bnecfit"))
}

fake_scale_hurdle <- function(growth, survival) {
  structure(list(growth = growth, survival = survival,
                 data = nec4param$fit$data,
                 formula = growth$bayesnecformula,
                 y_var = "y", n_exposed = 4L, n_dead = 2L),
            class = c("bayesnechurdlefit", "bnecfit"))
}

q <- function(expr) suppressWarnings(suppressMessages(expr))

xform_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    if (grepl("xform was applied", conditionMessage(w), fixed = TRUE)) {
      warnings <<- c(warnings, conditionMessage(w))
    }
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

test_that("the inverse is named in closed form only where one is known", {
  inv <- function(txt) bayesnec:::x_inverse_text(str2lang(txt))
  expect_identical(inv("log(x)"), "exp")
  expect_identical(inv("sqrt(x)"), "function(x) x^2")
  expect_identical(inv("log(x + 1)"), "function(x) exp(x) - 1")
  expect_identical(inv("log(1 + x)"), "function(x) exp(x) - 1")
  expect_identical(inv("log10(x - 0.5)"), "function(x) 10^x + 0.5")
  expect_identical(inv("log1p(x)"), "expm1")
  expect_identical(inv("exp(x)"), "log")
  # A second argument, a constant on the other side of a subtraction and a
  # function the table does not hold are not guessed at.
  expect_null(inv("log(x, 10)"))
  expect_null(inv("sqrt(1 - x)"))
  expect_null(inv("squared(x)"))
  expect_null(inv("-x"))
  # I() changes only the class, so what it wraps decides.
  expect_identical(inv("I(log(x))"), "exp")
})

test_that("the transformation is read from the crf() term", {
  expect_null(bayesnec:::inline_x_transform(nec4param))
  expect_null(bayesnec:::inline_x_transform(NULL))
  # Not a fit: left to the caller's validation, which names what it accepts.
  expect_null(bayesnec:::inline_x_transform(12))
  expect_error(compare_estimates(list(a = nec4param, b = 12)),
               "Not all objects in x are of class")
  tr <- bayesnec:::inline_x_transform(logged_x_fit(nec4param, "nec4param"))
  expect_identical(tr$label, "log(x)")
  expect_identical(tr$variable, "x")
  # The predictor is read as the model frame reads it, which fits crf(-x) on
  # x, so a fit holding it transforms nothing.
  neg <- logged_x_fit(nec4param, "nec4param", "-x")
  expect_null(bayesnec:::inline_x_transform(neg))
  expect_equal(bayesnec:::sub_x_transformation(2, neg$bayesnecformula), 2)
  # I(x) is the predictor itself, so there is nothing to invert. I() around a
  # transformation is inverted as the transformation is.
  as_is <- logged_x_fit(nec4param, "nec4param", "I(x)")
  expect_null(bayesnec:::inline_x_transform(as_is))
  expect_equal(bayesnec:::sub_x_transformation(2, as_is$bayesnecformula), 2,
               ignore_attr = TRUE)
  expect_identical(q(nec(as_is)), q(nec(nec4param)))
  wrapped <- logged_x_fit(nec4param, "nec4param", "I(log(x))")
  expect_identical(q(nec(wrapped)), q(nec(wrapped, xform = exp,
                                           x_scale = "fitted")))
})

test_that("xform is NULL or a function", {
  expect_error(nec(nec4param, xform = "exp"), "xform must be a function")
  expect_error(curve_params(nec4param, xform = 2), "xform must be a function")
  expect_no_error(nec(nec4param, xform = NULL))
})

test_that("recorded xform acts on each draw and warns once", {
  tf <- logged_x_fit(nec4param, "nec4param")
  f <- function(x) x * 1000
  base <- q(nec(tf, posterior = TRUE))
  out <- xform_warnings(q(nec(tf, xform = f, posterior = TRUE)))
  expect_equal(as.numeric(out$value), f(as.numeric(base)))
  expect_length(out$warnings, 0)
  out <- xform_warnings(nec(tf, xform = f, posterior = TRUE))
  expect_length(out$warnings, 1)
  expect_match(out$warnings, "log(x)", fixed = TRUE)
  expect_match(out$warnings, 'x_scale = "fitted"', fixed = TRUE)
  expect_equal(as.numeric(out$value), f(as.numeric(base)))
  expect_length(xform_warnings(nec(tf, xform = identity))$warnings, 0)
  expect_length(xform_warnings(nec(tf, xform = NULL))$warnings, 0)
  expect_length(xform_warnings(nec(nec4param, xform = f))$warnings, 0)
  fitted <- q(nec(tf, x_scale = "fitted", posterior = TRUE))
  out <- xform_warnings(nec(tf, x_scale = "fitted", xform = exp,
                             posterior = TRUE))
  expect_length(out$warnings, 0)
  expect_equal(as.numeric(out$value), exp(as.numeric(fitted)))
})

test_that("curve, parameter and plot calls warn once for recorded xform", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  tm <- logged_x_set(manec_example)
  g <- fake_scale_group(list(a = tf, b = tf))
  h <- fake_scale_hurdle(tf, tf)
  f <- function(x) x * 1000
  calls <- list(
    function() ecx(tf, resolution = 20, xform = f),
    function() nsec(tf, resolution = 20, xform = f),
    function() curve_params(tf, xform = f),
    function() exceedance(tf, threshold = 1000, xform = f),
    function() summary(tf, ecx = TRUE, ecx_vals = 50,
                       resolution = 20, xform = f),
    function() nec(tm, xform = f),
    function() nec(g, xform = f),
    function() nec(h, xform = f),
    function() ggbnec_data(tf, add_ecx = TRUE, add_nsec = TRUE, xform = f),
    function() autoplot(tf, ecx = TRUE, nsec = TRUE, xform = f),
    function() ggbnec_data(g, add_ecx = TRUE, add_nsec = TRUE, xform = f),
    function() autoplot(g, ecx = TRUE, nsec = TRUE, xform = f)
  )
  for (i in seq_along(calls)) {
    out <- xform_warnings(suppressMessages(calls[[i]]()))
    expect_equal(length(out$warnings), 1L, info = paste("call", i))
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_length(xform_warnings(plot(tf, xform = f))$warnings, 1)
  expect_length(xform_warnings(plot(g, xform = f))$warnings, 1)
  expect_false(isTRUE(getOption("bayesnec.recorded_xform_warned")))
  j <- joint_split()
  j$bayesnecformula <- bnf(y ~ crf(log(x), model = "nec4param"))
  expect_length(xform_warnings(ecx(j, resolution = 20,
                                   xform = f))$warnings, 1)
})

test_that("recorded xform preserves curve draws and remaps censoring", {
  skip_on_cran()
  te <- logged_x_fit(ecx4param, "ecx4param")
  f <- function(x) x * 1000
  for (read in list(function(...) ecx(te, ecx_val = 50,
                                     resolution = 20, posterior = TRUE, ...),
                    function(...) nsec(te, resolution = 20,
                                       posterior = TRUE, ...))) {
    base <- q(read())
    scaled <- q(read(xform = f))
    expect_equal(as.numeric(scaled), f(as.numeric(base)))
    expect_equal(attr(scaled, "censored")$upper,
                 f(attr(base, "censored")$upper))
    expect_equal(attr(scaled, "censored")$lower,
                 f(attr(base, "censored")$lower))
    fitted <- q(read(x_scale = "fitted"))
    on_fitted <- q(read(x_scale = "fitted", xform = exp))
    expect_equal(as.numeric(on_fitted), exp(as.numeric(fitted)))
  }
  base <- q(ecx(te, ecx_val = 90, resolution = 20,
                posterior = TRUE))
  flipped <- q(ecx(te, ecx_val = 90, resolution = 20,
                   posterior = TRUE, xform = function(x) -x))
  expect_equal(attr(flipped, "censored")$lower,
               -attr(base, "censored")$upper)
  expect_equal(attr(flipped, "censored")$upper,
               -attr(base, "censored")$lower)
})

test_that("model sets and levels transform recorded draws", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  tm <- logged_x_set(manec_example)
  g <- fake_scale_group(list(a = tf, b = tf))
  h <- fake_scale_hurdle(tf, tf)
  j <- joint_split()
  j$bayesnecformula <- bnf(y ~ crf(log(x), model = "nec4param"))
  f <- function(x) x * 1000
  for (obj in list(tm, g, h)) {
    base <- q(nec(obj, posterior = TRUE))
    scaled <- q(nec(obj, posterior = TRUE, xform = f))
    if (is.list(base)) {
      for (level in names(base)) {
        expect_equal(as.numeric(scaled[[level]]),
                     f(as.numeric(base[[level]])))
      }
    } else {
      expect_equal(as.numeric(scaled), f(as.numeric(base)))
    }
  }
  base <- q(ecx(j, resolution = 20, posterior = TRUE))
  scaled <- q(ecx(j, resolution = 20, posterior = TRUE, xform = f))
  for (level in names(base)) {
    expect_equal(as.numeric(scaled[[level]]),
                 f(as.numeric(base[[level]])))
  }
})

test_that("exceedance and plot annotations read transformed concentrations", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  f <- function(x) x * 1000
  at <- unname(q(nec(tf))[[1]])
  expect_equal(q(exceedance(tf, at, estimate = "nec"))$prob,
               q(exceedance(tf, f(at), estimate = "nec", xform = f))$prob)
  dat <- q(ggbnec_data(tf, add_ecx = TRUE, xform = f))
  expected <- q(ecx(tf, type = "range", xform = f))
  expect_equal(unique(dat$ecx_vals[!is.na(dat$ecx_vals)]),
               as.numeric(expected), tolerance = 1e-5)
  expect_equal(unique(dat$nec_vals[!is.na(dat$nec_vals)]),
               as.numeric(q(nec(tf, xform = f))), tolerance = 1e-5)
})

test_that("nec() applies xform on the selected scale", {
  tf <- logged_x_fit(nec4param, "nec4param")
  # The closed-form inverse is base exp(), so the default and the explicit
  # call are the same computation, and nothing is printed about the scale.
  expect_silent(by_default <- nec(tf))
  expect_identical(by_default, q(nec(tf, xform = exp,
                                        x_scale = "fitted")))
  # The fitted scale matches an untransformed fit.
  expect_identical(nec(tf, x_scale = "fitted"), nec(nec4param))
  expect_equal(as.numeric(q(nec(tf, xform = function(z) 2 * z))),
               2 * as.numeric(by_default))
  expect_equal(as.numeric(nec(tf, x_scale = "fitted",
                              xform = function(z) 2 * z)),
               2 * as.numeric(nec(tf, x_scale = "fitted")))
  expect_equal(as.numeric(nec(tf, posterior = TRUE)),
               exp(as.numeric(nec(nec4param, posterior = TRUE))))
  # A model set inverts its mixture of NEC and NSEC draws in the same way.
  tm <- logged_x_set(manec_example)
  expect_identical(q(nec(tm)), q(nec(tm, xform = exp,
                                     x_scale = "fitted")))
  expect_identical(q(nec(tm, x_scale = "fitted")), q(nec(manec_example)))
})

test_that("a fit with no inline transformation takes NULL as identity", {
  # NULL is the default; on these fits it must give exactly what identity, the
  # default it replaced, gives.
  expect_identical(nec(nec4param), nec(nec4param, xform = identity))
  expect_identical(q(nec(manec_example)), q(nec(manec_example,
                                                xform = identity)))
  expect_identical(curve_params(nec4param),
                   curve_params(nec4param, xform = identity))
  expect_identical(q(summary(nec4param))$nec_vals,
                   q(summary(nec4param, xform = identity))$nec_vals)
  skip_on_cran()
  expect_identical(q(ecx(ecx4param, resolution = 20)),
                   q(ecx(ecx4param, resolution = 20, xform = identity)))
  expect_identical(q(nsec(ecx4param, resolution = 20)),
                   q(nsec(ecx4param, resolution = 20, xform = identity)))
  expect_identical(ecnsec(nec4param, resolution = 20, posterior = TRUE),
                   attr(nsec(nec4param, resolution = 20, posterior = TRUE),
                        "ecnsec_relativeP"))
  expect_identical(q(ggbnec_data(nec4param, add_ecx = TRUE)),
                   q(ggbnec_data(nec4param, add_ecx = TRUE,
                                 xform = identity)))
})

test_that("inline curve grids are even on the fitted scale", {
  skip_on_cran()
  for (case in list(list(tr = "log(x)", inv = exp),
                    list(tr = "sqrt(x)", inv = function(x) x^2))) {
    te <- logged_x_fit(ecx4param, "ecx4param", case$tr)
    original <- bayesnec:::newdata_eval(te, 20, NA)$x_vec
    grid <- bayesnec:::extended_newdata_eval(te, 20, NA, NULL)$x_vec
    fitted <- bayesnec:::sub_x_transformation(grid, te$bayesnecformula)
    expect_length(grid, 20)
    expect_identical(grid[c(1, 20)], range(original))
    expect_lt(max(abs(diff(fitted) - mean(diff(fitted)))), 1e-10)
    expect_equal(q(ecx(te, resolution = 20)),
                 q(ecx(te, resolution = 20, xform = case$inv,
                       x_scale = "fitted")),
                 tolerance = 1e-12)
    expect_equal(q(nsec(te, resolution = 20)),
                 q(nsec(te, resolution = 20, xform = case$inv,
                        x_scale = "fitted")),
                 tolerance = 1e-12)
    # The fitted crossing maps once to the recorded scale.
    expect_equal(
      as.numeric(q(ecx(te, resolution = 20, x_scale = "fitted",
                       posterior = TRUE))),
      bayesnec:::sub_x_transformation(
        as.numeric(q(ecx(te, resolution = 20, posterior = TRUE))),
        te$bayesnecformula
      ),
      tolerance = 1e-12
    )
    control <- min(original)
    at_control <- q(nsec(te, sig_val = 0.2, resolution = 20,
                         posterior = TRUE))
    expect_true(any(as.numeric(at_control) == control))
    expect_true(all(as.numeric(at_control)[as.numeric(at_control) == control] ==
                    control))
  }
  # Censoring bounds retain the exact recorded ends.
  te <- logged_x_fit(ecx4param, "ecx4param")
  e90 <- q(ecx(te, ecx_val = 90, resolution = 20, posterior = TRUE))
  expect_equal(attr(e90, "censored")$upper, max(ecx4param$fit$data$x))
  expect_equal(attr(e90, "censored")$lower, min(ecx4param$fit$data$x))
})

test_that("an inline sqrt() is inverted exactly by every estimator", {
  sq <- function(x) x^2
  tf <- logged_x_fit(nec4param, "nec4param", "sqrt(x)")
  expect_identical(nec(tf), nec(tf, xform = sq, x_scale = "fitted"))
  expect_equal(curve_params(tf), curve_params(tf, xform = sq,
                                               x_scale = "fitted"))
  expect_equal(q(summary(tf))$nec_vals,
               q(summary(tf, xform = sq, x_scale = "fitted"))$nec_vals)
  skip_on_cran()
  tm <- logged_x_set(manec_example, "sqrt(x)")
  expect_equal(curve_params(tm), curve_params(tm, xform = sq,
                                               x_scale = "fitted"))
  expect_equal(q(nsec(tm, resolution = 20)),
               q(nsec(tm, resolution = 20, xform = sq,
                      x_scale = "fitted")), tolerance = 1e-12)
})

test_that("ecnsec reads the NSEC effect on inline transformed fits", {
  skip_on_cran()
  for (term in c("log(x)", "sqrt(x)")) {
    fit <- logged_x_fit(nec4param, "nec4param", term)
    ns <- q(nsec(fit, resolution = 20, posterior = TRUE))
    expect_identical(ecnsec(fit, resolution = 20, posterior = TRUE),
                     attr(ns, "ecnsec_relativeP"))
  }
})

test_that("a transformation with no closed form is inverted on the grid", {
  # asinh() is not in x_inverse_text()'s table, so the inverse is read off the
  # stored prediction grid by linear interpolation. sinh() is the exact
  # inverse, supplied by hand for comparison.
  tf <- logged_x_fit(nec4param, "nec4param", "asinh(x)")
  expect_equal(nec(tf), nec(tf, xform = sinh, x_scale = "fitted"),
               tolerance = 1e-5)
  # The relabelled prior bound lies beyond the grid, so only sinh() can place
  # it on the recorded scale.
  expect_equal(without_record(curve_params(tf)),
               without_record(curve_params(tf, xform = sinh,
                                           x_scale = "fitted")),
               tolerance = 1e-5)
  tm <- logged_x_set(manec_example, "asinh(x)")
  expect_equal(q(nec(tm)), q(nec(tm, xform = sinh,
                               x_scale = "fitted")), tolerance = 1e-5)
  skip_on_cran()
  # ECx uses the same numeric inverse as NEC after interpolation.
  te <- logged_x_fit(ecx4param, "ecx4param", "asinh(x)")
  expect_equal(q(ecx(te, resolution = 20)),
               q(ecx(te, resolution = 20, xform = sinh,
                     x_scale = "fitted")), tolerance = 1e-5)
})

test_that("the grid is refined where it is coarse on the fitted scale", {
  # A grid even on the recorded scale is coarse on log(x) near its foot.
  # unknown(x) has no closed form, so the log is inverted on the grid.
  grid <- seq(0.001, 1000, length.out = 1000)
  unknown <- function(x) log(x)
  f <- bnf(y ~ crf(unknown(x), model = "nec4param"))
  tr <- bayesnec:::inline_x_transform(list(bayesnecformula = f))
  map <- bayesnec:::recorded_x_map(f, grid, tr)
  expect_false(is.null(attr(map, "grid_inverse")))
  at <- log(c(0.002, 0.05, 3, 700))
  expect_equal(map(at), exp(at), tolerance = 1e-5)
  # A transformation that turns back on itself has no inverse.
  folded <- bnf(y ~ crf(I((x - 500)^2), model = "nec4param"))
  tr <- bayesnec:::inline_x_transform(list(bayesnecformula = folded))
  expect_error(bayesnec:::recorded_x_map(folded, grid, tr),
               "not strictly monotone")
})

test_that("an unknown transformation uses a numeric inverse for its grid", {
  skip_on_cran()
  te <- logged_x_fit(ecx4param, "ecx4param", "unknown(x)")
  original <- bayesnec:::newdata_eval(te, 30, NA)$x_vec
  grid <- bayesnec:::extended_newdata_eval(te, 30, NA, NULL)$x_vec
  expect_length(grid, 30)
  expect_identical(grid[c(1, 30)], range(original))
  expect_lt(max(abs(diff(log(grid)) - mean(diff(log(grid))))), 1e-4)
  expect_no_error(q(ecx(te, resolution = 30)))
  expect_no_error(q(nsec(te, resolution = 30)))
})

test_that("an inline log NSEC stabilises as the grid is refined", {
  skip_unless_full_suite()
  fit <- logged_x_fit(nec4param, "nec4param")
  coarse <- q(nsec(fit, resolution = 100))
  fine <- q(nsec(fit, resolution = 5000))
  expect_lt(abs(as.numeric(coarse[1] / fine[1] - 1)), 0.01)
})

test_that("a log range beginning at zero keeps its recorded grid", {
  skip_on_cran()
  fit <- logged_x_fit(ecx4param, "ecx4param")
  base <- bayesnec:::newdata_eval(fit, 20, c(0, 30))$x_vec
  searched <- bayesnec:::extended_newdata_eval(fit, 20, c(0, 30), NULL)$x_vec
  expect_identical(searched, base)
  expect_no_error(q(ecx(fit, x_range = c(0, 30), resolution = 20)))
})

test_that("the diuron inline log fit agrees at ordinary and fine resolution", {
  skip_unless_full_suite()
  path <- Sys.getenv("BAYESNEC_DIURON_FIT")
  skip_if_not(nzchar(path) && file.exists(path),
              "Set BAYESNEC_DIURON_FIT to the saved diuron fit")
  fit <- readRDS(path)$fits$diuron
  coarse <- q(nsec(fit, resolution = 100))
  ordinary <- q(nsec(fit, resolution = 500))
  fine <- q(nsec(fit, resolution = 5000))
  expect_lt(abs(as.numeric(coarse[1] / fine[1] - 1)), 0.01)
  expect_lt(abs(as.numeric(ordinary[1] / fine[1] - 1)), 0.002)
})

test_that("a draw beyond the grid of a numeric inverse is not given a value", {
  # asinh(x / 4) maps the grid to 0.008 to 0.73, below every nec draw of this
  # posterior, and the stored censoring record does not mark those draws.
  tf <- logged_x_fit(nec4param, "nec4param", "asinh(x / 4)")
  expect_error(nec(tf), "lie beyond that grid")
  expect_error(nec(tf), "Pass the inverse of asinh(x/4) as xform",
               fixed = TRUE)
  # curve_params() reports the rest of the table, with the nec row NA.
  expect_message(cp <- curve_params(tf), "nec of nec4param")
  expect_true(all(is.na(cp[cp$parameter == "nec", c("Estimate", "Q2.5",
                                                     "Q97.5")])))
  expect_false(anyNA(cp[cp$parameter != "nec", "Estimate"]))
  # The remedies the messages name both work.
  expect_no_error(nec(tf, xform = function(z) 4 * sinh(z),
                      x_scale = "fitted"))
  expect_identical(nec(tf, x_scale = "fitted"), nec(nec4param))
})

test_that("a decreasing transformation keeps the interval in order", {
  skip_on_cran()
  # I(4 - x) has no closed form in the table, so it goes through the grid,
  # which inverts a linear map exactly.
  back <- function(z) 4 - z
  tf <- logged_x_fit(nec4param, "nec4param", "I(4 - x)")
  by_default <- nec(tf)
  expect_equal(by_default, nec(tf, xform = back, x_scale = "fitted"),
               tolerance = 1e-10)
  expect_lt(by_default[["Q2.5"]], by_default[["Q97.5"]])
  te <- logged_x_fit(ecx4param, "ecx4param", "I(4 - x)")
  for (v in c(10, 90)) {
    d <- q(ecx(te, ecx_val = v, resolution = 20))
    e <- q(ecx(te, ecx_val = v, resolution = 20, xform = back,
               x_scale = "fitted"))
    expect_equal(d, e, tolerance = 1e-10)
    expect_identical(attr(d, "censored_summary")$bound,
                     attr(e, "censored_summary")$bound)
  }
})

test_that("extrapolate stays on the scale of the estimate it censors", {
  skip_on_cran()
  te <- logged_x_fit(ecx4param, "ecx4param")
  d <- q(nsec(te, resolution = 20, extrapolate = 5, posterior = TRUE))
  e <- q(nsec(te, resolution = 20, extrapolate = 5, xform = exp,
              x_scale = "fitted",
              posterior = TRUE))
  expect_equal(as.numeric(d), as.numeric(e), tolerance = 1e-12)
  # The limit is a concentration: 5, not log(5).
  expect_equal(attr(d, "censored")$upper, 5)
  expect_equal(attr(e, "censored")$upper, 5, tolerance = 1e-12)
  tm <- logged_x_set(manec_example)
  expect_equal(q(nec(tm, extrapolate = 5, resolution = 20)),
               q(nec(tm, extrapolate = 5, resolution = 20, xform = exp,
                     x_scale = "fitted")))
})

test_that("a group, a hurdle pair and a joint refit follow the default", {
  tf <- logged_x_fit(nec4param, "nec4param")
  g <- fake_scale_group(list(a = tf, b = tf))
  expect_identical(q(nec(g)), q(nec(g, xform = exp,
                                   x_scale = "fitted")))
  h <- fake_scale_hurdle(tf, tf)
  expect_identical(q(nec(h)), q(nec(h, xform = exp,
                                   x_scale = "fitted")))
  expect_identical(q(nec(h, which = "growth", x_scale = "fitted")),
                   q(nec(fake_scale_hurdle(nec4param, nec4param),
                         which = "growth")))
  skip_on_cran()
  expect_equal(q(ecx(g, resolution = 20)),
               q(ecx(g, resolution = 20, xform = exp,
                     x_scale = "fitted")), tolerance = 1e-12)
  expect_equal(q(ecx(h, resolution = 20)),
               q(ecx(h, resolution = 20, xform = exp,
                     x_scale = "fitted")), tolerance = 1e-12)
  expect_equal(q(nsec(h, resolution = 20)),
               q(nsec(h, resolution = 20, xform = exp,
                      x_scale = "fitted")), tolerance = 1e-12)
  j <- joint_split()
  j$bayesnecformula <- bnf(y ~ crf(log(x), model = "nec4param"))
  expect_equal(q(ecx(j, resolution = 20)),
               q(ecx(j, resolution = 20, xform = exp,
                     x_scale = "fitted")), tolerance = 1e-12)
  expect_equal(q(nsec(j, resolution = 20)),
               q(nsec(j, resolution = 20, xform = exp,
                      x_scale = "fitted")), tolerance = 1e-12)
})

test_that("summary() reports the no-effect row as nec() does", {
  tf <- logged_x_fit(nec4param, "nec4param")
  expect_equal(as.numeric(q(summary(tf))$nec_vals),
               as.numeric(bayesnec:::estimates_summary(exp(
                 nec4param$ne_posterior
               ))))
  # The fitted scale is the stored row.
  expect_identical(q(summary(tf, x_scale = "fitted"))$nec_vals,
                   q(summary(nec4param))$nec_vals)
  tm <- logged_x_set(manec_example)
  expect_equal(q(summary(tm, check_fit = FALSE))$nec_vals,
               q(summary(tm, xform = exp, x_scale = "fitted",
                         check_fit = FALSE))$nec_vals)
  skip_on_cran()
  # With ecx = TRUE the ECx rows take the same default as the no-effect row.
  s <- q(summary(tf, ecx = TRUE, ecx_vals = 50, resolution = 20))
  expect_identical(s$ecs[[1]], q(ecx(tf, ecx_val = 50, resolution = 20,
                                     x_range = range(tf$pred_vals$data$x))))
})

test_that("compare_estimates() and exceedance() read the recorded scale", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  te <- logged_x_fit(ecx4param, "ecx4param")
  cmp <- q(compare_estimates(list(a = tf, b = te), comparison = "n(s)ec"))
  expect_equal(as.numeric(cmp$posterior_list$a),
               exp(as.numeric(nec4param$ne_posterior)))
  cmp <- q(compare_estimates(list(a = tf, b = te), comparison = "nsec",
                             resolution = 20))
  expect_equal(as.numeric(cmp$posterior_list$b),
               as.numeric(q(nsec(te, resolution = 20, posterior = TRUE,
                                 x_range = bayesnec:::return_x_range(
                                   list(tf, te)
                                 )))))
  # A threshold is read as a concentration by default, and as a log
  # concentration with x_scale = "fitted".
  at <- unname(q(nec(tf))[[1]])
  expect_equal(q(exceedance(tf, threshold = at))$prob,
               q(exceedance(tf, threshold = log(at), x_scale = "fitted"))$prob)
})

test_that("the plots annotate the numbers the estimators return", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  g <- q(ggbnec_data(tf, add_ecx = TRUE))
  expect_equal(unique(g$nec_vals[!is.na(g$nec_vals)]),
               as.numeric(bayesnec:::summary_ne_vals(tf, NULL)))
  # plot_ecx() asks for type = "range" under a gaussian response.
  expect_equal(unique(g$ecx_vals[!is.na(g$ecx_vals)]),
               as.numeric(q(ecx(tf, type = "range"))))
  # identity on a transformed fit asks for nothing more than the default.
  expect_identical(g, q(ggbnec_data(tf, add_ecx = TRUE, xform = identity)))
  both <- q(ggbnec_data(tf, add_ecx = TRUE, add_nsec = TRUE))
  expect_identical(both,
                   q(ggbnec_data(tf, add_ecx = TRUE, add_nsec = TRUE,
                                  xform = identity)))
  same <- function(x) x
  same_frame <- q(ggbnec_data(tf, add_ecx = TRUE, add_nsec = TRUE,
                              xform = same))
  for (mark in c("nec_vals", "ecx_vals", "nsec_vals")) {
    expect_equal(same_frame[[mark]], both[[mark]])
  }
  expect_equal(unique(both$nsec_vals[!is.na(both$nsec_vals)]),
               as.numeric(q(nsec(tf))))
  # The axis and annotations use the selected recorded scale.
  g_exp <- q(ggbnec_data(tf, add_ecx = TRUE, add_nsec = TRUE,
                         xform = exp))
  expect_equal(unique(g_exp$nec_vals[!is.na(g_exp$nec_vals)]),
               as.numeric(q(nec(tf, xform = exp))), tolerance = 1e-6)
  expect_equal(unique(g_exp$ecx_vals[!is.na(g_exp$ecx_vals)]),
               as.numeric(q(ecx(tf, type = "range", xform = exp))),
               tolerance = 1e-6)
  expect_equal(unique(g_exp$nsec_vals[!is.na(g_exp$nsec_vals)]),
               as.numeric(q(nsec(tf, xform = exp))), tolerance = 1e-6)
  tm <- logged_x_set(manec_example)
  g <- q(ggbnec_data(tm))
  expect_equal(unique(g$nec_vals[!is.na(g$nec_vals)]),
               as.numeric(bayesnec:::summary_ne_vals(tm, NULL)))
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(q(plot(tf, add_ec10 = TRUE)))
  expect_no_error(q(plot(tm, add_ec10 = TRUE)))
  h <- fake_scale_hurdle(tf, tf)
  drawn <- NULL
  local_mocked_bindings(abline = function(v = NULL, ...) drawn <<- v,
                        .package = "bayesnec")
  q(plot(h))
  expect_equal(as.numeric(drawn), as.numeric(q(nec(h))))
})

test_that("crf((log(x))) is read as crf(log(x)) on every path (#479)", {
  # The model frame and the brms formula drop the parentheses, so the
  # estimators must as well.
  bare <- logged_x_fit(nec4param, "nec4param")
  paren <- logged_x_fit(nec4param, "nec4param", "(log(x))")
  expect_identical(q(nec(paren)), q(nec(bare)))
  skip_on_cran()
  bare <- logged_x_fit(ecx4param, "ecx4param")
  paren <- logged_x_fit(ecx4param, "ecx4param", "(log(x))")
  expect_equal(q(ecx(paren, resolution = 20, x_scale = "fitted")),
               q(ecx(bare, resolution = 20, x_scale = "fitted")))
  expect_equal(q(nsec(paren, resolution = 20)),
               q(nsec(bare, resolution = 20)))
})


test_that("plots use the recorded inverse before xform", {
  skip_on_cran()
  inverse <- function(z) 4 * sinh(z)
  tf <- logged_x_fit(nec4param, "nec4param", "asinh(x / 4)")
  tm <- logged_x_set(manec_example, "asinh(x / 4)")
  g <- fake_scale_group(list(a = tf, b = tf))
  # The default cannot place these draws, so a recorded-scale xform cannot
  # place them either. The estimator can still transform the fitted scale.
  expect_error(nec(tf), "lie beyond that grid")
  expect_no_error(nec(tf, xform = inverse, x_scale = "fitted"))
  expect_s3_class(q(autoplot(tf, xform = inverse)), "ggplot")
  expect_s3_class(q(autoplot(tm, xform = inverse)), "ggplot")
  expect_s3_class(q(autoplot(g, xform = inverse)), "ggplot")
  expect_s3_class(q(autoplot(tf, nec = FALSE, xform = inverse)), "ggplot")
  expect_error(autoplot(tf, x_scale = "fitted", xform = inverse),
               "cannot be combined")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(q(plot(tf, xform = inverse)))
})

test_that("disabled plot annotations do not require an inverse", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param", "asinh(x / 4)")
  tm <- logged_x_set(manec_example, "asinh(x / 4)")
  g <- fake_scale_group(list(a = tf, b = tf))
  expect_s3_class(q(autoplot(tf, nec = FALSE)), "ggplot")
  expect_s3_class(q(autoplot(tm, nec = FALSE)), "ggplot")
  expect_s3_class(q(autoplot(g, nec = FALSE)), "ggplot")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(q(plot(tf, add_nec = FALSE)))
  expect_no_error(q(plot(tm, add_nec = FALSE)))
})


test_that("a censored draw is mapped as NA whatever its stored value", {
  cens <- bayesnec:::censoring_record(10, 1, c(FALSE, FALSE, TRUE),
                                      c(TRUE, FALSE, FALSE))
  expect_silent(out <- bayesnec:::map_draws(c(-Inf, 4, Inf), log, cens))
  expect_equal(out, c(NA, log(4), NA))
  expect_identical(bayesnec:::map_draws(c(NA, 4, NA), log, cens), out)
})

test_that("numeric inversion retains infinite fitted endpoints", {
  grid <- seq(0, 3.22, length.out = 1000)
  at <- c(0, 1e-10, 1e-5, 0.1, 1, 3)
  for (sign in c(1, -1)) {
    f <- bnf(stats::as.formula(paste0(
      "y ~ crf(I(", sign, " * (log(x) + 1)), model = \"ecx4param\")"
    )))
    tr <- bayesnec:::inline_x_transform(list(bayesnecformula = f))
    map <- bayesnec:::recorded_x_map(f, grid, tr)
    fitted <- sign * (log(at) + 1)
    mapped <- bayesnec:::map_draws(fitted, map)
    expect_equal(mapped[1], 0)
    expect_equal(mapped[-1] / at[-1], rep(1, length(at) - 1),
                 tolerance = 1e-5)
    expect_true(is.na(map(NA_real_)))
    expect_true(is.na(map(sign * Inf)))
    # Finite draws beyond the other end still require an explicit inverse.
    expect_error(bayesnec:::map_draws(sign * (log(4) + 1), map),
                 "lie beyond that grid")
    original <- bayesnec:::censoring_record(max(at), min(at),
                                           rep(FALSE, length(at)),
                                           c(TRUE, rep(FALSE, length(at) - 1)))
    cens <- bayesnec:::xform_censoring(original,
                                      function(z) sign * (log(z) + 1))
    recorded <- bayesnec:::xform_censoring(cens, map)
    expect_equal(recorded$lower, original$lower)
    expect_equal(recorded$upper, original$upper, tolerance = 1e-5)
    expect_identical(recorded$above, original$above)
    expect_identical(recorded$below, original$below)
  }
})

test_that("summary and comparisons invert a stored grid beginning at zero", {
  skip_on_cran()
  f <- bnf(y ~ crf(I(log(x) + 1), model = "ecx4param"))
  # Reuse the sampled curve and rebuild only its stored NSEC and grid.
  tf <- q(expand_nec(list(fit = ecx4param$fit, model = "ecx4param",
                          bayesnecformula = f),
                     formula = f, x_range = c(0, 3.22), resolution = 100,
                     sig_val = 0.1, model = "ecx4param"))
  tf <- bayesnec:::allot_class(tf, c("bayesnecfit", "bnecfit"))
  inverse <- function(z) exp(z - 1)
  expect_equal(q(summary(tf))$nec_vals,
               q(summary(tf, xform = inverse,
                         x_scale = "fitted"))$nec_vals, tolerance = 1e-5)
  expect_equal(as.numeric(bayesnec:::return_nec_post(tf)),
               inverse(as.numeric(tf$ne_posterior)), tolerance = 1e-5)
})


test_that("identity and the recorded scale agree across parameter estimates", {
  tf <- logged_x_fit(nec4param, "nec4param")
  tm <- logged_x_set(manec_example)
  expect_identical(q(nec(tf, xform = identity)), q(nec(tf)))
  expect_identical(q(nec(tm, xform = identity)), q(nec(tm)))
  expect_identical(q(curve_params(tf, xform = identity)),
                   q(curve_params(tf)))
  expect_identical(q(curve_params(tm, xform = identity)),
                   q(curve_params(tm)))
  expect_identical(q(summary(tf, xform = identity))$nec_vals,
                   q(summary(tf))$nec_vals)
  expect_identical(q(summary(tm, xform = identity,
                             check_fit = FALSE))$nec_vals,
                   q(summary(tm, check_fit = FALSE))$nec_vals)
  expect_identical(q(curve_params(tf, x_scale = "fitted")),
                   q(curve_params(nec4param)))
  expect_identical(q(nec(nec4param, x_scale = "fitted")), q(nec(nec4param)))
  expect_equal(as.numeric(q(nec(nec4param, xform = function(x) x,
                                x_scale = "fitted"))),
               as.numeric(q(nec(nec4param))))
  expect_error(nec(tf, x_scale = "unknown"), "'arg' should be")
  expect_equal(as.numeric(q(nec(tf, x_scale = "fitted", xform = exp,
                                posterior = TRUE))),
               exp(as.numeric(q(nec(tf, x_scale = "fitted",
                                    posterior = TRUE)))))
  expect_equal(as.numeric(q(nec(tf, x_scale = "fitted",
                                xform = function(x) x))),
               as.numeric(q(nec(tf, x_scale = "fitted"))))
})

test_that("curve estimators and exceedance use the requested predictor scale", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  te <- logged_x_fit(ecx4param, "ecx4param")
  expect_identical(q(ecx(te, resolution = 20, xform = identity,
                         posterior = TRUE)),
                   q(ecx(te, resolution = 20, posterior = TRUE)))
  expect_identical(q(nsec(te, resolution = 20, xform = identity,
                          posterior = TRUE)),
                   q(nsec(te, resolution = 20, posterior = TRUE)))
  expect_equal(as.numeric(q(ecx(te, resolution = 20,
                                x_scale = "fitted", posterior = TRUE))),
               log(as.numeric(q(ecx(te, resolution = 20,
                                    posterior = TRUE)))))
  expect_equal(as.numeric(q(nsec(te, resolution = 20,
                                 x_scale = "fitted", posterior = TRUE))),
               log(as.numeric(q(nsec(te, resolution = 20,
                                     posterior = TRUE)))))
  at <- unname(q(nec(tf))[[1]])
  expect_identical(q(exceedance(tf, at, xform = identity)),
                   q(exceedance(tf, at)))
  expect_equal(q(exceedance(tf, log(at), x_scale = "fitted"))$prob,
               q(exceedance(tf, at))$prob)
  expect_equal(q(exceedance(tf, at, xform = exp,
                            x_scale = "fitted"))$prob,
               q(exceedance(tf, at))$prob)
  expect_identical(ecnsec(tf, resolution = 20, posterior = TRUE),
                   attr(nsec(tf, resolution = 20, posterior = TRUE),
                        "ecnsec_relativeP"))
})

test_that("group and hurdle estimates forward the selected scale", {
  tf <- logged_x_fit(nec4param, "nec4param")
  g <- fake_scale_group(list(a = tf, b = tf))
  h <- fake_scale_hurdle(tf, tf)
  expect_identical(q(nec(g, xform = identity)), q(nec(g)))
  expect_identical(q(nec(h, xform = identity)), q(nec(h)))
  expect_identical(q(nec(g, x_scale = "fitted"))$Estimate,
                   q(nec(fake_scale_group(list(a = nec4param,
                                               b = nec4param))))$Estimate)
  expect_identical(q(nec(h, x_scale = "fitted")),
                   q(nec(fake_scale_hurdle(nec4param, nec4param))))
  skip_on_cran()
  expect_identical(q(ecx(h, resolution = 20, xform = identity)),
                   q(ecx(h, resolution = 20)))
  expect_identical(q(nsec(h, resolution = 20, xform = identity)),
                   q(nsec(h, resolution = 20)))
  j <- joint_split()
  j$bayesnecformula <- bnf(y ~ crf(log(x), model = "nec4param"))
  expect_identical(q(ecx(j, resolution = 20, xform = identity)),
                   q(ecx(j, resolution = 20)))
  expect_identical(q(nsec(j, resolution = 20, xform = identity)),
                   q(nsec(j, resolution = 20)))
})

test_that("fitted plot annotations agree with fitted estimator values", {
  skip_on_cran()
  tf <- logged_x_fit(nec4param, "nec4param")
  g <- q(ggbnec_data(tf, add_ecx = TRUE, x_scale = "fitted"))
  expect_equal(unique(g$nec_vals[!is.na(g$nec_vals)]),
               as.numeric(q(nec(tf, x_scale = "fitted"))))
  expect_equal(unique(g$ecx_vals[!is.na(g$ecx_vals)]),
               as.numeric(q(ecx(tf, type = "range", x_scale = "fitted"))))
})

test_that("the x_range message compares the grid top on the estimate's scale", {
  # Half the draws at the middle of the grid and half at its top, so that the
  # upper credible limit is the top of the grid and the median is not.
  local_mocked_bindings(ecx_from_posterior = function(p_samples, x_vec, ...) {
    n <- nrow(p_samples)
    out <- rep(c(x_vec[length(x_vec) %/% 2], max(x_vec)), length.out = n)
    attr(out, "below_range") <- rep(FALSE, n)
    out
  })
  widen <- "upper bound of your x_range"
  expect_message(ecx(ecx4param, resolution = 20), widen)
  expect_message(suppressWarnings(ecx(ecx4param, resolution = 20,
                                      xform = log)), widen)
  tf <- logged_x_fit(ecx4param, "ecx4param")
  expect_message(suppressWarnings(ecx(tf, resolution = 20)), widen)
  expect_message(suppressWarnings(ecx(tf, resolution = 20,
                                      x_scale = "fitted")), widen)
})
