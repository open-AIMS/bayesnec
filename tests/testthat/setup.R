library(bayesnec)
library(brms)
library(testthat)

# Namespace stats and utils calls explicitly: testthat worker subprocesses
# may not attach those packages before sourcing this setup.
options(mc.cores = 1)

random_filename <- function(nchar) {
  paste0(c(round(stats::runif(nchar) * 15), sample(letters, nchar),
         sample(LETTERS, nchar))[sample(1:nchar * 3, nchar)], collapse = "")
}

add_na <- function(x, n = 3) {
  x_b <- x
  x_b[sample(seq_along(x), n)] <- NA
  x_b
}

# Collect and muffle warnings while retaining the result. Count warnings
# as well as matching their text: expect_warning() alone accepts repeats.
collect_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

utils::data(nec_data)
other_data <- nec_data
colnames(other_data) <- c("a", "b")
nec_data$count <- as.integer(round(nec_data$y * 20))
nec_data$trials <- as.integer(20)
nec_data$log_x <- log(nec_data$x)

utils::data(manec_example)
# A copy of a fit without the records bnec() writes (the call, the installation
# and the model-set record). The tests of what is done to a fit made before
# those records existed start from this.
legacy_fit <- function(x) {
  for (a in c("bnec_record", "bnec_version", "bnec_expand_args")) {
    attr(x, a) <- NULL
  }
  if (is.null(x$mod_fits)) {
    x$call_args <- NULL
  } else {
    for (m in names(x$mod_fits)) x$mod_fits[[m]]$call_args <- NULL
  }
  x
}

nec4param <- pull_out(manec_example, model = "nec4param") |>
  suppressMessages() |>
  suppressWarnings() |>
  legacy_fit()
ecx4param <- pull_out(manec_example, model = "ecx4param") |>
  suppressMessages() |>
  suppressWarnings() |>
  legacy_fit()

# A copy of manec_example whose second chain is shifted by a fraction of the
# first chain's standard deviation, so that both equations fail the R-hat and
# ESS screens. manec_example itself passes them. The default shifts give
# nec4param an R-hat near 1.22 and ecx4param one near 1.09. Recalibrate them
# whenever manec_example is refitted.
unconverged_manec <- function(x = manec_example,
                              shift = c(nec4param = 0.11, ecx4param = 0.05)) {
  for (m in names(x$mod_fits)) {
    sf <- x$mod_fits[[m]]$fit$fit
    first <- sf@sim$samples[[1]]
    shifted <- sf@sim$samples[[2]]
    for (i in seq_along(shifted)) {
      shifted[[i]] <- shifted[[i]] + shift[[m]] * stats::sd(first[[i]])
    }
    sf@sim$samples[[2]] <- shifted
    x$mod_fits[[m]]$fit$fit <- sf
  }
  x
}

# Change only formula metadata on a stored fit to exercise response-transform
# handling in plotting. Use exp(y): this fixture includes negative responses,
# so log(y) would produce NaN.
transformed_response_fit <- function(fit, model) {
  # Embed the equation name in the formula text: plotting fixtures inspect
  # that text rather than resolving a model variable.
  fit$bayesnecformula <- bayesnecformula(
    stats::as.formula(paste0("exp(y) ~ crf(x, model = \"", model, "\")"))
  )
  fit
}
# This metadata-only fixture was not fitted with its new formula. Use it
# only for plotting-path checks, never to validate posterior quantities.

# Change only the first component, which the model-average plotting path
# reads. Do not use this fixture to plot named equations or all_models: those
# paths read each component's own formula.
transformed_response_manec <- function(manec) {
  mod <- names(manec$mod_fits)[1]
  manec$mod_fits[[1]] <- transformed_response_fit(manec$mod_fits[[1]], mod)
  manec
}

# The largest predictor value the ggplot2 path put in its plotting frame. Used
# by test-autoplot.R, and by test-plot.R to compare the two paths' xform
# decisions against each other.
gg_x_max <- function(obj, ...) {
  max(suppressMessages(ggbnec_data(obj, ...))$x_e, na.rm = TRUE)
}

# Add a group-level term to a stored fit without refitting. The brms component
# is left unchanged because the plotting path needs its fitted curve only; the
# bayesnec formula and stored data provide the grouping metadata and values.
grouped_plot_fit <- function(fit = nec4param) {
  fit$fit$data$plate <- factor(rep(letters[1:4],
                                    length.out = nrow(fit$fit$data)))
  fit$bayesnecformula <- bayesnecformula(
    stats::as.formula(paste0(
      "y ~ crf(x, model = \"", fit$model, "\") + ogl(plate)"
    ))
  )
  fit
}

# Retain a categorical column that the fitted formula does not use. The source
# rows are deliberately reversed so tests observe name-based alignment rather
# than succeeding through the common case where both frames share an order.
unfitted_group_plot_fit <- function(fit = nec4param, values = NULL) {
  d <- fit$fit$data[rev(seq_len(nrow(fit$fit$data))), , drop = FALSE]
  if (is.null(values)) {
    values <- rep(c("ambient", "warm", "hot"), length.out = nrow(d))
  }
  d$climate <- factor(values)
  bayesnec:::retain_unused_data(fit, d)
}

# Use a response name other than y to check column-specific messages. Each
# near variant changes one value off the bound at a declining endpoint; it
# must pass the refusal shared by bnec() and get_priors().
at_bound_cases <- function() {
  x <- rep(c(0.1, 0.5, 1, 3, 10, 30), each = 5)
  n <- length(x)
  exposed <- rep(c(8L, 10L), length.out = n)
  top <- which.max(x)
  low <- which.min(x)
  set_crf <- "c(\"nec3param\", \"ecx4param\")"
  f <- function(lhs) {
    stats::as.formula(paste0(lhs, " ~ crf(x, ", set_crf, ")"))
  }
  one <- function(data, family, column, bound, lhs, near_row, near_value) {
    near <- data
    near[[column]][near_row] <- near_value
    list(formula = f(lhs), data = data, near = near, family = family,
         column = column, bound = bound)
  }
  list(
    bernoulli_one = one(data.frame(x = x, alive = rep(1L, n)), "bernoulli",
                        "alive", "upper", "alive", top, 0L),
    bernoulli_zero = one(data.frame(x = x, alive = rep(0L, n)), "bernoulli",
                         "alive", "lower", "alive", low, 1L),
    binomial_trials = one(data.frame(x = x, alive = exposed,
                                     exposed = exposed),
                          "binomial", "alive", "upper",
                          "alive | trials(exposed)", top, exposed[top] - 1L),
    binomial_zero = one(data.frame(x = x, alive = rep(0L, n),
                                   exposed = exposed),
                        "binomial", "alive", "lower",
                        "alive | trials(exposed)", low, 1L),
    beta_one = one(data.frame(x = x, cover = rep(1, n)), "Beta", "cover",
                   "upper", "cover", top, 0.9),
    beta_zero = one(data.frame(x = x, cover = rep(0, n)), "Beta", "cover",
                    "lower", "cover", low, 0.1),
    zib_one = one(data.frame(x = x, cover = rep(1, n)), "zero_inflated_beta",
                  "cover", "upper", "cover", top, 0.9),
    zib_zero = one(data.frame(x = x, cover = rep(0, n)), "zero_inflated_beta",
                   "cover", "lower", "cover", low, 0.1)
  )
}

# No equation, including ecxflat, can fit these all-zero beta components.
at_bound_refused <- c("beta_zero", "zib_zero")

# One fit split into two levels at x = 1: "low" observed from 0.0323 to 0.971
# and "high" from 1.02 to 3.22. Both levels read the same curve, so only the
# range each level is read over differs.
joint_split <- function() {
  d <- nec4param$fit$data
  d$site <- factor(ifelse(d$x < 1, "low", "high"), levels = c("low", "high"))
  bayesnec:::allot_class(
    list(fit = nec4param$fit, data = d, group_var = "site",
         levels = c("low", "high"), model = "nec4param",
         bayesnecformula = nec4param$bayesnecformula,
         level_spec = list(composed = FALSE)),
    c("bayesnecjointfit", "bnecfit")
  )
}

# Give each recorded argument a non-default value. Fix draw_ids so loo()
# uses the same subset of stored draws on each call.
expand_record <- function(x_range = c(0.03, 4), resolution = 200,
                          sig_val = 0.05, fitting = list(draw_ids = 1:50),
                          method = "pseudobma", leave_out = "group",
                          refit = FALSE, report_k = TRUE) {
  list(x_range = x_range, resolution = resolution, sig_val = sig_val,
       loo_controls = list(fitting = fitting,
                           weights = list(method = method),
                           leave_out = leave_out, refit = refit,
                           report_k = report_k))
}

# The record of a call that used every bnec() default.
default_expand_record <- function(leave_out = "group") {
  expand_record(x_range = NA, resolution = 500, sig_val = 0.01,
                fitting = list(), leave_out = leave_out)
}

with_expand_record <- function(x, record = expand_record()) {
  attr(x, "bnec_expand_args") <- record
  x
}

# The model set manec_example rebuilt with a record's arguments. Compare a
# rebuilt elpd with this, not with the stored one, which a LOO computed now
# does not reproduce exactly.
expanded_manec <- function(record) {
  fits <- manec_example$mod_fits
  suppressWarnings(suppressMessages(expand_manec(
    fits, lapply(fits, bayesnec:::extract_formula), x_range = record$x_range,
    resolution = record$resolution, sig_val = record$sig_val,
    loo_controls = record$loo_controls
  )))
}

# The estimates of manec_example's ecx4param computed with a record's
# arguments, as a reference for what the set-building functions return.
expanded_ecx4param <- function(record) {
  pre <- manec_example$mod_fits$ecx4param
  suppressWarnings(suppressMessages(expand_nec(
    pre, bayesnec:::extract_formula(pre), x_range = record$x_range,
    resolution = record$resolution, sig_val = record$sig_val,
    loo_controls = record$loo_controls, model = "ecx4param"
  )))
}

# Prior-bound records. Move draws or a stored prior bound without refitting;
# the counts test the report, not a posterior a sampler would produce.
near_bound_fit <- function(n_near, side = "upper", fit = nec4param,
                           n = 100) {
  bounds <- bayesnec:::ne_prior_bounds(fit$fit)
  span <- bounds$ub - bounds$lb
  edge <- if (side == "upper") bounds$ub - 0.01 * span else
    bounds$lb + 0.01 * span
  fit$ne_posterior <- c(rep(bounds$lb + 0.5 * span, n - n_near),
                        rep(edge, n_near))
  fit
}

# Set the bounds of a parameter's stored prior so that every draw lies below
# the upper bound and a fraction `share` of the draws lies within the outer 5%
# of the range below it. The lower bound is moved to give that fraction.
tighten_upper_bound <- function(fit, par, share = 0.2) {
  prior <- fit$prior
  rows <- prior$nlpar == par & prior$class == "b" & nzchar(prior$ub)
  draws <- brms::as_draws_df(fit)[[paste0("b_", par, "_Intercept")]]
  ub <- max(draws) + 0.001
  edge <- stats::quantile(draws, 1 - share, names = FALSE)
  prior$ub[rows] <- as.character(ub)
  prior$lb[rows] <- as.character(ub - (ub - edge) / 0.05)
  fit$prior <- prior
  fit
}

# The share of a parameter's draws within the outer 5% below its upper bound.
upper_bound_share <- function(fit, par) {
  prior <- fit$prior
  rows <- prior$nlpar == par & prior$class == "b" & nzchar(prior$ub)
  lb <- as.numeric(prior$lb[rows])
  ub <- as.numeric(prior$ub[rows])
  draws <- brms::as_draws_df(fit)[[paste0("b_", par, "_Intercept")]]
  mean(draws >= ub - 0.05 * (ub - lb) & draws <= ub)
}

# Collect the prior-bound notes and let every other message through.
prior_bound_notes <- function(expr) {
  notes <- character()
  value <- withCallingHandlers(expr, bayesnec_prior_bound_note = function(m) {
    notes <<- c(notes, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  list(value = value, notes = notes)
}

# The table without its prior-bound record, to compare estimates alone.
without_record <- function(x) {
  attr(x, "prior_bound_summary") <- NULL
  x
}
