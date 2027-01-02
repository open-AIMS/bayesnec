# bayesnec 3.0.0

The article
[bayesnec v3: An R Package for Concentration-Response Modelling and Estimation of Toxicity Metrics](https://open-aims.github.io/bayesnec/articles/bayesnec-v3.html)
describes the main changes from 2.1.3.1, with worked examples.

## Breaking changes

### Removed functions and arguments

- `average_estimates()` is removed. To combine estimates from several fits,
  call `nec()`, `nsec()` or `ecx()` with `posterior = TRUE` on each fit and
  combine the draws (#403).

- `nsec()` no longer has methods for `brmsfit` and `drc` objects. Use
  `toxval::nsec()` for those fits (#555).

- `ecx()`, `nsec()`, `compare_estimates()` and `compare_posterior()` no longer
  take `hormesis_def`, and a call that passes it stops with an error. Every
  ECx and NSEC is measured from the control, as under the former default
  `hormesis_def = "control"`; nothing replaces `hormesis_def = "max"`. A call
  to `ecx()`, `nsec()` or `compare_estimates()` that passed the later
  arguments by position must name them (#195).

- `all_models` in `plot()` and `autoplot()` on a model set is deprecated and
  gives a warning. `all_models = TRUE` still works, and is written
  `average = FALSE` (#120, #655).

### Changed defaults

- Where `crf()` transforms the predictor inline, as in
  `crf(log(concentration))`, `nec()`, `nsec()`, `ecx()`, `curve_params()`,
  `exceedance()`, `summary()`, `compare_estimates()`, `compare_posterior()`,
  `ggbnec_data()`, `plot()` and `autoplot()` give estimates on the scale the
  predictor was recorded on, a concentration. 2.1.3.1 gave them on the
  transformed scale. The estimators gain `x_scale`, and
  `x_scale = "fitted"` returns the transformed scale. `xform` defaults to
  `NULL`, and `xform = identity` gives the same result as the default. A
  function passed as `xform` is applied on the scale `x_scale` selects, so
  `xform = exp` on a `crf(log(x))` fit, the 2.1.3.1 way to obtain a
  concentration, now exponentiates a concentration and gives a warning;
  remove it. A fit whose predictor is an untransformed column is unaffected.
  See `?nec` (#299, #602, #621).

- `bnec()` fits on the identity link unless the call writes a link. A family
  object written in the call, such as `Beta()`, `Gamma()`, `binomial()` or
  `poisson()`, kept the link of its constructor in 2.1.3.1 (logit, inverse,
  logit, log), so its estimates and default priors change. Write
  `Beta(link = "logit")` to keep the earlier model. A family object held in a
  variable keeps its links, and `update()` applies the same rules. See
  `?bnec` (#256).

- The default `resolution` of `bnec()`, `ecx()` and `nsec()` is 500 instead
  of 1000, and that of `compare_estimates()` 500 instead of 100. Hurdle
  predictions and plots of hurdle and joint fits also default to 500 points.
  When `nec()` calculates an NSEC for an observed group level, it uses the
  resolution recorded at fitting unless you supply one. See `?nec` for the
  range used for each level. A fit saved by 2.1.3.1 keeps its original draws.
  Use `amend(fit, resolution = 500)` to recalculate them without refitting
  (#325, #578, #697).

- The default model set and the `"ecx"` and `"decline"` groups include
  `ecxflat`, a new equation whose mean is constant. A gaussian model set
  keeps the eleven equations of the `zero_bounded` group, which 2.1.3.1
  excluded. `ecxhormebc5` is excluded for a predictor with negative values
  on a family whose mean cannot be negative. Model weights and
  model-averaged estimates change accordingly (#206, #344, #419, #485).

- `models(c(-Inf, Inf))` returns all 24 equations. 2.1.3.1 returned 12,
  consistent with the gaussian exclusions then in force (#170, #485).

- Where each level of a group-level term is observed at a single
  concentration, such as `ogl(conc_group)` on `lum31`, model weights are
  computed by leaving out each level whole rather than each observation.
  `loo_controls = list(leave_out = "observation")` restores the earlier score
  (#529, #531).

- `rhat()` uses a cutoff of 1.01 instead of 1.05. `summary()` of a model set
  flags an equation above the new `rhat_cutoff`, also 1.01 (#148).

- `compare_estimates()`, `compare_fitted()`, `compare_posterior()` and
  `sample_priors()` gain `seed`, 10 by default, and leave the session's
  random number stream unchanged, so a preceding `set.seed()` no longer
  changes their results. `compare_estimates()` and `compare_fitted()` pair a
  random subset of the longer posterior rather than its first draws. Results
  differ from 2.1.3.1 (#218, #343).

- `amend()`, `update()`, `pull_out()` and `c()` reuse the `x_range`,
  `resolution`, `sig_val` and `loo_controls` a model set was fitted with,
  where 2.1.3.1 reset them to the defaults. `pull_out()` accepts `x_range`,
  `resolution` and `sig_val` to change them, and now accepts several
  equations or groups in one call. An equation added by `amend()`
  takes the set's `prior_type`, `asymptote_observed`, `predictor_scale`,
  `control` and `seed`. It inherits a supplied prior only if the original
  list names that equation. `nsec()`, `ecnsec()`,
  `compare_estimates()` and `compare_posterior()` use the recorded `sig_val`
  when none is given, including for the mean curve of a grouped fit
  (`pool = "mean_curve"`). Fits recording different values are compared at
  0.01, with a message, and a mean curve over levels fitted with different
  values needs `sig_val` to be supplied. A set fitted by 2.1.3.1 records none
  of these settings, so the defaults apply to it (#489, #522, #633, #655,
  #671).

### Changed estimates from the same fit

These changes apply when a fit is read with 3.0.0, including a fit saved by
2.1.3.1.

- `ecx()` and `nsec()` measure every estimate from the control, the predicted
  mean at the lowest observed concentration or at the `x_control` given to
  `bnec()`. They take the first concentration at or above the control where a
  draw's curve crosses the target, interpolating between grid points, and
  space the grid evenly on the fitted scale where `crf()` transforms the
  predictor. The NSEC that `bnec()` stores with such a fit, which `summary()`,
  `autoplot()` and `nec()` use, is computed the same way, although a fit saved
  by an earlier version keeps the NSEC it stored. 2.1.3.1 measured `type = "absolute"` from the highest point of
  the curve, read the control at the first point of the prediction grid, so
  that `x_range` changed it, and took the grid point nearest the target
  anywhere in the range. An NSEC draw already past the reference at the
  control takes a later decreasing crossing where there is one, and otherwise
  the control concentration, unless its curve later rises above the
  reference, when it is censored (#195, #527, #586, #589, #604, #643).

- A posterior draw whose curve does not reach the reference within the
  prediction range is censored. 2.1.3.1 assigned an in-range grid point to
  an unresolved ECx or NSEC draw, and reported a sampled `nec` beyond the
  range as a value. A summary quantile that falls among censored draws is
  reported as the bound and marked `>=` or `<=` in `summary()` and the plots,
  a warning gives the number of draws affected, and the quantiles are then
  order statistics of the draws. With `posterior = TRUE`, a draw censored
  above the range is `Inf` and one censored below it `-Inf`, with the bounds
  in `attr(, "censored")`; the curve-read draws stored in `ne_posterior` and
  `w_ne_posterior` take the same form. A posterior with no censored draw is
  summarised as before. See `?nec` (#39, #395).

- `ecx(type = "relative")` measures from the control to the limit of the
  expected response curve, for each posterior draw, and warns that its
  meaning has changed. The limit includes an `ogl()` intercept or
  observed-level deviation, and the probability of a non-zero response of a
  zero-inflated count fit; for a declining equation without `bot` it is 0, and
  `type = "relative"` is refused where the family is unbounded below, as for
  `nec3param` on a gaussian response. The quantity 2.1.3.1 reported, from the
  top of the fitted curve to its lowest point, is now `type = "range"`,
  measured from the control. `compare_estimates()` and `compare_posterior()`
  follow the same definitions (#195, #578, #628, #629).

- `nec()`, `summary()` and the plots give the NSEC as the no-effect estimate
  of the six hormesis threshold equations, `nechorme`, `nechorme4`,
  `neclinhorme`, `nechormepwr`, `nechorme4pwr` and `nechormepwr01`. 2.1.3.1
  gave their `nec` parameter, the concentration at which the decline term
  starts, where the response can still be above the control; `curve_params()`
  returns it. The model-averaged N(S)EC changes wherever these equations
  contribute (#570).

- The `ecnsec_relativeP` attribute of `nsec()` is the percent effect at each
  draw's own NSEC, measured from the control, and equals
  `ecnsec(type = "absolute")`. It is zero where the NSEC is the control
  concentration, and negative where the response at the NSEC is above the
  draw's own control (#195, #605).

- For a group-level term whose levels span concentrations, `nec()`, `nsec()`
  and `ecx()` read the curve of each observed level, with its fitted
  deviation, and by default pool the levels as an observation-weighted
  mixture. 2.1.3.1 read the population curve, with the deviations at zero.
  See "Group-level terms" (#554, #557).

- `ggbnec_data()` reads the credible band of a single fit from its stored
  `pred_vals` rather than from `brms::conditional_effects()`, so its values
  can differ slightly from 2.1.3.1 (#557).

### Changed fits from the same call

These changes apply when a model is fitted, or refitted, with 3.0.0.

- The default priors change. The `nec` and `ec50` prior is a lognormal
  centred on the median of the log of the distinct positive concentrations,
  or a normal for a predictor already on the log scale, so replicates no
  longer shift it; it is still bounded to the tested range. The `top` and
  `bot` priors of a `poisson` or `negbinomial` response that contains zeros
  are scaled from its positive values. Group-level standard deviations and
  the `ogl()` intercept have new default priors. A prior on a standard
  deviation for one grouping factor leaves the default in place for other
  grouping factors on the same parameter. A hurdle refit retains the
  prior and bounds for an existing growth term and uses the pooled
  default for a new grouping factor. A warning names the parameters
  completed from the default priors and a message names any equation omitted
  from a prior list. Both give the values of `prior_type` and
  `asymptote_observed` used to build the defaults. Joint fits identify the
  level or component that uses each default curve prior. If the defaults
  cannot be built, a warning names the coefficients that would have flat
  priors. In 2.1.3.1 the initial-value search refused
  an incomplete prior; if the user supplied
  `init`, the omitted parameters used the flat brms prior (#207, #210, #232,
  #245, #257, #269, #302, #314, #483, #720).

- On the identity link, a group-level deviation on a family whose mean is
  bounded is applied multiplicatively: on the odds for `Beta`, `binomial`,
  `bernoulli` and `beta_binomial`, and on the value for `Gamma`, `poisson`
  and `negbinomial`. This applies to an `ogl()` deviation, for the equations
  whose curve stays inside the bounds of the family, and to a `pgl()`,
  `(top | g)` or `(bot | g)` term on `top` or `bot`. The standard deviation
  of a term on `top` or `bot` is then reported as `sd(topgl_Intercept)` or
  `sd(botgl_Intercept)`, on the log or log-odds scale; code that reads those
  draws by name must use the new names. An equation whose group-level term
  could take a bounded mean outside its bounds is fitted at
  `adapt_delta = 0.99` unless `control` gives a value. See
  `?bayesnecformula` (#257, #294).

- `bnec()` no longer replaces a zero in the predictor with a tenth of the
  smallest positive value. The control is fitted at 0, which changes the
  estimates of such fits (#269).

- The initial-value search is rewritten, so a fit with the same seed starts
  from different initial values than under 2.1.3.1. The search stops with an
  error after a set number of redraws, and says so when it is still running
  after 20 seconds. `seed = NA` is accepted (#162, #266, #309, #310, #578).

- `bnec()` fits `ecxflat` alone, with a message, to a `bernoulli`,
  `binomial`, `beta_binomial` or `Beta` response at one bound in every
  observation, and to each such level of a grouped fit (#400, #419, #441).

- `manec_example` is refitted with two chains of 1200 post-warmup draws,
  where the 2.1.3.1 object held two chains of 50 (#579).

### Corrected results

These corrections of 2.1.3.1 defects change a reported value or fitted model.

- `ogl()` and `pgl()` fit `a/b`, `a:b`, `a*b` and a `gr()` grouping as
  written, rather than as separate terms on each variable they name, and
  `pgl(gr(plate, by = toxicant))` fits one standard deviation for each level
  of `by` (#466, #550).

- A draw whose curve stays above the NSEC reference no longer contributes the
  control concentration to the NSEC posterior. In 2.1.3.1 the nearest grid
  point was the control, although the curve did not reach the reference
  (#39, #395).

- For a `poisson` or `negbinomial` response with many zeros, the default
  `top` and `bot` priors no longer collapse towards zero, so fitted estimates
  can change (#210, #232).

- A `brms` version before 2.23.0 could pass the whole `trials` array to the
  `beta_binomial` likelihood, changing fitted posteriors without a warning.
  `bayesnec` now requires `brms` 2.23.0 or later (#578).

- `bnec()` refuses a `prior` of the wrong class or a list of priors without
  names. In 2.1.3.1 the error was caught without a message and the defaults
  replaced the supplied prior, so fitted estimates could change (#543,
  #552).

- `bnec()` uses the intended number of trials where `trials()` contains
  arithmetic; 2.1.3.1 applied it twice (#258).

- `ecx()`, `nsec()` and the stored NSEC apply arithmetic inside an inline
  transformation, such as `crf(log(x + 1))`, to the estimate correctly (#196).

- `c()` and `+` recompute the LOO criterion of every equation, so the
  weights of a combined set come from the same settings. In 2.1.3.1,
  stored criteria scored under different settings could be combined, so
  model weights could be based on incomparable scores (#522).

- `c()`, `+` and `update()` weight a model set by pseudo-BMA, as `bnec()`
  does; 2.1.3.1 used stacking (#320).

- The `sample_size` of a model set counts the draws of each equation where
  `thin` does not divide the post-warmup iterations. 2.1.3.1 understated the
  count and sampled fewer draws into the model average (#477).

- `fitted()`, `predict()`, `posterior_epred()` and `posterior_predict()` on a
  model set return one row for a one-row `newdata`, where 2.1.3.1 returned
  one row for each kept draw of the equation with the most weight, with a
  warning.

- `summary(ecx = TRUE)` reads each ECx over the `x_range` given to `bnec()`.
  In 2.1.3.1 its ECx rows ignored that range and used the data range instead
  (#395, #439).

- `dispersion()` uses the link the model was fitted with rather than the
  family's default link, so its value changes for a `poisson` or binomial fit
  on the identity link (#247).

- With `newdata`, `update(force_fit = TRUE)` applies the boundary changes
  `bnec()` makes to the data. In 2.1.3.1 it passed the unadjusted data to
  `brms`, so a zero that `bnec()` shifts inside the support, such as a zero
  concentration on a continuous predictor, was fitted unshifted (#274, #435).

- Model-averaged estimates and predictions are drawn once when a model set is
  built and recorded in `w_draw_index`, so `fitted()`, `posterior_epred()`,
  `ecx()` and `nsec()` give the same result on every call (#216).

- Ten equations are evaluated in numerically stable forms that compute the
  same curves: `ecx4param`, `ecxll3`, `ecxll4`, `ecxll5`, `ecxwb1`,
  `ecxwb1p3`, `ecxwb2`, `ecxwb2p3`, `ecxhormebc4` and `ecxhormebc5`. In
  2.1.3.1 their `exp()` term overflowed for a steep curve, so Stan marked
  transitions as divergent and the steepest curves consistent with the data
  were not sampled, and `ecxll5` could fail to initialise. Where the data
  allow a steep decline, as where it falls between two tested
  concentrations, fits of these equations now have fewer divergent
  transitions, so their diagnostics, model weights and estimates can change.
  The default priors are unchanged. `update()` retains the formula stored in
  a saved fit, so refit a saved object with `bnec()` to use the new forms
  (#600, #701).

- `bnec()` drops a parameter an equation lacks from every `(par | group)` term
  that names it. In 2.1.3.1 only the first matching term was changed, so a
  later term could prevent an equation from contributing to a model set
  (#466).

- A named list passed as `priors` to `amend()` is applied to each equation
  added. In 2.1.3.1 later equations received the first equation's prior or
  the defaults, which changed their fitted estimates and model weights.

- The 2.1.3.1 `manec_example` failed its own convergence screen. The refitted
  object changes estimates computed from it; check results based on the
  earlier object (#579).

- `bnec()` refuses a `crf()` predictor written with a formula operator at its
  top level, such as `crf(-x)`, `crf(x - 1)` or `crf(x^2)`. 2.1.3.1 fitted
  such a model on `x` alone while `ecx()` and `nsec()` applied the expression
  to the estimate, so the reported values were wrong. Write `crf(I(x - 1))`
  or compute a column. `ecx()`, `nsec()` and `autoplot()` refuse an earlier
  fit with such a predictor (#438, #479).

### Changed return values

- A fitted object no longer contains `pred_vals$posterior`, and a model set
  no longer contains `w_pred_vals$posterior`. For a fit made with the default
  `resolution` and `x_range`, obtain the matrix with
  `posterior_epred(fit, newdata = bnec_newdata(fit, resolution = 500),
  re_formula = NA)`. Objects saved by 2.1.3.1 keep it (#180, #213).

- `compare_estimates()` and `compare_posterior()` compare a censored draw
  through its `censored` attribute. `prob_diff` gains `prob_lower`,
  `prob_upper`, `censored_first` and `censored_second`, and `diff_data` gains
  `positive` and `indeterminate`. `prob` is `NA` where censoring leaves the
  order of some pairs undetermined, so code reading `prob` must handle `NA`
  (#404).

- `dispersion(summary = TRUE)` returns a fourth element, `P(>1)`, the
  posterior probability of over-dispersion (#262).

- A model set no longer contains `w_predicted_y` or `w_residuals`, whose
  values were about three times the fitted values, and the fit of a single
  equation no longer contains `predicted_y` or `residuals`. `residuals()`
  computes the residuals by posterior draw when it is called, and returns
  the residuals of the model average for a model set, where 2.1.3.1 returned
  `NULL`. For a single equation it returns the summary 2.1.3.1 stored,
  except that a censored response has an `NA` residual. Use `fitted(fit)`
  for the fitted values. Objects saved by 2.1.3.1 keep the elements (#681).

- `bnec()` no longer computes WAIC, so a fit no longer prints the warning
  that p_waic estimates are greater than 0.4. No model weight was computed
  from WAIC. The weights use the cross-validation scores summarised in
  `mod_stats$elpd`. Neither `mod_stats` nor the weights table of `summary()`
  includes a `waic` column. For the WAIC of one equation, call
  `brms::waic(pull_brmsfit(fit, model = "nec4param"))`. Objects saved by
  2.1.3.1 keep the column (#709).

### Newly refused input

- `bnec()` refuses a brms additional-response term other than `trials()`,
  `weights()`, `cens()` and `rate()`, which 2.1.3.1 passed on after a message.
  Remove the term, or fit the model with `brms::brm()` (#136).

- A string naming a function that is not a family is refused with a message
  naming the accepted families (#256).

- A `gr()` grouping in a `(par | group)` term is refused with a message
  giving the `pgl()` and `ogl()` form (#466, #550).

- `bnec()`, including its grouped and factorised hurdle fits, `get_priors()` and
  `update()` refuse a missing value in any variable the formula names, and
  report the rows. Apply `na.omit()` to the data first. 2.1.3.1 stopped with an
  unrelated error on a bare column and, under an inline transformation, fitted
  the complete rows (#278).

- `bnec()`, including its grouped fits, `amend()` and `update()` check the data
  and their arguments before fitting, and refuse input that 2.1.3.1 ignored or
  failed on later. The data checks refuse a predictor or response value that is
  not finite, a `rate()` denominator of zero or less, a predictor with a single
  value, data with no rows, `binomial` or `beta_binomial` trials that are not a
  positive whole number or are fewer than the response, a `poisson` or
  `negbinomial` response with no positive value, a `Beta` response of 0 in every
  observation, and a column named `bnecmu`, `ogl`, `topgl`, `bnectop`, `botgl`
  or `bnecbot`. The argument checks refuse a link other than identity, log or
  logit; a user prior on `top` or `bot` without bounds when a group-level term
  applies to that parameter; a user prior whose scale, shape or rate is zero or
  negative, such as `normal(10, -1)`, which 2.1.3.1 reported as a failed model;
  an invalid `sig_val`, `resolution`, `x_range`, equation name or
  `loo_controls$weights` element; a second `crf()` term or one without an
  equation; and `x_var`, `y_var`, `trials_var`, `model`, `random` and
  `random_vars`, removed in 2.0 (#210, #211, #232, #256, #257, #294, #325, #400,
  #578, #583, #712). Supply finite, increasing limits for a uniform
  prior. For one half, write `0.5` because Stan evaluates `1/2` as zero
  (#744).

- `nsec()`, `pull_out()` and `compare_posterior()` refuse an argument they do
  not use, such as `type` in `nsec()`, which 2.1.3.1 ignored. The estimators
  and comparison functions refuse invalid values of their own arguments, and
  the comparison functions refuse fewer than two fits (#578).

- `autoplot()` and `ggbnec_data()` refuse `dpar`, and a `which` they cannot
  draw. 2.1.3.1 ignored both, or stopped with "unused argument" under
  `ecx = TRUE` (#564, #565).

- `c()` refuses to combine a fit from 2.1.3.1 whose zero predictor was
  replaced with a new fit of the same data; refit it (#269).

### Dependencies

- bayesnec no longer imports evaluate (#249, #578).

## Estimates

- `bnec()` gains `x_control`, a stated control concentration on the scale the
  predictor was recorded on. It sets where the estimators read the control, the
  lower bound of the default `nec` and `ec50` priors, the start of the
  prediction grid and the control of the fit checks; without it the control is
  the lowest observed concentration. A control below the lowest concentration
  tested is reported as an extrapolation. A grouped or factorised hurdle fit
  applies it to every level or component, `amend()`, `update()` and
  `refit_joint()` reuse it, and `c()` refuses fits with different controls.
  A regularising joint refit accepts a prior on `top` from the earlier fit
  or the current call for each level or component with no observation at
  the stated control (#586, #720).

- `nec()`, `nsec()`, `ecx()` and `ecnsec()` gain `extrapolate`, which widens
  the bound at which a draw is censored. A finite limit extends the
  prediction grid at its spacing. `nec(extrapolate = TRUE)` removes the bound
  where every equation samples its NEC; the other estimators refuse `TRUE`. A
  sampled NEC above the tested range also needs `asymptote_observed = FALSE`,
  because the default `nec` prior is bounded to that range. See `?nec`
  (#392, #570, #589).

- `exceedance()` gives the posterior probability that a NEC, NSEC or ECx is
  above a threshold concentration, such as a guideline value. Censored draws
  are counted from their `censored` attribute, and the probability is
  reported with the lower and upper limits they allow. As for `nec()`,
  `nsec()` and `ecx()`, `pool = "none"` gives one row per observed group
  or, for grouped and joint fits, per level of the `by` column. Pooling
  gives one probability for the combined draws (#44, #725).

- `ecnsec()` gives the percent effect at each posterior draw's own NSEC, and
  `epx()` the percent effect at a stated concentration, with the control and
  floor choices of `ecx()` (#195, #605, #608).

- `curve_params()` reports the curve parameters of each equation with their
  credible intervals and model weight (#297).

- `ecx()` accepts any `ecx_val` above 0, where 2.1.3.1 refused values above
  99. The span of an absolute ECx for a gaussian equation without `bot` now
  runs from the control to zero; 2.1.3.1 also returned a value, using a span
  from the top of the curve to zero (#206, #325).

- `compare_posterior()` compares the levels of a grouped fit or joint refit,
  the components of a hurdle fit and the equations of a model set, as well
  as a named list of fits. On a joint refit it contrasts the levels at the
  same posterior draw, so each contrast keeps the dependence between levels
  estimated in one posterior; separate fits are paired at random (#33, #571,
  #574, #616).

## Group-level terms

- `hgl(group)` adds a horizontal group-level deviation to `nec` or `ec50`,
  whichever places an equation's curve along the concentration axis, chosen
  for each equation in a model set. See `?bayesnecformula` (#623).

- `bnec()` excludes before fitting an equation left with no group-level term
  on a grouping variable the formula names, and records why.
  `get_priors()` leaves out the same equations (#470, #690).

- For a group-level term whose levels span concentrations, `nec()`, `nsec()`,
  `ecx()` and `ecnsec()` read the curve of each observed level, including its
  fitted deviation, in single fits, model sets, hurdle fits and joint refits,
  and in the no-effect estimate stored at fitting. A level observed at only
  one concentration is excluded, with a message naming it (#554, #557).

- `pool` chooses how observed levels are combined. `"mixture"` gives each
  posterior draw to one level in proportion to its observation count,
  `"mean_estimate"` averages the levels' estimates at each draw,
  `"mean_curve"` estimates from their weighted mean curve, and `"none"`
  returns one estimate per level. For a model average with `pool = "none"`,
  use distinct group labels so that groups can be matched across equations.
  A grouped fit or joint refit defaults to `"none"`, and other fits to
  `"mixture"`. `nec()` refuses `"mean_curve"`.
  `x_control = "own"`, the default, reads each level from its own control,
  `"shared"` reads every level from the lowest control, and a number gives
  the control concentration. Pooled estimates use the range shared by every
  level and, for observed plates, the range shared by every plate of that
  level. Draws beyond it are censored (#557, #578, #651, #652, #725).

- `autoplot()` and `ggbnec_data()` draw the population curve and credible
  band, with the group deviations at zero, so the estimate lines need not
  fall where that curve equals the corresponding response (#576).

- `group_level_sd()` tabulates the group-level standard deviations of each
  equation, such as those of an `ogl()` or `pgl()` term, beside the
  equation's model weight, for a single fit, model set, grouped fit or hurdle
  fit (#532).

## Grouped fits

- `bnec(y ~ crf(x, model, by = g))` fits one joint model with a curve for
  each observed level of `g` and returns a `bayesnecjointfit`. Supply one
  equation for every level or a named list with one equation per level.
  For example, `list(Cu = "nec4param", Zn = "ecxll5")` gives copper and
  zinc different equations. Each curve takes its default priors from its
  own observations. `get_priors()` and `make_brmsformula()` accept the same
  formula. Direct joint fitting requires a single-block family (#700).

- With `factorise = TRUE`, `bnec()` fits each level of `g` separately and
  returns a `bayesnecgroupfit`. Each entry in the model list can be an
  equation, a vector of equations or a model group. Model averaging uses
  the equations specified for that level. To give copper and zinc different
  priors for the same equation, use `prior = list(Cu = p_cu, Zn = p_zn)`.
  Each entry can be a `brmsprior` or a list named by equation. Omitted
  levels use their own defaults. To reuse the fitted priors, supply
  `prior = get_priors(fit)`. If only one equation in a set fitted
  successfully, its priors apply only to that equation on a second fit.
  The estimators return one row
  for each level, with `bound_` columns marking
  censored entries, and take `pool` to combine the levels. Its other methods
  return one result for each level, named by level or with a `level` column, and
  those that read one fit accept a `level` argument. `update()` refits every
  level, `c()` and `+` combine matching grouped fits within each level, and
  `dispersion()` refuses it in favour of a call on each level. With
  `family = NULL` the family is chosen once from the whole response. A `by`
  column that is numeric or not a bare column name, fewer than two levels, a
  level with fewer than four observations, a level observed at a single
  concentration and a group-level or `disp()` term on the `by` column are
  refused before fitting, and a level observed at two concentrations gives a
  warning. Each level's seed is derived from `seed` or from the session's random
  number stream, and is stored in `level_seeds`. See `?factorised_levels` and
  the article
  [Grouping and factor covariates](https://open-aims.github.io/bayesnec/articles/example8.html)
  (#33, #338, #557, #578, #693, #700, #744).

- `crossed_group_weights()` gives the model weights of each level of a
  grouped fit, the crossed weight of every combination of per-level
  equations as a table where it has at most one million cells, the best
  combination with its weight, and the weights of the equations common to
  every level. Given a pooled fit as well, it compares the grouped and
  pooled fits on the leave-one-group-out score where every fit was weighted
  by leaving out the same groups, and otherwise on LOO with each observation
  left out. Keep the row names when reordering data so that observations
  can be paired for the standard error. The function refuses a set weighted
  by stacking (#33, #531, #709).

- `nec()` and `exceedance()` on a grouped fit or joint refit return `NA`,
  with one message naming the levels, for a level fitted with a smooth
  equation, which has no `nec` parameter, and stop where every level is of
  that kind. A level holding a model set returns its model-averaged N(S)EC.
  On a joint refit, `nec()` names each level's equation in a `model` column
  and the kind of its estimate in an `ne_type` column, and
  `nec(no_effect = TRUE)` gives the NSEC of a smooth level as well (#388,
  #570).

## Hurdle and zero-inflated models

- `bnec()` accepts the two-block families `hurdle_gamma`,
  `zero_inflated_beta`, `hurdle_poisson` and `hurdle_negbinomial`. They fit
  one curve to the positive response, on the untruncated mean for a count
  hurdle, and a second, the zero block, to the probability of a non-zero
  response. `bnec()` also accepts `zero_inflated_poisson` and
  `zero_inflated_negbinomial`, which hold that probability constant. Each of
  these families is used only when named in `family`. `crf(..., survival = )`
  names the equation of the zero block, which is fitted on the identity
  link. Equations a family cannot fit are excluded; `?models` lists them.
  `posterior_epred()` on a two-block fit returns the mean of the positive
  block multiplied by the probability of a non-zero response (#104, #173,
  #209, #249).

- `ecx()` and `nsec()` gain `dpar`, which reports one block of a two-block
  fit. Under `dpar = "mu"` the estimate for a count hurdle is taken from the
  mean of the positive counts. On a two-block fit, `ecx(type = "relative")` without `dpar` is
  refused, and so is `ecnsec(type = "relative")` (#249, #491).

- `autoplot()` and `ggbnec_data()` on a two-block fit take `which`.
  `which = "all"` draws the combined curve, the response of survivors and the
  probability of survival in three panels, each with the estimates of its
  own block; `"growth"` or `"survival"` draws one of them.
  `ggbnec_data()` returns a `panel` column naming the curve of each row
  (#564, #565).

- `bnec(family = hurdle_gamma(), factorise = TRUE)`, or another two-block
  family, fits a hurdle model as two `bnec()` fits, one for the growth of the
  units with a non-zero response with the family's base family, such as `Gamma`,
  and a `bernoulli` model for their survival, and returns a `bayesnechurdlefit`.
  Without `family` the two-block family is chosen from the non-zero responses,
  with a message. `update()` on the fit takes the two-block family as well. Its
  estimators, plots and predictions take `which = "combined"`, `"growth"` or
  `"survival"`, and the combined NEC is the per-draw minimum of the two
  components. A `disp()` term applies to the growth component, and so does a
  `cens()` term where the growth family is continuous. `trials()`, `weights()`,
  a family with one block and the zero-inflated count families are refused.
  `crossed_weights()` gives the weight of every growth and survival pair, and
  requires pseudo-BMA weights where both components are model sets;
  `best_crossed()` names the pair with the highest. See `?factorised_hurdle` and
  the article
  [Hurdle and zero-inflated concentration–response models](https://open-aims.github.io/bayesnec/articles/example6.html)
  (#188, #249, #412, #415, #547, #693).

- A factorised hurdle fit with `hurdle_poisson` or `hurdle_negbinomial` fits
  the count survivors by a zero-truncated likelihood, which needs brms 2.23.2 or
  later. With an earlier brms it stops before fitting and names the joint
  count hurdle, `bnec(family = "hurdle_poisson")` or
  `bnec(family = "hurdle_negbinomial")`, which brms 2.23.0 fits (#249).

## Joint refits

- A joint fit or refit can share a `disp()` model and group-level terms
  across different equations. With `refit_joint()`, set `disp_by_level =
  FALSE` when the formula includes `disp()`. A horizontal deviation
  (`hgl()`) shifts `nec` or `ec50` according to the equation at each level.
  A vertical deviation (`ogl()`) requires a common offset scale. Where the
  equations differ, name the parameters to vary explicitly in place of
  `pgl()` (#700).

- `refit_joint()` refits a factorised hurdle fit or a grouped fit as one model,
  and returns a `bayesnecfit` with a two-block family for a hurdle fit and a
  `bayesnecjointfit` for a grouped fit. A hurdle fit is refitted with the
  matching two-block family, using the pair `best_crossed()` names. A grouped
  fit is refitted as one model in which every curve parameter takes a value for
  each level, using the equation each level favours; with
  `disp_by_level = TRUE`, the default, the dispersion parameter does as well. A
  supplied formula can name an equation for each level in `crf()`, and the
  survival equation of a hurdle fit as `crf(..., survival = )`. Its `by`, where
  given, must name the grouping column of a grouped fit. Each level is read over
  its own concentrations from its own control. The joint refit keeps the
  mean link of the grouped fit or the growth component. For a grouped
  two-block family, use the separate fits in `object$fits`, as `refit_joint()`
  cannot estimate a separate survival curve per level. The priors, `prior_type`,
  `asymptote_observed` and `predictor_scale` of the earlier fit are used unless
  supplied, and each chain starts from a different posterior draw of that fit.
  A refit keeps flat priors on dispersion by level. If combining the
  bounds would widen a flat prior on a curve parameter or dispersion,
  supply common bounds or a prior for the affected coefficient.
  See `?refit_joint` and the article
  [Grouping and factor covariates](https://open-aims.github.io/bayesnec/articles/example8.html)
  (#382, #388, #448, #500, #516, #557, #578, #632, #693, #744).

- A `bayesnecjointfit` has the methods of a fitted object. Those that report
  on a fit, such as `summary()`, `plot()`, `rhat()`, `check_fit()` and
  `curve_params()`, give one result, row or panel for each level, and
  `model.frame()` returns one table with a `level` column. Predictions cover
  the fitted rows of every level, or a `newdata` naming one level's rows.
  Because the levels share one posterior, these methods refuse a `level`
  argument, and `amend()`, `pull_out()`, `c()` and `+` refuse the object
  (#578).

- Where a `Gamma` growth fit includes a left-censored survivor, `refit_joint()`
  fits that row as an interval from zero to the recorded bound, so that the
  joint likelihood conditions on known survival. A `zero_inflated_beta`
  joint refit with such a row is refused (#544, #546).

## Model weights

- `loo_controls` gains three elements. `leave_out` is `"group"`, the default,
  `"observation"` or `"kfold"`; `"group"` leaves out each level of a
  group-level term whole where every level is observed at a single
  concentration, and otherwise each observation is scored, with a warning
  where such a term exists. `refit = TRUE` refits each equation without each
  level whose Pareto *k* is at or above 0.7 and scores that level from the
  refit. `report_k = FALSE` silences the Pareto *k* report (#529, #531, #536,
  #578, #598).

- `kfold_groups()` computes exact K-fold scores over the levels of a
  grouping, for one equation or each equation of a model set, by refitting
  each equation without each fold of levels. A fold can be computed in its
  own R process and the folds joined with `kfold_combine()`.
  `kfold_weights()` weights a model set by the scores, and `amend()`,
  `pull_out()` and `c()` keep those weights (#598).

- When a model set is built, a message gives, for each equation with at
  least 0.01 of the model weight, the number of Pareto *k* values at or above
  0.7 among the scores behind its weights (#536, #553).

- Computing a LOO score no longer prints the posterior package's warning
  "The ESS has been capped to avoid unstable estimates", which is common
  when the score uses few draws and calls for no action. The Pareto *k*
  diagnostics still flag an unreliable score (#709).

- `mod_stats` gains `elpd`, the score the weights were computed from, and
  `summary()` prints what the score left out. A set fitted by 2.1.3.1 keeps
  its score when `amend()`, `pull_out()`, `c()` or `update()` rebuilds it;
  `amend(x, loo_controls = list(leave_out = "group"))` recomputes its weights
  (#531).

## Diagnostics

- `check_fit()` compares the observed location and spread of the response at
  each predictor value with the values the fit simulates, and gives a
  posterior predictive p-value for each comparison. It takes readings
  censored through `cens()` into account, reports the Pareto *k* summary of
  the stored LOO criterion, and accepts a single fit, model set, grouped fit
  or hurdle fit, with `print()` and `plot()` methods. See `?check_fit` (#56,
  #148, #542, #558, #562, #563, #566, #568, #578).

- `pp_check()` has methods for `bayesnecfit`, `bayesmanecfit` and
  `bayesnechurdlefit` objects. A model set returns one plot per equation
  (#56, #148).

- `check_sampling()` reports the largest Rhat, the smallest effective sample
  size and the number and proportion of divergent transitions of each
  equation, and `screen_models()` drops the equations that fail and reports
  why. An equation fails on divergences where more than `divergence_cutoff`
  of its retained draws are divergent, by default 0.00125, which is 10 of the
  8,000 draws `bnec()` retains by default (#148, #597).

- Use `refit_failing(fit)` before `screen_models()` to refit just the
  equations that fail `check_sampling()`, separately at each level of a
  grouped fit. The printed table gives each equation's weight before the
  refit alongside its new diagnostics. Use `weight_cutoff` to skip refitting
  equations below that weight. The cutoff applies before recalculating the
  model-averaged estimates; it defaults to 0, which refits every failing
  equation. Set a `future` plan before the call to refit equations or
  group levels in parallel. A nested plan can do both. Each refit starts
  its chains from new initial values and uses a seed derived from the
  recorded seed unless you supply one. If the fit has no recorded seed,
  use `set.seed()` before the call to reproduce the refit under any plan.
  See `?refit_failing` (#692, #721, #723, #724).

- `check_priors()` and `check_chains()` no longer print a message for each
  equation of a model set. With `filename` supplied, each component of a
  hurdle fit or level of a grouped fit that contains a model set has a
  separate PDF (#444, #459).

- `summary()` of a single fit or a model set reports the number of divergent
  transitions of each equation, and warns where they exceed
  `divergence_cutoff` (#447, #597).

- `bnec()` reports an equation that does not reproduce the mean or spread of
  the control. `summary()` of a model set does the same by default, which
  simulates from each equation, controlled by the new `check_fit` and
  `fit_ratio_cutoff` arguments (#148).

- `nec()`, the printed `summary()` and `curve_params()` report a sampled
  `nec` or `ec50` posterior with more than 7.5 per cent of its draws within
  the outer 5 per cent of its prior range, where the prior bound may set the
  credible limit, and `nec()` and `summary()` return a `prior_bound_summary`
  attribute. The estimates are unchanged (#584).

- `failed_models()` returns each equation that `bnec()` or `amend()` could not
  fit, with its error, priors and initial values, and `summary()` lists them
  (#133).

## Priors

- `bnec()` and `amend()` gain `prior_type`. `prior_type = "regularizing"`
  narrows the default `top`, `bot`, `nec`, `ec50` and group-level priors,
  centring `top` on the response at the lowest concentrations and `bot` on
  the response at the highest, and places `normal(0, 1)` on the curve-shape
  exponents `d` and `f`. For most equations, the upper bound on
  `beta` (`d` for `ecxsigm`) depends on the smallest gap between tested
  concentrations. For `ecxll5`, `f` is also bounded above at 2. Where the bound
  on `beta` admits fewer than one in a million prior draws, `bnec()` omits
  independent prior draws by default. Use `sample_priors()` to obtain them.
  For a constant response on the link scale, both prior sets use a
  positive standard deviation for normal priors on `top` and `bot`.
  See `?bnec` and `vignette("example3")` (#535, #537, #706, #744).

- `bnec()` and `amend()` gain `asymptote_observed`. `FALSE` declares that the
  highest concentration did not reach the lower asymptote: it places the
  `bot` prior between the floor of the response and the mean response at the
  end of the series, removes the upper bound of the `nec` and `ec50` priors,
  and extends the initial-value search to the floor. If the equation
  estimates `bot` and the response has no floor or no observation above
  it, supply a prior for `bot`. Before fitting, `bnec()` checks whether the
  response still declines between the two highest concentrations. Grouped
  levels and hurdle blocks are assessed separately (#390, #394, #449, #483,
  #516, #561, #585).

- `bnec()` and `amend()` gain `predictor_scale`, `"concentration"` or `"log"`,
  which declares the scale of the predictor for the default `nec` and `ec50`
  priors. The default `"auto"` treats a predictor with a negative value as
  logged (#317).

- `get_priors()` returns priors in the form `bnec(prior = )` accepts, from a
  fit or from a formula and data before anything is fitted. With a formula it
  takes `prior`, and returns the supplied priors completed from the defaults,
  which is the set `bnec()` fits with the same arguments. A prior on `bot` or
  `top` then lifts the refusals of `asymptote_observed = FALSE` and of
  `prior_type = "regularizing"` that it lifts in `bnec()` (#141, #578, #713).

- `bnec()` takes `prior` as a named argument, and accepts a prior on the
  family's dispersion parameter (`sigma`, `shape` or `phi`) (#207).

## Dispersion

- `bnec()` accepts a `disp()` term in the formula. `disp(~x)` models the
  dispersion parameter on the predictor, and `disp("power")`,
  `disp("twosided")` and `disp("loglinear")` model it as a function of the
  mean. It is refused for a family with no free dispersion parameter and for
  `hurdle_poisson` and the zero-inflated count families, and a function of
  the mean is refused under a link other than the identity. On
  `hurdle_gamma`, `zero_inflated_beta` and `hurdle_negbinomial` it models the
  positive block. See `?bnec` and the article
  [A complete analysis workflow](https://open-aims.github.io/bayesnec/articles/example9.html)
  (#191, #397, #410, #443, #468, #472, #627).

- `dispersion()` accepts a model set, returning a named list of draws, or
  with `summary = TRUE` one row per equation, and a `bayesnechurdlefit`, for
  which it returns the growth and survival components. `mod_stats` gains
  `dispersion_P_over_1`, which the weights table of `summary()` shows where
  the test applies (#262).

- `dispersion()` returns a value where a fitted variance is zero (#298).

## Families, formulas and equations

- `bnec()` accepts a `rate()` term for `poisson` and `negbinomial` responses.
  The curve, its estimates and the plots, observations included, are then per
  unit of exposure, and the default `top` and `bot` priors are built on that
  scale. The denominator must be a column of the data (#136, #389).

- `bnec()` accepts a `cens()` term. A censored observation keeps its recorded
  value rather than being shifted off a boundary, and censoring at a bound the
  family excludes is refused. See `vignette("example1")` (#181).

- `ecxflat` is a new equation whose mean is constant over the predictor. It
  has no `nec` parameter, so its no-effect estimate is an NSEC, and every ECx
  it gives is censored above the prediction range (#419).

- `check_formula()` accepts a fitted object and checks its stored formulas
  against the fitting data or a supplied data frame (#614).

- `bnec(family = "beta")` accepts the lower-case family name; 2.1.3.1
  documented `"Beta"` (#256).

- `crf()` accepts a predictor wrapped in `I()` (#479).

- `bayesnecformula()` and `bnf()` gain `env`, the environment in which a
  formula given as a string is resolved (#319). `models()` gains `max_pars`,
  the largest number of curve parameters an equation may have (#301).
  `make_brmsformula()` gains `family`, which a two-block family and a
  `disp()` term need.

## Plots and predictions

- `plot()` and `autoplot()` annotate the same EC10 on a gaussian fit, using
  the span selected by `type = "range"`. In 2.1.3.1 `plot()` annotated a
  relative EC10 and `autoplot()` an absolute one. The absolute calculation
  returned a value for an equation without `bot`
  ([#281](https://github.com/open-AIMS/bayesnec/pull/281),
  [#626](https://github.com/open-AIMS/bayesnec/pull/626)).

- `predict()`, `plot()` and `autoplot()` on a model set gain `model`, which
  selects equations, groups or both, and `average`: `TRUE` returns or draws
  the selection's model average, `FALSE` each equation, and `"add"` both.
  `predict()` returns a list when individual equations are requested
  (#120, #655).

- `autoplot()` gains `nsec = TRUE` to mark the median and 95% credible
  interval returned by `nsec()`, on a single fit, a model set, or each panel
  of a grouped or joint fit, alone or with the ECx.
  `ggbnec_data(add_nsec = TRUE)` returns the same marks (#612).

- `ggbnec_data()` and `autoplot()` accept `x_scale = "fitted"` where `crf()`
  transforms the predictor inline. The curve and observations are then drawn
  on the fitted scale, with the axis labelled in recorded concentrations.
  A function other than `identity` passed as `xform` is refused with
  `x_scale = "fitted"` (#547, #621).

- `ggbnec_data()` refuses an `xform` that is not a function on a model set,
  as it does on a single fit (#278).

- `ggbnec_data()` gains `group`, and `autoplot()` gains `group` and
  `group_aes`, which joins the means of each level of a grouping variable or
  colours its observations (#368).

- `autoplot()` gains `point_alpha`, the opacity of the observation points,
  and every `autoplot()` method takes `xlab` and `ylab` (#533, #565).

- `summary(ecx = TRUE)` accepts `x_range`, `resolution` and `xform` for its
  ECx rows (#439).

## Fitting and records

- `bnec()` and `amend()` fit the equations of a model set in parallel under
  the `future` plan in force, and a grouped fit fits its levels or equations
  in parallel. Without a plan they are fitted in sequence, as before. With a
  `seed`, the model weights and model-averaged estimates are the same under
  any plan (#184, #216, #338, #685).

- `bnec()` and `amend()` gain `timeout`, a time limit for each equation. An
  equation of a set that exceeds it is recorded as failed, and a single
  equation stops with an error. A finite limit needs the R.utils package
  (#157, #578).

- `amend()` has a method for `bayesnecfit`. Adding an equation returns a model
  set (#176).

- `amend()` uses the set's backend, algorithm and `save_pars` when fitting an
  added equation (#489).

- `pull_best()` returns the equation of a model set with the most model weight
  as a `bayesnecfit` (#324).

- `bnec_record()` reports the equations requested, those attempted, those
  excluded with the reason, and any change made to the response before
  fitting (#93, #261).

- `bnec_version()` reports the bayesnec version, its source and commit, and
  the R, brms and Stan interface versions that fitted each equation of an
  object. For an object fitted earlier the source is `"unknown"` (#464).

- `bnec()` reports, once per call, each value of the response it shifts off a
  boundary of the family (#93), and a response that appears normalised to
  the control or to its maximum (#173).

- A fit no longer stores the environment its formula was written in, only the
  objects the formula uses that the data do not supply, so saved fits are
  smaller (#329).

## Bug fixes

- A constant that R prints in scientific notation in an inline transformation
  of the predictor, such as `crf(log(x + 0.000075), ...)`, now reaches Stan
  intact. brms wrote it with spaces around the minus sign (`7.5e - 05`), and
  in 2.1.3.1 the model failed to compile.

- On the identity link, `nechormepwr` and `nechorme4pwr` are excluded for
  `bernoulli`, `binomial`, `beta_binomial` and `Beta` responses. 2.1.3.1
  attempted them although its `example2b` vignette says they are unsuitable
  for those families; the attempts could fail to initialise (#177).

- A group-level term on a bounded response with the identity link now has a
  suitable default prior on its standard deviation. In 2.1.3.1 the brms
  default allowed starting values outside the response bounds, so `Beta`,
  `binomial` and `bernoulli` fits could fail to initialise (#245).

- `bnec()` no longer stops after sampling a model set when an equation has
  lost its only group-level term. In 2.1.3.1 it rebuilt a model frame from
  the fitted data, could not find the grouping variable, and returned no fit
  (#470).

- `rhat()` no longer includes independent `prior_*` draws in its convergence
  check (#148).

- `check_formula()` checks every grouping variable in `(par | group)` terms.
  In 2.1.3.1 a missing variable after the first term reached `brms` without
  this check (#466).

- `models()` accepts `"decline"` and `"hormesis"`, which 2.1.3.1 failed to
  return, and applies the same family exclusions as `bnec()` when given a
  numeric range (#170).

- `?models` now states that `bnec()` excludes the three linear-decay
  equations on a 0–1 bounded family with the identity link. In 2.1.3.1 it
  said every equation with a `slope` parameter was excluded (#170, #285).

- `bnec()` accepts a user prior on a group-level standard deviation or on
  `ogl()`, a `lognormal` or `constant()` prior on a curve parameter, and a
  prior taken from a fitted object, whose bounds are stored as `""`. 2.1.3.1
  refused or failed on each of them (#84, #141, #244, #245, #302).

- `sample_priors()` draws from `lognormal` and `constant()` priors, and with
  `plot = NA` returns the draws, as documented (#84, #244, #302).

- `sample_priors()` draws a bounded prior from the truncated distribution
  instead of resampling the draws inside the bounds with replacement. In
  2.1.3.1 resampling failed when one or no draw fell inside the bounds.

- `set.seed()` before `bnec()` makes the fit repeatable. In 2.1.3.1 the
  initial-value search called `set.seed(NULL)`, resetting the random stream
  (#310).

- The model weights and the model-averaging draw of a set fitted with a
  `seed` are computed under that seed: by `bnec()` under the `seed` of the
  call, by `amend()` and `pull_out()` under the seed recorded with the set,
  by `update()` under a `seed` passed to it, and by `refit_failing()` under a
  `seed` passed to it or one derived from the seed recorded with the set.
  Repeated calls give the same model-averaged estimates without `set.seed()`.
  In 2.1.3.1 the model-averaging draw was taken from the session's random
  number stream. See `?bnec` (#685).

- `dispersion()` leaves the session's random number stream unchanged. In
  2.1.3.1 it reset that stream before drawing posterior predictions for a
  `poisson` or binomial fit (#337).

- `autoplot()` labels its EC10 annotation `EC10`. In 2.1.3.1 it printed the
  brackets in `EC[10]`
  ([#281](https://github.com/open-AIMS/bayesnec/pull/281),
  [#626](https://github.com/open-AIMS/bayesnec/pull/626)).

- The `"toxicity_estimate"` attribute of a `nec()` result distinguishes NEC,
  NSEC and N(S)EC draws. In 2.1.3.1 it said `"nec"` even for NSEC draws,
  contradicting the accompanying message (#570).

- extraDistr is suggested so that LOO can evaluate a `beta_binomial` fit.
  Without it, LOO for the model fitted in the 2.1.3.1 `example1` vignette
  stopped on a clean install ([#224](https://github.com/open-AIMS/bayesnec/pull/224)).

- `bnec()` clamps a `bernoulli`, `binomial`, `beta_binomial` or `Beta`
  response of exactly 0 or 1 inside the unit interval when it searches for
  initial values on the identity link, as it already did on the logit link
  (#162).

- `bnec()` finds a model set or a predictor transformation defined in the
  calling function or chunk (#319).

- `bnec()` fits an integer response with negative values as gaussian without a
  `family` argument. 2.1.3.1 did not choose a family for it (#272).

- `bnec()` refuses a `binomial` or `beta_binomial` formula without `trials()`
  once, naming the missing term (#442), and refuses a column name that is not
  syntactic, giving its `make.names()` form (#398).

- `bnec()` no longer gives warnings from `min()` when it builds the
  priors of a gaussian response with no positive value (#210, #229).

- `crf(sqrt(log(x) + 1))` is read as written; 2.1.3.1 split its expression at
  the addition and failed to parse it (#479).

- `update()` keeps the fitted family when given new data. In 2.1.3.1 it
  inferred a family from the new response and compared it with the stored
  family; a Gamma fit was refused because the tags differed (`"Gamma"` and
  `"gamma"`) (#435).

- `update()` treats a family equal to the fitted one as unchanged, where
  2.1.3.1 asked for `force_fit = TRUE`. It also accepts boundary-corrected
  new data and, on a model set with one equation left, returns a
  `bayesnecfit` (#256, #274, #288).

- `amend(add = )` works on a `Gamma` fit, excluding the equations `Gamma`
  cannot fit on the identity link (#436).

- `c()` and `+` accept equations with different numbers of posterior draws,
  and the model average contains as many draws as the equation with the
  fewest. In 2.1.3.1 the combination stopped with an error, although
  `?c.bnecfit` gave no restriction on draw counts (#548, #583).

- `compare_estimates()` and `compare_posterior()` return the names of the fits
  unchanged in `posterior_data`. 2.1.3.1 turned a name such as `"2018"` into
  `"X2018"`, which then did not match `prob_diff` and `diff_data`.

- `autoplot()` on a model set with `multi_facet = FALSE` honours
  `plot = FALSE`. It and `check_priors()` restore the page prompt on exit,
  and `check_priors()` closes its PDF device and returns the plots invisibly
  (#444, #459).

- `plot()` accepts `position_legend` as x and y coordinates, as documented
  (#278).

- `bnec()` keeps a boundary shift of the response where `crf()` transforms the
  predictor, and refuses a transformed response at a boundary
  (#258).

- `plot()` and `autoplot()` draw the NEC and EC10 annotations at the matching
  point of the curve where the predictor is transformed, apply `xform` to the
  predictor axis whenever the predictor itself is untransformed, and order
  the interval correctly under a decreasing `xform` (#160, #161, #268, #417).

- Vignette figures are PNG files, which render in the HTML vignettes (#178).

## Datasets, documentation and vignettes

- New datasets: `alga`, `coral_colour`, `coral_pam`, `lum31` and `nassarius`
  (#6, #33, #173, #181, #301).

- Further new datasets: `daphnia_reproduction`, the offspring and days alive
  of each *Daphnia magna* in the chlordane reproduction test of Manar et al.
  (2009), from the morse package; and `millepora_metamorphosis`,
  `muricata_mortality`, `muricata_colour`, `sponge_metamorphosis`,
  `urchin_fertilisation`, `cryptophyte_growth`, `symbiont_growth`,
  `snail_growth` and `barnacle_metamorphosis`, one for each table of the
  experimental data of Negri et al. (2021) for eight tropical marine species,
  documented together on `?condensate`.

- `inst/COPYRIGHTS`, named in the `Copyright` field of `DESCRIPTION`, records
  that `lum31` and `coral_pam` remain under the Creative Commons Attribution
  3.0 Australia licence of their source records.

- `?herbicide` is corrected from Jones and Kerswell (2003): `fvfm` is the
  effective quantum yield of the symbionts of *Seriatopora hystrix* after a
  10-hour exposure, not the maximum quantum yield, and the control is stored
  as a concentration of 0.1 µg/L.

- `example1`, `example2`, `example2b` and `example3` remain vignettes and are
  installed with the package. The other worked examples, including `example4`
  and `example5`, which were vignettes in 2.1.3.1, are now articles on the
  package website (<https://open-aims.github.io/bayesnec/articles/>), so
  `vignette("example4")` and `vignette("example5")` no longer find them.

- New articles:
  [Hurdle and zero-inflated concentration–response models](https://open-aims.github.io/bayesnec/articles/example6.html)
  fits `nassarius` with the two-block families, jointly and with
  `factorise = TRUE` (#175).
  [Modelling growth data and other potentially negative response values](https://open-aims.github.io/bayesnec/articles/example7.html)
  compares approaches on simulated growth data and then fits `alga` (#193).
  [Grouping and factor covariates](https://open-aims.github.io/bayesnec/articles/example8.html)
  fits `lum31` with group-level terms, `crf(by = )` with `factorise = TRUE`
  and `refit_joint()`,
  and compares a horizontal dilution term, `hgl(conc_group)`, with a vertical
  one, `ogl(conc_group)`, using `kfold_groups()` (#33, #596).
  [A complete analysis workflow](https://open-aims.github.io/bayesnec/articles/example9.html)
  takes one `lum31` zinc plate read at 15 minutes from data to estimates,
  fitting `model = "all"` with `hgl(conc_group)` and `disp("power")` (#219,
  #367, #687).
  [Hormesis and the no-significant-effect concentration](https://open-aims.github.io/bayesnec/articles/example10.html)
  sets out the candidate no-effect estimates of a hormetic curve and fits the
  hormesis equations to `symbiont_growth` and to the lettuce series of
  van Ewijk and Hoekstra (1993), distributed as
  `inst/extdata/hormesis_lettuce_1993.csv` (#570, #573).

- The article
  [Comparisons and exceedance probabilities](https://open-aims.github.io/bayesnec/articles/example4.html),
  formerly the vignette "Comparing posterior predictions", compares the seven
  herbicides of `herbicide` and the three climate scenarios of `coral_colour`
  and `coral_pam`, in place of simulated data, and compares the N(S)EC of each
  herbicide with a guideline value for diuron using `exceedance()` (#534).
  `example5` is rewritten as the article
  [Installation and setup](https://open-aims.github.io/bayesnec/articles/example5.html)
  (#342).

- `vignette("example3")`, "Priors", is rewritten to cover the default priors,
  the choice between `prior_type` sets, fixing a parameter, and priors in
  models with group-level terms. `vignette("example1")` gains sections on the
  scale of the predictor, counts observed over an exposure, preparing the
  response, censoring and non-constant dispersion (#173, #181, #191, #193,
  #194). Its examples of each family and of non-constant dispersion are
  fitted to real data in place of simulated or unattributed data:
  `urchin_fertilisation`, the tebuthiuron series of `herbicide`,
  `daphnia_reproduction`, which is fitted with the Poisson family, then the
  negative binomial family, then with the days each daphnid was alive as the
  exposure, one `lum31` plate, and the growth rates of *Cladocopium
  proliferum* under contaminant B in `alga`, which are fitted with the
  Gaussian family. `vignette("example2")` demonstrates `screen_models()`
  and fitting a model set in parallel (#184, #248).

- `vignette("example2b")` and `?models` state that `NEC.3()` and `NEC.4()` in
  the drc package correspond to `nec3param` and `nec4param`, and that
  `NEC.2()` has no counterpart (#139). `?models` states that a model group
  names a response shape (#285).

# bayesnec 2.1.3.0

- Added citation for JSS manuscript describing `bayesnec`.

# bayesnec 2.1.2.0

- Added `step` function to toolkit to allow for `brms` non-linear formula evaluation ([89edef72](https://github.com/open-AIMS/bayesnec/commit/89edef72)).

# bayesnec 2.1.1.0

- Fixed issues with `summary` and `print` methods ([bf058f36](https://github.com/open-AIMS/bayesnec/commit/bf058f36)).

- Plotting methods now display the proper no-effect toxicity legend label ([2be55d51](https://github.com/open-AIMS/bayesnec/commit/2be55d51)).

- Implemented native `brms::beta_binomial()` instead of custom family `beta_binomial2` ([c6c78fb7](https://github.com/open-AIMS/bayesnec/commit/c6c78fb7)).

- `compare_*` functions now have N(S)EC as default behaviour ([c4c84ba1](https://github.com/open-AIMS/bayesnec/commit/c4c84ba1)).

- Changed argument name `precision` to `resolution` in many functions to maintain syntax compatibility with `brms` ([727d6700](https://github.com/open-AIMS/bayesnec/commit/727d6700)).

- Standardised plot style between `sample_priors` and `check_priors` ([6c59af07](https://github.com/open-AIMS/bayesnec/commit/6c59af07)).

# bayesnec 2.1.0.3

- Improved speed in test runs for CRAN ([d5d097fb](https://github.com/open-AIMS/bayesnec/commit/d5d097fb)).

- Aligned generic method consistency for  `rhat`  ([afb10577](https://github.com/open-AIMS/bayesnec/commit/afb10577)).

- Fixed a bug relating to 01 bounded x data in  `define_prior`  ([3ab93e0](https://github.com/open-AIMS/bayesnec/commit/3ab93e0)).

- Fixed messages returned for `set_distirbution` ([f483160](https://github.com/open-AIMS/bayesnec/commit/f483160)).

- Reduced n_trials and deleted unnecessary set.seed in while call for `make_good_inits` ([3c5f084](https://github.com/open-AIMS/bayesnec/commit/3c5f084)).


# bayesnec 2.1.0.2

- Fixed bug introduced when implementing recycling the seed passed to `bnec`  ([01394a17](https://github.com/open-AIMS/bayesnec/commit/01394a17)).

- Included additional criteria in the initial values algorithm to ensure initial values can be fit in stan ([fe89484a](https://github.com/open-AIMS/bayesnec/commit/fe89484a)).

# bayesnec 2.1.0.1

- Cleaned parameter title names in `sample_priors` ([6973bae1](https://github.com/open-AIMS/bayesnec/commit/6973bae1)).

- Small tweak to initialisation search, such that the seed used for a `bnec` call (via `...` arguments to `brms::brm`) gets recycled and therefore it generates the same initialisation values across platforms ([c74a3c46](https://github.com/open-AIMS/bayesnec/commit/c74a3c46)).

# bayesnec 2.1.0.0

- Many improvements to package following suggestions from JSS editors. These include many things like dependency on R 4.1 to support native pipeOp, revamp of predict method for classes, major overhaul on package documentation, and much more. All issues were dealt with collectively via a [milestone](https://github.com/open-AIMS/bayesnec/milestone/4?closed=1).

# bayesnec 2.0.2.5

- Fixed issue with new "inits"-->"init" argument name in `brm` ([`30eb8e6`](https://github.com/open-AIMS/bayesnec/commit/30eb8e6)).

# bayesnec 2.0.2.4

- Fixed issue with new prior structures in `brms` ([`c5c16be`](https://github.com/open-AIMS/bayesnec/commit/c5c16be)).

# bayesnec 2.0.2.3

- Fixed issue with `expand_manec` ([`1ced4d4`](https://github.com/open-AIMS/bayesnec/commit/1ced4d4)).

- Fixed issue with `check_formula` ([`87fab44`](https://github.com/open-AIMS/bayesnec/commit/87fab44)).

# bayesnec 2.0.2.2

- Fixed issue with `gsub` substitution of x in original brms non-linear formulas, and added various tests ([`fa588fb`](https://github.com/open-AIMS/bayesnec/commit/fa588fb)).

# bayesnec 2.0.2.1

- Fixed vignette formula bugs ([`162fec9`](https://github.com/open-AIMS/bayesnec/commit/162fec9)).

# bayesnec 2.0.2

- Fixed CRAN bugs related to `testthat` ([`cfe9f20`](https://github.com/open-AIMS/bayesnec/commit/cfe9f20)).

- Changed decline detection behaviour in function `check_data` ([`c2744e3`](https://github.com/open-AIMS/bayesnec/commit/c2744e3)).

# bayesnec 2.0.1

- Addition of `herbicide data` ([`2b13ef5`](https://github.com/open-AIMS/bayesnec/commit/2b13ef5)).

- streamlined `check_*` functions for negative predictors vectors – no error anymore (via `check_data`), now drop models with informative message (via `check_models`) ([`f134311`](https://github.com/open-AIMS/bayesnec/commit/f134311)).

# bayesnec 2.0

- `bnec` now works exclusively with formulas ([`4bccc07`](https://github.com/open-AIMS/bayesnec/commit/4bccc07), [`d3531b4`](https://github.com/open-AIMS/bayesnec/commit/d3531b4), [`bccb0da`](https://github.com/open-AIMS/bayesnec/commit/bccb0da), [`340269e`](https://github.com/open-AIMS/bayesnec/commit/340269e)).

- Added `+`, `c` and `update` methods via a common class `bnecfit` ([`d5e81ab`](https://github.com/open-AIMS/bayesnec/commit/d5e81ab), [`3adf3fa`](https://github.com/open-AIMS/bayesnec/commit/3adf3fa)).

- Fixes to `ecx`, `nec` and `nsec` following new formula-based implementation ([`6ec1372`](https://github.com/open-AIMS/bayesnec/commit/6ec1372), [`0a9d307`](https://github.com/open-AIMS/bayesnec/commit/0a9d307) and [`19a37b9`](https://github.com/open-AIMS/bayesnec/commit/19a37b9)).

- Fixes to predict methods following formula-based implementation ([`8843a1c`](https://github.com/open-AIMS/bayesnec/commit/8843a1c), [`08484a7`](https://github.com/open-AIMS/bayesnec/commit/08484a7)).

- Dispersion now takes a `bayesnecfit` as input ([`200bc11`](https://github.com/open-AIMS/bayesnec/commit/200bc11)).

# bayesnec 1.1.0

- Added `brms::bernoulli` to the list of allowed model distributions ([`7606461`](https://github.com/open-AIMS/bayesnec/commit/76064617a299a07da29c690a7d07715c889bfa65)).

- Made `identity` the default link ([`6640867`](https://github.com/open-AIMS/bayesnec/commit/664086715092dfd9a61b766ea13230743beee0b7)).

- Added more controls and tweaks to checking model relative to input data ([`85a3819`](https://github.com/open-AIMS/bayesnec/commit/85a38196a5e963df956787174cd5235c7e65ae02)), [`065a445`](https://github.com/open-AIMS/bayesnec/commit/065a44513d509d9812c872bcc130e6c2db402049)).

- Added `formula` and `model.frame` methods to main classes ([`9df4a64`](https://github.com/open-AIMS/bayesnec/commit/9df4a64d1fb1ced15824a0d388d61e712dba7d92)).

- Upgraded `ggbnec` to `autoplot` as `bayesnec` standard `ggplot2` plotting method ([`65fe15f`](https://github.com/open-AIMS/bayesnec/commit/65fe15fec2c2a13f34d3238c05a841dffd7a1780)).

- Enhanced handling of argument `loo_controls` in `bnec` to allow argument for both `brms::add_criterion` and `loo::loo_model_weights` ([`9712fcc`](https://github.com/open-AIMS/bayesnec/commit/9712fcce54adc83dbd26edc9ce659dda354fed6a)).

- Added Bayesian R^2^ to `summary` ([`9a71a3c`](https://github.com/open-AIMS/bayesnec/commit/9a71a3cc2b9cfacf5920094cbd16f7da81709e4a)).

- Expanded `bnec`'s capacity to accept input x and y vectors, data frames ([`f256b39`](https://github.com/open-AIMS/bayesnec/commit/f256b399ab9115fffa7349a7a9daef21090f53f5)) and formulas ([`32e74ac`](https://github.com/open-AIMS/bayesnec/commit/32e74ac419c39c660aceb3d0914622de753a7a83)).

- Corrected error for logit link cases for the beta_binomial2 where data contain 0 and 1 to ensure appropriate prior values on top and bot ([`4158237`](https://github.com/open-AIMS/bayesnec/commit/41582378a1a55c9420f69e578cfc98dc23182515)).

- Series of internal fixes to standardise function class outputs ([`81369bb`](https://github.com/open-AIMS/bayesnec/commit/81369bbaef5e860410a5e2cc5227b6033687d36c), [`1c70efe`](https://github.com/open-AIMS/bayesnec/commit/1c70efeea54abe39c078ebfd014434e060c6f337), [`5bce2b5`](https://github.com/open-AIMS/bayesnec/commit/5bce2b5c40d8c1c480423529aaa59e0c82eda188), [`455ca70`](https://github.com/open-AIMS/bayesnec/commit/455ca70603a890b26a45b566975f21603f9f87df), [`5e6b41e`](https://github.com/open-AIMS/bayesnec/commit/5e6b41e6845321b5ff1f96c6733d59b6629fb707)).

# bayesnec 1.0.1

- If link functions are not specified in bnec, then the default link function is used; previous versions of bayesnec used the identity link.

- An additional family has been added beta_binomial2 for over-dispersed binomial data.

- The package supports using link functions for generalised modelling, which appears to be more stable and is also in line with more typical generalised modelling approaches.

- There are multiple options for model weights calculation from the loo package. The default is "pseudobma BB".

- There is now a compare_posterior function that also includes a bootstrapping procedure. This can be used to compare model fits across different datasets, or even different model sets for the same dataset (i.e. nec v ecx models). Please see the vignette for examples of usage.

- There is a vignette detailing the models available in bayesnec. Note that not all models are suitable for all families, and also depending if link functions are used.

- A new check_chains function has been added to allow chain plotting in base R and that works more smoothly with plotting chains for multiple fits for bayesmanec objects.
