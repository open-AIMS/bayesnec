# The merger of the fitting functions into bnec()

Plan for 3.0.0, in answer to Diego Barneche's issue
[#693](https://github.com/open-AIMS/bayesnec/issues/693), agreed by RF on
22 December 2026. It replaces the ruling of 13 November 2026 that kept
`bnec_hurdle()`, `bnec_group()` and `bnec_joint()` as separate functions.

## The change for a user

`bnec()` becomes the only function that fits a model from a formula and data.
A grouped fit is declared in the formula, through a new `by` argument of `crf()`.
A hurdle fit is declared by its family, as it already is for the joint two-block
fit. With a new argument of `bnec()`, `factorise`, the user chooses whether the
parts of the model are fitted separately. `bnec_joint()` is renamed `refit_joint()`,
and still takes a fitted object.

| Today | After the change | Class returned |
|---|---|---|
| `bnec(f, d)` | unchanged | `bayesnecfit` or `bayesmanecfit` |
| `bnec(f, d, family = hurdle_gamma())` | unchanged | `bayesnecfit` or `bayesmanecfit` |
| `bnec_hurdle(f, d, family_growth = Gamma())` | `bnec(f, d, family = hurdle_gamma(), factorise = TRUE)` | `bayesnechurdlefit` |
| `bnec_group(y ~ crf(x, m), d, group_var = "toxicant")` | `bnec(y ~ crf(x, m, by = toxicant), d, factorise = TRUE)` | `bayesnecgroupfit` |
| `bnec_joint(fit)` | `refit_joint(fit)` | `bayesnecjointfit`, or `bayesnecfit` for a hurdle fit |

The grouped call of `example8` would read:

```r
fits_tox <- bnec(
  rlu_cens | cens(censoring) ~ crf(log(conc), "all", by = toxicant) +
    pgl(plate) + hgl(conc_group) + disp("power"),
  data = zn_cu_15, family = gfam, factorise = TRUE,
  iter = 2e4, warmup = 1.6e4, thin = 2,
  seed = 228, refresh = 0, control = list(adapt_delta = 0.99))
```

The three functions are new since 2.1.3.1, the release on CRAN, so removing them
breaks no code written for a released version. After 3.0.0 the same change would
require the old functions to be kept, with a warning, for at least one release.

The methods do not change. `nec()`, `ecx()`, `summary()`, `autoplot()` and the
other methods dispatch on the class of the fitted object, and each call in the
table returns the class its current form returns.

## Grouped fits through `crf(by = )`

`crf(x, model, by = toxicant)` declares a concentration–response curve for each
level of `toxicant`, with its own value of every curve parameter. The grouping
variable must be a column of the data, and a factor or character with no missing
value, as `group_var` must be now.

`by` is used as in `mgcv` and `brms`, where `s(x, by = f)` and
`gr(plate, by = f)` give each level of `f` its own term within one model. A
formula with `by` therefore describes one model, and fitting each level
separately is one way of fitting it. This is stated on the help page of
`bayesnecformula()`, together with the rule that `factorise = TRUE` gives the
separate fits.

## The factorise argument

With `factorise = TRUE`, `bnec()` splits the data into the parts declared by the
formula and family, and fits the whole formula to each part. The parts are the levels of
`by` where the formula has one. Otherwise they are the two blocks of a two-block
family: the growth of survivors, fitted to the positive responses, and survival,
fitted as a Bernoulli response to every individual. The default is
`factorise = FALSE`, under which the formula is fitted as one model.

Where no parameter spans the parts, the factorised fit and the joint fit are the
same model, because the log-likelihood is then a sum over the parts. Because of
that sum, every combination of equations across the parts can be weighted from
one fit per equation and part, which gives the crossed model weights.

Where the formula has a group-level term or a `disp()` term, each part is fitted
with its own copy of that term. For example, in a fit factorised by `toxicant`,
`pgl(plate)` gives a plate standard deviation for each metal, which in one model
would be written `pgl(gr(plate, by = toxicant))`. This is what
`bnec_group()` and `bnec_hurdle()` do now. A term shared across the parts can be
fitted only in one model, through `refit_joint()`.

Four cases need a rule.

- With `by` and a two-block family, `factorise = TRUE` splits the levels, and each
  level is fitted as a joint two-block model. This is what `bnec_group()` does
  now with a two-block family. Splitting both the levels and the blocks would
  need a class holding a factorised hurdle fit for each level, and none exists.
- `factorise = TRUE` without `by` or a two-block family is refused, because there
  is nothing to split.
- `zero_inflated_poisson` and `zero_inflated_negbinomial` are refused with
  `factorise = TRUE`, for the reason `bnec_hurdle()` refuses them now: a zero can
  come from either part, so the likelihood does not separate.
- With `factorise = TRUE` and no family, the two-block family is chosen from the
  positive responses, as `bnec_hurdle()` chooses the growth family now:
  `hurdle_gamma` for positive continuous values, `zero_inflated_beta` for values
  between 0 and 1, and `hurdle_poisson` for counts stored as integers.

The family then has one meaning throughout `bnec()`: the distribution of the
whole response. At present `bnec_hurdle()` takes the growth family, `Gamma()`,
for the model that `bnec()` fits jointly as `hurdle_gamma()`. `update()` on a
hurdle fit changes in the same way, taking the two-block family.

## The joint refit

`refit_joint()` stays a function of a fitted object, not an argument of `bnec()`,
because it takes three things from the earlier fit that a formula and data do not
supply. It is `bnec_joint()` renamed, with the same arguments and return values.

1. The equation for each part. Each level or block is fitted with the equation
   its own model weights favour, and the levels may favour different equations.
   On the copper and zinc data of `example8`, fitting each metal the equation it
   favoured gave no divergent transitions in 40,000 post-warmup draws, against
   eight when one equation was imposed on both metals (PR #402, on the stored
   `example8` fits).
2. The priors. Each part's curve parameters take the prior that part was fitted
   with, including a prior the user supplied to the earlier fit. A term shared
   across the parts, or new in the joint model, takes the default built on the
   pooled data. In the stored `example8` fits, the prior mean of the pooled
   default for `bot` was 12.5 times that of copper's fit and 23 times smaller
   than that of zinc's (PR #636).
3. The starting values. Each chain starts from a different posterior draw of the
   earlier fit. Before this was introduced, the joint refit of `example8` was run
   at full length (four chains of 10,000 iterations, 8,000 of them warmup) at
   seed 228. Two of its four chains settled in a second mode, and the largest
   R-hat was 2.41 (#632). The same refit was then run with four chains of 1,000
   warmup iterations and 500 draws at seeds 228, 229 and 230 (PR #636). Started
   from prior draws on pooled priors, two chains at seed 228 again settled in the
   second mode, with a largest R-hat of 2.03. Started from the earlier fit's
   draws with each part's own priors, the four chains agreed at all three seeds,
   with largest R-hat values of 1.015 to 1.042. Priors and starting values were
   changed together in that comparison, so it does not separate their effects.
   The R-hat values describe the short runs only.

The joint refit has always taken a fitted object. The first version, of 3 August
2026, refitted a factorised hurdle fit, and the method for a grouped fit, of
19 September 2026, refitted a grouped fit. The purpose has been stated on its
help page from the start. Where the parts share no parameter, the factorised and
joint fits give the same inference, so the model sets are compared in the
factorised fit, where every combination of equations can be weighted. The joint
refit then fits the favoured combination in one posterior, to which structure
spanning the parts can be added, such as a group-level term shared by two metals.
The assessment on #33 (21 August 2026) that proposed the grouped refit gave a
further reason for building it from the grouped fit: no new formula syntax was
needed. `by` is that syntax, so that reason no longer applies, although the
three in the list above still do.

Were the joint refit an argument of `bnec()`, the first argument of `bnec()`
would be a formula in some calls and a fitted object in others, each with its
own set of valid arguments. The joint refit belongs instead with the functions
that act on a fit: `update()`, `amend()`, `pull_best()`, and `refit_failing()`,
proposed in PR #696. Under the new name it is listed with them, and it no longer
has the `bnec_` prefix under which it read as a third way to start a fit.

## The joint fit from a formula

3.0.0 refuses the joint model across levels when it is written directly in a
formula, and a later release will fit it (RF, 22 December 2026). With `by` in the formula, `bnec(y ~ crf(x, "nec3param", by = toxicant), d)`
describes that model, which `bnec()` cannot fit directly at present. The only
route is a grouped fit followed by the joint refit. Hurdle models have both
routes already, since `family = hurdle_gamma()` fits the joint model directly, so
the gap is in grouped fits only. A refusal would name `factorise = TRUE` and
`refit_joint()`, as in "A formula with `by` describes one model with a curve per
level, which this version does not fit directly. Add `factorise = TRUE` to fit
each level separately, and refit the favoured equations as one model with
`refit_joint()`."

A direct fit has none of the three things `refit_joint()` takes from an earlier
fit, and each has to be supplied another way.

- The equation comes from `crf()`, so one equation is fitted at every level. A
  model set would give a set of joint fits, for which no class exists, and would
  be refused.
- Default priors are built on each level's own data. The joint refit already
  builds them this way, so the code exists. A user's prior for one level would
  be supplied through `prior`, naming that level's coefficient.
- The chains start from prior draws, because there is no posterior to start
  from. This is the start under which two of four chains of the `example8` joint
  model settled in a second mode. However, that run also used pooled priors, and
  no run has combined each level's own priors with prior-draw starts. Whether a direct
  fit of a model of that complexity converges is therefore not known.
- The dispersion needs a rule. The rule proposed for the later release is one
  dispersion parameter for each level by default, as in the factorised fit, and a `disp()` term fitted as one
  dispersion model across the levels, as `disp_by_level = FALSE` gives in the
  joint refit now.

Where the levels share no term, a direct joint fit is the factorised model in one
posterior, and the only gain is that `compare_posterior()` pairs the levels draw
by draw. Where they share a term, the dependence between the levels is estimated
as well, but that is the case in which the starting values were found to matter.

Deferring it breaks no code, because a call that 3.0.0 refuses can be given a
result later, and `factorise = FALSE` is the default in both releases. The rest
of the change reorganises existing code without changing its output, whereas the
direct fit is a new route to a posterior. The later release therefore adds it
with a convergence check on a model with a shared term. The work then is to
build the per-level priors and the joint formula without an earlier fit.

## The classes

No class changes. Each call returns the class its current form returns. The
ruling of 13 November 2026 that every fit class has its own method, or a refusal
naming the class, for every exported generic is therefore unaffected.

The class vector suggested in #693, `c("bayesnecfit", "hurdle")`, is not
adopted. With `bayesnecfit` first, S3 dispatch would select the method written
for one `brmsfit` for an object with the elements `$growth` and `$survival` and
no `$fit`. With the hurdle class first and `bayesnecfit` as its parent, `is_bayesnecfit()` would
return `TRUE` for a hurdle fit on the 29 lines of `R/` that call it, and
`toxval_predict()`, which has a method for `bayesnecfit` and not for the hurdle
class, would accept a hurdle fit as one `brmsfit`. The kind of fit is already
identified by its class, so `bnec()` can return four classes as it now returns
two.

## Other changes

The rest of the work, in the order it would be done:

- `crf()` gains `by`, and `bnec()` gains `factorise` and passes a grouped or
  factorised call to the code of `bnec_group()` and `bnec_hurdle()`, which
  becomes internal. Every message, help page and refusal that names the three
  functions is rewritten.
- The 238 calls of the three functions in 23 test files are rewritten, and tests
  are added for `by`, `factorise` and each refusal set out under the factorise
  argument.
- `?bnec` gains one argument, and `?bayesnecformula` documents `by`. Each route
  has a help page of its own, linked from `?bnec`, with the detail now on the
  pages of `bnec_hurdle()` and `bnec_group()`.
- The three bullets of `NEWS.md` are rewritten as features of `bnec()` and
  `refit_joint()`.
- `example4`, `example6`, `example8`, `bayesnec-v3` and `README.Rmd` are edited.
  `example4` and `example6` are rendered again on the cluster, `example8` is
  rendered from its fit store, and `bayesnec-v3` is rebuilt from its report, with
  Figure 1 redrawn.
- Each fit in the `example8` store is filed under a key built from the text of
  its call and its data, so every grouped and joint key changes. What is sampled
  does not change, so the stored fits are filed under the new keys, and the
  formula recorded in the grouped fit is updated to include `by`, with no
  sampling. If a comparison with a fresh fit of a small grouped model shows any
  other difference, the affected units are refitted. The key code of the
  compendium `grouping-structures` is updated to the new call.
- Two error messages in `toxval` name `bnec_hurdle()` and `bnec_joint()`, and are
  reworded through a `toxval` issue. Its methods are unaffected, because the
  classes do not change.
- `R CMD check --as-cran` and the win-builder check on the release pull request
  (#684) are run again, as they must be for PR #696 in any case.
- A reply on #693 records the change, and that it replaces the ruling of
  13 November 2026.

Code references and counts refer to `predev` at `ba736ce9`.
