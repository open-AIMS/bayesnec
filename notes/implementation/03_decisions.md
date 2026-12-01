# Settled decisions

Answers given by the author on 2026-08-14, before the unattended run. A session
must **implement these as written** rather than re-open them. Where an entry
says "report", write the finding in the PR body and change nothing.

---

## D1 — Branching and review

Branch per issue from `dev`, named `issue-<n>-<slug>`. PR targets `dev`.
**Sessions do not merge.** PRs stack up for review.

## D2 — #180, the cached posterior matrix

**Drop the cache and compute on demand.** Remove `pred_vals$posterior`;
accessors recompute from the `brmsfit` via `posterior_epred()`. Expected
31.8 MB → roughly 1.5 MB on the measured example.

Accessors must **fall back gracefully for objects saved before the change** — an
old object still carrying the cache must keep working, and a new object without
it must not error. Test both.

## D3 — #170, `check_models()` versus `?models`

**Align the documentation to the code, and report only.** Add a test asserting
the two agree so they cannot drift again. **Do not relax the restriction**, even
if investigation suggests it is unnecessary — write that up as a recommendation
in the PR body instead.

## D4 — #104, zero-inflated counts

**Joint path only.** Add `zero_inflated_poisson` and
`zero_inflated_negbinomial` to the normal `bnec()` family path.
`bnec_hurdle()` must **refuse** them, with an error explaining why and pointing
at the hurdle families instead.

The reasoning matters and should appear in the documentation. #183 treated
`zero_inflated_beta` as identical to `hurdle_gamma`, and that was correct
*because neither Gamma nor Beta can emit a zero* — so zero-inflation collapses
to a hurdle and `brms` generates the hurdle form with no `log_sum_exp`. Poisson
and negbinomial **can** emit zeros, so the equivalence fails: a zero-inflated
count model is a genuine mixture. The existing two-block machinery does not
carry over, and pretending it does would give users a different model from the
one they asked for.

## D5 — #120, replacing `all_models`

**Two orthogonal arguments**: `model =` names one or more models, `average =`
(logical) controls whether the model-averaged outcome is shown. Applies to
`predict`, `plot` and `autoplot` for `bayesmanecfit`.

**Deprecate `all_models` for one cycle**: it keeps working, warns once, and maps
onto the new arguments. Removal is a later release. No existing user script
should break on upgrade.

## D6 — #148, diagnostics

**Split it, on this principle:** sensitivity to the *estimator's* own choices
belongs to toxval; sensitivity to what the *fit* supplies belongs here.

- **toxval** — how *NSEC* responds to `sig_val`, to the reference definition and
  to resolution. Not Bayesian-specific: it applies equally to `nsec.drc` and
  `nsec.brmsfit`, which is the point of testing it there.
- **bayesnec** — diagnostics on whether the fit supports a stable control
  estimate: posterior spread at the control, prior sensitivity, and the
  dispersion assumption.

The dispersion half already has a tool. On the `example1` simulation, `nsec`
moved from 0.93 [0.43, 1.32] to 1.09 [0.50, 1.53] under `disp("power")` while
`ecx` tightened — the estimator was unchanged, the fit was not. `disp()` is
therefore a *NSEC*-stability diagnostic, and that is worth saying explicitly.

**#148 stays open** as the bayesnec half, rescoped. It is **not** in the
unattended queue — it needs a specific list of diagnostics first.

## D7 — Sessions

**One session, sequential**, working Tier 1 of `01_work_queue.md` (deleted; `git show 023e6806:notes/implementation/01_work_queue.md`) top to bottom
in a single worktree.

## D10 — Sequencing against the toxval migration

Superseded by D46 (2026-10-30), which abandons the migration. D11 had already
replaced step 3.

The queue is split so that **no Tier 1 item edits a file the migration moves.**
That was checked, not assumed: the migration deletes `R/ecx.R` and `R/nsec.R`
from `bayesnec` and relocates `predict.bayesnecfit` / `predict.bayesmanecfit`,
and #120, #93, #160 and #161 all touch that territory. They are Tier 2.

#180 was checked in the same pass and **is** clear: `pred_vals$posterior` is
written at `R/expand_classes.R:78` and read at exactly one place,
`R/helpers.R:105`, in the model-averaging path. `predict()` does not read it,
plotting uses the `pred_vals$data` summary, and toxval does not touch it.

The order overall:

1. **Tier 1**, unattended, `bayesnec` only.
2. **toxval Phase 1** — the dependency untangle. *Attended*: it spans two repos,
   needs a `Remotes:` entry in the interim, and carries the ordering constraint
   in D8.
3. **toxval bug fixes** — #195, #196, #166, #39, #44.
4. **Tier 2** in `bayesnec`, once the boundary is stable.
5. **#190**, the full precompile, last.

The bugs do not have to be fixed before `bayesnec` work proceeds. What has to
come first is the *structural* move, because it relocates files. That is the
whole reason for the split.

## D8 — Repository scope

**The unattended run is `bayesnec` only.** toxval is a separate session with a
separate queue, and it is *not* runnable concurrently:

`bayesnec` cannot declare `Imports: toxval` until a toxval carrying the new API
is installable, or bayesnec's R CMD check fails on a function that does not
exist yet. toxval's Phase 1 must land and be installable first; in the interim
bayesnec would need a `Remotes:` entry. That ordering is a hard constraint, not
a preference.

D46 (2026-10-30) makes the paragraph above moot: `bayesnec` does not import
`toxval`.

## D9 — #141, `get_priors()`

**Both entry points, one function.**

- given a **fit**, return the priors that fit actually used, including any the
  user overrode — so `bnec(..., prior = get_priors(fit))` reproduces the model;
- given a **formula and data**, return the priors `bayesnec` would generate,
  without fitting anything — so a user can inspect and edit them before their
  first run.

Return a `brmsprior` for a single model and a named list of `brmsprior` objects
for a model set, in both cases directly usable as the `prior =` argument.
Document that the two entry points answer different questions and can disagree
once a user has overridden a prior.

## D11 — The estimator fixes are made in `bayesnec`, and the migration is deferred

D46 (2026-10-30) replaces this entry's statement that the estimators still
migrate to `toxval`: they stay in `bayesnec`. It also narrows the obligation at
the end of this entry to changes that alter a returned value.

RF, 2026-09-06. **This supersedes D10's step 3.** `ecx()`, `nsec()` and
`ecnsec()` still migrate to `toxval`, and #255 remains the tracker, but the
migration is not run in this pass and it no longer defers a fix to an estimator.
#195, #196, #160, #161 and #206 were tier B of the deleted `01_work_queue.md`.

**What changed.** D10 was written when the migration was the next structural
piece of work. It has not started: toxval#39 is open with no commits against it,
and its own prerequisite toxval#45, CRAN readiness, is also open. Meanwhile a
training course is to be written against `dev` within days, so the estimators are
about to be taught from.

**Why fixing here is not work discarded.** The migration relocates files. A
corrected `R/ecx.R` relocates exactly as an uncorrected one does, and the
correction is then in toxval's history rather than being re-derived there. What
the deferral was avoiding is editing a file that is about to be deleted; what it
was producing instead is a known-wrong result shipped for as long as the
migration takes.

**The measurement that settled it.** `example1.Rmd.orig:253` fits
`resp ~ crf(log(raw_x + 1), model = "nec4param")` and `:109` calls `ecx()` on
that fit. #196's back-transform substitutes into the first argument slot of the
parsed call, so the inverse applied is `log(raw_x)` and the `+ 1` is discarded.
The package's introductory vignette therefore reports an ECx computed from a
back-transform that drops a term. `example1` is the only vignette using an inline
transformation with arithmetic; `example6` uses a pre-computed `log_dose` column.

**What D10 keeps.** Its ordering constraint on the structural move stands, and
D8's constraint that `bayesnec` cannot declare `Imports: toxval` before toxval is
installable is unchanged. Only the position of the bug fixes changes.

**The obligation this creates.** Each tier B fix is recorded on the matching
toxval issue as it lands — #196 to toxval#19, #195 to toxval#8 and toxval#12, #39
to toxval#40 — so the migration re-lands the corrected version rather than the
one toxval forked.

## D12 — All three vignettes are finalised, and #228 goes last

RF, 2026-09-06. **This supersedes the 2026-09-03 decision to keep the vignette
pull requests open until the software stabilised.** The training course teaches
from the vignettes, so they are a deliverable of this run rather than an
instrument of it.

The ordering is by what blocks each one, not by issue number:

1. **PR #243**, example7 — reported mergeable; what remains is verification.
2. **PR #238**, example9 — a full review is on the PR, unactioned. Two of its
   errors of fact expired when #260 merged and must be re-checked before the
   review is applied.
3. **PR #228**, the grouping vignette — blocked on a scientific question about
   family choice and on 2000/2000 divergences under `ogl()` for the binomial
   families.

**#228's blocker is raised as its own issue** rather than held on the PR, because
it is material to #250's claim that group-level terms work for bounded families
generally, and that claim outlives this vignette. **Take #257 first**: applying a
group-level deviation on a scale where the mean cannot leave its support is the
one candidate explanation not yet refuted, and it would produce this signature on
a binomial response near the ceiling.

## D13 — The precompile runs once, after the vignettes

RF, 2026-09-06. #190 and #248 are tier E, and they run after tier D rather than
before a CRAN submission. The trigger changed: the rendered vignettes have to be
current because the training course reads them, not because a submission is due.

One ordering constraint follows from D11. B1 changes the ECx values reported in
`example1`, so `example1` cannot be re-rendered before B1 lands or it is rendered
twice.

## D14 — The run is autonomous and stacked

RF, 2026-09-06. `00_protocol.md` stands unchanged: one worktree, one branch per
issue cut from the previous issue's branch, each PR targeting the branch below
it, and RF reviews and merges down the stack. Parallel worktrees were considered
and rejected for the reason already recorded — tier B's five items are all in
`R/ecx.R`, `R/nsec.R` and the plotting path, so a fan-out would produce mutually
conflicting pull requests.

## D15 — The ECx reference, and the `type` vocabulary in `bayesnec`

RF, 2026-09-06. Eight rulings, taken together because they are one definition.
They align `bayesnec` with toxval T8, T9 and T10, which are stated in full in
`/mnt/c/Rworking/toxval/REFACTOR-claude.md` §3.9 and §3.10 and summarised in
that repository's `notes/implementation/02_decisions.md`.

**The governing ruling.** *Any ECx value is measured relative to the control
predicted mean, taken as the predicted response at the lowest concentration in
the supplied predictor.* `bnec()` fits decreasing curves only, so the increasing
forms in toxval T9 do not arise here; hormesis remains in scope and is the case
the ruling decides.

**What the code does now, and why that is the defect.** `ecx_x_absolute()`
(`R/ecx.R:331`) uses `max(y_d)` as the reference and `ecx_x_relative()`
(`R/ecx.R:319`) uses `max(y_d)` as the top of the span. For a monotonic
decreasing curve the maximum of the predicted curve is the control, so the two
agree. For a hormetic curve the maximum is the peak at the *NEC*, so every
reported ECx is measured from the peak rather than from the control. That is the
behaviour `hormesis_def = "max"` describes, applied unconditionally and without
the `modify_posterior()` call that would have implemented the alternative.
`nsec()` is anchored on the control already (`R/nsec.R:155`,
`quantile(p_samples[, 1], sig_val)`) except for a live `hormesis_def == "max"`
branch at `:167`. The two estimators therefore disagree on hormetic curves, which
is the inconsistency the ruling removes.

| | ruling |
|---|---|
| 1 | **Four `type` values, matching toxval T9.** `absolute` (default), control → 0; `relative`, control → the equation's theoretical asymptote; `range`, control → the lowest response the curve predicts over the predictor range; `direct`, a supplied response value. `range` is what `relative` computes today |
| 2 | **The control is read at the lowest observed predictor value**, not at the lowest point of the prediction grid. Supplying `x_range` therefore does not change any reported estimate |
| 3 | **A target the curve never reaches within the predictor range returns `NA` with a warning.** Today the nearest grid point is returned, which for a curve that never declines to the target can report the control concentration itself as the ECx |
| 4 | **`hormesis_def` is removed** from `ecx()`, `nsec()` and `ecnsec()`, as in toxval T10. Its `ecx()` consumer is already commented out and it selects nothing once the control is the reference |
| 5 | **`ecnsec` follows toxval T8**: it inverts the `ecx` reference construction under the same `type` and defaults to `absolute`. One formula replaces the three that stand in `R/nsec.R:157`, `R/nsec.R:363` and `R/ecnsec.R:131` |
| 6 | **`relative` is refused where the bound is infinite** — an equation with no `bot` fitted with a family that has no lower bound. Error for a single fit; drop with a warning, name the equations and renormalise the weights for a model-averaged one |
| 7 | **`absolute` uses 0 on an unbounded family deliberately**, following OECD TG 201, so the `gaussian`-without-`bot` refusal at `R/ecx.R:161` is removed and `ecx_val` stays uncapped |
| 8 | **`type = "relative"` warns when supplied explicitly**, naming `range`, because its meaning changes and 2.1.3 is released. A plain `warning()` rather than `lifecycle::deprecate_warn()`, so no dependency is added |

**Consequences to state in `NEWS.md` rather than let arrive as side effects.**
Every ECx from a hormesis equation changes. Every `ecnsec` changes and generally
becomes smaller. `type = "relative"` returns a different quantity. `NA` appears
in results that previously always returned a number. `example1` reports ECx
values computed through the #196 back-transform and changes for that reason as
well.

**Recorded on the matching toxval issues as each lands**, per D11: #196 to
toxval#19, #195 to toxval#8 and toxval#12, #39 to toxval#40, and the `ecnsec`
alignment to toxval#49.

## D16 — Three further rulings taken with D15

RF, 2026-09-06.

**#206 — the `gaussian` exclusion is removed entirely.** The six zero-bounded
equations become available under `gaussian()` with an identity link, which is the
curve shape OECD TG 201 and Ritz, Gerhard & Streibig (2026) both recommend for
algal growth-rate data. The issue measures that they fit cleanly and that model
weights reject them when wrong. The separate `log`/`logit` link exclusion at
`R/check_models.R:20` is untouched — it is reachable and it is correct.

**#273 — `gamma(5, 4/m)`, chosen on consistency rather than on fits.** RF,
2026-09-07, superseding the instruction to choose on a measurement. The three
entries of `x_prs` are selected on the predictor's distribution, and two of them
place their maximum density at a central measure of it: `beta(2, 2)` at the
centre of the unit interval, `normal(median(x), ...)` at the median. The gamma
entry should therefore peak at *m*, which `rate = 4/m` gives and `rate = 2/m`
does not. It is also the only one of the three that did not do what `?bnec` and
`vignette("example3")` describe.

`gamma(2, 2/m)` was considered and rejected: its *mean* is *m* but its maximum
density is at *m*/2, so it matches neither the documentation nor the convention
the other two entries follow, both of which are specified by where the density
peaks rather than by where its mean falls.

**Refits were run and are not the basis of the decision.** They measured a
bias-variance trade-off with no clear winner, which is not what settles a
question about whether a default is internally consistent, and they have been
removed from the record so that a later reader does not treat them as the
argument. The one quantitative statement that remains is arithmetic rather than
empirical: `(5 - 1) / (2/m)` equals `max(x)` exactly on a series spaced evenly
from zero, so the old prior's mode sat on its own truncation bound.

One thing the episode is worth keeping: `x_prs`'s entries are labelled with
family names but are indexed on the \emph{predictor}'s distribution, so the
`Gamma` entry is the one any non-negative predictor takes whatever the response
family is. That is easy to read the other way round and now has its own test.

**#93 — the two remaining response corrections message once and are recorded on
the fit.** Once per `bnec()` call rather than once per model, stating what was
substituted and how many rows, and stored on the fitted object so a user
comparing `bayesnec` against another engine can recover what was altered. The
`bnec()`-not-`check_data()` placement rule in `R/bnec.R` applies.

## D17 — The NSEC of a draw at or below the reference at the control

RF via Claude, 2026-09-12, on #325. Corrects D15 ruling 3 where it reaches the
NSEC, and leaves it standing for the ECx.

RF amended ruling 1 on 2026-10-29. It now takes a later decreasing crossing
when one exists. With no such crossing, a draw past the reference at control
is censored above the prediction range if its first meaningful response change
goes away from the effect and a later grid value lies on the no-effect side.
Otherwise it takes the control concentration. A meaningful change exceeds
`1e-8` times the largest absolute response in the draw. This adopts toxval T21
as amended on #74; the original reasoning and measurements below remain the
record of the earlier rule. The amendment also applies when `expand_nec()`
computes a fitted object's stored NSEC. The `brmsfit` method now summarises
the censored draws through the same order-statistic rule as `bayesnecfit`;
previously it stopped when any such draw was missing.

**The ruling as taken.** "A target the curve never reaches within the predictor
range returns `NA` with a warning. Today the nearest grid point is returned,
which for a curve that never declines to the target can report the control
concentration itself as the ECx."

**One of the three statements in that rationale is wrong.** Measured on
`x = seq(0, 10, length.out = 11)` and `y = 10 - x`: for a target below the whole
curve, which is the case a curve that never declines to the target presents,
`which.min(abs(y - target))` returns the *highest* concentration, not the
control. The nearest grid point is the control only where the target lies
*above* the curve at the first grid point. For an ECx that requires
`type = "direct"` with a supplied target above the control, since every other
type derives the target from the draw's own control. For an NSEC it is the lower
`sig_val` tail of the control posterior, and there the control is the correct
answer rather than a defect.

**Why it is the correct answer.** The NSEC reference is the `sig_val` quantile of
the control posterior, so `sig_val` of the draws have a control at or below it by
construction of the quantile, and each of those reaches the reference at the
control itself. Fisher and Fox (2023) obtain every draw's NSEC by backward
interpolation, solving the inverse of the fitted equation analytically, with no
crossing search and no exclusion step. Their printed code,
`(-log(p/b0)/b1)^(1/b2)`, does not itself return zero for such a draw: the base
is negative where `b0 < p` and a fractional exponent of it is `NaN` in R, exactly
zero arising only at `b0 == p`. What the paper *reports* for those draws is zero,
and the text says so twice: at p. 2026 that the lower bound of the credible
interval
"will be 0 for any significance level greater than the 0.025 quantile", and in
the discussion that such an outcome "potentially validly reflects the underlying
fact that the confidence bounds of a true no-effect value may in fact contain 0
because, for smooth curves, a decline in the response may occur at the lowest
concentration". Their Table 3 reports it: 10.5 (6.15–13.6) at 0.01, and 8.78
(0–12.1), 7.84 (0–11.5) and 6.51 (0–10.7) at 0.05, 0.10 and 0.20.

**What `bayesnec` reads as zero concentration.** The lowest observed value of the
predictor named in `crf()`. The package already treats it as the control —
`control_posterior()`, `R/bnec.R:23` and the `top` prior rule at
`R/define_prior.R:374` — and a design that adds a small value to a zero control
so the predictor can be modelled on a log scale needs no separate case, because
that value is the control.

**The rulings.**

| | ruling |
|---|---|
| 1 | A draw whose **control** is at or below the reference returns the control concentration. The test is on the control posterior, the same vector `reference` is a quantile of, not on the curve at the first grid point: `sig_val` of the draws satisfy it by construction, and the value is then independent of `x_range` as D15 ruling 2 requires. A draw whose control is above the reference but whose curve is already below it where a supplied `x_range` begins reached the reference below the range asked for; that is not identified within the range, so it is `NA` and is reported with the draws that never reach the reference. The first implementation tested the curve at the first grid point instead, which on `nsec(ecx4param, x_range = c(1, 3))` reported the control --- a concentration below the whole grid --- for 65 of 100 draws, 64 of them not in the `sig_val` tail, with no warning |
| 1a | `crossing_x()` takes an `x_start` argument for the same case, defaulting to `NA_real_` so that the ECx callers are unchanged. `nsec.drc()` uses it, having no per-draw control posterior to test |
| 2 | Those draws are not reported. They are `sig_val` of the draws of every fit by construction, so a message about them restates the definition of the quantile |
| 3 | `NA` and the warning are kept for a draw whose curve does not reach the reference at any tested concentration, and the wording is theirs alone. This is a departure from Fisher and Fox (2023), whose analytic inversion is unbounded above and returns an extrapolated concentration; declining to extrapolate is a package decision and is documented as one |
| 4 | The NSEC crossing is sought from the control upward, because the reference is defined there. The control is made the first point of the searched grid, the control posterior supplying the predictions at it, rather than the points below it being dropped: dropping them starts the search one grid step above the control and loses any draw crossing in between, which on `nsec(ecx4param, sig_val = 0.05, x_range = c(0, 100))` was 11 of 100 draws whose estimate over the observed range is 0.064 to 0.484, the first searched point being 0.503. A crossing *below* the control is not sought at all: it would be read off an extrapolation into concentrations the design did not cover. Together these make the estimate independent of what `x_range` adds below the data, which is ruling 2 of D15. Where a grid holds no concentration above the control --- an `x_range` at or below the lowest observed value, or `resolution = 1` --- the call is refused by name rather than returning a vector of `NA` under a warning that names the wrong cause. `crossing_x()` also guards a series shorter than two, which `modelbased::zero_crossings()` stops on with "`lower` is not smaller than `upper`" |
| 4a | The two classes of `NA` are reported separately. A draw that reached the reference below a supplied `x_range` is not a draw whose curve never reaches it, and one message for both states of each the thing that is true of the other --- which is the defect #325 was opened for. `nsec_from_posterior()` returns the count as an attribute and the callers word the two warnings |
| 4b | `bnec()`, `amend()` and `update.bnecfit()` refuse a `resolution` below 2, before any fitting. It is a property of the call rather than of any one model, and reaching it from `expand_nec()` means reaching it after every model in the set has compiled and sampled --- the placement rule §11 records for `check_data()`. `check_args_newdata()` is the wrong place: `resolution = 1` is a valid request of `bnec_newdata()`, which `test-bayesmanec_methods.R` uses to pin a prediction shape |
| 5 | `hurdle_control_x()` is removed. `control_x()` resolves a hurdle fit to its survival component and returns the same value |
| 6 | The value is the lowest *observed* concentration, which is where this departs from the paper at the lower end as ruling 3 departs from it at the upper. Fisher and Fox (2023) report zero, extrapolating from `b0` to zero concentration; `bayesnec` reports the control, 0.0323 on `nec_data`. The two agree where the design's control is a true zero and the predictor is untransformed, and a reader checking against Table 3 will otherwise see a small positive bound where the paper reports 0. Documented in `?nsec` |
| 7 | A curve that has already reached its target where the grid begins takes `x_start`. Where it is hormetic the first sign change is on the rising limb --- the concentration at which the response reaches the target on the way up --- which estimates nothing; where it is not, the nearest grid point was the lowest concentration. For an NSEC the draw is at or below the reference at the control and the control is its estimate. For an ECx three routes reach the case, all degenerate, and each returns `NA`: `type = "direct"` with a supplied target above the curve at the control; `type = "range"` where the curve's lowest predicted response is at the control, which makes the target equal to it exactly; and `type = "relative"` on a hormetic equation for a draw whose `bot` exceeds its control. `type = "absolute"`, the default, cannot reach it |

**What was measured, and on what.** `cache/logworkflow/fit_log_regularizing.rds`
--- a local cache, not in the repository, so these numbers cannot be re-run from
the record alone --- the `example9` workflow fit,
`suc | trials(tot) ~ crf(log(dose_adj), model = "decline")`, 8000 draws. Of the
draws `crossing_x()` discarded, every one reached
the reference and none failed to: 80 of 80 on `ecxll3`, `ecxwb1` and
`ecx4param`, 79 of 79 on `nec3param`. The count is `sig_val × n_draws` at each of
0.01, 0.05, 0.10 and 0.20, and the reported 2.5% bound was 0.983, 0.883, 0.829
and 0.761 where the control is 0.005. Master's estimator, applied to the same
posterior, places exactly `sig_val × n_draws` draws at the control, discards
none, and reproduces the structure of Table 3, so the defect was introduced in
this development cycle and never released; it entered in PR #281 at `ce2aa236`
and `027b9f9d`.

**Not decided here.** Whether a draw that never reaches the reference should
instead return the highest tested concentration, making the estimate a lower
bound in the conventional "greater than the highest concentration tested" sense,
and whether a summary should be reported at all when most draws are in that
class — `quantile(..., na.rm = TRUE)` currently reports a value computed from
whichever draws crossed. No fit in which the class is non-empty over the full
tested range has been measured; the only demonstration was obtained by
truncating a prediction grid, which is not a design that would have been fitted.
RF, 2026-09-12: a real example is needed before deciding.

---

# The backlog run

Answers given by RF on 2026-09-26 on the plan in
`notes/tasks/backlog-run-human.md` (deleted; `git show 9bca4808:notes/tasks/backlog-run-human.md`). The evidence and alternatives for each are in
`git show 9895f097:notes/tasks/backlog-run-claude.md` §5, under the question number given, and each
ruling is also posted as a comment headed "Decision" on its issue.

## D18 — The run merges into `predev` in order

Every pull request targets `predev` and is merged by the run once every check
has passed; branches are cut from the tip of `predev` and do not stack. This
replaces D1 and D14 for this run. RF reviews `predev` as a whole before it
reaches `dev`, which is expected to become the 3.0 release.

`DESCRIPTION` `Version` is bumped in item 1, and afterwards only by an item that
changes what a fit produces. A per-pull-request bump was judged excessive for
bug fixes to code that has never been released.

Items 13 and 14 wait for PR #402, but not indefinitely: if it has not merged when
item 12 is finished, they are done on `predev` and PR #402 takes them in when it
is next brought up to date.

The run ends by submitting a precompile of the vignettes to the AIMS HPC before
RF's VPN connection closes, near 18:00 AEST on 2026-09-27, after RF renewed it at
19:50 AEST on 2026-09-26.

## D19 — #120 and #44 are in the run (Q1)

Both are taken in `bayesnec` rather than deferred to the toxval migration, on
D11's reasoning, and each is recorded on its toxval issue when it lands. #120
follows D5.

## D20 — The combined hurdle bound (Q3, #415)

The existing one-sided censoring record: a combined draw whose minimum is not
identified is marked censored above the smaller of the two components' limits.

## D21 — A missing component in an average (Q4, #403)

Propagated through the censoring record: the averaged draw is marked censored in
the direction of its censored component and summarised as a bound. A zero
component is treated as censored below at the grid's lower limit; an all-missing
input returns `NA`, marked censored.

## D22 — Censoring in group tables and comparisons (Q5, Q6, #404)

Group and joint tables carry the mark as a column. A comparison over censored
draws reports `prob_diff` as a lower and an upper probability with each
component's censored fraction, and does not refuse.

## D23 — The scale of a returned estimate (Q8, #299)

Option 3: a message once per call where the predictor is transformed inline and
no `xform` is supplied. Option 1, the recorded scale as the default, is left to
the 3.0 release.

## D24 — Measuring `example8` (Q9, #413)

A minimum-version check in `vignettes/fit_store.R` and documentation. The store
is refitted on the HPC within the run, once PR #402 has merged.

## D25 — The exceedance interface (Q12, #44)

A new exported function, `exceedance()`, returning a probability with its lower
and upper bound; a threshold beyond the prediction range is reported as an
interval.

## D26 — The extent of #418 (Q13)

One data seed and the gaussian family first.

## D27 — #27 stays open (Q2)

Not closed. An investigation fits a truncated gaussian to the `nassarius` growth
data and drafts the issue body, including a hurdle version if the growth-only
result shows value. Not part of the run; its implementation needs RF's
decisions.

## D28 — The hurdle ECx grid (Q7, #412)

Superseded by D44.

Growth's estimates are read from growth's own observed range; survival's and the
combined estimates from the survival range; `summary()` and the bare estimators
alike. RF first accepted a recommendation that read the combined estimate on the
intersection of the two grids; it conflicted with the design of
`hurdle_component_preds()`, which reads the combined endpoint on the survival
range because growth has no data above the last concentration with survivors,
and was replaced.

## D29 — `disp()` in both hurdle routes (Q10, #410)

The dispersion is modelled, not refused. In `bnec_hurdle()` a `disp()` term
stays on the growth formula and is removed from the survival formula. The joint
families `hurdle_gamma`, `hurdle_negbinomial` and `zero_inflated_beta` accept
`disp()` on the dispersion parameter of their positive block, written in that
block's component mean; `hurdle_poisson` keeps refusing. `bnec_joint()` includes
the growth block's term in the joint model.

## D30 — Responses at a bound (Q11, #400)

Refused by name through `bnec()` and `get_priors()`. `bnec_group()` refuses the
whole call where any one level has every observation at a bound, naming the
level. `beta` at 1 is refused rather than shifted to 0.999. The constant equation
RF proposed as an alternative is #419.

## D31 — The constant equation (Q14, #419)

Named `ecxflat`, following the prefix convention of `?bnec`. Available by name in
this run and in no group; it joins `all`, `ecx` and `decline` at the 3.0 release.
A response with no variation, fitted with any model set, is fitted with
`ecxflat` alone with a message, which replaces D30's refusal on the fitting
routes once it lands. The two checks in `R/nec.R` that read the `"ecx"` substring
are changed to test for a `nec` parameter.

---

# The second backlog run

Answers given by RF on 2026-09-28 for the issues filed during the first run.
The procedure is unchanged (`00_protocol.md`); the queue was the "Second run"
section of the deleted `01_work_queue.md` (`023e6806`).

## D32 — `update()` never infers a family (#435)

`update(newdata = )` keeps the fitted family, changes it only when the caller
passes `family =`, and checks the new data against that family's requirements.
It no longer re-derives a family from the new data or compares one against the
fit. RF: "why does update change anything about a family?"

## D33 — `ecnsec()` beyond the prediction range (#437)

Refused with a message naming the range, as #430 does for hurdle growth. On a
hurdle fit, `xform` is changed to apply to `nsec` rather than to the returned
percentage, with a deprecation warning for one release.

## D34 — `crf(-x)` (#438)

Refused, with a message suggesting `crf(I(-x))`.

## D35 — `zero_inflated_beta` at a bound (#441)

A response of 1 throughout is fitted with `ecxflat` alone, as D31 does for the
other bounded families; a response of 0 throughout is refused.

## D36 — `disp(~z)` on a column other than the predictor (#443)

The original ruling refused the term before fitting. RF superseded that
ruling on 2026-10-20 in [issue #443](https://github.com/open-AIMS/bayesnec/issues/443#issuecomment-6285103724),
with a [family-specific qualification](https://github.com/open-AIMS/bayesnec/issues/443#issuecomment-6285491821).

The term is allowed where the reported mean is independent of dispersion.
Generated grids hold each non-predictor column at its first factor level or
numeric median when reading the mean curve and its estimates. For predicted
readings, `posterior_predict()` and `predict()` replace marked placeholders
with values sampled from the fitted rows, once per draw with equal row
probabilities. Supplied `newdata` is used as given and is refused if it lacks
a required column. Predictions over the observed rows, including
`check_fit_combined()`, use each row's recorded covariates.

A term naming a non-predictor column is refused for a `negbinomial` growth
component of `bnec_hurdle()` and for the joint `hurdle_negbinomial` family:
their reported means depend on the shape of the zero-truncated counts.
This restriction does not refuse every `disp()` term on those routes; D39
and [PR #482](https://github.com/open-AIMS/bayesnec/pull/482) cover the permitted
forms. [PR #474](https://github.com/open-AIMS/bayesnec/pull/474) implemented
the grid and prediction rules. The public description is in
[`?bayesnecformula`](../../man/bayesnecformula.Rd).

## D37 — Divergent transitions in `summary()` (#447)

The count is always reported, and flagged at the cutoff of 10 that
`check_sampling()` uses.

## D38 — #402 is taken over by the run

RF, 2026-09-28: the run merges `predev` into PR #402's branch, resolves the
conflicts, takes in the changes listed in the `[claude]` comment on it, fixes
its plan document and body, and merges it once green.

## D39 — `disp()` on `hurdle_negbinomial` (#410)

RF, 2026-09-28: accepted. The dispersion sub-model is read at `mu = bot` for a
variance function of the mean, and a relative ECx or NSEC under `disp(~x)` is
refused.

## D40 — The joint refit across factor levels (#448)

RF, 2026-09-28: each level's estimates are read over that level's own
concentration range, and a joint refit raises `adapt_delta` to 0.99 by default.
The two untested cases are tested. After PR #402.

## D41 — The recorded scale by default (#299)

RF, 2026-09-28: for the 3.0 release, the estimators default to the recorded
scale for a fit with an inline-transformed predictor: the exact inverse where
one is known, numeric inversion on the prediction grid otherwise.

#27 was closed by RF on 2026-09-28.

## D42 — The flatness report and the declared prior (#449, #450, #451)

RF, 2026-09-28: no addition to `?bnec` for the wide last step; `MASS` not added;
the declared gamma-branch `bot` prior fixed to shape 2 with its 97.5th percentile
at the endpoint mean. The advice in an already-declared fit is fixed.

## D43 — The 3.0 changes go into `predev` now

RF, 2026-09-28: "we want 3.0 to be released as complete as possible". Because
`predev` becomes 3.0, the changes decided for that release are made in this run:
D41 (#299, the recorded scale by default) and D31's second part (`ecxflat`
joins `all`, `ecx` and `decline`). Both change published numbers, so the
vignettes are precompiled again after them, and the `example8` fit store is
refitted after the `ecxflat` change, since the store's units follow the model set.

## D44 — The growth range of a hurdle fit (#412)

RF, 2026-09-29, superseding D28: every hurdle estimate, growth included, is read
over the whole concentration series, and `bnec_hurdle()` predicts the growth
component over it.
D28 read growth's estimates over the concentrations at which something survived,
on a recommendation that called an estimate above the last survivor
extrapolated. Those concentrations were tested, so such an estimate lies inside
the tested range. The option list for D28 also left out reading every estimate
over the whole series, which is what a bare `ecx()` did before #412. With both
components on one range the combined threshold is never read across unequal
bounds, so #421 does not arise for a fit made after D44; a fit made before it
keeps its growth grid until refitted.

## D45 — The removal of `average_estimates()` (#403)

RF, 2026-09-29: `average_estimates()` is removed rather than fixed. Nothing in the
package calls it and no vignette uses it. D21 had ruled that a missing component
enters the average as a censored value; implementing that needs a bound for
each averaged draw, which no summary in the package represents, and D44 left
this function as the only place that would need it. Removal is a breaking change
for the 3.0 release. `gm_mean()`, used only by it, is removed with it.

## D46 — Retention of the estimators in `bayesnec` (#255)

RF, 2026-10-30: `ecx()`, `nsec()` and `ecnsec()` stay in `bayesnec`, and
`bayesnec` does not import `toxval`. #255 is closed as superseded. Under toxval
decision T35 (toxval#68), `toxval` contains the `toxval_predict()` methods for
`bayesnec` fits and lists `bayesnec` under `Suggests`, so the dependency
reversal #255 tracked is no longer needed. This replaces D10, the
`Imports: toxval` constraint in D8, and D11's statement that the estimators
still migrate.

`predev` was compared with toxval's open branches on 2026-10-29. Under equivalent
calls the two packages return the same estimates: after #527 adopted toxval's
amended NSEC rule and its 500-point grid, paired NSEC draws agreed on a
model-averaged fixture and on a heavily censored `brmsfit`. The comparison
covers `bayesnecfit`, `bayesmanecfit` and the `brmsfit` method of `nsec()`, and
not the `drc` method. Both
packages export `ecx()` and `nsec()`, and the one attached last masks the other
without a warning. The detail is on #255.

RF, 2026-10-30, with the scope narrowed by RF on 2026-10-31, so that the two
packages do not drift: a change that edits `ecx()`, `nsec()`, `nec()` or
`ecnsec()`, or an internal function they call, and that changes a value they
return for the same fitted object, is compared with `toxval` under matching options before it
merges. The result, and whether `toxval` is to follow, is recorded on a
`toxval` issue. No other change is compared. A change to fitting, priors or
model weights alters the fitted object, from which `toxval` also computes its
estimates, and a new message or refusal changes no returned value. This
replaces D11's rule that every fix is recorded.

## D47 — The release is 3.0.0 (#582)

RF, 2026-11-12: `predev` is released as 3.0.0, not 2.2.0, because the change
since 2.1.3.1 includes breaking changes (D45, the removal of `nsec()` for
`brmsfit` and `drc` objects, and changed estimates for the same call). The
version is raised in the release-render step, before the pull request from
`predev` into `dev`.

## D48 — A joint refit has the methods of an ordinary fit

RF, 2026-11-13: every method an ordinary `bayesnecfit` has is given to a
`bayesnecjointfit`, reversing a ruling made during the release review that
inherited methods would refuse a joint refit. The methods reuse the per-level
view through which the estimators already read a joint refit. A generic that
cannot apply to one brmsfit with several levels refuses with its reason.

## D49 — Four vignettes ship with the package

RF, 2026-11-13: `example1`, `example2`, `example2b` and `example3` ship as
vignettes, because they are the closest to true vignettes. `example4` to
`example10` become pkgdown articles, which the website builds and the package
tarball does not contain. This brings the tarball within CRAN's 5 MB guidance.
The shipped vignettes and help pages link to the articles by their website
address, which resolves only once the 3.0.0 site is published, so the CRAN
submission follows the site's deployment.

## D50 — Hurdle, grouped and joint fitting stay separate functions

RF, 2026-11-13: `bnec_hurdle()`, `bnec_group()` and `bnec_joint()` stay
separate exported functions rather than becoming arguments of `bnec()`. Making
them arguments would be a cleaner design, but it would make `?bnec`, already
long, harder to read, and in 3.0.0 it would require refitting the `example8`
fit store, whose units are keyed on the fitting call.

## D51 — Every fit class has its own method or a clear refusal

RF, 2026-11-13: for every exported generic, each fit class has a method written
for it or a refusal that names the class, so that no class reaches a parent
method by accident. The `bnecfit` methods of `c()`, `+` and `update()` refuse a
class they were not written for, and the work is done by shared internal
functions that the ordinary, model-set and hurdle classes call. A grouped fit
has the methods of an ordinary fit, each delegating to the fit of the level it
names: `update()` refits every level, and `c()` and `+` combine two grouped
fits of the same data and levels into a model set at each level. The internal
view of one level of a joint refit exposes only the estimators. Estimates
returned by `ecx()`, `nsec()`, `nec()` and `ecnsec()` do not change.

## D52 — A censored posterior draw is returned as an infinite value

RF, 2026-11-13: with `posterior = TRUE`, `ecx()`, `nsec()`, `nec()` and
`ecnsec()` return a draw censored above the search range as `Inf` and one
censored below it as `-Inf`, in place of `NA`, keeping `attr(, "censored")`.
An infinite draw keeps its rank, so `quantile()` and `sort()` treat it
correctly without special handling, whereas an `NA` invites `na.rm = TRUE`,
which drops the censored draws and biases the estimate low. `toxval` already
returns an unresolved draw as `Inf`. Summaries and comparisons, which read the
censoring record, return the same values as before.

A curve-read NSEC draw stored in a fit's `ne_posterior` or `w_ne_posterior`
takes the same `±Inf` form (2026-11-20). A sampled NEC draw outside the search
range keeps its sampled value in the stored posterior, marked by the record,
because the `extrapolate` release and the prior-bound note read it there; the
estimators still return it as `±Inf`. A fit read at observed levels is the
exception: its stored posterior is pooled from `nec()` output, so a censored
draw is stored as `±Inf`. An object saved with `NA` plus a record is
read by the record and returns the same results as one saved with `±Inf`.

## The scale selected for `xform` (D53)

RF, 2026-12-01: `xform = identity` keeps the recorded concentration returned
by default. For any other function, `x_scale` selects the estimate's scale,
then `xform` is applied to that estimate. An inline transformation in `crf()`
has already been inverted when the selected scale is recorded, so a function
passed with the default `x_scale = "recorded"` gives a warning naming that
inverse and suggesting `x_scale = "fitted"` for a function intended for the
fitted scale. The call is allowed because the inverse may be close but not
exact, and a user may intend to transform the recorded concentration.
