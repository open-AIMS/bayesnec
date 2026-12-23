# Specification for the merger of the fitting functions into bnec()

Companion to `single-fitting-function-human.md`, which states the decisions for
RF. This file is for the session that implements them. Base: `origin/predev` at
`424c89fc`. Branch `issue-693-single-fitting-function`, worktree
`/mnt/c/Rworking/bayesnec-693`. Pull request into `predev`.

## The rulings

RF agreed these on 22 December 2026, on #693.

1. `bnec()` is the only function that fits a model from a formula and data.
   `bnec_hurdle()` and `bnec_group()` are removed from the exports. They were
   never on CRAN (`master` 2.1.3.1 exports neither), so no deprecation stub is
   kept.
2. `crf(x, model, survival = NULL, by = NULL)`. `by` names a factor column and
   declares a curve per level, with its own value of every curve parameter, in
   one model: the meaning of `by` in `mgcv::s()` and `brms::gr()`.
3. `bnec(..., factorise = FALSE)` is a new formal argument of `bnec()`, placed
   immediately before `...`.
   - With `by`: `factorise = TRUE` fits each level separately, which is today's
     `bnec_group()`. With a two-block family, each level is a joint two-block
     fit, which is today's `bnec_group(family = <two-block>)`.
   - Without `by`, with a two-block family (`hurdle_gamma`,
     `zero_inflated_beta`, `hurdle_poisson`, `hurdle_negbinomial`):
     `factorise = TRUE` fits growth and survival separately, which is today's
     `bnec_hurdle()`.
   - Without `by` and with no family: `factorise = TRUE` chooses the two-block
     family from the positive responses, mapping today's `bnec_hurdle()` choice
     of growth family: `Gamma` → `hurdle_gamma`, `Beta` → `zero_inflated_beta`,
     `poisson` → `hurdle_poisson`.
4. `by` with `factorise = FALSE` is refused in 3.0.0, before anything is
   compiled. The message names `factorise = TRUE` and `refit_joint()`; the
   wording is in the human document. A later release replaces this refusal with
   a direct joint fit, so keep it in one function with one call site.
5. `bnec_joint()` is renamed `refit_joint()`: the generic, every method, every
   refusal method in `R/class-method-refusals.R`, and every message. Its
   arguments and behaviour do not change, except for the handling of `by` in a
   supplied `formula`, described under "Edge cases".
6. No class changes. Each call returns the class its current form returns:
   `bayesnecfit` or `bayesmanecfit` from `bnec()`, `bayesnechurdlefit` and
   `bayesnecgroupfit` from `bnec(factorise = TRUE)`, and from `refit_joint()` a
   `bayesnecjointfit`, or a `bayesnecfit` for a hurdle fit. Diego's
   `c("bayesnecfit", "hurdle")` is rejected (see "Rejected alternatives").
7. `family` means the distribution of the whole response everywhere, including
   `update()` on a hurdle fit, which now takes the two-block family.

## Design

### Routing in `bnec()`

Route at the top of `bnec()`, before any check that reads the response, the
model set or the family:

```r
bnec <- function(formula, data, ..., factorise = FALSE, ...)
  # 1. refuse removed arguments (see below)
  # 2. formula <- bayesnecformula(formula, env = parent.frame())
  # 3. by <- get_by_from_formula(formula)     # NULL or a column name
  # 4. if (!is.null(by) && !factorise) refuse_direct_joint_by()
  # 5. if (!is.null(by))  return(fit_factorised_levels(...))   # body of bnec_group()
  # 6. if (factorise)     return(fit_factorised_blocks(...))   # body of bnec_hurdle()
  # 7. existing bnec() body
```

The internal names are suggestions. Move the bodies of `bnec_group()` and
`bnec_hurdle()` into these internal functions with as few changes as possible:
the outputs must be identical to today's for the same inputs (see "The identity
check"). Both currently call `bnec()` once for each part: `bnec_group.R:352`
calls `do.call("bnec", ...)`, and `bnec_hurdle.R` calls `bnec()` once for growth
and once for survival. Those calls keep going through `bnec()`. They must not
pass `factorise`, and the formula they pass must have `by` removed from
`crf()`. That is what stops them from routing back into steps 5 and 6.

The private `.bayesnec_*` arguments (`.bayesnec_group_seed`,
`.bayesnec_control_checked`, `.bayesnec_group_terms_reported`, and the others
`bnec.R` strips around line 554) keep their current meaning.

`bnec_group()` reads its family argument unevaluated with
`family_link_source(substitute(family), ...)`, and `bnec_hurdle()` reads
`family_growth` the same way. `bnec()` reads `family` out of `...` at
`bnec.R:583`. Read the link source once in `bnec()`, before routing, and pass it
to the internal functions. Do not re-read it inside them, because
`substitute()` there sees the internal argument, not the user's call. The
gotcha "Default and explicitly chosen links" in `CLAUDE.md` applies: an
unspecified mean link becomes identity, and an explicit `log` or `logit` is
honoured.

### The components of a factorised hurdle fit

| `family` given to `bnec()` | Growth component | Survival component |
|---|---|---|
| `hurdle_gamma(link = L, link_shape = S)` | `Gamma(link = L, ...)` with the dispersion link kept | `bernoulli(link = "identity")` |
| `zero_inflated_beta(link = L, link_phi = P)` | `Beta(link = L, ...)` | same |
| `hurdle_poisson(link = L)` | `poisson(link = L)`, zero-truncated as now | same |
| `hurdle_negbinomial(link = L, link_shape = S)` | `negbinomial(...)`, zero-truncated as now | same |

`bnec_joint.bayesnechurdlefit` already maps in the other direction; reuse its
table or invert it, rather than writing a second copy. Apply the mean-link
policy of `kept_links()` and `chosen_link_args()` (`R/validate_family.R`) to the
growth component exactly as `bnec_hurdle(family_growth = )` applies it now, and
keep the dispersion links as given.

A chosen `link_hu` or `link_zi` other than identity is refused under
`factorise = TRUE`. `bnec_hurdle()` fits survival with the identity link only,
and the refusal keeps that behaviour rather than adding a link no factorised
test covers. The agent may honour `log` and `logit` instead, if it finds that
simpler and tests it; record either choice in the pull request.

### `crf(by = )`

- `crf <- function(x, model, survival = NULL, by = NULL, arg_to_retrieve = "x")`.
  `arg_to_retrieve = "by"` returns the column name as a string, deparsed from
  the unevaluated argument as `x` is, never evaluated.
- `get_by_from_formula(formula)`, beside `get_survival_from_formula()`
  (`R/bayesnecformula.R:1895`).
- `by` must be a bare column name. Refuse a character string, a call
  (`interaction(a, b)`) or anything else, with a message to compute a column. A
  string could be accepted later without breaking anything.
- `strip_by_from_formula(formula)` returns the formula with `by` removed from
  `crf()`, keeping the class, the environment and every other term. Every path
  that builds a `brms` formula, a per-level formula or a key from the
  formula calls it first.
- The column checks are today's `group_var` checks in `bnec_group.R:100–141`:
  the column exists, is not numeric, has no `NA`, has at least two levels, and
  has at least four observations at each level. They run once, before any
  fitting, from a helper that both `bnec()` and `check_formula()` call.
- A group-level term whose grouping variable is the `by` column (`ogl(g)`,
  `pgl(g)`, `hgl(g)`, `(par | g)`, where `crf(..., by = g)`) is refused under
  `factorise = TRUE`. Each level has a single value of `g`, so the term has
  nothing to estimate. Check whether `bnec_group()` already refuses this through
  a level-wise check, and keep one refusal, before fitting.

### The formula recorded in a fitted object

`bayesnecgroupfit$formula` records the formula as written, with `by`;
`$group_var` stays the column name. Each level's fit records the formula
without `by`, as today. `bayesnechurdlefit$formula` records the formula as
written. Anything that reads `$formula` from a grouped fit and passes it on to
`bnec()`, `brms`, or a per-level step strips `by` first. Search
`R/bayesnecgroupfit-methods.R`, `R/bnec_joint.R` (soon `refit_joint.R`) and
`R/check_formula-fit-methods.R`.

### Removed arguments

`bnec()` refuses `group_var` and `family_growth` passed through `...`, with a
message giving the new form. Otherwise `brm()` would receive them, and
`brms` may ignore an argument it does not know. Follow
`has_removed_survival_arg()` (`R/bnec.R:6`), including its handling of
abbreviations.

### `refit_joint()`

- Rename the file to `R/refit_joint.R` and the test file to
  `tests/testthat/test-refit_joint.R`.
- In `NAMESPACE` (through roxygen), replace `export(bnec_joint)` and the six
  `S3method(bnec_joint, ...)` entries with their `refit_joint` equivalents.
- A supplied `formula` containing `by`:
  - on a grouped fit, accepted where `by` names `object$group_var`, refused
    otherwise, and stripped before use;
  - on a hurdle fit, refused.

  A supplied formula without `by` is accepted as now.
- The message at `bnec_joint.R:409–417` ("refit with bnec_group()") becomes
  "refit with `bnec(..., factorise = TRUE)`".

### `update()` on a hurdle fit

`update.bayesnechurdlefit()` (`R/bayesnechurdlefit-methods.R:1033`) currently
reads a supplied `family` as the growth family. It now takes the two-block
family and maps it through the table above. A single-block family is refused
with a message naming the two-block family to use. The removal of
`family` before the survival update (`update_survival`) stays.

### Exported functions that take a formula

`check_formula()`, `get_priors()` (its `formula`, `character` and
`bayesnecformula` methods), `make_brmsformula()` and `bnf()` /
`bayesnecformula()` must each handle `by` or refuse it. None may ignore it
silently. Recommended:
- `check_formula()` runs the `by` column checks.
- `make_brmsformula()` refuses `by`, because a factorised model has no single
  `brms` formula.
- `get_priors()` either refuses `by`, or returns a named list with one element
  per level, as `get_priors()` on a grouped fit does.

The agent chooses and records the choice in the pull request.

### Messages and documentation

- Rewrite every message, comment and help page that names `bnec_hurdle()`,
  `bnec_group()` or `bnec_joint()`. On `origin/predev` there are 87, 69 and 78
  matching lines under `R/`, help text included. Code comments follow section 6
  of the global `CLAUDE.md`: shorten a comment you touch where it breaks those
  rules.
- `?bnec`:
  - documents `factorise` in its `@param`, with one example call for each route;
  - the details section "Two-block families" (`R/bnec.R:296–346`) refers to
    `factorise = TRUE` in place of `bnec_hurdle()`;
  - add the new pages to `@seealso`.
- `?bayesnecformula`:
  - the grammar line (`R/bayesnecformula.R:35`) becomes
    `crf(x, model, survival = NULL, by = NULL)`;
  - a section on `by` states the one-model meaning, that 3.0.0 fits it only
    with `factorise = TRUE`, and that `refit_joint()` gives the joint model.
- The `@details` of `bnec_hurdle()` and `bnec_group()` describe what each route
  fits, and that text must survive. Put it on one help topic per route, for
  example `?factorised_hurdle` and `?factorised_levels`, written with roxygen
  `@name` and no function. Link both from the `factorise` argument and from
  `by`. The agent may instead fold the text into `?bayesnechurdlefit` and
  `?bayesnecgroupfit` where it reads better there.
- `?refit_joint`, renamed from `?bnec_joint`, with its examples updated.
- Regenerate `man/` with `devtools::document()`. Delete the pages for the
  removed functions, and check that `pkgdown::check_pkgdown()` passes.
- `R/bnec_version.R:88` lists the fitting functions in a message. Update it.

### `NEWS.md`

Following "NEWS.md" in `bayesnec/CLAUDE.md`, revise the existing bullets in
place, describing the features as they now work. Do not describe the
change. The main bullets are at about lines 462 (`bnec_group()`), 524 and 539
(`bnec_hurdle()`) and 547 and 571 (`bnec_joint()`). Others mention the functions
at about lines 91, 204, 342, 348, 387–389, 771, 968 and 972. Add one bullet for
`crf(by = )` and `factorise` only if no existing bullet can take them.

### Articles and README

- Edit `vignettes/articles/example4.Rmd.orig`, `example6.Rmd.orig` and
  `example8.Rmd.orig` (15, 17 and 19 matching lines), and `README.Rmd` line 54.
  Update both the code and the prose.
- In `example8`'s table of grouping types (around line 97) the routes are now
  `crf(by = )` with `factorise = TRUE`, a group-level term, and `refit_joint()`
  on the factorised fit.
- `example8`'s joint refit formula keeps `pgl(gr(plate, by = toxicant))`, which
  is `brms` syntax inside `pgl()`. Whether to add `by = toxicant` to its
  `crf()` is the agent's choice, since `refit_joint()` accepts it either way.
- Do not edit the rendered `.Rmd` files. They stay stale until the release
  render, which is the normal state (`bayesnec/CLAUDE.md`, Vignettes).
- Do not edit `vignettes/articles/bayesnec-v3.Rmd` or its figures: they are
  generated from the report in `ignore/predev-change-report/`. That is part of
  the render work.

## Tests

Rewrite the 239 calls on `origin/predev` (89 of `bnec_hurdle()`, 64 of
`bnec_group()`, 86 of `bnec_joint()`) in 24 test files. `family_growth = X`
becomes `family = <two-block of X>, factorise = TRUE`, and `group_var = "g"`
becomes `by = g` inside `crf()` plus `factorise = TRUE`. Check each rewritten
`expect_error()` and `expect_message()` pattern against the new message text.

New tests. The refusals are raised before fitting, so most compile nothing:

1. `crf()` and the formula:
   - `by` is retrieved as a string;
   - `strip_by_from_formula()` keeps every other term, the class and the
     environment;
   - a string, a call or a numeric column given as `by` is refused;
   - `check_formula()` runs the column checks.
2. `by` without `factorise = TRUE` is refused, and the message names both
   `factorise = TRUE` and `refit_joint()`.
3. `factorise = TRUE` with a single-block family and no `by` is refused.
4. `zero_inflated_poisson` and `zero_inflated_negbinomial` without `by` are
   refused under `factorise = TRUE`.
5. `group_var` and `family_growth` passed to `bnec()` are refused, with the new
   form in the message.
6. A group-level term on the `by` column is refused under `factorise = TRUE`.
7. `refit_joint()`:
   - accepts a formula whose `by` names the grouped fit's variable;
   - refuses one naming another column;
   - refuses `by` on a hurdle fit.
8. `update()` on a hurdle fit:
   - accepts `family = hurdle_gamma(link = "log")`;
   - refuses `family = Gamma()`.
9. `factorise = TRUE` with no family chooses the two-block family, with a
   message.
10. The link policy: `hurdle_gamma()` with no link gives an identity growth link,
    and `hurdle_gamma(link = "log")` a log growth link.
11. Whatever the agent decided for `get_priors()` and `make_brmsformula()` on a
    `by` formula.

Reuse the existing fixtures rather than adding fits (`bayesnec/CLAUDE.md`, The
test suite: compiling Stan programs takes most of the time). `NOT_CRAN=true` is required. Confirm
against an installed build, not `load_all()`.

## The identity check

The `example8` store is reused only if the new calls give the same fits. Before
the pull request leaves draft:

1. At `origin/predev`, fit a small grouped model with `bnec_group()`, two levels
   and one equation, using a fixed seed. Fit a small factorised hurdle model
   with `bnec_hurdle()` the same way.
2. On the branch, fit the same data with the new calls and the same seeds.
3. Compare the per-level and per-component fits with `identical()` on the
   posterior draws, `pred_vals` and the priors. Compare every element of the
   grouped and hurdle objects except `$formula`, where `by` is expected.

Report the result in the pull request body. Do not commit the check script
(memory: keep the result, not the route). If anything other than `$formula`
differs, stop and report: the plan for the store in the render work depends on this.

## The definition of done for the package pull request

- The rulings above are implemented. `devtools::document()` is clean, and
  `pkgdown::check_pkgdown()` passes.
- The rewritten and new tests pass locally for the touched files with
  `NOT_CRAN=true` against an installed build. The four-platform check on the
  pull request passes.
- The identity check is reported in the body.
- The pull request is opened as a draft into `predev`, with a body following
  section 14 of the global `CLAUDE.md`. It states each implementation choice
  made under this specification, and links #693.
- The full suite (`BAYESNEC_FULL_TESTS=true`) runs on the cluster only once RF
  agrees. Another session's test run is using it.

## The render work, after RF's go

These steps need the cluster or a render, and RF's explicit go
(memory: release steps need an explicit go).

1. `vignettes/fit_store.R`: `FIT_FUNS <- c("bnec", "refit_joint")` and
   `FIT_FUNS_ON_FIT <- "refit_joint"`. The file is generated from
   `grouping-structures` (`R/keys.R`, `shim/fit_store_body.R`). Change it there
   first, then regenerate.
2. `grouping-structures`:
   - `R/units.R` splits a `bnec(... crf(..., by = g) ..., factorise = TRUE)`
     call into one unit per level and equation, with a per-unit call identical
     to today's (`by` stripped, data narrowed, no `factorise`), so that the unit
     keys do not change and the existing units are reused;
   - `analysis/assemble_store.R` builds the grouped object with the recorded
     formula including `by`;
   - `analysis/run_joint.R` uses `refit_joint()`.
3. The `example8` joint refit is a long fit. Its key changes because its call and
   its prerequisite's key change. If the identity check passed, file the stored
   refit under the new key rather than refitting it. Record that in the
   compendium's `MANIFEST` or README.
4. Render `example4` and `example6` on the cluster, and `example8` from the
   store.
5. Rebuild `bayesnec-v3` from `ignore/predev-change-report/` with
   `build_article.R`, editing its code, prose and Figure 1 (a mermaid diagram).
   It reads stored fits, so nothing is refitted.
6. File a `toxval` issue for the two messages in `R/toxval-predict-bayesnec.R`
   that name `bnec_hurdle()` and `bnec_joint()`.
7. Run the release checks on #684 again (`R CMD check --as-cran` with the PDF
   manual, and win-builder).

## Rejected alternatives

- A `group_var` argument of `bnec()`, as in option C without the formula
  change. RF chose `by` in the formula.
- The joint refit as an argument of `bnec()` or of `update()`.
  - It takes a fit: the equation for each part chosen by model weight, the
    priors recorded for each part, and posterior-draw starting values.
  - As a `bnec()` argument, the first argument of `bnec()` would be a formula in
    some calls and a fit in others.
  - As an `update()` argument, `update()` would return a different class from
    the one it was given.
  - The evidence is in PRs #402 and #636 and issue #632.
- `c("bayesnecfit", "hurdle")`, or `bayesnecfit` as a parent class.
  - S3 dispatch would send a hurdle object, which has no `$fit`, to methods
    written for one `brmsfit`.
  - `is_bayesnecfit()`, called on 29 lines of `R/`, would return `TRUE` for a
    hurdle fit.
  - `toxval_predict.bayesnecfit` would accept it.
  - This is what D51 prevents.
- A direct joint fit from `by` in 3.0.0. It is deferred because it would start
  from prior draws. In the `example8` joint model, prior-draw starts left two of
  four chains in a second mode (#632; PR #636 at seed 228). No run has combined
  per-level priors with prior-draw starts.
- `factorise = TRUE` as the default when `by` is given. Adding the direct joint
  fit later would then change what an existing call does.
- A character `factorise` (`"levels"` or `"blocks"`). A logical with the rule
  "levels where `by` is given, otherwise blocks" reads more simply in the common
  cases, and the combined case reproduces today's `bnec_group()` with a
  two-block family.
- A mechanism like `brm_multiple()`. It pools the draws of one model fitted to
  imputed data sets, which is not separate fits by level.

## Constraints

- Do not touch `/mnt/c/Rworking/bayesnec-692` (PR #696, another session).
- `refit_failing()` from PR #696 may merge into `predev` while this work is in
  progress. If it does, merge `predev` into this branch, and check that the new
  function's messages and docs use the new names.
- No renders, no cluster jobs, and no changes to the store or the compendium in
  the package pull request.
- Keep the branch on `/mnt/c`: a WSL restart clears `/tmp`. Commit each step.
- Log to `prompts/issue-693-single-fitting-function.md` in the main checkout
  (`/mnt/c/Rworking/bayesnec`), never in the worktree.
