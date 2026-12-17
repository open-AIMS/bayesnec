# Running the test suite

## Routine and full tests

Most of the suite's duration is Stan compilation. The routine `devtools::test()`
and `R CMD check` runs skip the 30 test files that fit models, at file entry,
and run the other 57. Six of those 57 (`test-component-args.R`, `test-ecx.R`,
`test-fitted_scale.R`, `test-hgl.R`, `test-kfold_groups.R` and
`test-zero-inflated-counts.R`) also contain individual tests that fit models and
are skipped in the routine run. Set `BAYESNEC_FULL_TESTS=true` to run every
test. The full suite is a release check, not part of every pull request, so run
it before a release, including on Windows.

Guard a new test that compiles or samples a model with
`skip_unless_full_suite()`. Keep tests based on stored fits or mocked fitting
calls in the routine suite.

## `NOT_CRAN`

Without `NOT_CRAN=true` a run prints zero failures while skipping nearly
every assertion, because most files open with `skip_on_cran()`. A clean run
that finishes much faster than usual has most likely skipped its assertions.
`r-lib/actions/check-r-package` sets `NOT_CRAN: true` itself.

## Parallel workers

`Config/testthat/parallel: true` in `DESCRIPTION` runs each test file in its own
R subprocess, which inherits nothing from the parent session. Parallelism is by
file, so the run takes at least as long as the slowest file. Each of the
following fails with a message that does not name the cause:

1. `devtools::load_all()` is not visible to the workers, which call
   `library(bayesnec)`, so the package must be installed. The failure is
   `testthat subprocess failed to start ... attempt to use zero-length variable
   name`.
2. `R_LIBS_USER` replaces the library path. Setting it to a scratch directory
   hides every other installed package (for example `package 'brms' 2.22.0 was
   found, but >= 2.23.0 is required`). Prepend to `.libPaths()` in the script
   instead.
3. `test_dir()` does not infer the package name when it loads an installed
   build. Without `package =`, the workers stop with `invalid package name`.
4. `setup.R` runs in every worker, where `utils` and `stats` are not attached.
   Everything in it outside base is called with its namespace; keep it that way.

A full local run against an installed build:

```bash
R CMD INSTALL --no-docs --library=/tmp/lib .

BAYESNEC_FULL_TESTS=true NOT_CRAN=true TESTTHAT_PARALLEL=TRUE TESTTHAT_CPUS=8 Rscript -e '
  .libPaths(c("/tmp/lib", .libPaths()))
  library(testthat); library(bayesnec)
  test_dir("tests/testthat", package = "bayesnec", load_package = "installed")'
```

A worker with `brms` loaded uses about 1.4 GB of memory, so the worker count is
limited by memory rather than cores. `TESTTHAT_CPUS` sets it, and
`getOption("Ncpus")` takes precedence where it is set.

A worker that has accumulated no CPU time while blocked in
`poll_schedule_timeout` is deadlocked, not fitting slowly. Check
`ps -o etime,times,wchan` on the worker before waiting for it.

## Help pages

`tools::checkRd()` and `R CMD check` pass an Rd file in which `\\%` comments out
the rest of a line, because that is valid Rd. It arises from `\%` in a roxygen
block under `Roxygen: list(markdown = TRUE)`; write a bare `%` instead. Find it
with `git grep '\\\\%' -- man/`, and read a changed help page rendered with
`Rscript -e 'tools::Rd2txt("man/<topic>.Rd", out = stdout())'`.
`devtools::check_man()` checks the cross-references between help pages.
