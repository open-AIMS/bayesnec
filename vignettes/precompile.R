# Adapted from
# https://github.com/bcgov/bcdata/blob/master/vignettes/precompile.R

# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
# http://www.apache.org/licenses/LICENSE-2.0

# Precompile the vignettes in vignettes/ and the pkgdown articles in
# vignettes/articles/. Both are named by their stem:
#
#   Rscript vignettes/precompile.R                  # every vignette and article
#   Rscript vignettes/precompile.R example7         # one
#   Rscript vignettes/precompile.R example2 example7
#   source("vignettes/precompile.R")                # every vignette and article
#
# Each .Rmd is written beside its .Rmd.orig, and each figure is moved beside the
# .Rmd that references it. The articles are not in the package tarball.
#
# and, for the routes that cannot pass arguments -- an interactive source(),
# `R CMD BATCH`, a container `%runscript` -- the same selection is read from
# BAYESNEC_VIGNETTES as a comma- or space-separated list.
#
# Run from the repository root. Errors are not caught: under Rscript an
# uncaught error exits non-zero, which is what lets the HPC job fail rather
# than return a plausible-looking .Rmd. See hpc/README.md and #306.

library(knitr)
library(tools)
library(purrr)

# produce theoretical curves first in example 2b
# source("vignettes/exmp2b_theoretical_curves.R")

# Read the selection before the workspace is cleared. The name is dotted so
# that the `rm(list = ls())` below leaves it alone -- ls() omits dotted names --
# but that is too quiet to rely on, so it is also named in the setdiff.
.bayesnec_selection <- local({
  # commandArgs() is only consulted when this is not an interactive session:
  # an IDE may start R with --args of its own, and a stray argument there
  # should not silently narrow a precompile to one vignette.
  args <- if (interactive()) character(0) else commandArgs(trailingOnly = TRUE)
  if (!length(args)) {
    env <- Sys.getenv("BAYESNEC_VIGNETTES")
    args <- if (nzchar(env)) strsplit(trimws(env), "[,[:space:]]+")[[1]] else character(0)
  }
  args[nzchar(args)]
})
rm(list = setdiff(ls(), ".bayesnec_selection"))

# Convert *.orig to *.Rmd -------------------------------------------------
available <- c(
  dir(path = "vignettes", pattern = "\\.Rmd\\.orig$", full.names = TRUE),
  dir(path = "vignettes/articles", pattern = "\\.Rmd\\.orig$", full.names = TRUE)
)
if (!length(available)) {
  stop("no vignettes/*.Rmd.orig or vignettes/articles/*.Rmd.orig found. Run",
       " this from the repository root.", call. = FALSE)
}
if (length(.bayesnec_selection)) {
  # A vignette may be named as `example7`, `example7.Rmd`, `example7.Rmd.orig`
  # or with the directory attached, because all four are what a person has in
  # front of them when they come to rebuild one.
  stem <- function(x) file_path_sans_ext(file_path_sans_ext(basename(x)))
  wanted <- stem(.bayesnec_selection)
  unknown <- setdiff(wanted, stem(available))
  if (length(unknown)) {
    stop("no such vignette source: ", paste(unknown, collapse = ", "),
         "\nAvailable: ", paste(sort(stem(available)), collapse = ", "),
         call. = FALSE)
  }
  orig_files <- available[stem(available) %in% wanted]
} else {
  orig_files <- available
}
message("Precompiling: ", paste(file_path_sans_ext(basename(orig_files)),
                                collapse = ", "))

# Package source ----------------------------------------------------------
# A direct run is a development operation, so load this checkout rather than
# whichever bayesnec installation happens to be first on .libPaths(). Loading
# only the exports preserves the installed-package boundary: an unexported
# function cannot make a vignette pass here and fail under R CMD check.
#
# The HPC job is the exception. It installs this checkout into an isolated,
# job-local library and verifies the resolved path before calling this script.
# BAYESNEC_PRECOMPILE_PACKAGE=installed lets that route use its verified build
# without requiring a development package in the pinned container.
.package_mode <- Sys.getenv("BAYESNEC_PRECOMPILE_PACKAGE", "source")
if (!.package_mode %in% c("source", "installed")) {
  stop("BAYESNEC_PRECOMPILE_PACKAGE must be 'source' or 'installed', not '",
       .package_mode, "'.", call. = FALSE)
}
if (identical(.package_mode, "source")) {
  if (!requireNamespace("pkgload", quietly = TRUE)) {
    stop("pkgload is required to precompile from the source checkout. ",
         "Install the package's suggested dependencies and try again.",
         call. = FALSE)
  }
  pkgload::load_all(".", export_all = FALSE, helpers = FALSE,
                    attach_testthat = FALSE, quiet = TRUE)
  .package_source <- normalizePath(".")
} else {
  if (!requireNamespace("bayesnec", quietly = TRUE)) {
    stop("BAYESNEC_PRECOMPILE_PACKAGE=installed, but bayesnec is not installed.",
         call. = FALSE)
  }
  suppressPackageStartupMessages(library(bayesnec))
  .package_source <- normalizePath(find.package("bayesnec"))
}
message("bayesnec ", as.character(packageVersion("bayesnec")), " from ",
        .package_source, " (", .package_mode, ")")

# need to set system variable locally first -------------------------------
Sys.setenv("NOT_CRAN" = "true")

# Stan backend ------------------------------------------------------------
# cmdstanr for every vignette, not brms's rstan default. cmdstan compiles each
# Stan program once and caches the executable under a name derived from a hash
# of the Stan source, so the cache is reusable between runs, between vignettes
# and between branches wherever the data and priors are unchanged. rstan has no
# equivalent cross-session cache. What that saves depends on how much sampling
# the vignette does: on example4, 14 programs, a cold run took 13 m 58 s and a
# warm one 13 m 06 s; example7 compiled 304 programs cold and none warm (#306).
#
# This changes the sampler that produces the committed vignette output, so the
# next full precompile is expected to change numbers in every vignette. That is
# a deliberate decision recorded on #306, not a side effect.
#
# BAYESNEC_BACKEND overrides it, for a machine that has rstan and not cmdstan.
# .github/workflows/precompile-vignettes.yaml set it to rstan until #313, and
# so sampled with a different back end from the cluster; it now installs the
# cmdstan version hpc/image.lock records and leaves this default in place.
options(brms.backend = Sys.getenv("BAYESNEC_BACKEND", "cmdstanr"))

# Chains run in parallel across the cores this run has been given. Without
# this, brms takes cores from getOption("mc.cores"), whose default is 1, and
# four chains run one after another: example1 and example4 were sampling
# serially on a four-core allocation. SLURM_CPUS_PER_TASK is the allocation
# rather than the node; the fallback is used off the cluster.
#
# No vignette overrides this any more. example3 and example6 each set mc.cores
# to parallel::detectCores() in an echo = FALSE chunk, which reported the node
# rather than the allocation; both chunks were removed for the #190 re-render.
#
# example2 no longer has such a chunk. #322 replaced it with an explicit
# cores = getOption("mc.cores", 1) on the call the reader sees, which reads
# this allocation rather than overriding it.
.cpus <- suppressWarnings(as.integer(Sys.getenv("SLURM_CPUS_PER_TASK")))
if (is.na(.cpus) || .cpus < 1) {
  .cpus <- max(1L, parallel::detectCores(logical = FALSE))
}
options(mc.cores = .cpus)
message("Chains run on ", .cpus, " core(s)")

# Printed output wraps at getOption("width") before knitr ever sees it, so the
# committed .Rmd files recorded whatever width the renderer's .Rprofile set:
# two machines rendering the same unchanged vignette produced different files.
# Setting it here makes the committed output a property of the vignette rather
# than of the machine (#246).
#
# 115 is chosen rather than inherited. The width the previous output was
# produced at is not recoverable -- the models() print in example2b wraps
# identically for every width from 116 to 131 -- so some re-wrapping in the
# first render under this setting cannot be avoided, and the #190 diff shows it.
#
# What decides the value is the widest thing the package prints. pull_prior()
# reaches 103 characters in example3, and a width below that splits a prior
# table across lines in the vignette about priors; the summary() and
# check_fit() tables are narrower again. 115 clears all of them. example9 sets
# its own 100 in its setup chunk, which its tables fit within.
options(width = 115)

# Fit the models of a set in parallel, where the job asks for it -------------
# Since #184 `bnec()` fits its model set under whatever `future` plan is set, and
# passes `cores = 1` to `brm()` under a plan of more than one worker. The two
# arrangements spend the same cores: N workers with chains serial, or N/4 workers
# each given `cores = 4`. The first needs no change to a vignette's fit calls.
#
# The useful width is the number of equations in one call, not the number of fits
# in the vignette, because the parallelism is inside `bnec()` and a grouped fit
# (`factorise = TRUE`) still fits its levels in sequence under this plan.
# example8's largest set is 18 equations and most are 15, so workers beyond
# about 16 have nothing to take.
#
# Off unless BAYESNEC_VIGNETTE_WORKERS is set, so every other vignette keeps the
# behaviour it was last rendered under and #190 is not silently a different run.
.workers <- suppressWarnings(as.integer(Sys.getenv("BAYESNEC_VIGNETTE_WORKERS")))
if (!is.na(.workers) && .workers > 1) {
  if (!requireNamespace("future", quietly = TRUE)) {
    stop("BAYESNEC_VIGNETTE_WORKERS is set but the future package is not installed",
         call. = FALSE)
  }
  # Each worker holds a fitted model on return, so the default 500 MB ceiling on
  # what may cross between processes is too low for a set on 1452 rows.
  options(future.globals.maxSize = 4 * 1024^3)
  # Not reset afterwards: on.exit() outside a function never fires, and the
  # workers go with the process this script runs in.
  future::plan(future::multisession, workers = .workers)
  message("Model sets fitted across ", .workers, " worker(s)")
}

# Where cmdstanr writes the .stan files it names by hash, and therefore where
# the compiled executables live. Unset, it is the session tempdir and nothing
# survives the run. The HPC job points it at shared scratch; see hpc/README.md.
.stan_cache <- Sys.getenv("BAYESNEC_STAN_CACHE")
if (nzchar(.stan_cache)) {
  dir.create(.stan_cache, recursive = TRUE, showWarnings = FALSE)
  options(cmdstanr_write_stan_file_dir = .stan_cache)
  message("Stan program cache: ", .stan_cache)
}

# Optional local fit cache ------------------------------------------------
# A full vignette is hours of sampling, so a prose-only correction otherwise
# costs a complete refit -- example9 took 3902 s on 2026-09-08, and was rendered
# twice in two days for changes that touched no chunk. With the cache on, knitr
# reloads each chunk's objects and only re-runs the chunks whose code changed.
#
# OFF unless BAYESNEC_VIGNETTE_CACHE=true, and deliberately so. Two reasons:
#
# 1. A release render must fit from scratch. #190 ships the rendered .Rmd as the
#    published record of what the package does, and a cached chunk is a fit made
#    by whatever version was installed when the cache was written. The gate makes
#    the release path the default and caching the thing you opt into.
# 2. Invalidation is by chunk-code hash. `autodep` tracks which cached chunks
#    read objects another chunk created and invalidates downstream, but it reads
#    only the chunks it has seen, so a change reaching a fit indirectly -- an
#    edited helper or a different seed set outside a chunk -- is not detected.
#    The failure is silent and looks like a normal render. A change to bayesnec
#    itself is detected, because every cached chunk is keyed on its files.
#
# So: use it while iterating on prose, and delete the cache before any render
# whose numbers will be quoted. `unlink("cache/vignettes", recursive = TRUE)`.
#
# Distinct from BAYESNEC_STAN_CACHE above, which caches compiled Stan programs
# and not fits. That one is always safe: a program is reused only when its Stan
# source hashes the same, and the sampling is re-run either way.
use_cache <- identical(Sys.getenv("BAYESNEC_VIGNETTE_CACHE"), "true")
cache_root <- "cache/vignettes"
if (use_cache) {
  # knitr keys a chunk on its code and options only. The digest of the source
  # checkout, or of the installed build (whose DESCRIPTION records when it was
  # built), re-runs every cached chunk when bayesnec changes.
  .package_files <- c(
    file.path(.package_source, c("DESCRIPTION", "NAMESPACE")),
    list.files(file.path(.package_source, c("R", "data", "inst")),
               recursive = TRUE, full.names = TRUE)
  )
  .package_key <- tools::md5sum(.package_files[file.exists(.package_files)])
  names(.package_key) <- substring(names(.package_key),
                                   nchar(.package_source) + 2)
  message("Vignette fit cache is ON, under ", cache_root, "/. Chunks whose code",
          " is unchanged will NOT be refitted unless bayesnec has changed. Do",
          " not ship this render without clearing the cache and re-running.")
}

knit_one <- function(f) {
  if (use_cache) {
    base <- file_path_sans_ext(file_path_sans_ext(basename(f)))
    knitr::opts_chunk$set(cache = TRUE, autodep = TRUE,
                          cache.path = file.path(cache_root, base, ""),
                          cache.extra = .package_key)
  }
  # knit() keeps going after a chunk error and writes the error into the .Rmd,
  # where rmarkdown::render() would stop. Stop here too, so that a failed fit
  # cannot ship as printed output.
  knitr::opts_chunk$set(error = FALSE)
  started <- Sys.time()
  # Each vignette is knitted into an environment of its own. knit()'s default
  # is parent.frame(), which is this function's frame, so a chunk's objects
  # landed among the loop's own variables and a chunk was able to delete them:
  # example6 releases a fit with rm(f) inside a for loop, which removed this
  # function's `f` argument, and the run failed on basename(f) below after the
  # vignette had knitted successfully and 95 minutes had been spent (job
  # 910976, 2026-09-15). A fresh environment also stops one vignette's objects
  # reaching the next in a run that builds several.
  knitr::knit(f, file_path_sans_ext(f), envir = new.env(parent = globalenv()))
  message(basename(f), " knitted in ",
          format(round(difftime(Sys.time(), started, units = "mins"), 1)))
}

# Figures written to the working directory by this run, so that a stale figure
# left behind by an interrupted run is neither copied over a good committed one
# nor deleted. Recorded before each knit and compared after: a partial rebuild
# must not touch the figures of the vignettes it is not rebuilding.
# Contents, not modification time. A figure rewritten within the same second to
# the same size would be missed by an mtime-and-size comparison, and the
# filesystems this runs on include one with one-second mtime resolution. These
# are a handful of small PNGs, so hashing them costs nothing worth measuring.
fig_state <- function() {
  f <- dir(".", pattern = "^vignette-fig.*\\.png$")
  tools::md5sum(f)
}

# Move the figures one knit wrote into `dest`, the directory of its source ----
# knitr writes figures to the working directory, the repository root, while the
# .Rmd refers to them by a path relative to its own directory. Every vignette
# and article is rendered to HTML and so uses the png device: an embedded pdf is
# rendered by the browser's pdf plugin rather than as an image.
place_figures <- function(before, dest) {
  after <- fig_state()
  is_new <- !(names(after) %in% names(before))
  changed <- names(after)[is_new |
                            (!is_new & after != before[names(after)])]
  if (!length(changed)) {
    return(character(0))
  }
  # The package is built from these PNGs and embeds each one again in its html,
  # so palette quantisation here is what keeps the built package small.
  # magick is a maintainer dependency only; it is not in DESCRIPTION.
  # BAYESNEC_QUANTISE_FIGURES=false skips this; quantise the PNGs before release.
  quantise <- !identical(Sys.getenv("BAYESNEC_QUANTISE_FIGURES"), "false")
  if (quantise && !requireNamespace("magick", quietly = TRUE)) {
    stop("The magick package is needed to reduce the figure files. Install it ",
         "and re-run.", call. = FALSE)
  }
  # Keep colorspace = "sRGB": the default "rgb" is linear RGB in ImageMagick 7,
  # and quantising in it darkens every mid-tone of the figure.
  for (f in changed[quantise]) {
    img <- magick::image_quantize(magick::image_read(f), max = 256,
                                  dither = FALSE, colorspace = "sRGB")
    magick::image_write(img, f, format = "png8")
  }
  success <- file.copy(from = changed, to = file.path(dest, changed),
                       overwrite = TRUE)
  if (!all(success)) {
    stop("Image files were not successfully transferred to ", dest, ": ",
         paste(changed[!success], collapse = ", "), call. = FALSE)
  }
  unlink(changed)
  message("Copied ", length(changed), " figure(s) into ", dest, "/")
  changed
}

# Precompiled fits --------------------------------------------------------
# example8 fits 189 models, which in sequence on a four-core allocation is the
# better part of a day -- longer than the precompile job's walltime, and far
# longer than a vignette should take to rebuild after a prose correction. The
# compendium at open-AIMS/grouping-structures runs each of those fits as its own
# cluster task and writes the assembled objects to a store keyed by a hash of the
# call and the data. With BAYESNEC_FIT_STORE pointing at that store, bnec() and
# refit_joint() are answered from it instead of sampling.
#
# The reader sees no difference: knitr echoes the chunk's source, so the vignette
# still shows the bnec() call the fit came from. A call the store does not hold
# stops the render at that chunk rather than falling back to fitting, which is
# what keeps the stored fit and the printed call the same thing.
#
# Unset, which is the default and what CI and a local run use, nothing here does
# anything.
#
# Installed after the rm(list = ls()) above, which would otherwise remove it.
if (nzchar(Sys.getenv("BAYESNEC_FIT_STORE"))) {
  if (length(orig_files) != 1) {
    stop("BAYESNEC_FIT_STORE is set, but ", length(orig_files), " vignettes are",
         " being built. A store holds one vignette's fits; name that vignette.",
         call. = FALSE)
  }
  source("vignettes/fit_store.R")
  fit_store_install()
}

# Knit each source, then move the figures it wrote beside it, so that a
# vignette's figures go to vignettes/ and an article's to vignettes/articles/.
moved <- unlist(lapply(orig_files, function(f) {
  before <- fig_state()
  knit_one(f)
  place_figures(before, dirname(f))
}))

# Anything left here was written by an earlier run that did not finish, and is
# deliberately neither copied nor deleted: it may belong to a vignette this run
# was not asked to rebuild. Reported, because otherwise it accumulates silently
# -- the working directory is the repository root and these names are not
# covered by vignettes/.gitignore.
stale <- setdiff(names(fig_state()), moved)
if (length(stale)) {
  message("Left in place, not written by this run: ", paste(stale, collapse = ", "),
          "\n  They are from an interrupted run. Delete them once you have",
          " checked which vignette they belong to.")
}

# Fail on a vignette whose chunks errored ---------------------------------
# knitr renders a failed chunk as `#> Error...` and carries on, so a run can
# report success while emitting a vignette that is a cascade of errors --
# which is exactly what happened to example8 on 2026-08-24, unnoticed until
# someone read the output. R CMD check does not catch this either: the error
# text is just text in a rendered .Rmd. Check it here, where it is produced.
#
# Scoped to what this run actually knitted, not to every rendered vignette in
# the directory. The precompile workflow rebuilds one vignette per job -- now
# by naming it rather than by holding back the other `.Rmd.orig` files -- and
# it cannot hide the rendered `.Rmd` files, which have to stay in place for the
# partial diff to make sense. Globbing the directory therefore judged a partial
# rebuild against vignettes it had not touched and was not shipping, so one
# known-bad vignette sitting in the tree would fail every partial rebuild, at
# the last step, after the compute had been spent. See #251.
#
# One `#> Error` line is not a chunk error. `bnec()` fits a set and reports any
# equation it could not fit, then returns the fit for the rest -- that is what
# `failed_models()` is for -- and `try()` prints that report as
# `#> Error : Failed to fit model <name>.`. Matching on `^#> Error` alone
# therefore refuses to ship a vignette whose chunks all succeeded, which is what
# stopped example8 on 2026-09-12 after 23 h of fitting: `ecxhormebc5` does not
# initialise on a Gamma identity fit with a log predictor, and the other
# fourteen equations of the set fitted normally.
#
# The exemption is written to the exact text and no wider. `bnec()` stopping
# because nothing fitted reports "None of the models fit successfully", and an
# ordinary chunk failure is `#> Error in ...`; both still fail here. A reported
# model failure is announced rather than passed over in silence, because a
# vignette in which many equations fail is worth looking at even though it is
# shippable.
model_failure <- "^#> Error : Failed to fit model [^ ]+\\.$"
rendered <- file_path_sans_ext(orig_files)
error_lines <- lapply(rendered, function(f) {
  grep("^#> Error", readLines(f, warn = FALSE), value = TRUE)
})
names(error_lines) <- rendered
reported <- lapply(error_lines, function(x) x[grepl(model_failure, x)])
genuine <- lapply(error_lines, function(x) x[!grepl(model_failure, x)])

for (f in rendered[lengths(reported) > 0]) {
  message("Equations reported as not fitted in ", basename(f), ": ",
          length(reported[[f]]), " (", paste(unique(reported[[f]]), collapse = "; "),
          "). Shippable, but check they are the ones you expect.")
}

errored <- rendered[lengths(genuine) > 0]
if (length(errored)) {
  detail <- vapply(errored, function(f) {
    ln <- readLines(f, warn = FALSE)
    i <- grep("^#> Error", ln)
    # A model bnec() reported as not fitted is exempt, per model_failure above,
    # so it is dropped before the first genuine error is identified.
    i <- i[!grepl(model_failure, ln[i])]
    # knitr wraps a long message onto following `#>` lines, so reporting only
    # the matched line yields a bare "#> Error:" that says nothing. Carry the
    # continuation lines of the first error through to the message.
    first <- ln[i[1]]
    j <- i[1] + 1
    while (j <= length(ln) && grepl("^#>", ln[j]) && !grepl("^#> Error", ln[j])) {
      first <- paste(first, sub("^#>\\s*", "", ln[j])); j <- j + 1
    }
    paste0("  ", basename(f), " (", length(i), " errored chunks): ", first)
  }, character(1))
  stop("Chunks errored while knitting:\n", paste(detail, collapse = "\n"),
       "\nFix the vignette source and re-run; do not ship this output.",
       call. = FALSE)
}
message("Precompiled without error: ",
        paste(basename(rendered), collapse = ", "))
