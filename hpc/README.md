# Precompiling the vignettes on the AIMS HPC

The `bayesnec` vignettes are precompiled: `vignettes/precompile.R` knits each
`.Rmd.orig` to a `.Rmd`, and it is the `.Rmd` that is committed and shipped.
The pkgdown articles in `vignettes/articles/` are precompiled in the same way,
named by their stem as a vignette is, and their output is copied back to
`vignettes/articles/`. A
full precompile is days of wall clock on a workstation, and #190 requires one
across every vignette before the next release. This directory moves that work
to the cluster.

The image holds the toolchain — R, cmdstan, `brms`, and the packages the
vignettes load — and does not hold `bayesnec`. The job installs `bayesnec` from
the checked-out source into a job-local library at start-up. One image therefore
precompiles a vignette from any branch, and the statement in `example7` that its
case studies are computed at build time so that they track the version of the
package they ship with remains true whichever branch is being built.

## The command

```sh
./hpc/build.sh                          # once, and again only when a dependency changes
./hpc/precompile-hpc.sh example7        # deploy, submit, wait, collect
```

`precompile-hpc.sh` copies the working tree — not the commit — to
`/export/scratch/$USER/bayesnec-precompile`, copies the image if the cluster does
not already hold that exact image, submits, waits, and copies back the vignette's
`.Rmd` and the figures the run wrote. Nothing else is copied back. What was sent
is recorded in `PROVENANCE` in the job directory.

Named vignettes are optional; with none it precompiles all of them. `--no-wait`
returns the job id instead of blocking, and `--fetch` collects a run submitted
that way.

Settings live in `hpc/local.conf`, which is gitignored; copy
`hpc/local.conf.example` and edit it. An account name, a login node and a path on
one person's disk are not the repository's business, so they are kept out of it.
An environment variable overrides the file.

`HOST` is required and is the only one that usually has to be set: the cluster as
`ssh` would take it. `DEST` defaults to `/export/scratch/<account>/bayesnec-precompile`.

`SIF` is the image on this machine, and is needed to build one and to copy it to
the cluster the first time. Once the cluster holds an image matching
`hpc/image.lock` it can stay unset, and `precompile-hpc.sh` checks the remote
image against the lock instead. Under WSL, build it somewhere other than the
repository: the repository is on a 9p mount where unpacking the base image takes
an order of magnitude longer. Whatever it is called locally, it is copied to the
cluster under one fixed name.

`APPTAINER_TMPDIR` chooses where `build.sh` unpacks the base image. It needs about
15 GB on a local Linux filesystem; `build.sh` refuses a tmpfs or a 9p mount,
because the extraction of tens of thousands of small files is what decides how
long the build takes.

## Building the image

Built on a workstation with `apptainer` and copied across. That is not a
preference. Verified on the AIMS HPC login node on 2026-09-10: the cluster
provides singularity 3.6.3, and

```
FATAL: could not use fakeroot: no mapping entry found in /etc/subuid for <account>
```

so a definition file with a `%post` section cannot be built there by an
unprivileged account. `singularity exec docker://…` does work, so an image that
needs no `%post` could be pulled on the cluster; this one needs cmdstan compiled
into it. Singularity 3.6.3 is also the minimum these scripts need: `singularity
exec --env` was added in 3.6.0, and the job sets the library and startup-file
paths that way.

The consequence is small under this design. The image changes when a dependency
changes, not when the package or the branch changes, so the copy is rare rather
than per-run, and `precompile-hpc.sh` skips it when the cluster already holds a
byte-identical image.

`build.sh` writes `hpc/image.lock` from a manifest generated inside the image,
and appends the SHA-256 of the `.sif` file.

## Image identity

Precompiling in a container makes the committed `.Rmd` files depend on the
image's R, cmdstan and package versions rather than on whichever workstation ran
them. That is an improvement in reproducibility, and it makes the image part of
what the output should record.

`hpc/image.lock` is that record, and it is committed. It states the base image
digest, the R and cmdstan versions, the repository the packages were resolved
from, the version of every package installed in the image -- read from
`installed.packages()`, so the transitive ones brms brings in are named as well
as the ones asked for -- and the SHA-256 of the image file. Before anything is
fitted, `run.precompile` compares the SHA-256 of the image it has been given with
the one in the lock file and refuses to run on a mismatch. Rebuilding the image
is therefore a change that has to be made deliberately, on a pull request, and
cannot alter committed vignette output as a side effect.

`./hpc/build.sh --check` performs the same comparison locally, by digest alone,
and reads the manifest only to report what differs.

Two things the lock does not do. The SHA-256 is of the file, and a squashfs image
is not bit-reproducible, so a rebuild from an unchanged definition file still
produces a different digest, a lock commit and a fresh copy to the cluster. And
the package repository is pinned by date while `cmdstanr` comes from r-universe,
which is not; the definition file asserts the `cmdstanr` version instead, so a
rebuild that would pick up a different one fails rather than quietly changing
what the vignettes were built with.

## The Stan program cache

Every vignette is precompiled with the `cmdstanr` backend. `cmdstanr` writes each
Stan program to a file named after a hash of its source and keeps the compiled
executable beside it, so a program is reused only where its Stan source is
identical, and is recompiled otherwise. `rstan`, the `brms` default, has no
equivalent cache that survives a session.

Measured on `example7` over 2026-09-09 and 2026-09-10 — six data-handling
conventions across four datasets, model-averaged over the declining candidate
set, 320 individual model fits and 304 distinct Stan programs:

| run | Stan cache | result |
|---|---|---|
| first | cold, all 304 programs compiled | 309 min end to end |
| second | warm, nothing recompiled | 147 min of fitting; still running at 4 h 31 m |

What the cache is worth depends on how much sampling the vignette does. On
`example4`, which compiles 14 programs, a cold run took 13 m 58 s and a warm one
13 m 06 s, and the warm run wrote nothing -- the 28 cache files were unchanged in
name, size and modification time. The `example7` figures above are as reported on
#306: they establish that 304 programs were compiled cold and none warm, and the
second run had not finished when it was last observed, so they do not on their
own give a warm total to set against the cold 309 min.

The cache lives under `/export/scratch/$USER/bayesnec-stan-cache`, outside any
job directory, and is shared between vignettes, between runs and between
branches. `BAYESNEC_STAN_CACHE` overrides the location.

It is keyed on the toolchain, in a subdirectory named from the base image digest
and the cmdstan version. `cmdstanr` names a cached program after a hash of its
Stan source and nothing else, so the executable beside it records neither the
cmdstan that produced it nor the compiler. Sharing one directory across images
would hand a run binaries built by a different one, which is the guarantee the
image check exists to give. Changing the base image or cmdstan therefore starts
a cold cache; changing an R package does not, because it cannot change the
binary that a given Stan source compiles to.

The second run also showed a cost that is not fitting: extracting `ecx()` and
`nsec()` from 24 model-averaged fits took over two hours on its own, because each
call solves across every posterior draw of thirteen equations. That is a property
of the vignette rather than of the build, but it is why the job is sized for a
day rather than for the sampling alone.

## One task at a time

The array is submitted with `%1`, so tasks run in sequence. `cmdstanr` does not
lock the compile cache: two tasks needing the same Stan program would write the
same `.stan` file and run `make` on the same executable path at the same time.
Vignettes share programs wherever a family and equation coincide, so this is not
hypothetical.

Serialising affects wall clock only on the first, cold run. Once the cache is
warm the tasks read it rather than write it, and the `%1` can be raised
deliberately.

`%1` orders one array and not two. The cache is shared between runs and between
branches, which is the point of it, so two array jobs submitted independently
would collide in exactly the way `%1` prevents within one. `precompile-hpc.sh`
therefore refuses to deploy while a `bnec-precompile` job of the account's is
queued or running -- which it must do in any case, because a second deployment
would rewrite the source tree and `vignettes.txt` underneath the tasks of the
first that have not yet started.

## Fits computed elsewhere

`example8` fits 189 models. In sequence on the four cores this job asks for that
is the better part of a day, which is longer than the walltime above and far
longer than a vignette should take to rebuild after a prose correction. Every one
of those fits is independent of every other, and this job cannot exploit that:
`precompile.R` knits one chunk after another.

The compendium at
[open-AIMS/grouping-structures](https://github.com/open-AIMS/grouping-structures)
runs them instead. It reads the fit calls out of `example8.Rmd.orig`, splits each
model set into one array task per equation --- per equation and level, for the
calls with `crf(..., by = )` and `factorise = TRUE` --- reassembles them with `c.bnecfit()`, and writes the nine
objects the vignette expects to a store. Set `BAYESNEC_FIT_STORE` to that
directory and `vignettes/fit_store.R` answers `bnec()` and `refit_joint()` from it
instead of sampling.

```sh
BAYESNEC_FIT_STORE=/export/scratch/$USER/grouping-structures/store \
  ./hpc/precompile-hpc.sh example8
```

A fit is filed under a hash of the call and a digest of the data it was given,
and `vignettes/fit_store.R` recomputes that hash during the render. A call the
store does not hold stops the render at that chunk, naming the key it wanted and
the keys the store has. It does not fall back to fitting: a vignette edit nobody
noticed would otherwise turn into a day-long render, or into one chunk fitted
fresh among eight from a store built against a different draft.

What this does not change is which sampler produced the numbers. The compendium
sets `brms.backend` to `cmdstanr` as `precompile.R` does, installs `bayesnec`
from a commit it records in its own `hpc/bayesnec.lock`, and runs inside this
image --- the same one, checked against the same `image.lock`.

Two consequences follow. The store is a few gigabytes of `brmsfit`
objects, so it stays on scratch beside the job rather than being fetched. And an
assembled model set is not bit-identical to one from a single `bnec()` call: each
equation is, because the vignette's `seed` reaches `brm()` either way, but
`expand_manec()` draws from the session's random number stream to build the
averaged prediction grid, and a session that has just fitted seventeen other
equations is at a different point in that stream. `bnec()` documents the same
thing for its own parallel model loop under *Fitting a model set in parallel*.

`vignettes/fit_store.R` is generated in the compendium and copied here; it
records the digest of the source it was built from. Edit it there.

## The CI route

`.github/workflows/precompile-vignettes.yaml` also runs `precompile.R`. It
installs `cmdstanr` and the cmdstan version `hpc/image.lock` records (#313), so
both routes sample with the same back end and the same cmdstan. A diff between a
render made there and one made here is therefore a difference in the package
rather than in the sampler.

The R packages are still not the same. The runner takes R from `setup-r` and
every R package from the package manager's current snapshot, while the image
pins R, `brms` and the rest by `hpc/image.lock`. `brms` is what writes the Stan
program, so a different `brms` is a different program rather than a different
sampler, and that is why this remains the route for a render whose numbers will
be quoted.

The compiled-program cache is not the same either. This job's cache is a
directory on shared scratch and is read by every run, every vignette and every
branch. A GitHub Actions cache is scoped to the branch: a run restores entries
created on its own ref or on the default branch, and `master` is the default
branch while this workflow is dispatched on `dev` or on a `precompile/**`
branch. Repeated runs against one ref therefore warm each other and nothing
else, and the first run on a new branch is cold in every leg --- including the
cmdstan installation, which is 10 to 15 minutes of compiling. Seeding those
entries from the default branch would need a run on `master`, which nothing
currently does.

## Failure and the exit status

`knitr` renders a chunk that errored as `#> Error…` and carries on, so a
precompile can report success while emitting a vignette that is a cascade of
errors. That happened to `example8` on 2026-08-24 and was not noticed until
someone read the output; `R CMD check` does not catch it either, because the
error text is only text in a rendered `.Rmd`.

`precompile.R` therefore greps what it knitted and stops. Under `Rscript` that
exits non-zero, `set -e` in `run.precompile` turns it into a failed job, and the
outputs are staged into `out/<vignette>/` only after that check has passed. A
failed run leaves nothing to collect, which is what `--fetch` reports.

## The package source

A direct run of `vignettes/precompile.R` loads the repository checkout with
`pkgload`, with unexported objects kept unavailable. The log reports the
package version and source path before knitting starts. This prevents an older
installation in a user library from producing output attributed to the branch.

The HPC job sets `BAYESNEC_PRECOMPILE_PACKAGE=installed` because it has already
installed the deployed checkout into a job-local library and verified the
resolved package path. The explicit setting keeps that installed-build check
while direct and CI runs use the source checkout by default.

## Changing a dependency

The image names the packages it installs. Adding a dependency to `bayesnec`
therefore requires a rebuild, and the job checks for this before it samples.
`R CMD INSTALL` fails on a missing `Depends` or `Imports`. The step after it
asserts, in addition, the packages `precompile.R` loads and the packages the
vignette being built attaches with `library()` or `require()` — read from the
vignette source, because three of them, `bayesplot`, `posterior` and `cmdstanr`,
appear in no field of `DESCRIPTION`. Anything else in `Suggests` is reported
when missing rather than asserted: `testthat` is one, and an image for
precompiling vignettes has no reason to hold it.

Rebuild with `./hpc/build.sh`, commit the changed `hpc/image.lock`, and state on
the pull request that the image changed and what it changed to.

## Files

| file | what it is |
|---|---|
| `bayesnec-precompile.def` | the image definition; base pinned by digest |
| `build.sh` | builds the image locally and writes `image.lock` |
| `image.lock` | the image's identity, committed |
| `precompile-hpc.sh` | deploy, submit, wait, collect |
| `run.precompile` | the SLURM array task: install, knit, stage |
