## Loading precompiled fits from a store, instead of fitting them.
##
## GENERATED FILE -- do not edit here.
## Source: grouping-structures/R/keys.R + shim/fit_store_body.R
## Regenerate with: Rscript analysis/build_shim.R <path to this file>
##
## example8 fits 189 models. Run in sequence at the cluster's four cores that
## is the better part of a day, which is longer than the walltime and far
## longer than a vignette should take to rebuild after a prose edit. The
## compendium at open-AIMS/grouping-structures runs every one of those models
## as its own array task and writes the assembled fits to a store; this file
## is how the store reaches the render.
##
## Set BAYESNEC_FIT_STORE to the directory. Leave it unset and nothing here
## does anything, so an ordinary precompile is unaffected.
## keys_sha256: 2c23a2b19cdd7d44

## The key a stored fit is filed under.
##
## The same key is computed in two places that never see each other's code: here,
## from the call this compendium extracted out of the vignette source, and in
## bayesnec's shim/fit_store.R, from the call the vignette actually makes while
## it is being knitted. Agreement between the two is what makes the store
## trustworthy, so the key is derived from the call and the data rather than from
## a name either side chooses. A vignette edit that changes a fit call changes
## its key, the render finds nothing under it, and the render stops -- which is
## the whole point. Keying by name instead would have loaded the old fit under
## the new code and said nothing.
##
## Kept free of every dependency but digest, because this file is copied verbatim
## into bayesnec and has to behave identically there.

FIT_FUNS <- c("bnec", "refit_joint", "refit_failing")

## The fitting functions whose first argument is a fitted object rather than a
## data frame. refit_joint() refits a bayesnecgroupfit or a bayesnechurdlefit as
## one model, and refit_failing() refits the equations of a set that fail
## check_sampling(), so what each is handed is the result of an earlier call in
## the same vignette. There is no `data` to digest, and keying on the call alone
## would file two refits of two different fits under one key.
FIT_FUNS_ON_FIT <- c("refit_joint", "refit_failing")

## The argument each of those takes the fitted object in. They differ:
## refit_joint() is a generic over a fit and names it `object`, and
## refit_failing() names it `x`. Read it from here rather than assuming
## `object`, which was the only case until refit_failing() was added.
FIT_FUN_OBJECT <- c(refit_joint = "object", refit_failing = "x")

fit_object_arg <- function(fn_name) {
  arg <- FIT_FUN_OBJECT[[fn_name]]
  if (is.null(arg)) {
    stop("no fitted-object argument is recorded for ", fn_name, "()",
         call. = FALSE)
  }
  arg
}

## bayesnec::bnec -> "bnec"; bnec -> "bnec"; anything else -> NA.
fit_fun_name <- function(e) {
  if (!is.call(e)) return(NA_character_)
  nm <- e[[1L]]
  if (is.call(nm) && as.character(nm[[1L]]) %in% c("::", ":::")) {
    nm <- nm[[3L]]
  }
  if (!is.name(nm)) return(NA_character_)
  nm <- as.character(nm)
  if (nm %in% FIT_FUNS) nm else NA_character_
}

## A call reduced to text that does not depend on how it was written.
##
## match.call() against the real definition names every argument and puts them in
## the formals' order, so `bnec(f, d)` and `bnec(data = d, formula = f)` normalise
## to the same string. The arguments are then sorted by name, which the formals'
## order already almost gives but which `...` arguments do not follow. `data` is
## dropped and digested separately: it is a whole data frame, and deparsing one
## would be both enormous and dependent on print width.
##
## The fitted object is dropped for the same reason and on the same terms, but
## only for the functions that take one: it names the fit being refitted, and
## what identifies that fit is its own key rather than the symbol the vignette
## happened to bind it to. joint_key() digests the key in its place.
##
## refit_joint() is a generic, and the definition matched against here is the
## generic rather than the method, so only the fit is named by match.call() and
## everything else keeps whatever name the call gave it. Matching against the
## method would normalise `model` and `formula` as well, but it would mean the
## two sides choosing a method -- by class during the render and from the
## prerequisite's own function here -- and the whole value of this file is that
## both sides reach the same string without consulting each other.
##
## deparse() with a wide cutoff rather than deparse1(), because the file has to
## run under the R in the container as well as here.
normalise_fit_call <- function(cl, fn_name = fit_fun_name(cl)) {
  if (is.na(fn_name)) {
    stop("not a bayesnec fitting call: ", paste(deparse(cl), collapse = " "))
  }
  def <- get(fn_name, envir = asNamespace("bayesnec"))
  cl <- match.call(def, cl, expand.dots = TRUE)
  cl$data <- NULL
  if (fn_name %in% FIT_FUNS_ON_FIT) {
    cl[[fit_object_arg(fn_name)]] <- NULL
  }
  args <- as.list(cl)[-1L]
  if (length(args)) {
    args <- args[order(names(args))]
  }
  parts <- vapply(seq_along(args), function(i) {
    paste0(names(args)[[i]], "=",
           paste(deparse(args[[i]], width.cutoff = 500L), collapse = " "))
  }, character(1L))
  paste(c(fn_name, parts), collapse = ";")
}

## The data frame is digested rather than deparsed. Both sides build it by
## running the vignette's own preparation code, so the objects are identical
## rather than merely equivalent, and digest() on the object itself is then both
## exact and cheap. It is exact about the things that decide a fit and are easy
## to change by accident: row order, factor levels and their order, and the
## numeric values to full precision.
fit_key <- function(cl, data, fn_name = fit_fun_name(cl)) {
  substr(digest::digest(list(call = normalise_fit_call(cl, fn_name),
                             data = data),
                        algo = "sha256"), 1L, 16L)
}

## A joint refit is keyed on its call and on the key of the fit it refits.
##
## The dependency is part of the identity rather than beside it: change the
## grouped fit's call and its key changes, so the joint refit's key changes with
## it and the render stops at the joint chunk instead of loading a refit of the
## previous draft. That is the same contract the data digest keeps for every
## other call in the store, reached the only way it can be reached for a call
## that is handed a fit rather than data.
##
## The list element is named `depends_on` rather than `data`, which keeps a
## joint refit's key out of the space fit_key() addresses even where a
## prerequisite key and a data frame happened to digest alike.
joint_key <- function(cl, depends_on, fn_name = fit_fun_name(cl)) {
  substr(digest::digest(list(call = normalise_fit_call(cl, fn_name),
                             depends_on = depends_on),
                        algo = "sha256"), 1L, 16L)
}

## ---------------------------------------------------------------------------
## The shim
## ---------------------------------------------------------------------------
##
## Replaces bnec() and refit_joint() for the duration of a
## precompile with functions that load a fit from the store instead of running
## one. Installed only when BAYESNEC_FIT_STORE names a directory, so an ordinary
## precompile is untouched.
##
## What the reader sees is unaffected: knitr echoes the chunk's source, so the
## vignette still shows the bnec() call the analysis was actually run from. What
## changes is only that the call is answered from a file rather than by sampling
## for the twenty minutes it took on the cluster.
##
## A key that is not in the store stops the render. That is the design and not a
## limitation. The alternative -- falling back to fitting -- would turn a
## vignette edit that nobody noticed into a twenty-two hour render, or worse,
## into a render where one chunk was fitted fresh and the rest came from a store
## built against a different draft.

## The oldest bayesnec a store may have been fitted with.
##
## The key covers the call and the data, not the code that answers the call, so
## a store fitted before a change to what bayesnec fits still resolves every key
## and loads without complaint. PR #409 changed the default priors and left
## Version at 2.1.3.39, which is what the store assembled on 2026-09-18 records;
## 2.1.3.40 is the first version that can only be a build after it (#413).
##
## A minimum rather than equality with the installed version, because most
## version bumps change nothing example8 fits: 2.1.3.41 (#397) changes the
## disp() centring of negbinomial and beta_binomial fits, and example8 fits
## Gamma and Beta. Equality would turn every such bump into a refit of 189
## models with no number changed. In exchange the value has to be raised by
## hand, by the change that does alter what example8 fits.
##
## First added to the copy in bayesnec (PR #432, #413), then to
## shim/fit_store_body.R in the compendium, so that regenerating the copy
## keeps it.
FIT_STORE_MIN_BAYESNEC <- "2.1.3.44"

## Refuse a store whose MANIFEST records a bayesnec older than the minimum.
##
## The version is read from the MANIFEST that analysis/assemble_store.R writes.
## Its `bayesnec:` line is the version the manifest was built against, and the
## assembly refuses a set whose units were fitted by any other, so it is also
## the version the units of the last assembly were fitted with. It certifies
## that assembly, not every file in the directory: notes/example8_fit_store.md
## gives the cases where an older fit survives it. Compared with
## numeric_version() rather than as a string, under which "2.1.3.100" sorts
## before "2.1.3.40".
##
## A store with no MANIFEST, or with none recording a version, is not refused:
## the compendium's key check creates a store of empty files with no MANIFEST
## and installs this shim against it, and that gate has to keep working. It is
## reported instead, so that an unchecked store does not read as a checked one.
## Leading space before `bayesnec:` is allowed, so that a padded line is checked
## rather than taken for a missing one.
fit_store_check_version <- function(manifest,
                                    minimum = FIT_STORE_MIN_BAYESNEC) {
  lines <- if (file.exists(manifest)) readLines(manifest, warn = FALSE)
  version_line <- "^[[:space:]]*bayesnec:"
  recorded <- trimws(sub(version_line, "",
                         grep(version_line, lines, value = TRUE)))
  if (!length(recorded)) {
    message("  The store records no bayesnec version, so it was not checked ",
            "against the minimum of ", minimum, ".")
    return(invisible(NA_character_))
  }
  # assemble_store.R writes one `bayesnec:` line. The first is read so that a
  # hand-edited MANIFEST cannot turn one version into a vector of them.
  recorded <- recorded[[1L]]
  have <- numeric_version(recorded, strict = FALSE)
  if (is.na(have)) {
    stop("the fit store's MANIFEST records bayesnec \"", recorded, "\", which ",
         "is not a version number.\n  MANIFEST: ", manifest, call. = FALSE)
  }
  if (have < numeric_version(minimum)) {
    stop("the fit store was fitted with bayesnec ", recorded, ", and example8 ",
         "needs a store fitted with ", minimum, " or later.\n",
         "  MANIFEST: ", manifest, "\n",
         "  Fits from an older bayesnec were made by code that has since\n",
         "  changed what example8 fits, so they are not what this render\n",
         "  would produce. Refit the store in the grouping-structures\n",
         "  compendium. First rename the cluster's old units/ and store/\n",
         "  directories: the units and joint jobs skip a file that exists,\n",
         "  and their keys do not include the version, so old fits would be\n",
         "  reused. Then run ./hpc/deploy.sh --ref <bayesnec commit>, fetch the\n",
         "  store with ./hpc/fetch-store.sh, and point BAYESNEC_FIT_STORE at\n",
         "  it. notes/example8_fit_store.md in bayesnec gives the steps.",
         call. = FALSE)
  }
  invisible(recorded)
}

fit_store_install <- function(store = Sys.getenv("BAYESNEC_FIT_STORE"),
                              envir = globalenv()) {
  if (!nzchar(store)) return(invisible(FALSE))
  if (!dir.exists(store)) {
    stop("BAYESNEC_FIT_STORE is set to \"", store, "\", which is not a ",
         "directory.", call. = FALSE)
  }
  manifest <- file.path(store, "MANIFEST")
  message("Fit store: ", normalizePath(store))
  if (file.exists(manifest)) {
    message(paste0("  ", readLines(manifest, warn = FALSE), collapse = "\n"))
  }
  # Checked before any shim is assigned, so a refused store leaves bnec() and
  # the other fitting functions as they were.
  fit_store_check_version(manifest)
  for (nm in FIT_FUNS) {
    assign(nm, fit_store_shim(nm, store), envir = envir)
  }
  invisible(TRUE)
}

fit_store_shim <- function(fn_name, store) {
  force(fn_name); force(store)
  function(...) {
    cl <- sys.call()
    caller <- parent.frame()
    def <- get(fn_name, envir = asNamespace("bayesnec"))
    mcl <- match.call(def, cl, expand.dots = TRUE)
    key <- if (fn_name %in% FIT_FUNS_ON_FIT) {
      joint_key(cl, fit_store_prereq_key(mcl, fn_name, caller), fn_name)
    } else {
      if (is.null(mcl$data)) {
        stop("the fit store needs `data` named or matched in the call to ",
             fn_name, "().", call. = FALSE)
      }
      fit_key(cl, eval(mcl$data, caller), fn_name)
    }
    path <- file.path(store, paste0(key, ".rds"))
    if (!file.exists(path)) {
      fit_store_miss(key, cl, fn_name, store)
    }
    message("fit store: ", key, " <- ", basename(path))
    # Every object the store hands back is stamped with the key it came from, so
    # that a later call which refits it can name its prerequisite without being
    # told. The compendium reaches the same key by following the variable back to
    # the earlier fit call in the vignette source, which is a different route to
    # the same string -- and two routes that agree is the property the whole
    # store rests on.
    obj <- fit_store_rebuild_display(readRDS(path))
    attr(obj, "fit_store_key") <- key
    obj
  }
}

## Rebuild the stored values of a fit saved before either of two bayesnec
## changes: bands and no-effect summaries read at the observed levels of a group
## term that spans the series, and the NSEC as the no-effect estimate of a
## hormesis threshold equation.
##
## amend() rebuilds both from the stored draws without sampling, so the object
## holds the values bnec() now stores. A current fit is returned unchanged.
fit_store_rebuild_display <- function(obj) {
  ns <- asNamespace("bayesnec")
  # A bayesnec version without a test has nothing of that kind to rebuild.
  tests <- c("needs_observed_rebuild", "needs_ne_rebuild")
  tests <- tests[vapply(tests, exists, logical(1), envir = ns,
                        inherits = FALSE)]
  if (!length(tests)) {
    return(obj)
  }
  tests <- lapply(tests, get, envir = ns)
  stale <- function(fit) {
    any(vapply(tests, function(test) isTRUE(test(fit)), logical(1)))
  }
  rebuild <- function(fit) {
    if (!inherits(fit, c("bayesmanecfit", "bayesnecfit")) || !stale(fit)) {
      return(fit)
    }
    stored <- if (inherits(fit, "bayesmanecfit")) fit$w_pred_vals else
      fit$pred_vals
    message("fit store: rebuilding the stored display and no-effect values")
    bayesnec::amend(fit, resolution = nrow(stored$data))
  }
  # A grouped fit holds only its level fits and their metadata, so rebuilding
  # each level is what amend() on the grouped fit does.
  if (inherits(obj, "bayesnecgroupfit")) {
    obj$fits <- lapply(obj$fits, rebuild)
    return(obj)
  }
  rebuild(obj)
}

## The key of the fit a joint refit was handed.
##
## Read off the object rather than off the symbol, because the symbol is not
## evidence: a variable rebound between the grouped fit and the joint refit would
## still be called `fits_herb`. The stamp is only on an object this shim
## returned, so a missing one means the fit reaching refit_joint() is not the one
## the compendium planned against, and that is reported rather than guessed
## around.
fit_store_prereq_key <- function(mcl, fn_name, caller) {
  arg <- fit_object_arg(fn_name)
  if (is.null(mcl[[arg]])) {
    stop("the fit store needs `", arg, "` named or matched in the call to ",
         fn_name, "().", call. = FALSE)
  }
  obj <- eval(mcl[[arg]], caller)
  dep <- attr(obj, "fit_store_key")
  if (is.null(dep)) {
    stop("the fit handed to ", fn_name, "() did not come from the fit store.\n",
         "  object: ", paste(deparse(mcl[[arg]], width.cutoff = 500L),
                             collapse = " "), "\n",
         "  A refit is keyed on the key of the fit it refits, so that fit has\n",
         "  to be one the store answered. It is not, which means something\n",
         "  between the two calls returned a new object -- screen_models() and\n",
         "  amend() both do. Refit from the object the fitting call returned,\n",
         "  or teach the compendium about the step in between.",
         call. = FALSE)
  }
  dep
}

## A miss is reported with everything needed to find the cause: the key, the
## normalised form of the call the key was computed from, and what the store does
## hold. Without the normalised form the only information is that two hashes
## differ, which says nothing about which argument moved.
fit_store_miss <- function(key, cl, fn_name, store) {
  idx <- file.path(store, "index.csv")
  held <- if (file.exists(idx)) {
    d <- utils::read.csv(idx, stringsAsFactors = FALSE)
    paste0("  ", d$key, "  ", d$target, "  (", d$n_units, " units)",
           collapse = "\n")
  } else {
    "  (no index.csv in the store)"
  }
  stop("no stored fit under key ", key, "\n",
       "  call: ", paste(deparse(cl, width.cutoff = 500L), collapse = " "), "\n",
       "  normalised: ", normalise_fit_call(cl, fn_name), "\n",
       "  the store holds:\n", held, "\n",
       "  This call has changed since the store was built. Rebuild it in the\n",
       "  grouping-structures compendium: analysis/build_manifest.R, then the\n",
       "  array, then analysis/assemble_store.R.", call. = FALSE)
}
