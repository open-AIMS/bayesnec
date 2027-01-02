#' Refit equations that fail the sampler diagnostics
#'
#' By default, refits each equation that fails \code{\link{check_sampling}}
#' once and prints its new diagnostics, including whether it still fails.
#' For a grouped fit the equations are selected separately at each level.
#'
#' @param x A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#'   \code{\link{bayesnecgroupfit}}.
#' @inheritParams check_sampling
#' @param model Optional character vector of fitted equation names. If supplied,
#'   refit these equations at each level where they were fitted, regardless of
#'   the diagnostics and model weights.
#' @param weight_cutoff A \code{\link[base]{numeric}} vector of length 1 from 0
#'   to 1. Skip failing equations with a model weight below this value.
#'   Defaults to 0, which refits every equation that fails.
#' @param ... Named sampler arguments passed to \code{\link[brms]{update.brmsfit}},
#'   using their full names. Accepted arguments are \code{iter}, \code{warmup},
#'   \code{thin}, \code{chains}, \code{control}, \code{init}, \code{seed},
#'   \code{cores}, \code{threads}, \code{opencl}, \code{future}, \code{backend},
#'   \code{refresh}, \code{silent}, \code{stan_model_args} and \code{recompile}.
#'   Supply \code{seed} and \code{init} directly, outside \code{control}.
#'   If you supply \code{iter}, \code{warmup}, \code{thin}, \code{chains} or
#'   \code{control}, the usual \code{\link[=update.bnecfit]{update}} defaults
#'   apply in place of those below. Specify \code{warmup} as well as
#'   \code{iter} to fix the length of warmup. The other arguments retain the
#'   defaults below.
#'
#' @details An equation with little model weight contributes little to the
#' model average. To skip refitting such equations, set \code{weight_cutoff}
#' to the smallest weight to include. For a grouped fit, the cutoff applies
#' to the weights at each level. A failing equation with a missing weight
#' is still refitted. The single equation of a \code{\link{bayesnecfit}}
#' has weight 1.
#'
#' A message names the failing equations below the cutoff and gives their
#' weights. The printed table shows the weight of each refitted equation
#' before the refit alongside its new diagnostics. Skipped equations remain
#' in the set and their weights can change when other equations are refitted.
#'
#' Unless \code{...} supplies \code{iter}, \code{warmup},
#' \code{thin}, \code{chains} or \code{control}, the number of iterations of
#' each selected equation is increased by 60% (rounded up), retaining its
#' warmup and thinning interval. For an equation that exceeds the divergence
#' cutoff, \code{adapt_delta} is raised to 0.99 if it was lower.
#' With the \code{\link{bnec}} defaults this gives 16,000 iterations including
#' 8,000 for warmup, retaining 8,000 draws per chain in place of 2,000.
#' Keeping the additional draws may increase the effective sample size.
#' Pseudo-BMA and stacking compare predictive scores for the same observations
#' or groups. The number of draws used to estimate those scores can differ
#' among equations. The size of the model-averaged sample is limited by the
#' equation with the fewest draws.
#'
#' Each refit starts new chains, including warmup, and replaces the previous
#' draws. The chains start from new initial values, drawn under the seed of
#' the refit from the priors of the equation, as \code{\link{bnec}} draws
#' them. Without new values, \pkg{brms} would start each chain where the
#' original chain started, and a chain that did not converge because of where
#' it started would start there again. Initial values supplied to
#' \code{bnec()} are not reused; supply \code{init} to set them.
#' If sampling raises an error, returns no draws or returns fewer chains
#' than requested, a message names the equation and the original fit is kept.
#' Inspect the printed rows before deciding whether to refit again or to
#' remove any equations with \code{\link{screen_models}}.
#'
#' Under a parallel \pkg{future} plan, \code{refit_failing()} refits the
#' selected equations or, for a grouped fit, the selected levels in parallel.
#' As in \code{\link{factorised_levels}}, a single strategy applies to one
#' loop. With a list of strategies the first applies to levels and the
#' second to equations within each level, even if only one level needs a
#' refit. When several workers refit equations in parallel, each samples
#' its chains in sequence unless you supply \code{cores}.
#'
#' An \pkg{rstan} fit made with \code{stan_model_args = list(save_dso = FALSE)}
#' omits the compiled model when sent to another R session. If \pkg{rstan}
#' cannot load the compiled model, \code{refit_failing()} recompiles it once
#' with the same initial values and seed. Set \code{recompile = FALSE} to
#' keep the original fit in that case, or \code{recompile = TRUE} to
#' request compilation from the outset.
#'
#' The calling session prepares the sampler settings and draws the default
#' initial values before any refit starts. For the same starting random
#' number stream, the choice of plan and the order of completion do not
#' affect the refits or the model averages. The conditions for reproducible
#' sampling in \code{\link{bnec}} also apply here.
#'
#' Without \code{seed}, each equation is refitted under a new seed derived
#' from the seed recorded on it, which is the \code{seed} of the
#' \code{bnec()} call or, for a grouped fit, the seed of the level. The same
#' fit therefore gives the same refit, a refit of the result uses a further
#' seed, and the levels of a grouped fit keep separate seeds. The seed used is
#' recorded on the refitted equation. Where an equation records no seed, the
#' calling session draws the initial values and a random sampler seed from its
#' own stream. The equation remains unseeded for subsequent refits.
#' A supplied \code{seed} is used as given. For a grouped fit, it
#' determines a separate seed for each level, as in
#' \code{\link{factorised_levels}}. Passing the seed the fit was made with
#' draws the initial values it started from, and can reproduce its chains,
#' including a chain that did not converge. Use \code{seed = NA} to ignore
#' the recorded seed and draw from the session's stream.
#'
#' The weights and estimates are recomputed once per changed set using the
#' recorded \code{x_range}, \code{resolution}, \code{sig_val} and
#' \code{loo_controls}. The model weights and the model-averaging draw are
#' computed under the supplied \code{seed}, or without one under a seed
#' derived as above from the seed recorded on the first equation of the set.
#' The weights use the stored scores of equations
#' that were not refitted. With \code{loo_controls$refit = TRUE}, only
#' the new fits may require further sampling to score omitted groups.
#' For a set weighted by exact K-fold scores, first
#' use \code{amend(x, loo_controls = list(leave_out = "group"))}, then
#' recompute the K-fold scores and weights after refitting.
#' Use \code{update()} for a joint fit or a whole hurdle fit.
#'
#' @return An object of the class of \code{x}, unchanged if no equation is
#'   named and either none fails or every failing equation falls below
#'   \code{weight_cutoff}. The original \code{\link{bnec_record}} and
#'   \code{\link{failed_models}} are kept. \code{\link{bnec_version}}
#'   identifies the installation used for each equation.
#'
#' @examples
#' \dontrun{
#' data(manec_example)
#' fit <- refit_failing(manec_example)
#' fit <- refit_failing(manec_example, weight_cutoff = 0.01)
#' fit <- refit_failing(fit, model = "nec4param", iter = 4000,
#'                      warmup = 1000, seed = 17, recompile = TRUE)
#' }
#' @export
refit_failing <- function(x, rhat_cutoff = 1.01, ess_cutoff = 400,
                          divergence_cutoff = 0.00125, model = NULL,
                          weight_cutoff = 0, ...) {
  if (is_bayesnecjointfit(x)) {
    stop("A joint fit has one posterior. Use update() to refit it.",
         call. = FALSE)
  }
  if (is_bayesnechurdlefit(x)) {
    stop("Use update() for a hurdle fit or refit_failing() on its growth",
         " or survival component.", call. = FALSE)
  }
  check_weight_cutoff(weight_cutoff)
  grouped <- is_bayesnecgroupfit(x)
  if (grouped && "prior" %in% ...names()) {
    stop("refit_failing() accepts only sampler settings and reuses the",
         " fitted priors. To change them, use bnec(..., factorise = TRUE)",
         " with a list named by level.", call. = FALSE)
  }
  if (grouped) group_method(x, NULL, function(fit, lev) NULL)
  screen <- function(fit) {
    check_sampling(fit, rhat_cutoff, ess_cutoff, divergence_cutoff)
  }
  fits <- if (grouped) x$fits else list(x)
  levels <- if (grouped) x$levels else ""
  tab <- screen(x)
  if (!grouped) tab$level <- ""
  tab <- screen_weights(tab, fits, levels)
  if (is.null(model)) {
    failing <- tab[tab$failed, , drop = FALSE]
    below <- weight_below(failing$weight, weight_cutoff)
    selected <- failing[!below, , drop = FALSE]
    left <- failing[below, , drop = FALSE]
  } else {
    if (!is.character(model) || !length(model) || !all(model %in% tab$model)) {
      stop("Supply fitted equation names in model. Available equations: ",
           paste(unique(tab$model), collapse = ", "), ".", call. = FALSE)
    }
    selected <- tab[tab$model %in% model, , drop = FALSE]
    left <- tab[0, , drop = FALSE]
  }
  if (nrow(left)) {
    message("Not refitted, below weight_cutoff = ", weight_cutoff, ": ",
            paste(weight_labels(left, grouped, weight_cutoff), collapse = ", "),
            ".")
  }
  if (!nrow(selected)) {
    message(if (nrow(left)) {
      paste0("No equation that failed the sampler screen received ",
             weight_cutoff, " or more of the model weight. The fit is",
             " returned unchanged; name an equation in model to refit it",
             " whatever its weight, or lower weight_cutoff.")
    } else {
      "All equations passed the sampler screen. No equations refitted."
    })
    return(x)
  }

  dots <- list(...)
  if (length(dots) && (is.null(names(dots)) || any(!nzchar(names(dots))) ||
                       anyDuplicated(names(dots)))) {
    stop("Name each sampler argument once.", call. = FALSE)
  }
  # Partial argument matching in brm() can bypass the chain count check.
  invalid <- setdiff(names(dots), c(
    "iter", "warmup", "thin", "chains", "control", "init", "seed",
    "cores", "threads", "opencl", "future", "backend", "refresh", "silent",
    "stan_model_args", "recompile"
  ))
  # The cmdstanr backend merges control into the arguments to sample().
  nested <- intersect(names(dots$control), c("data", "seed", "init"))
  if (length(nested)) invalid <- c(invalid, paste0("control$", nested))
  if (length(invalid)) {
    stop("Unsupported refit arguments: ", paste(invalid, collapse = ", "),
         ". See ?refit_failing for sampler settings or use update() to",
         " change the model.", call. = FALSE)
  }

  changed <- which(levels %in% selected$level)
  # Check all selected levels before starting a potentially long first refit.
  plans <- lapply(changed, function(i) {
    fit <- fits[[i]]
    equations <- recover_prebayesnecfit(fit)
    method <- fit_weights_method(fit)
    # Subsetting the weights table can strip the method from the weight vector.
    if (is.null(method) && is_bayesmanecfit(fit)) {
      method <- attr(fit, "bnec_expand_args")$loo_controls$weights$method
    }
    args <- recorded_expand_args(list(fit), method = method,
                                 fam_tag = equations[[1]]$fit$family$family)
    check_refit_scores(equations, args$loo_controls)
    sel <- selected[selected$level == levels[i], , drop = FALSE]
    check_refit_chains(equations[sel$model], dots[["chains"]])
    list(index = i, level = if (grouped) levels[i] else NULL,
         selected = sel, equations = equations, expand_args = args,
         version = stored_version(fit), record = bnec_record(fit),
         failed = fit[["failed_models"]])
  })
  # Pooled means pair draws by position, so levels need independent streams.
  seeds <- if (grouped && !is.null(dots$seed) && !is.na(dots$seed)) {
    group_level_seeds(length(levels), dots$seed)
  }
  recompile <- dots[["recompile"]]
  dots$recompile <- NULL
  # Prepare all levels here. A level worker has its own random number stream
  # even when it refits just one equation.
  prepare <- function(plan) {
    sel <- plan$selected
    originals <- recover_update_args(plan$equations)
    args <- dots
    if (!is.null(seeds)) args$seed <- seeds[plan$index]
    plan$steps <- lapply(seq_len(nrow(sel)), function(i) {
      refit_step(originals[[sel$model[i]]], sel$model[i],
                 sel$divergent_ratio[i], args, divergence_cutoff)
    })
    ready <- vapply(plan$steps, function(step) is.null(step$failure), logical(1))
    for (step in plan$steps[!ready]) {
      message("Could not refit ", step$model, ". Keeping the original fit. ",
              step$failure)
    }
    plan$steps <- plan$steps[ready]
    if (!length(plan$steps)) return(NULL)
    seed <- args[["seed"]]
    if (is.null(seed)) seed <- refit_seed(originals[[1]]$call_args$seed)
    # A single equation can also draw a random subset for its LOO score.
    if (is.null(seed) || is.na(seed)) {
      seed <- sample.int(.Machine$integer.max, 1L)
    }
    plan$averaging_seed <- seed
    plan
  }
  plans <- lapply(plans, function(plan) {
    if (!grouped) return(prepare(plan))
    with_level_error(plan$level, with_level_label(plan$level, prepare(plan)))
  })
  plans <- Filter(Negate(is.null), plans)
  if (!length(plans)) return(x)
  level_plan <- if (grouped) {
    n_models <- max(vapply(plans, function(plan) length(plan$steps), integer(1)))
    plan_group_levels(length(plans), n_models, caller = "refit_failing")
  } else {
    list(dispatch = FALSE, concurrent = FALSE)
  }
  # Read the option here, not in the worker: future does not export options,
  # so a multisession worker would see it unset.
  cache_root <- getOption("cmdstanr_write_stan_file_dir")
  concurrent <- level_plan$concurrent
  # narrow_environment() keeps only the names listed below, so that a worker is
  # not sent this frame, which holds every level's fits.
  refit_level <- narrow_environment(
    function(plan) {
      if (concurrent) {
        # Two levels refit the same equations, so with recompile = TRUE they
        # would write the same Stan program at once. Restore the option on
        # exit, in case the plan evaluates in this session.
        old <- options(
          cmdstanr_write_stan_file_dir = worker_stan_cache_dir(cache_root)
        )
        on.exit(options(old), add = TRUE)
      }
      if (is.null(plan$level)) {
        return(refit_selected(plan, recompile))
      }
      # As group_method() labels a level, without sending a worker the whole
      # grouped object to reach one level's fit.
      with_level_error(plan$level, with_level_label(
        plan$level, refit_selected(plan, recompile)
      ))
    },
    list(recompile = recompile, concurrent = concurrent, cache_root = cache_root)
  )
  results <- if (concurrent) {
    bnec_parallel_lapply(plans, refit_level, parallel = TRUE)
  } else {
    # Dispatch one level at a time: future_lapply() relays messages only when
    # it collects. Entering a future still hands the inner strategy of a
    # nested plan to the equation loop.
    lapply(plans, function(plan) {
      if (level_plan$dispatch) {
        bnec_parallel_lapply(list(plan), refit_level, parallel = TRUE)[[1]]
      } else {
        refit_level(plan)
      }
    })
  }
  rows <- list()
  for (j in seq_along(results)) {
    result <- results[[j]]
    if (!length(result$models)) next
    i <- plans[[j]]$index
    fits[[i]] <- result$fit
    after <- screen(result$fit)
    after <- after[after$model %in% result$models, , drop = FALSE]
    # The weight the selection read, not the weight after the refit, so that
    # the rows show why the equations below the cutoff were left.
    sel <- plans[[j]]$selected
    after$weight <- sel$weight[match(after$model, sel$model)]
    after <- after[, c("model", "weight",
                       setdiff(names(after), c("model", "weight")))]
    if (grouped) after <- cbind(level = levels[i], after)
    rows[[length(rows) + 1L]] <- after
  }
  if (!length(rows)) return(x)
  print(do.call(rbind, rows), row.names = FALSE)
  if (!grouped) return(fits[[1]])
  x$fits <- fits
  x$level_seeds <- NULL
  x
}

#' Refuse a weight cutoff that is not a share of the model weight
#'
#' @param weight_cutoff The value supplied by the caller.
#'
#' @return \code{weight_cutoff}, invisibly, or an error.
#'
#' @noRd
check_weight_cutoff <- function(weight_cutoff) {
  chk_number(weight_cutoff)
  if (weight_cutoff < 0 || weight_cutoff > 1) {
    stop("weight_cutoff is a share of the model weight, so it must be from 0",
         " to 1; got ", weight_cutoff, ".", call. = FALSE)
  }
  invisible(weight_cutoff)
}

#' The model weight of each row of a sampler screen
#'
#' @param tab The table \code{check_sampling()} returns, with a \code{level}
#' column.
#' @param fits The fit of each level, in the order of \code{levels}.
#' @param levels The levels, or \code{""} for a fit that is not grouped.
#'
#' @details The single equation of a \code{\link{bayesnecfit}} has weight 1.
#'
#' @return \code{tab} with a \code{\link[base]{numeric}} \code{weight} column,
#' \code{NA} for a row whose level records no weight for that equation.
#'
#' @noRd
screen_weights <- function(tab, fits, levels) {
  tab$weight <- 1
  for (i in seq_along(fits)) {
    if (!is_bayesmanecfit(fits[[i]])) next
    rows <- tab$level == levels[i]
    tab$weight[rows] <- model_weights_for(fits[[i]], tab$model[rows],
                                          allow_missing = TRUE)
  }
  tab
}

#' Which equations received less than the cutoff share of the model weight
#'
#' An unknown weight does not exclude an equation: a refit the user asked for
#' is skipped only on a weight that was read.
#'
#' @param weight The weights of the rows screened.
#' @param cutoff The smallest share an equation can receive and still be
#' refitted.
#'
#' @return A \code{\link[base]{logical}} vector as long as \code{weight}.
#'
#' @noRd
weight_below <- function(weight, cutoff) {
  !is.na(weight) & weight < cutoff
}

#' Name the equations left below the weight cutoff, with their weights
#'
#' @param rows Rows of the screen table, each with \code{level}, \code{model}
#' and \code{weight}.
#' @param grouped Whether the fit is a \code{\link{bayesnecgroupfit}}, whose
#' levels weight their equations separately.
#' @param cutoff The smallest weight eligible for refitting.
#'
#' @return A \code{\link[base]{character}} vector as long as \code{nrow(rows)}.
#'
#' @noRd
weight_labels <- function(rows, grouped, cutoff) {
  # Rounding up to the cutoff would suggest the equation qualified.
  rounded <- signif(rows$weight, 2)
  shown <- as.character(ifelse(rounded >= cutoff, rows$weight, rounded))
  shown[shown == as.character(cutoff)] <- paste0("<", cutoff)
  if (grouped) {
    paste0(rows$model, " at \"", rows$level, "\" (", shown, ")")
  } else {
    paste0(rows$model, " (", shown, ")")
  }
}

#' @noRd
refit_selected <- function(plan, recompile) {
  equations <- plan$equations
  steps <- plan$steps
  set_plan <- plan_model_set(steps[[1]]$args, length(steps),
                             caller = "refit_failing")
  # Attach the fit only here. Sending it in both the step and the level's
  # equations would serialise every selected fit twice.
  steps <- lapply(steps, function(step) {
    step$equation <- equations[[step$model]]
    step$equation$call_args <- step$call_args
    step$args$cores <- set_plan$brm_args$cores
    step
  })
  sampled <- bnec_parallel_lapply(
    steps,
    narrow_environment(function(step) sample_refit(step, recompile),
                       list(recompile = recompile)),
    parallel = set_plan$parallel
  )
  versions <- plan$version
  refitted <- character()
  for (result in sampled) {
    if (is.null(result$failure)) {
      equations[[result$model]] <- result$equation
      versions[versions$model == result$model, ] <- result$version
      refitted <- c(refitted, result$model)
    } else {
      message("Could not refit ", result$model, ". Keeping the original fit. ",
              result$failure)
    }
  }
  if (!length(refitted)) return(list(models = refitted))
  # Reuse scores before weighting. Restoring them afterwards could leave
  # weights computed from a different sample of draws.
  attr(equations, "reuse_criteria") <- setdiff(names(equations), refitted)
  if (isFALSE(recompile)) attr(equations, "recompile") <- FALSE
  out <- with_averaging_seed(plan$averaging_seed,
                             expand_updated_fits(equations, plan$expand_args))
  # Exact leave-one-group-out refits use the sampler seed during expansion.
  # Restore missing seeds afterwards so the next refit draws a fresh one.
  for (result in sampled) {
    if (!is.null(result$failure)) next
    if (!is.null(result$seed) && !is.na(result$seed)) next
    if (is_bayesmanecfit(out)) {
      out$mod_fits[[result$model]]$call_args["seed"] <- list(result$seed)
    } else {
      out$call_args["seed"] <- list(result$seed)
    }
  }
  out <- attach_version(out, versions)
  attr(out, "bnec_record") <- plan$record
  out <- attach_failed_models(out, plan$failed)
  out <- attach_expand_args(out, plan$expand_args)
  list(fit = out, models = refitted)
}

#' @noRd
sample_refit <- function(step, recompile) {
  # rstan can start chain processes before drawing a missing seed.
  # Give all chains the same sampler seed, regardless of the core count.
  args <- step$args
  args$seed <- step$rng_seed
  fit <- function(recompile) {
    with_averaging_seed(step$rng_seed, update_equation(
      step$equation, NULL, recompile, args, silent = TRUE
    ))
  }
  failed <- function(reason) list(model = step$model, failure = reason)
  updated <- fit(recompile)
  if (inherits(updated, "somethingwentwrong")) {
    reason <- conditionMessage(attr(updated$fit, "condition"))
    # rstan signals a simple error before sampling if this process cannot
    # load the compiled model. Never retry an error from sampling itself.
    if (!invalid_stan_model(reason)) return(failed(reason))
    if (isFALSE(recompile)) {
      return(failed(paste0("Use recompile = TRUE to rebuild the model. ",
                           reason)))
    }
    if (!is.null(recompile)) return(failed(reason))
    message("Recompiling ", step$model,
            " because rstan cannot load the compiled model in this R session.")
    updated <- fit(TRUE)
    if (inherits(updated, "somethingwentwrong")) {
      return(failed(conditionMessage(attr(updated$fit, "condition"))))
    }
  }
  if (!isTRUE(ndraws(updated$fit) > 0)) {
    return(failed("The sampler returned no draws."))
  }
  if (!are_chains_correct(updated$fit, step$chains)) {
    return(failed(paste0("Expected ", step$chains, " chains but received ",
                         extract_simdat(updated)$chains, ".")))
  }
  list(model = step$model, equation = updated, seed = step$args[["seed"]],
       version = version_table(step$model, version_record()))
}

#' Sampler settings and initial values for one refit
#'
#' @param equation A \code{\link{prebayesnecfit}} with recovered call arguments.
#' @param model The name of the equation.
#' @param divergent_ratio The proportion of divergent draws.
#' @param dots The sampler arguments, with \code{recompile} removed.
#' @param divergence_cutoff The divergence cutoff of the screen.
#'
#' @return A list of the model name, call and sampler arguments, chain count,
#' seed for R and any failure to draw initial values.
#'
#' @noRd
refit_step <- function(equation, model, divergent_ratio, dots,
                       divergence_cutoff) {
  args <- dots
  if (!any(c("iter", "warmup", "thin", "chains", "control") %in%
             names(dots))) {
    sim <- extract_simdat(equation)
    # brms can reset warmup when iter changes.
    args$iter <- ceiling(1.6 * sim$iter)
    args$warmup <- sim$warmup
    if (divergence_failed(divergent_ratio, divergence_cutoff)) {
      control <- attr(equation$fit$fit@sim$samples[[1]], "args")$control
      args$control <- list(adapt_delta = max(
        0.99, control$adapt_delta, equation$call_args$control$adapt_delta
      ))
    }
  }
  chains <- args$chains
  if (is.null(chains)) chains <- extract_simdat(equation)$chains
  if (is.null(dots[["seed"]])) {
    args$seed <- refit_seed(equation$call_args$seed)
  }
  failure <- NULL
  # brms restarts every chain from the recorded init unless given another.
  if (!"init" %in% names(dots)) {
    init <- tryCatch(refit_chain_inits(equation, args[["seed"]], chains),
                     error = function(e) e)
    if (inherits(init, "error")) {
      failure <- paste0("No new initial values could be drawn: ",
                        conditionMessage(init), " Supply `init` to set them.")
    } else {
      args["init"] <- list(init)
    }
  }
  rng_seed <- args[["seed"]]
  if (is.null(rng_seed) || is.na(rng_seed)) {
    rng_seed <- sample.int(.Machine$integer.max, 1L)
  }
  list(model = model, call_args = equation$call_args, args = args,
       chains = chains, rng_seed = rng_seed, failure = failure)
}

#' The seed of a refit made without a seed
#'
#' @param seed The seed recorded on the equation, or \code{NULL} or \code{NA}.
#'
#' @details The same \code{seed} always gives the same result, which differs
#' from \code{seed}, so a second refit does not repeat the first. The
#' generator is named, as in \code{\link{group_level_seeds}}, and the session's
#' stream is restored.
#'
#' @return An \code{\link[base]{integer}} seed, or \code{NULL} where
#' \code{seed} is \code{NULL} or \code{NA}.
#'
#' @noRd
refit_seed <- function(seed) {
  if (is.null(seed) || (length(seed) == 1 && is.na(seed))) return(NULL)
  with_preserved_rng_state({
    suppressWarnings(set.seed(seed, kind = "Mersenne-Twister",
                              normal.kind = "Inversion",
                              sample.kind = "Rejection"))
    sample.int(.Machine$integer.max, 1L)
  })
}

#' Initial values for a refit, drawn as bnec() draws them
#'
#' @param equation A \code{\link{prebayesnecfit}} whose \code{call_args}
#'   \code{recover_update_args()} has filled in.
#' @param seed The sampler seed of the refit, or \code{NULL} or \code{NA}.
#' @param chains The number of chains of the refit.
#'
#' @details The priors are rebuilt from the recorded call, so that the seed an
#' equation was fitted with gives the values it started from. Where the
#' rebuilt priors differ from the priors the equation was fitted with, as
#' after a change to the defaults, the values are drawn from the fitted priors.
#'
#' @return The \code{init} argument for \code{\link[brms]{brm}}: a list
#'   with one element per chain, or \code{"random"} where the search failed.
#'
#' @noRd
refit_chain_inits <- function(equation, seed, chains) {
  rec <- equation$call_args
  fit <- equation$fit
  recorded <- function(name, default) {
    if (is.null(rec[[name]])) default else rec[[name]]
  }
  prepare <- function(prior, what) {
    brm_args <- list(family = fit$family, prior = prior, chains = chains)
    if (!is.null(seed)) brm_args$seed <- seed
    fit_bayesnec(
      formula = equation$bayesnecformula, data = fit$data,
      model = equation$model, brm_args = brm_args, skip_check = TRUE,
      prior_type = recorded("prior_type", "uninformative"),
      asymptote_observed = recorded("asymptote_observed", TRUE),
      predictor_scale = recorded("predictor_scale", "auto"),
      model_survival = rec$model_survival, x_control = rec$x_control,
      prepare = what
    )
  }
  fitted <- fitted_user_prior(fit)
  # A joint fit can inherit a prior absent from its recorded call. Without
  # it the defaults may be impossible to rebuild, as at an unobserved control.
  prior <- tryCatch(
    suppressWarnings(suppressMessages(prepare(rec[["prior"]], "priors"))),
    error = function(e) {
      if (is.null(fitted)) stop(e)
      fitted
    }
  )
  if (!is.null(fitted) && !same_priors(prior, fitted)) prior <- fitted
  if (is.null(seed) || (length(seed) == 1 && is.na(seed))) {
    return(prepare(prior, "init"))
  }
  # The initial-value search resets the session's stream from the seed.
  with_preserved_rng_state(prepare(prior, "init"))
}

#' The priors a fit was given, without the rows brms added
#'
#' @param fit A \code{\link[brms]{brmsfit}}.
#'
#' @return A \code{\link[brms]{brmsprior}}, or \code{NULL} where the fit
#'   does not record the source of each prior.
#'
#' @noRd
fitted_user_prior <- function(fit) {
  prior <- fit$prior
  if (is.null(prior) || !"source" %in% names(prior)) return(NULL)
  prior[prior$source == "user", , drop = FALSE]
}

#' Whether two prior sets hold the same rows, in any order
#'
#' @param a,b Objects of class \code{\link[brms]{brmsprior}}.
#'
#' @details A blank bound and \code{NA} compare equal, because a fitted object
#' records an absent bound as \code{""}. Curve and group-level starts depend
#' on their bounds. \pkg{brms} adds a lower bound of zero to a pooled
#' standard deviation. A group without bounds inherits the pooled bounds.
#'
#' @return A \code{\link[base]{logical}} value.
#'
#' @noRd
same_priors <- function(a, b) {
  cols <- c("prior", "class", "coef", "group", "resp", "dpar", "nlpar",
            "lb", "ub")
  rows <- function(p) {
    p <- as.data.frame(p)
    values <- lapply(cols, function(col) {
      v <- if (col %in% names(p)) as.character(p[[col]]) else
        rep("", nrow(p))
      v[is.na(v)] <- ""
      if (col %in% c("lb", "ub")) v[!p$class %in% c("b", "sd")] <- ""
      if (col == "lb") {
        pooled_sd <- p$class == "sd" & !nzchar(p$group)
        v[pooled_sd & !nzchar(v)] <- "0"
      }
      v
    })
    sort(do.call(paste, c(values, sep = "\r")))
  }
  identical(rows(a), rows(b))
}
