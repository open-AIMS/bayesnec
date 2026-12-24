#' Refit equations that fail the sampler diagnostics
#'
#' Refits each equation that fails \code{\link{check_sampling}} once and
#' prints its new diagnostics, including whether it still fails. For a grouped
#' fit the equations are selected separately at each level.
#'
#' @param x A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#'   \code{\link{bayesnecgroupfit}}.
#' @inheritParams check_sampling
#' @param weight_cutoff A \code{\link[base]{numeric}} vector of length 1 from 0
#'   to 1, the smallest share of the model weight an equation can have and
#'   still be refitted. Defaults to 0, which refits every equation that fails.
#' @param model Optional character vector of fitted equation names. If supplied,
#'   refit these equations irrespective of the diagnostics, at each level
#'   where they were fitted.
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
#' @details Each equation of a model-averaged set is fitted, including one
#' whose shape suits the data badly, and such an equation often both fails the
#' sampler diagnostics and receives almost no model weight: the variation its
#' curve cannot account for is counted as dispersion, and the sampler struggles
#' with the same mismatch. A check it fails says something about that curve and
#' nothing about the model-averaged estimates. An equation that fails is
#' therefore refitted only where its model weight is \code{weight_cutoff} or
#' more. The weights read are those of the level the equation was fitted at,
#' the printed rows give the weight each refitted equation had before its
#' refit, and a message names the equations left below the cutoff. Where every
#' failing equation falls below it the fit is returned unchanged. The default
#' of 0 refits every equation that fails. An equation named in \code{model} is
#' refitted whatever its weight, and the one equation of a
#' \code{\link{bayesnecfit}} has a weight of 1, so no cutoff excludes it.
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
#' Under a parallel \pkg{future} plan the selected equations are refitted in
#' parallel, and for a grouped fit the selected levels are, as
#' \code{\link{bnec}} and \code{\link{factorised_levels}} fit them: one plan
#' drives one of the two loops, a message states which, and a plan that is a
#' list drives both. Every rule those functions apply to a plan applies here.
#' A plan that resolves to a single worker refits one equation at a time and
#' takes no chains away from \pkg{brms}, and a list whose strategies are all
#' sequential refits one level at a time. The seed and the initial values of
#' every refit are decided in the calling session before any of them samples,
#' so a refit gives the same draws under any plan and in any order.
#'
#' Without \code{seed}, each equation is refitted under a new seed derived
#' from the seed recorded on it, which is the \code{seed} of the
#' \code{bnec()} call or, for a grouped fit, the seed of the level. The same
#' fit therefore gives the same refit, a refit of the result uses a further
#' seed, and the levels of a grouped fit keep separate seeds. The seed used is
#' recorded on the refitted equation. Where an equation records no seed, its
#' initial values and sampler seed are drawn from the session's random number
#' stream. A supplied \code{seed} is used as given; for a grouped fit, it
#' determines a separate seed for each level, as in
#' \code{\link{factorised_levels}}. Passing the seed the fit was made with
#' draws the initial values it started from, and can reproduce its chains,
#' including a chain that did not converge. \code{seed = NA} refits without a
#' seed.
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
                          divergence_cutoff = 0.00125, weight_cutoff = 0,
                          model = NULL, ...) {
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
            paste(weight_labels(left, grouped), collapse = ", "), ".")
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
  # A plan carries what one level's refit needs rather than that level's fit:
  # future sends one plan to a worker, and the recovered equations are the
  # same fitted objects.
  plans <- lapply(changed, function(i) {
    fit <- fits[[i]]
    equations <- recover_prebayesnecfit(fit)
    args <- recorded_expand_args(list(fit), method = fit_weights_method(fit),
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
  level_plan <- plan_group_levels(
    length(plans),
    max(vapply(plans, function(plan) nrow(plan$selected), numeric(1)))
  )
  # Read the option here, not in the worker: future does not export options,
  # so a multisession worker would see it unset.
  cache_root <- getOption("cmdstanr_write_stan_file_dir")
  concurrent <- level_plan$concurrent
  # narrow_environment() keeps only the names listed below, so that a worker is
  # not sent this frame, which holds every level's fits.
  refit_level <- narrow_environment(
    function(plan) {
      level_dots <- dots
      if (!is.null(seeds)) level_dots[["seed"]] <- seeds[plan$index]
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
        return(refit_selected(plan, level_dots, divergence_cutoff))
      }
      # As group_method() labels a level, without sending a worker the whole
      # grouped object to reach one level's fit.
      with_level_error(plan$level, with_level_label(
        plan$level, refit_selected(plan, level_dots, divergence_cutoff)
      ))
    },
    list(dots = dots, seeds = seeds, concurrent = concurrent,
         cache_root = cache_root, divergence_cutoff = divergence_cutoff)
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
#' @details One equation is fitted at a \code{\link{bayesnecfit}} level, and
#' \code{fit_model_weights()} gives it a weight of 1, so no cutoff excludes it.
#'
#' @return \code{tab} with a \code{\link[base]{numeric}} \code{weight} column,
#' \code{NA} for a row whose level records no weight for that equation.
#'
#' @noRd
screen_weights <- function(tab, fits, levels) {
  weights <- lapply(fits, fit_model_weights)
  tab$weight <- vapply(seq_len(nrow(tab)), function(i) {
    w <- weights[[match(tab$level[i], levels)]][tab$model[i]]
    if (length(w) != 1L) NA_real_ else as.numeric(w)
  }, numeric(1))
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
#'
#' @return A \code{\link[base]{character}} vector as long as \code{nrow(rows)}.
#'
#' @noRd
weight_labels <- function(rows, grouped) {
  shown <- ifelse(is.na(rows$weight), "weight not read",
                  format(signif(rows$weight, 2), scientific = FALSE,
                         trim = TRUE))
  if (grouped) {
    paste0(rows$model, " at \"", rows$level, "\" (", shown, ")")
  } else {
    paste0(rows$model, " (", shown, ")")
  }
}

#' @noRd
refit_selected <- function(plan, dots, divergence_cutoff) {
  selected <- plan$selected
  expand_args <- plan$expand_args
  equations <- plan$equations
  originals <- recover_update_args(equations)
  recompile <- dots$recompile
  dots$recompile <- NULL
  set_plan <- plan_model_set(dots, nrow(selected), caller = "refit_failing")
  dots <- set_plan$brm_args
  derive_seed <- is.null(dots[["seed"]])
  # Decide the sampler settings, the seed and the initial values of every refit
  # here, before any of them samples, so that the draws depend on neither the
  # order the refits run in nor the process that makes them.
  steps <- lapply(seq_len(nrow(selected)), function(i) {
    refit_step(originals[[selected$model[i]]], selected$model[i],
               selected$divergent_ratio[i], dots, divergence_cutoff)
  })
  kept <- function(model, failure) {
    message("Could not refit ", model, ". Keeping the original fit. ", failure)
  }
  ready <- vapply(steps, function(step) is.null(step$failure), logical(1))
  for (step in steps[!ready]) kept(step$model, step$failure)
  sampled <- bnec_parallel_lapply(
    steps[ready],
    narrow_environment(function(step) {
      updated <- update_equation(step$equation, NULL, recompile, step$args,
                                 silent = TRUE)
      failure <- if (inherits(updated, "somethingwentwrong")) {
        conditionMessage(attr(updated$fit, "condition"))
      } else if (!isTRUE(ndraws(updated$fit) > 0)) {
        "The sampler returned no draws."
      } else if (!are_chains_correct(updated$fit, step$chains)) {
        paste0("Expected ", step$chains, " chains but received ",
               extract_simdat(updated)$chains, ".")
      }
      list(model = step$model, equation = updated, failure = failure)
    }, list(recompile = recompile)),
    parallel = set_plan$parallel
  )
  refitted <- character()
  for (result in sampled) {
    if (is.null(result$failure)) {
      equations[[result$model]] <- result$equation
      refitted <- c(refitted, result$model)
    } else {
      kept(result$model, result$failure)
    }
  }
  if (!length(refitted)) return(list(models = refitted))
  # Reuse scores before weighting. Restoring them afterwards could leave
  # weights computed from a different sample of draws.
  attr(equations, "reuse_criteria") <- setdiff(names(equations), refitted)
  averaging_seed <- if (derive_seed) {
    refit_seed(originals[[1]]$call_args$seed)
  } else {
    dots[["seed"]]
  }
  out <- with_averaging_seed(averaging_seed,
                             expand_updated_fits(equations, expand_args))
  previous <- plan$version
  out <- attach_version(out, previous[!previous$model %in% refitted, ])
  attr(out, "bnec_record") <- plan$record
  out <- attach_failed_models(out, plan$failed)
  out <- attach_expand_args(out, expand_args)
  list(fit = out, models = refitted)
}

#' Decide one refit, before anything samples
#'
#' @param equation A \code{\link{prebayesnecfit}} whose \code{call_args}
#' \code{recover_update_args()} has filled in.
#' @param model The name of the equation.
#' @param divergent_ratio The proportion of divergent draws the screen found.
#' @param dots The sampler arguments, with \code{recompile} removed.
#' @param divergence_cutoff The divergence cutoff of the screen.
#'
#' @details The seed and the initial values are drawn in the calling session,
#' not where the refit samples, so that one fit gives one refit whatever plan
#' is in effect. An equation that records no seed draws its values from the
#' session's stream, in the order of the screen rather than the order the
#' refits are dispatched.
#'
#' @return A \code{\link[base]{list}} with \code{model}, \code{equation},
#' \code{args}, \code{chains} and \code{failure}, the last \code{NULL} unless
#' no initial values could be drawn.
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
    init <- tryCatch(refit_inits(equation, args[["seed"]], chains),
                     error = function(e) e)
    if (inherits(init, "error")) {
      failure <- paste0("No new initial values could be drawn: ",
                        conditionMessage(init), " Supply `init` to set them.")
    } else {
      args["init"] <- list(init)
    }
  }
  list(model = model, equation = equation, args = args, chains = chains,
       failure = failure)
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
refit_inits <- function(equation, seed, chains) {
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
  # Rebuilding repeats the messages and warnings of the original fit.
  prior <- suppressWarnings(suppressMessages(prepare(rec$prior, "priors")))
  fitted <- fitted_user_prior(fit)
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
#' records an absent bound as \code{""}. Bounds are compared only for class
#' \code{"b"}: \pkg{brms} adds a lower bound of zero to a standard deviation.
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
      if (col %in% c("lb", "ub")) v[p$class != "b"] <- ""
      v
    })
    sort(do.call(paste, c(values, sep = "\r")))
  }
  identical(rows(a), rows(b))
}
