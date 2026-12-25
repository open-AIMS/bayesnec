#' Refit equations that fail the sampler diagnostics
#'
#' Refits each equation that fails \code{\link{check_sampling}} once and
#' prints its new diagnostics, including whether it still fails. For a grouped
#' fit the equations are selected separately at each level.
#'
#' @param x A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#'   \code{\link{bayesnecgroupfit}}.
#' @inheritParams check_sampling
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
#' @details Unless \code{...} supplies \code{iter}, \code{warmup},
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
#' @return An object of the class of \code{x}, unchanged if no equation
#'   fails and none is named. The original \code{\link{bnec_record}} and
#'   \code{\link{failed_models}} are kept. \code{\link{bnec_version}}
#'   identifies the installation used for each equation.
#'
#' @examples
#' \dontrun{
#' data(manec_example)
#' fit <- refit_failing(manec_example)
#' fit <- refit_failing(fit, model = "nec4param", iter = 4000,
#'                      warmup = 1000, seed = 17, recompile = TRUE)
#' }
#' @export
refit_failing <- function(x, rhat_cutoff = 1.01, ess_cutoff = 400,
                          divergence_cutoff = 0.00125, model = NULL, ...) {
  if (is_bayesnecjointfit(x)) {
    stop("A joint fit has one posterior. Use update() to refit it.",
         call. = FALSE)
  }
  if (is_bayesnechurdlefit(x)) {
    stop("Use update() for a hurdle fit or refit_failing() on its growth",
         " or survival component.", call. = FALSE)
  }
  grouped <- is_bayesnecgroupfit(x)
  if (grouped) group_method(x, NULL, function(fit, lev) NULL)
  screen <- function(fit) {
    check_sampling(fit, rhat_cutoff, ess_cutoff, divergence_cutoff)
  }
  tab <- screen(x)
  if (is.null(model)) {
    selected <- tab[tab$failed, , drop = FALSE]
  } else {
    if (!is.character(model) || !length(model) || !all(model %in% tab$model)) {
      stop("Supply fitted equation names in model. Available equations: ",
           paste(unique(tab$model), collapse = ", "), ".", call. = FALSE)
    }
    selected <- tab[tab$model %in% model, , drop = FALSE]
  }
  if (!nrow(selected)) {
    message("All equations passed the sampler screen. No equations refitted.")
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

  fits <- if (grouped) x$fits else list(x)
  levels <- if (grouped) x$levels else ""
  if (!grouped) selected$level <- ""
  changed <- which(levels %in% selected$level)
  # Check all selected levels before starting a potentially long first refit.
  plans <- lapply(changed, function(i) {
    fit <- fits[[i]]
    equations <- recover_prebayesnecfit(fit)
    args <- recorded_expand_args(list(fit), method = fit_weights_method(fit),
                                 fam_tag = equations[[1]]$fit$family$family)
    check_refit_scores(equations, args$loo_controls)
    sel <- selected[selected$level == levels[i], , drop = FALSE]
    check_refit_chains(equations[sel$model], dots[["chains"]])
    list(selected = sel, equations = equations, expand_args = args)
  })
  # Pooled means pair draws by position, so levels need independent streams.
  seeds <- if (grouped && !is.null(dots$seed) && !is.na(dots$seed)) {
    group_level_seeds(length(levels), dots$seed)
  }
  rows <- list()
  for (j in seq_along(changed)) {
    i <- changed[j]
    if (!is.null(seeds)) dots$seed <- seeds[i]
    result <- if (grouped) {
      group_method(x, levels[i], function(fit, lev) {
        refit_selected(fit, plans[[j]], dots, divergence_cutoff)
      })
    } else {
      refit_selected(x, plans[[j]], dots, divergence_cutoff)
    }
    if (length(result$models)) {
      fits[[i]] <- result$fit
      after <- screen(result$fit)
      after <- after[after$model %in% result$models, , drop = FALSE]
      if (grouped) after <- cbind(level = levels[i], after)
      rows[[length(rows) + 1L]] <- after
    }
  }
  if (!length(rows)) return(x)
  print(do.call(rbind, rows), row.names = FALSE)
  if (!grouped) return(fits[[1]])
  x$fits <- fits
  x$level_seeds <- NULL
  x
}

#' @noRd
refit_selected <- function(x, plan, dots, divergence_cutoff) {
  selected <- plan$selected
  expand_args <- plan$expand_args
  equations <- plan$equations
  originals <- recover_update_args(equations)
  recompile <- dots$recompile
  dots$recompile <- NULL
  use_defaults <- !any(c("iter", "warmup", "thin", "chains", "control") %in%
                         names(dots))
  derive_seed <- is.null(dots[["seed"]])
  refitted <- character()
  for (i in seq_len(nrow(selected))) {
    m <- selected$model[i]
    eq <- originals[[m]]
    args <- dots
    if (use_defaults) {
      sim <- extract_simdat(eq)
      # brms can reset warmup when iter changes.
      args$iter <- ceiling(1.6 * sim$iter)
      args$warmup <- sim$warmup
      if (divergence_failed(selected$divergent_ratio[i], divergence_cutoff)) {
        control <- attr(eq$fit$fit@sim$samples[[1]], "args")$control
        args$control <- list(adapt_delta = max(0.99, control$adapt_delta,
                                              eq$call_args$control$adapt_delta))
      }
    }
    chains <- args$chains
    if (is.null(chains)) chains <- extract_simdat(eq)$chains
    if (derive_seed) args$seed <- refit_seed(eq$call_args$seed)
    failure <- NULL
    # brms restarts every chain from the recorded init unless given another.
    if (!"init" %in% names(dots)) {
      init <- tryCatch(refit_inits(eq, args[["seed"]], chains),
                       error = function(e) e)
      if (inherits(init, "error")) {
        failure <- paste0("No new initial values could be drawn: ",
                          conditionMessage(init), " Supply `init` to set them.")
      } else {
        args["init"] <- list(init)
      }
    }
    if (is.null(failure)) {
      updated <- update_equation(eq, NULL, recompile, args, silent = TRUE)
      failure <- if (inherits(updated, "somethingwentwrong")) {
        conditionMessage(attr(updated$fit, "condition"))
      } else if (!isTRUE(ndraws(updated$fit) > 0)) {
        "The sampler returned no draws."
      } else if (!are_chains_correct(updated$fit, chains)) {
        paste0("Expected ", chains, " chains but received ",
               extract_simdat(updated)$chains, ".")
      }
    }
    if (!is.null(failure)) {
      message("Could not refit ", m, ". Keeping the original fit. ", failure)
    } else {
      equations[[m]] <- updated
      refitted <- c(refitted, m)
    }
  }
  if (!length(refitted)) return(list(fit = x, models = refitted))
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
  previous <- stored_version(x)
  out <- attach_version(out, previous[!previous$model %in% refitted, ])
  attr(out, "bnec_record") <- bnec_record(x)
  out <- attach_failed_models(out, x[["failed_models"]])
  out <- attach_expand_args(out, expand_args)
  list(fit = out, models = refitted)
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
