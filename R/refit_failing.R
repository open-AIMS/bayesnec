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
#'   e.g. \code{iter}, \code{warmup}, \code{thin}, \code{control} and
#'   \code{seed}. If you supply sampler settings, the usual
#'   \code{\link[=update.bnecfit]{update}} defaults apply. Specify
#'   \code{warmup} as well as \code{iter} to fix the length of warmup.
#'   Supplying only \code{recompile} retains the defaults below.
#'
#' @details With no sampler settings in \code{...}, the number of iterations of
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
#' draws. If sampling raises an error, a message names the equation and the
#' original fit is kept. Inspect the printed rows before deciding whether to
#' refit again or to remove any equations with \code{\link{screen_models}}.
#'
#' The weights and estimates are recomputed once per changed set using the
#' recorded \code{x_range}, \code{resolution}, \code{sig_val} and
#' \code{loo_controls}. The weights use the stored scores of equations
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
  invalid <- intersect(names(dots), c(
    "newdata", "data", "data2", "formula", "formula.", "family", "prior",
    "stanvars", "force_fit", "x_range", "resolution", "sig_val", "loo_controls",
    "file", "fit", "testmode"
  ))
  if (length(invalid)) {
    stop("Only sampler settings can change. Use update() to change ",
         paste(invalid, collapse = ", "), ".", call. = FALSE)
  }

  grouped <- is_bayesnecgroupfit(x)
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
  rows <- list()
  for (j in seq_along(changed)) {
    i <- changed[j]
    result <- refit_selected(fits[[i]], plans[[j]], dots, divergence_cutoff)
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
  use_defaults <- !length(dots)
  refitted <- character()
  for (i in seq_len(nrow(selected))) {
    m <- selected$model[i]
    eq <- originals[[m]]
    args <- dots
    if (use_defaults) {
      sim <- extract_simdat(eq)
      # brms can reset warmup when iter changes.
      args <- list(iter = ceiling(1.6 * sim$iter), warmup = sim$warmup)
      if (divergence_failed(selected$divergent_ratio[i], divergence_cutoff)) {
        control <- attr(eq$fit$fit@sim$samples[[1]], "args")$control
        args$control <- list(adapt_delta = max(0.99, control$adapt_delta,
                                              eq$call_args$control$adapt_delta))
      }
    }
    updated <- update_equation(eq, NULL, recompile, args, silent = TRUE)
    if (inherits(updated, "somethingwentwrong")) {
      level <- selected$level[i]
      message("Could not refit ", m, if (nzchar(level)) paste0(" at level ", level),
              ". Keeping the original fit. ",
              conditionMessage(attr(updated$fit, "condition")))
    } else {
      equations[[m]] <- updated
      refitted <- c(refitted, m)
    }
  }
  if (!length(refitted)) return(list(fit = x, models = refitted))
  # Reuse scores before weighting. Restoring them afterwards could leave
  # weights computed from a different sample of draws.
  attr(equations, "reuse_criteria") <- setdiff(names(equations), refitted)
  out <- expand_updated_fits(equations, expand_args)
  previous <- stored_version(x)
  out <- attach_version(out, previous[!previous$model %in% refitted, ])
  attr(out, "bnec_record") <- bnec_record(x)
  out <- attach_failed_models(out, x[["failed_models"]])
  out <- attach_expand_args(out, expand_args)
  list(fit = out, models = refitted)
}
