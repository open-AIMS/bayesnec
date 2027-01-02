#' Factorised fits by level of a factor
#'
#' With a \code{by} column in \code{crf()} and \code{factorise = TRUE},
#' \code{\link{bnec}} fits the model set separately within each level of that
#' column, model-averaging within each level, and returns a
#' \code{\link{bayesnecgroupfit}}. \code{\link{crossed_group_weights}} computes
#' the model weights of every combination of per-level equations from the
#' per-level weights.
#'
#' @details Specify a common candidate set or match equations and sets
#' to observed levels by name. For example,
#' \code{crf(x, list(Cu = "ecxll5", Zn = c("nec3param", "nec4param")), by = toxicant)}
#' fits one equation for copper and averages over two for zinc. With
#' \code{factorise = FALSE}, specify one equation per level for a joint
#' model (see \code{\link{bayesnecjointfit}}).
#'
#' With \code{factorise = TRUE} each level is fitted separately, so
#' the levels share no parameters. Where the family has a dispersion parameter
#' (\code{sigma}, \code{shape} or \code{phi}), each level has its own, and
#' each level's model weights are computed from its own observations.
#' \code{\link{refit_joint}} fits the equation with the highest weight at each
#' level as one model, in which the dispersion parameter can be shared across
#' levels. Each level's fit records the formula without \code{by}, and the
#' returned object records the formula as written.
#'
#' To supply a prior for each level, name the entries of \code{prior} by
#' the observed levels of \code{by}. For the copper and zinc equations
#' above, use \code{prior = list(Cu = p_cu, Zn = list(nec3param = p_3,
#' nec4param = p_4))}, where \code{p_cu}, \code{p_3} and \code{p_4} are
#' \code{\link[brms]{brmsprior}} objects. A single \code{brmsprior} for a level
#' applies to all its equations. If a level is omitted, \code{\link{bnec}}
#' names it in a message and builds its priors from its own observations.
#' To reuse the fitted priors, pass \code{prior = get_priors(fit)} with
#' \code{factorise = TRUE}.
#'
#' A single \code{brmsprior} supplied to \code{bnec()} applies to all
#' levels. A list named by equation applies wherever each equation is
#' fitted, even if only one level uses it. Use each name once and keep
#' level and equation names in separate lists. If an outer name identifies
#' both a level and an equation, rename the level before fitting.
#'
#' With a grouped fit, \code{update()} takes one \code{brmsprior} for
#' all levels and \code{\link{amend}} takes \code{priors} as one
#' \code{brmsprior} or a list named by equation for the added equations.
#' \code{\link{refit_failing}} reuses the fitted priors.
#' \code{\link{refit_joint}} uses the curve priors from each level unless
#' a prior for the joint model overrides them.
#'
#' Where \code{family} is not given, it is chosen once, from the whole response,
#' with a message, and used at every level. A family chosen at each level
#' could differ between levels, and the levels' expected log predictive
#' densities would then not be comparable. With a two-block family such as
#' \code{hurdle_gamma}, each level is fitted as one two-block model.
#' \code{refit_joint()} cannot combine these models across levels.
#' \code{predictor_scale} is checked against the whole predictor before any
#' level is fitted.
#'
#' The data are checked as a whole before any level is fitted. A \code{by}
#' column that is numeric, has missing values or fewer than two levels, a
#' level with fewer than four observations, and a level observed at a single
#' concentration are refused. So is a group-level term or a \code{disp()}
#' term on the \code{by} column, which has one value within each level. A
#' level observed at only two concentrations gives a warning, because two
#' mean responses cannot identify an equation with more than two curve
#' parameters. A level whose response is at a bound of the family in every
#' observation is fitted with \code{ecxflat} alone, with a message.
#'
#' \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{nec}} and
#' \code{\link{ecnsec}} return one row per level by default; their \code{pool}
#' and \code{x_control} arguments combine the levels or set a common control.
#' \code{\link{bayesnecgroupfit}} describes the returned table.
#'
#' Under a parallel \pkg{future} plan, either the levels or the equations
#' within each level are fitted in parallel, and a message states which.
#' \pkg{future} evaluates a nested future sequentially unless the plan is a
#' list, so a plan of one strategy runs only one of the two loops in parallel.
#' With \emph{L} levels, at most \emph{M} equations per level and \emph{W}
#' workers, fitting levels in parallel takes up to \code{ceiling(L / W) * M}
#' rounds of one fit, and fitting equations in parallel takes up to
#' \code{L * ceiling(M / W)}. The levels are fitted in parallel only where
#' the upper bound is lower for that arrangement. A
#' plan that is a list, such as \code{plan(list(tweak(multisession, workers =
#' 2), tweak(multisession, workers = I(4))))}, fits the levels under its first
#' strategy and the equations under its second, and
#' \code{plan(list(sequential, ...))} fits the levels one at a time. No
#' argument of \code{bnec()} changes this. The article
#' \href{https://open-aims.github.io/bayesnec/articles/example8.html}{\emph{Grouping
#' and factor covariates}} gives an
#' example under \emph{Fitting the levels in parallel}.
#'
#' Each level is fitted under its own seed, generated in the calling session
#' before any level is fitted and derived from \code{seed} where one is passed.
#' The level's seed is used for every equation fitted at that level and for
#' the sampling of posterior draws that forms its model average, so the
#' estimates do not depend on the plan or the number of workers. With
#' \code{seed} the call is reproducible; without it, call
#' \code{\link[base]{set.seed}} before the call. The seeds are stored in the
#' \code{level_seeds} element of the returned object. \code{\link{bnec}}
#' describes the other effects of a plan on a fit.
#'
#' @seealso \code{\link{bnec}}, \code{\link{bayesnecformula}},
#' \code{\link{crossed_group_weights}}, \code{\link{bayesnecgroupfit}},
#' \code{\link{refit_joint}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$site <- rep(c("a", "b"), length.out = nrow(nec_data))
#' fit <- bnec(y ~ crf(x, "nec3param", by = site), data = nec_data,
#'             factorise = TRUE)
#' nec(fit)
#' crossed_group_weights(fit)
#' }
#'
#' @name factorised_levels
NULL

#' Fit each level of the \code{by} column separately
#'
#' The body of \code{bnec(..., factorise = TRUE)} where \code{crf()} has
#' \code{by}; see \code{?factorised_levels}.
#'
#' @param formula A \code{\link{bayesnecformula}} whose \code{crf()} term has
#' \code{by}.
#' @param data A \code{\link[base]{data.frame}}.
#' @param group_var The name of the \code{by} column.
#' @param family The family the caller passed to \code{bnec()}, or
#' \code{NULL}.
#' @param predictor_scale The predictor-scale declaration.
#' @param link_source What \code{family_link_source()} read from the caller's
#' \code{family} argument.
#' @param ... Further arguments passed to \code{bnec()} for every level.
#' @param prior A common prior or a list named by level.
#'
#' @return An object of class \code{\link{bayesnecgroupfit}}.
#'
#' @noRd
fit_factorised_levels <- function(formula, data, group_var, family = NULL,
                                  predictor_scale = "auto",
                                  link_source = "none", ..., prior = NULL) {
  predictor_scale <- validate_predictor_scale(predictor_scale)
  # Narrow the formula's environment before anything is built from it. Every
  # level and every model sends the formula, with that environment, to a worker.
  formula <- narrow_formula_environment(formula, data)
  grp <- check_by_formula(formula, data, by = group_var)
  recorded_formula <- formula
  levs <- levels(grp)
  formula <- strip_by_from_formula(formula)
  check_syntactic_names(formula)
  check_crf_formula_operator(formula)
  requested_models <- level_model_sets(recorded_formula, levs)
  level_formulas <- lapply(requested_models, function(models) {
    swap_crf_model(formula, models)
  })
  # The response, predictor and additional terms are common to all levels.
  formula <- level_formulas[[1]]
  counts <- table(grp)
  # Check missing values on the whole data before fitting any level. Left to a
  # level's bnec() call, a refusal would arrive after earlier levels had
  # sampled, and the row names would refer to a subset.
  mod_dat <- model.frame(formula, data = data)
  check_complete_cases(mod_dat)
  check_finite_cases(mod_dat)
  check_rate_denominator(mod_dat)
  check_level_concentrations(mod_dat, grp, group_var)
  validate_predictor_scale(
    predictor_scale, retrieve_var(mod_dat, "x_var", error = TRUE)
  )
  check_disp_finite(formula, data)
  check_reserved_names(data)
  dots <- list(...)
  sig_val <- dots_arg(dots, "sig_val")
  if (!is.null(sig_val)) {
    check_sig_val(sig_val)
  }
  check_x_range(dots_arg(dots, "x_range"))
  timeout <- dots_arg(dots, "timeout")
  if (!is.null(timeout)) {
    check_timeout(timeout)
  }
  # dots_arg() matches an abbreviation such as `asymptote = FALSE`, as bnec()
  # does when do.call() passes it these arguments.
  declared <- dots_arg(dots, "asymptote_observed", TRUE)
  # Check the value before printing any message, as bnec() does.
  chk_flag(declared, x_name = "`asymptote_observed`")
  prior_type <- match.arg(dots_arg(dots, "prior_type", "uninformative"),
                          c("uninformative", "regularizing"))
  priors <- level_priors(prior, levs, prior_type, declared)
  # Each level's bnec() call reports its own response substitutions, because
  # the values substituted differ between levels.
  # Choose the family once, from the whole response; see Details.
  if (is.null(family)) {
    y <- retrieve_var(mod_dat, "y_var", error = TRUE)
    tr <- retrieve_var(mod_dat, "trials_var")
    family <- set_distribution(y, support_integer = TRUE, trials = tr)
    message("Family chosen once from the whole response: ", family,
            ". Pass `family` to override.")
  }
  family <- validate_family(family, link_source = link_source)
  # Refuse a missing trials() term before the reports below read the response,
  # which they cannot do without it.
  check_trials_term(mod_dat, family)
  check_trials_values(mod_dat, family)
  # Report any constant substitutions before checking the remaining models.
  flat_levels <- constant_fallback_levels(
    mod_dat, family, grp, group_var, model = requested_models
  )
  dots[[".bayesnec_bound_reported"]] <- TRUE
  # Validate all levels before sampling. Pass their original sets to bnec()
  # below so it records each exclusion on the appropriate fit.
  level_models <- setNames(lapply(levs, function(level) {
    level_set <- if (level %in% flat_levels) {
      constant_equations()
    } else {
      requested_models[[level]]
    }
    kept <- tryCatch(
      suppressMessages(check_models(level_set, family,
                                    mod_dat[grp == level, , drop = FALSE])),
      error = function(e) {
        stop("At level \"", level, "\" of \"", group_var, "\": ",
             conditionMessage(e), call. = FALSE)
      }
    )
    if (!length(kept)) {
      stop("At level \"", level, "\" of \"", group_var, "\": no requested",
           " equation is valid for negative predictor values.", call. = FALSE)
    }
    kept
  }), levs)
  # Exclude here, for every level, an equation that keeps no group-level
  # term on a grouping variable, and report it once. Each level's bnec() call
  # still makes and records the exclusion; the marker set below silences only
  # its report. This must precede the flatness report.
  group_excluded <- NULL
  for (level in levs) {
    level_excluded <- group_term_exclusions(formula, level_models[[level]])
    level_kept <- setdiff(level_models[[level]], level_excluded$model)
    if (length(level_kept) == 0 && nrow(level_excluded) > 0) {
      stop("At level \"", level, "\" of \"", group_var, "\": ",
           group_terms_refusal(level_excluded), call. = FALSE)
    }
    level_models[[level]] <- level_kept
    group_excluded <- rbind(group_excluded, level_excluded)
  }
  if (!is.null(group_excluded) && nrow(group_excluded) > 0) {
    message(group_terms_report(unique(group_excluded)))
  }
  dots[[".bayesnec_group_terms_reported"]] <- TRUE
  level_survival <- suppressMessages(
    check_model_survival(get_survival_from_formula(formula), family, mod_dat)
  )
  stated_control <- dots_arg(dots, "x_control")
  for (level in levs) {
    level_frame <- mod_dat[grp == level, , drop = FALSE]
    attr(level_frame, "bnec_pop") <- attr(mod_dat, "bnec_pop")
    check_fit_x_control(stated_control, formula,
                        retrieve_var(level_frame, "x_var", error = TRUE),
                        dots_arg(dots, "x_range", NA), predictor_scale,
                        report = FALSE)
    with_level_error(level, check_control_top_prior(
      level_frame, family, level_models[[level]], priors[[level]],
      prior_type, stated_control,
      formula, model_survival = level_survival
    ))
  }
  if (!is.null(stated_control)) {
    at <- fitted_x_control(stated_control, formula)
    lows <- vapply(levs, function(level) min(retrieve_var(
      mod_dat[grp == level, , drop = FALSE], "x_var", error = TRUE
    )), numeric(1))
    if (any(at < lows)) {
      message("The control at ", signif(stated_control, 3),
              " is below the lowest observed concentration in ",
              sum(at < lows), " group level(s); those curves",
              " are extrapolated from the control to the data.")
    }
    dots[[".bayesnec_control_checked"]] <- TRUE
  }
  sensitive_blocks <- Map(uses_response_range_defaults, priors, level_models,
                          MoreArgs = list(family = family,
                                          model_survival = level_survival))
  if (any(unlist(sensitive_blocks, use.names = FALSE))) {
    check_response_flattened(
      mod_dat, family, group = grp,
      blocks = lapply(sensitive_blocks, function(blocks) {
        names(blocks)[blocks]
      }),
      pool_dispersion = is.null(parse_disp_term(formula)),
      asymptote_observed = declared,
      x_control = fitted_x_control(stated_control, formula)
    )
  }
  dots[[".bayesnec_flatness_checked"]] <- TRUE
  if (!declared) {
    # A negative Gaussian response rules out a default floor only for
    # that level, and only when its equations need a default for bot.
    for (level in levs) {
      level_frame <- mod_dat[grp == level, , drop = FALSE]
      attr(level_frame, "bnec_pop") <- attr(mod_dat, "bnec_pop")
      with_level_error(level, with_level_label(level, check_asymptote_declaration(
        level_frame, family, level_models[[level]], declared,
        priors[[level]], level_survival
      )))
    }
  }
  dots[[".bayesnec_asymptote_checked"]] <- TRUE
  # Record the requested weighting method for crossed_group_weights(), which
  # cannot always read it off the fits: row-subsetting mod_stats drops the
  # method attribute, and a single-model level has no mod_stats.
  wt_method <- dots_arg(dots, "loo_controls")$weights$method
  if (is.null(wt_method)) {
    wt_method <- "pseudobma"
  }
  # The longest requested set gives an upper bound for both arrangements.
  n_models <- max(lengths(requested_models))
  level_plan <- plan_group_levels(length(levs), n_models)
  # Read the option here, not in the worker: future does not export options,
  # so a multisession worker would see it unset.
  cache_root <- getOption("cmdstanr_write_stan_file_dir")
  # One seed per level, derived from `seed` where one was given. Each level
  # applies it to its model fits and to its model-averaging draw; without both,
  # the estimates would depend on the number of workers.
  level_seeds <- group_level_seeds(length(levs), dots[["seed"]])
  if (level_plan$concurrent) {
    # Announce every level here. A message sent from a worker arrives out of
    # order or not at all.
    message("Levels: ",
            paste0("\"", levs, "\" (", counts[levs], " observations)",
                   collapse = ", "), ".")
  }
  # Dispatch the subsets themselves, not indices into `data`: future sends a
  # function's globals with every future, so each level would receive all of
  # `data`. split() orders the pieces by levels(grp), the order of `levs`.
  parts <- Map(
    function(i, d) list(i = i, data = d, formula = level_formulas[[i]],
                        prior = priors[[i]]),
    seq_along(levs), unname(split(data, grp))
  )
  concurrent <- level_plan$concurrent
  # narrow_environment() keeps only the names listed below, so that a worker
  # is not sent this frame, which holds `data`. It cannot hold `...`, so the
  # arguments are forwarded with do.call(). Pass "bnec" by name: given the
  # function itself, do.call() prints its source in every error from a level.
  fit_level <- narrow_environment(
    function(part) {
      i <- part$i
      set.seed(level_seeds[i])
      if (concurrent) {
        # Restore the option on exit, in case the plan evaluates in this
        # session. See worker_stan_cache_dir().
        old <- options(
          cmdstanr_write_stan_file_dir = worker_stan_cache_dir(cache_root)
        )
        on.exit(options(old), add = TRUE)
      }
      # `seed` fixes initialisation and sampling. .bayesnec_group_seed, which
      # bnec() removes before brms sees it, fixes the model-averaging draw.
      level_dots <- dots
      level_dots[["prior"]] <- part$prior
      level_dots[["seed"]] <- level_seeds[i]
      level_dots[[".bayesnec_group_seed"]] <- level_seeds[i]
      do.call("bnec", c(list(part$formula, data = part$data, family = family,
                             predictor_scale = predictor_scale),
                        level_dots))
    },
    list(family = family, dots = dots,
         predictor_scale = predictor_scale,
         concurrent = concurrent, cache_root = cache_root,
         level_seeds = level_seeds)
  )
  # Restore the caller's random number stream after the loop. fit_level()
  # calls set.seed() on every path, the sequential one included.
  rng_kind <- RNGkind()
  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (has_seed) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
  on.exit({
    suppressWarnings(do.call(RNGkind, as.list(rng_kind)))
    if (is.null(old_seed)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  }, add = TRUE)
  fits <- if (level_plan$concurrent) {
    bnec_parallel_lapply(parts, fit_level, parallel = TRUE)
  } else {
    # Dispatch one level at a time, so that each level's message prints as it
    # starts: future_lapply() relays messages only when it collects. Entering
    # a future still hands the inner strategy of a nested plan to the models.
    lapply(parts, function(part) {
      message("Fitting level \"", levs[part$i], "\" (",
              counts[[levs[part$i]]], " observations).")
      if (level_plan$dispatch) {
        bnec_parallel_lapply(list(part), fit_level, parallel = TRUE)[[1]]
      } else {
        fit_level(part)
      }
    })
  }
  names(fits) <- levs
  out <- list(fits = fits, group_var = group_var, levels = levs,
              formula = recorded_formula, data = data,
              family = unmark_family(family),
              n = as.integer(counts[levs]), weights_method = wt_method,
              # Store the realised seeds: a seed regenerated in a later R
              # version may differ, as sample.int() has changed before.
              level_seeds = level_seeds)
  allot_class(out, c("bayesnecgroupfit", "bnecfit"))
}

#' Refuse a level observed at one concentration, and warn of one at two
#'
#' @param data The model frame of the whole data, rows in the order of
#' \code{group}.
#' @param group The grouping factor.
#' @param group_name The name of the grouping column, for the messages.
#'
#' @return \code{NULL}, invisibly. Called for its error and warning.
#'
#' @noRd
check_level_concentrations <- function(data, group, group_name) {
  x <- retrieve_var(data, "x_var", error = TRUE)
  n_conc <- tapply(x, group, function(v) length(unique(v)))
  name_levels <- function(levels) {
    paste0("Level(s) ", paste0("\"", levels, "\"", collapse = ", "), " of \"",
           group_name, "\"")
  }
  single <- names(n_conc)[n_conc < 2]
  if (length(single) > 0) {
    stop(name_levels(single), " have observations at a single",
         " concentration. Each level is fitted as a complete",
         " concentration-response model, which needs observations at two or",
         " more concentrations; remove those levels before calling",
         " bnec().", call. = FALSE)
  }
  pair <- names(n_conc)[n_conc == 2]
  if (length(pair) > 0) {
    warning(name_levels(pair), " have observations at only two",
            " concentrations. Two concentrations give two mean responses, so",
            " the data cannot identify an equation with more than two curve",
            " parameters, whose fitted shape then depends on its priors.",
            call. = FALSE)
  }
  invisible(NULL)
}

#' The weighting method a fit was built with
#'
#' Reads the method \code{expand_manec()} stores on the weight vector.
#' Row-subsetting \code{mod_stats} drops it, and a single-model fit has no
#' \code{mod_stats}, so \code{NULL} means unknown, not pseudo-BMA.
#'
#' @param x A fitted object, or one level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @return A length-1 \code{\link[base]{character}}, or \code{NULL}.
#'
#' @noRd
fit_weights_method <- function(x) {
  if (!inherits(x, "bayesmanecfit")) {
    return(NULL)
  }
  attr(x$mod_stats$wi, "method")
}

#' The model weights one fit holds
#'
#' @param x A fit for one level, of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}}.
#'
#' @details A single-model fit has a weight of one on its own equation.
#'
#' @return A named \code{\link[base]{numeric}} vector.
#'
#' @importFrom stats setNames
#'
#' @noRd
fit_model_weights <- function(x) {
  if (inherits(x, "bayesmanecfit")) {
    setNames(x$mod_stats$wi, rownames(x$mod_stats))
  } else {
    setNames(1, x$model)
  }
}

#' Crossed model weights across the levels of a factor
#'
#' Computes the model weight of every combination of per-level equations in a
#' grouped fit (see \code{\link{factorised_levels}}), the highest-weighted
#' combination, and the
#' weights of the equations fitted at every level. Optionally compares the
#' grouped fit with a fit that ignores the factor.
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param pooled Optionally, a fit of the same model set to the whole data set,
#' ignoring the factor, as returned by \code{\link{bnec}}. See Details.
#'
#' @details The levels partition the data and share no parameters, so the
#' expected log predictive density (elpd) of a combination of per-level
#' equations is the sum of their per-level values. For pseudo-BMA weights
#' computed without the Bayesian bootstrap, the crossed weight of a combination
#' is therefore the product of its per-level weights. The default pseudo-BMA
#' weights use the Bayesian bootstrap, which each level applies to its own
#' observations, so for them the product approximates the weight of a
#' combination scored on all levels together.
#'
#' A fit weighted by stacking, or one whose levels were weighted by different
#' methods, is refused. Stacking weights are optimised over the whole set at
#' once and are not the product of per-level weights, so no crossed table can
#' be computed from them. \code{\link{crossed_weights}} has the same
#' restriction for hurdle fits.
#'
#' \code{crossed} is returned where it has at most one million cells. With the
#' 24 equations of \code{model = "all"} and \emph{G} levels it has \code{24^G}
#' cells, so it is returned for up to four such levels. Above the limit,
#' \code{crossed} is \code{NULL}, with a message, and the other elements are
#' computed from the per-level weights.
#'
#' \code{best_combination} is the equation with the highest weight at each
#' level, chosen at each level separately, so it can name different equations
#' at different levels. Different equations suggest that the shape of the
#' response differs between levels, and \code{per_level} gives the weights
#' behind each choice. \code{diagonal} contains the crossed weights of the
#' combinations that fit the same equation at every level, rescaled to sum to
#' one. Its highest-weighted equation is the single equation that best
#' describes all levels. Only equations fitted at every level
#' (\code{common_models}) are included.
#'
#' With \code{pooled}, the grouped and pooled fits are compared on the same
#' observations by LOOIC, \code{-2} times the elpd computed with each
#' observation left out. The grouped LOOIC is the sum over levels of the LOOIC
#' of each level's highest-weighted equation, and \code{diff} is the pooled
#' LOOIC minus the grouped LOOIC. A positive \code{diff} means the grouped fit
#' has the lower LOOIC, and a negative one that the pooled fit does. The
#' comparison uses the highest-weighted equation of each fit, not the
#' model-averaged predictions. The comparison requires a stored pointwise
#' LOO score for every selected equation. Refit an older model set if it
#' lacks these scores.
#'
#' To compute \code{se_diff}, the observations scored in the pooled fit are
#' matched by row name to the rows of the grouped data. Keep the row names
#' if you reorder the data, including any \code{newdata} passed through
#' \code{loo_controls$fitting}. Where the rows cannot be paired or the
#' columns used for scoring differ, \code{se_diff} and \code{n_obs} are
#' \code{NA}. Compare the totals only for fits of the same observations.
#'
#' Under a group-level term whose levels are each observed at a single
#' concentration, a score computed with each observation left out depends
#' little on the shape of the curve (see the \code{loo_controls} argument of
#' \code{\link{bnec}}). Where every level and the pooled fit is a model set
#' weighted by leaving out each level of the same group-level term, the
#' comparison uses that score instead, and \code{se_diff} pairs the left-out
#' levels by name. Where only some of the fits have that score, the comparison
#' leaves out each observation, with a warning.
#'
#' @return A \code{\link[base]{list}} with elements:
#' \describe{
#'   \item{\code{per_level}}{The model weights of each level, a named list of
#'   named vectors.}
#'   \item{\code{crossed}}{The crossed weight of every combination: a matrix
#'   for two levels, and otherwise an array with one dimension per level, its
#'   dimensions named by level. \code{NULL} above one million cells.}
#'   \item{\code{best_combination}}{The highest-weighted equation at each
#'   level.}
#'   \item{\code{best_weight}}{The crossed weight of that combination.}
#'   \item{\code{common_models}}{The equations fitted at every level.}
#'   \item{\code{diagonal}}{The rescaled weights of those equations, in
#'   decreasing order.}
#'   \item{\code{pooled}}{Where \code{pooled} is given, a list with
#'   \code{grouped_models}, \code{pooled_model}, \code{criterion}, which is
#'   \code{"looic"}, \code{group}, \code{looic_grouped}, \code{looic_pooled},
#'   \code{diff} and \code{se_diff}. \code{group} names what each score left
#'   out: the group-level term whose levels were left out, with
#'   \code{n_groups} the number of levels, or \code{"observation"}, with
#'   \code{n_obs} the number of observations paired.}
#' }
#'
#' @seealso \code{\link{factorised_levels}}, \code{\link{crossed_weights}}
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(nec_data)
#' nec_data$site <- rep(c("a", "b"), length.out = nrow(nec_data))
#' fit <- bnec(y ~ crf(x, c("nec3param", "ecx4param"), by = site),
#'             data = nec_data, factorise = TRUE)
#' crossed_group_weights(fit)
#' }
#'
#' @importFrom stats setNames sd
#'
#' @export
crossed_group_weights <- function(object, pooled = NULL) {
  if (!is_bayesnecgroupfit(object)) {
    stop("crossed_group_weights requires an object of class",
         " bayesnecgroupfit.", call. = FALSE)
  }
  # Refuse rather than warn: no crossed table is correct under stacking.
  # Prefer the method the fits hold to object$weights_method, which is what was
  # requested and can differ once a fit has been amended.
  observed <- unique(unlist(lapply(object$fits, fit_weights_method)))
  method <- if (length(observed) > 0) {
    observed[[1]]
  } else if (!is.null(object$weights_method)) {
    object$weights_method
  } else {
    "pseudobma"
  }
  if (length(observed) > 1) {
    stop("The levels of this fit were weighted by different methods (",
         paste0("\"", observed, "\"", collapse = ", "), "). Their weights",
         " are not on a common footing, so there is no crossed table to",
         " return. Refit every level the same way.", call. = FALSE)
  }
  if (!identical(method, "pseudobma")) {
    stop("crossed_group_weights is defined for pseudo-BMA weights only, and",
         " this fit used \"", method, "\". The product of a combination's",
         " per-level weights is its crossed weight, exactly without the",
         " Bayesian bootstrap and approximately with it, because a pseudo-BMA",
         " weight is a function of that model's own elpd, which is additive",
         " over levels. Stacking optimises a",
         " different objective over the whole set at once and its solution is",
         " not an outer product, so multiplying stacked weights gives a table",
         " that looks right and is not. Refit with the default weighting, or",
         " read the per-level weights off the fits directly.", call. = FALSE)
  }
  per_level <- lapply(object$fits, fit_model_weights)
  n_cells <- prod(lengths(per_level))
  crossed <- if (n_cells <= 1e6) {
    array(Reduce(outer, lapply(per_level, as.vector)),
          dim = unname(lengths(per_level)),
          dimnames = lapply(per_level, names))
  } else {
    message("The crossed table would have ", format(n_cells, big.mark = ","),
            " cells, so crossed is NULL; the per-level weights are in",
            " per_level.")
    NULL
  }
  best <- vapply(per_level, function(w) names(w)[which.max(w)], character(1))
  best_weight <- prod(vapply(per_level, max, numeric(1)))
  # The diagonal is only defined over models every level actually fitted; a
  # model dropped from one level by check_models() cannot be the common form.
  common <- Reduce(intersect, lapply(per_level, names))
  diagonal <- if (length(common) > 0) {
    d <- vapply(common, function(m) {
      prod(vapply(per_level, function(w) w[[m]], numeric(1)))
    }, numeric(1))
    if (sum(d) > 0) d / sum(d) else d
  } else {
    numeric(0)
  }
  out <- list(per_level = per_level,
              crossed = crossed,
              best_combination = best,
              best_weight = best_weight,
              common_models = common,
              diagonal = sort(diagonal, decreasing = TRUE))
  if (!is.null(pooled)) {
    out$pooled <- compare_pooled(object, pooled, best)
  }
  out
}

#' Pooled row indices in the order of the level fits
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param scores The pointwise scores and data for each level, in level order.
#' @param pooled The corresponding scores and data for the pooled fit.
#'
#' @return Row indices, or \code{NULL} if the observations do not match.
#'
#' @noRd
pooled_rows <- function(object, scores, pooled) {
  n <- nrow(object$data)
  if (length(pooled$looic) != n || !identical(nrow(pooled$data), n)) {
    return(NULL)
  }
  # split() preserves order within each level but can reset tibble row names.
  grp <- factor(object$data[[object$group_var]], levels = object$levels)
  if (length(grp) != n || anyNA(grp)) return(NULL)
  ids <- split(rownames(object$data), grp)
  if (!identical(unname(lengths(ids)), as.integer(object$n))) return(NULL)
  rows <- vector("list", length(scores))
  for (i in seq_along(scores)) {
    data <- scores[[i]]$data
    if (length(scores[[i]]$looic) != length(ids[[i]]) ||
          !identical(nrow(data), length(ids[[i]]))) return(NULL)
    # brms scores newdata in the supplied order, independently of fit$data.
    if (scores[[i]]$newdata) {
      if (!setequal(rownames(data), ids[[i]])) return(NULL)
      ids[[i]] <- rownames(data)
    }
    rows[[i]] <- match(ids[[i]], rownames(pooled$data))
    if (anyNA(rows[[i]])) return(NULL)
    # Reordering can reset row names. Check the observations themselves,
    # allowing factors to omit levels absent from a subset.
    cols <- names(data)
    if (!length(cols) || !setequal(cols, names(pooled$data))) return(NULL)
    same <- vapply(cols, function(col) {
      identical(as.vector(data[[col]]),
                as.vector(pooled$data[[col]][rows[[i]]]))
    }, logical(1))
    if (!all(same)) return(NULL)
  }
  unlist(rows, use.names = FALSE)
}

#' Grouped versus pooled, on the same observations
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param pooled A fit of the same model set to the whole data.
#' @param best The best model per level, from \code{crossed_group_weights}.
#'
#' @return A \code{\link[base]{list}}.
#'
#' @noRd
compare_pooled <- function(object, pooled, best) {
  if (!inherits(pooled, c("bayesnecfit", "bayesmanecfit"))) {
    stop("`pooled` must be a bayesnecfit or bayesmanecfit, as returned by",
         " bnec() on the whole data set with the factor ignored.",
         call. = FALSE)
  }
  weights <- fit_model_weights(pooled)
  pooled_model <- names(weights)[which.max(weights)]
  by_group <- compare_pooled_logo(object, pooled, best, pooled_model)
  if (!is.null(by_group)) {
    return(c(list(grouped_models = best, pooled_model = pooled_model),
             by_group))
  }
  score <- function(x, model, label) {
    fit <- pull_brmsfit(x, model = model)
    pw <- fit$criteria[["loo"]]$pointwise
    if (!"elpd_loo" %in% colnames(pw) || !nrow(pw)) {
      stop(label, " stores no LOO criterion with pointwise scores for ",
           model, ". Refit it with this version.", call. = FALSE)
    }
    # brms accepts partial names for newdata, including newd.
    fitting <- attr(x, "bnec_expand_args")$loo_controls$fitting
    i <- match(1L, pmatch(names(fitting), "newdata"))
    newdata <- if (!is.na(i)) fitting[[i]]
    data <- fit$data
    if (!is.null(newdata)) {
      newdata <- as.data.frame(newdata)
      cols <- names(data)
      data <- if (all(cols %in% names(newdata))) newdata[cols]
    }
    list(looic = -2 * pw[, "elpd_loo"], newdata = !is.null(newdata),
         data = data)
  }
  pooled_score <- score(pooled, pooled_model, "The pooled fit")
  scores <- Map(score, object$fits[object$levels], best[object$levels],
                paste0('The fit for level "', object$levels, '"'))
  grouped <- unlist(lapply(scores, `[[`, "looic"), use.names = FALSE)
  pooled_pw <- pooled_score$looic
  rows <- pooled_rows(object, scores, pooled_score)
  n_obs <- if (is.null(rows)) NA_integer_ else length(rows)
  se_diff <- if (is.null(rows)) NA_real_ else
    sqrt(n_obs) * sd(pooled_pw[rows] - grouped)
  list(grouped_models = best,
       pooled_model = pooled_model,
       criterion = "looic",
       group = "observation",
       looic_grouped = sum(grouped),
       looic_pooled = sum(pooled_pw),
       diff = sum(pooled_pw) - sum(grouped),
       se_diff = se_diff,
       n_obs = n_obs)
}

#' Grouped versus pooled, on the leave-one-group-out score
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param pooled A fit of the same model set to the whole data.
#' @param best The best model per level.
#' @param pooled_model The best model of \code{pooled}.
#'
#' @return \code{NULL} where not every fit is a model set weighted by leaving
#' out each level of one grouping, after a warning if any of them is.
#' Otherwise the \code{\link[base]{list}} of comparison elements.
#'
#' @noRd
compare_pooled_logo <- function(object, pooled, best, pooled_model) {
  fits <- c(object$fits[object$levels], list(pooled))
  models <- c(unname(best[object$levels]), pooled_model)
  logo <- Map(function(x, m) {
    if (!inherits(x, "bayesmanecfit") ||
          weights_leave_out(x) %in% c("observation", "kfold")) {
      return(NULL)
    }
    x$mod_fits[[m]]$fit$criteria$logo
  }, fits, models)
  held <- !vapply(logo, is.null, logical(1))
  groups <- unique(unlist(lapply(logo[held], attr, "group")))
  if (!all(held) || length(groups) != 1) {
    if (any(held)) {
      warning("The grouped and pooled fits do not all hold a",
              " leave-one-group-out score for one grouping, so they are",
              " compared on LOO with each observation left out. See",
              " ?crossed_group_weights.", call. = FALSE)
    }
    return(NULL)
  }
  looic <- function(l) {
    stats::setNames(-2 * l$pointwise[, "elpd_loo"], attr(l, "levels"))
  }
  grouped <- unlist(lapply(unname(logo[-length(logo)]), looic))
  pooled_pw <- looic(logo[[length(logo)]])
  if (anyDuplicated(names(grouped)) || anyDuplicated(names(pooled_pw)) ||
        !setequal(names(grouped), names(pooled_pw)) ||
        length(grouped) != length(pooled_pw)) {
    warning("The grouped and pooled leave-one-group-out scores do not",
            " cover the same levels, so they are compared on LOO with each",
            " observation left out. See ?crossed_group_weights.",
            call. = FALSE)
    return(NULL)
  }
  d <- pooled_pw[names(grouped)] - grouped
  n_groups <- length(d)
  se_diff <- sqrt(n_groups) * stats::sd(d)
  list(criterion = "looic", group = groups,
       looic_grouped = sum(grouped), looic_pooled = sum(pooled_pw),
       diff = sum(pooled_pw) - sum(grouped), se_diff = se_diff,
       n_groups = n_groups)
}

# Read when the package is built, so that a test that mocks bnec() does not
# change which names abbreviate its formals.
bnec_formal_names <- setdiff(names(formals(bnec)), "...")

#' One argument of \code{bnec()}, read from a dot list passed on to it
#'
#' @details Matches \code{name} as \code{do.call(bnec, ...)} will. An exact
#' name is taken first. Otherwise a supplied name that is not itself a formal
#' of \code{bnec()} is read as \code{name} where it abbreviates \code{name}
#' and no other formal not supplied exactly. \code{prior} is never
#' \code{prior_type}.
#'
#' @param dots The dot list \code{fit_factorised_levels()} or
#' \code{fit_factorised_hurdle()} collected.
#' @param name The \code{\link{bnec}} formal to read.
#' @param default What to return where the argument was not supplied.
#'
#' @return The supplied value, or \code{default}.
#'
#' @noRd
dots_arg <- function(dots, name, default = NULL) {
  supplied <- names(dots)
  if (is.null(supplied)) {
    return(default)
  }
  exact <- which(supplied == name)
  if (length(exact) > 0) {
    return(dots[[exact[1]]])
  }
  formal_names <- bnec_formal_names
  open_formals <- setdiff(formal_names, supplied)
  abbreviates <- function(s) {
    nzchar(s) && !s %in% formal_names && startsWith(name, s) &&
      sum(startsWith(open_formals, s)) == 1L
  }
  hit <- which(vapply(supplied, abbreviates, logical(1)))
  if (length(hit) == 1) dots[[hit]] else default
}
