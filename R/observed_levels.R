#' Group-level terms in a fitted brms formula
#'
#' @param fit A brms fit.
#' @return A list of grouping expressions, without duplicates.
#' @noRd
fitted_group_terms <- function(fit) {
  walk <- function(expr) {
    if (!is.call(expr)) return(list())
    if (identical(expr[[1]], as.name("|")) ||
        identical(expr[[1]], as.name("||"))) {
      return(list(expr[[3]]))
    }
    unlist(lapply(as.list(expr)[-1], walk), recursive = FALSE)
  }
  forms <- c(list(fit$formula$formula), fit$formula$pforms)
  terms <- unlist(lapply(forms, function(f) walk(f[[3]])), recursive = FALSE)
  keys <- vapply(terms, deparse1, character(1))
  terms[!duplicated(keys)]
}

#' Warn when a saved fit holds display values of an earlier version
#' @param object A single fit or model set.
#' @return Invisible NULL.
#' @noRd
warn_stale_observed_display <- function(object) {
  if (!needs_observed_rebuild(object)) return(invisible(NULL))
  if (inherits(object, "bayesmanecfit")) {
    stored <- object$w_pred_vals
  } else {
    stored <- object$pred_vals
  }
  stale <- if (isTRUE(stored$observed_levels)) {
    paste0("Its plotted band mixes the curves of the observed levels,",
           " where this version plots the population curve.")
  } else {
    paste0("Its stored no-effect summary describes the population curve,",
           " where this version reads the observed levels.")
  }
  warning("This fit was saved by an earlier version of bayesnec. ", stale,
          " Rebuild the stored values with amend(x, resolution = ",
          nrow(stored$data), "); ecx(), nsec(), ecnsec() and nec() already",
          " read the observed levels directly.", call. = FALSE)
  invisible(NULL)
}

#' Whether a saved fit needs its observed-level display rebuilt
#'
#' A fit with a spanning group term is current when its stored values carry
#' both flags: \code{observed_levels}, for no-effect summaries read from the
#' observed levels, and \code{band = "population"}, for a band drawn from the
#' population curve.
#' @param object A single fit or model set.
#' @return A logical value.
#' @noRd
needs_observed_rebuild <- function(object) {
  current <- function(stored) {
    isTRUE(stored$observed_levels) && identical(stored$band, "population")
  }
  if (inherits(object, "bayesmanecfit")) {
    if (current(object$w_pred_vals)) return(FALSE)
    return(any(vapply(object$mod_fits, function(fit) {
      !is.null(fit$fit) && !is.null(observed_level_spec(fit))
    }, logical(1))))
  }
  !current(object$pred_vals) &&
    !is.null(object$fit) && !is.null(observed_level_spec(object))
}

#' Observed combinations of grouping terms that span the series
#'
#' A term spans the series if at least one observed level has more than one
#' predictor value. Terms whose every level occurs at one value are excluded
#' from the prediction formula. A combination observed at one predictor value
#' has no curve of its own, so it is not read; its label is kept in
#' \code{excluded}. Where no combination remains, the terms are read as nested.
#'
#' For a level of a joint refit, \code{coupling} holds what
#' \code{observed_assignment()} needs to match the levels of the refit on the
#' group terms they share.
#'
#' @param object A single fit, a level of a joint refit, or a hurdle pair.
#' @return A list of observed combinations, their counts, ranges and term
#' labels, or NULL.
#' @noRd
observed_level_spec <- function(object) {
  spec <- spanning_level_spec(object)
  if (!is.null(spec) && inherits(object, "bayesnecjointlevel")) {
    specs <- lapply(object$levels, function(level) {
      other <- object
      other$level <- level
      spanning_level_spec(other)
    })
    spec$coupling <- list(n = lapply(specs, `[[`, "n"),
                          keys = shared_term_keys(specs),
                          which = match(object$level, object$levels))
  }
  spec
}

#' The body of observed_level_spec(), without the joint coupling
#' @inheritParams observed_level_spec
#' @return As \code{observed_level_spec()}, without \code{coupling}.
#' @noRd
spanning_level_spec <- function(object) {
  if (!is.null(object$observed_group)) return(NULL)
  if (is_bayesnechurdlefit(object)) {
    # The survival component holds every exposed individual, so it has the
    # whole series of each level.
    object <- object$survival
  }
  if (inherits(object, "bayesmanecfit")) object <- object$mod_fits[[1]]
  fit <- object$fit
  groups <- fitted_group_terms(fit)
  if (!length(groups)) return(NULL)
  dat <- fit$data
  if (inherits(object, "bayesnecjointlevel")) {
    dat <- dat[joint_row_levels(object) == object$level, , drop = FALSE]
  }
  frame <- stats::model.frame(object$bayesnecformula, data = fit$data)
  x_var <- attr(frame, "bnec_pop")[["x_var"]]
  spanning <- vapply(groups, function(group) {
    vars <- all.vars(group)
    if (!length(vars) || !all(vars %in% names(dat))) {
      stop("The fitted group term ", deparse1(group),
           " cannot be matched to its data columns.", call. = FALSE)
    }
    keys <- interaction(dat[vars], drop = TRUE, lex.order = TRUE)
    any(vapply(split(dat[[x_var]], keys), function(x) {
      length(unique(x[is.finite(x)])) > 1L
    }, logical(1)))
  }, logical(1))
  if (!any(spanning)) return(NULL)
  groups <- groups[spanning]
  vars <- unique(unlist(lapply(groups, all.vars), use.names = FALSE))
  combinations <- unique(dat[vars])
  rownames(combinations) <- NULL
  n <- integer(nrow(combinations))
  x <- vector("list", nrow(combinations))
  for (i in seq_len(nrow(combinations))) {
    keep <- rep(TRUE, nrow(dat))
    for (v in vars) keep <- keep & dat[[v]] == combinations[[v]][i]
    n[i] <- sum(keep)
    x[[i]] <- dat[[x_var]][keep]
  }
  spans <- vapply(x, function(v) length(unique(v[is.finite(v)])) > 1L,
                  logical(1))
  if (!any(spans)) return(NULL)
  excluded <- level_labels(combinations[!spans, , drop = FALSE])
  combinations <- combinations[spans, , drop = FALSE]
  rownames(combinations) <- NULL
  rhs <- paste(vapply(groups, function(g) {
    paste0("(1 | ", deparse1(g), ")")
  }, character(1)), collapse = " + ")
  re_formula <- stats::as.formula(paste("~", rhs),
                                   env = environment(fit$formula$formula))
  term_vars <- unique(unlist(lapply(groups, group_term_vars),
                             recursive = FALSE))
  terms <- lapply(term_vars, function(v) {
    level_labels(combinations[v])
  })
  names(terms) <- vapply(term_vars, paste, character(1), collapse = ":")
  list(combinations = combinations, n = n[spans], x = x[spans],
       re_formula = re_formula, x_var = x_var, excluded = excluded,
       terms = terms)
}

#' The variables of each grouping factor in a group term
#'
#' \code{a/b} fits a term for \code{a} and one for \code{a:b}, as in
#' \pkg{brms}, so it gives two sets.
#'
#' @param expr The grouping expression of one term, for example, \code{batch/plate}.
#' @return A list of character vectors, one per grouping factor.
#' @noRd
group_term_vars <- function(expr) {
  if (is.call(expr) && identical(expr[[1]], as.name("/"))) {
    outer <- group_term_vars(expr[[2]])
    inner <- unique(c(outer[[length(outer)]], all.vars(expr[[3]])))
    return(c(outer, list(inner)))
  }
  list(all.vars(expr))
}

#' Keys that match the levels of a joint refit on their shared group terms
#'
#' A term is shared where one of its labels, such as \code{batch=b1}, occurs in
#' more than one level of the refit. The key of a combination joins its labels
#' on the shared terms. A level that does not read a shared term gets a key no
#' other level has.
#'
#' @param specs One \code{spanning_level_spec()} per level of the refit, or
#' \code{NULL} for a level with no spanning term.
#' @return A list with one character vector of keys per level, one key per
#' combination, or \code{NULL} where the spec is \code{NULL}.
#' @noRd
shared_term_keys <- function(specs) {
  present <- which(!vapply(specs, is.null, logical(1)))
  terms <- lapply(specs[present], `[[`, "terms")
  names_all <- unique(unlist(lapply(terms, names), use.names = FALSE))
  shared <- names_all[vapply(names_all, function(term) {
    labels <- unlist(lapply(terms, function(t) unique(t[[term]])),
                     use.names = FALSE)
    anyDuplicated(labels) > 0L
  }, logical(1))]
  out <- vector("list", length(specs))
  for (j in seq_along(present)) {
    t <- terms[[j]]
    size <- length(specs[[present[j]]]$n)
    parts <- lapply(shared, function(term) {
      if (is.null(t[[term]])) rep(paste0("\001", present[j]), size) else
        t[[term]]
    })
    out[[present[j]]] <- if (length(parts)) {
      do.call(paste, c(parts, sep = "\n"))
    } else {
      rep("", size)
    }
  }
  out
}

#' Labels of observed group combinations
#' @param combinations A data frame with one row per combination.
#' @return A character vector such as \code{"plate=a"}.
#' @noRd
level_labels <- function(combinations) {
  vapply(seq_len(nrow(combinations)), function(i) {
    paste(paste0(names(combinations), "=",
                 vapply(combinations[i, , drop = FALSE], as.character,
                        character(1))), collapse = ", ")
  }, character(1))
}

#' Say which group levels an estimate leaves out
#'
#' Signals a message of class \code{bayesnec_level_note}, which
#' \code{once_level_note()} reduces to one per call.
#'
#' @param spec An observed level specification.
#' @return Invisible NULL.
#' @noRd
note_excluded_levels <- function(spec) {
  if (!length(spec$excluded)) return(invisible(NULL))
  text <- paste0(
    "Group level(s) ", paste(spec$excluded, collapse = "; "),
    " were observed at one concentration, so they have no curve of their",
    " own and are left out of the estimate."
  )
  message(structure(
    class = c("bayesnec_level_note", "message", "condition"),
    list(message = paste0(text, "\n"), call = NULL)
  ))
  invisible(NULL)
}

#' Print each repeated note once
#'
#' The equations and levels of one call each repeat the excluded-level note
#' and the lower-limit message of \code{report_curve_read_lower_limit()}.
#'
#' @param expr The expression to evaluate.
#' @return The value of \code{expr}.
#' @noRd
once_level_note <- function(expr) {
  seen <- character()
  withCallingHandlers(expr, bayesnec_level_note = function(m) {
    text <- conditionMessage(m)
    if (text %in% seen) invokeRestart("muffleMessage")
    seen <<- c(seen, text)
  })
}

#' Mutable state for internal calls
#' @noRd
bnec_state <- new.env(parent = emptyenv())

#' One equation of a model set, for an estimator to read
#'
#' \code{pull_out()} rebuilds the stored display values, which for a fit with
#' a spanning group term means predicting every level. The estimators read the
#' levels directly, so those values are built on the zero-deviation basis here.
#' Do not return the result to a user.
#'
#' @param object A model set.
#' @param model The equation to extract.
#' @return A single fit.
#' @noRd
pull_equation <- function(object, model) {
  old <- bnec_state$skip_level_display
  bnec_state$skip_level_display <- TRUE
  on.exit(bnec_state$skip_level_display <- old, add = TRUE)
  # The estimators read the saved posterior, not the LOO score. Pass empty
  # fitting controls so a set scored with reloo is not refitted per equation.
  out <- suppressMessages(pull_out(
    object, model = model, loo_controls = list(fitting = list())
  ))
  source <- object$mod_fits[[model]]
  if (!is.null(object$observed_group)) {
    for (field in c("observed_group", "level_x", "re_formula")) {
      out[[field]] <- object[[field]]
    }
    if (!is.null(source$ne_posterior)) {
      out$ne_posterior <- source$ne_posterior
    }
  }
  out
}

#' One observed combination viewed as a single fit
#' @param object The parent fit, or a hurdle pair.
#' @param spec Its observed level specification.
#' @param i The combination to read.
#' @param with_ne Whether to read the level's nec parameter.
#' @return A single fit with prediction metadata for one combination.
#' @noRd
observed_level_fit <- function(object, spec, i, with_ne = FALSE) {
  if (is_bayesnechurdlefit(object)) {
    out <- object
    out$observed_group <- spec$combinations[i, , drop = FALSE]
    out$level_x <- spec$x[[i]]
    out$re_formula <- spec$re_formula
    for (part in c("growth", "survival")) {
      component <- out[[part]]
      if (inherits(component, "bayesnecfit")) {
        out[[part]] <- observed_level_fit(
          component, spec, i,
          with_ne = with_ne &&
            sampled_nec_is_no_effect(component$model, component$fit)
        )
      } else if (inherits(component, "bayesmanecfit")) {
        component$observed_group <- out$observed_group
        component$level_x <- out$level_x
        component$re_formula <- out$re_formula
        for (model in names(component$mod_fits)) {
          source <- component$mod_fits[[model]]
          level <- observed_level_fit(
            allot_class(source, c("bayesnecfit", "bnecfit")), spec, i,
            with_ne = with_ne && sampled_nec_is_no_effect(
              model, source$fit
            )
          )
          for (field in c("observed_group", "level_x", "re_formula",
                          "ne_posterior")) {
            source[[field]] <- level[[field]]
          }
          component$mod_fits[[model]] <- source
        }
        out[[part]] <- component
      }
    }
    return(out)
  }
  out <- object
  out$observed_group <- spec$combinations[i, , drop = FALSE]
  out$level_x <- spec$x[[i]]
  out$re_formula <- spec$re_formula
  if (with_ne) {
    nd <- newdata_eval(out, resolution = 2, x_range = NA)$newdata[1, ,
                                                                 drop = FALSE]
    ne <- as.numeric(brms::posterior_linpred(
      out$fit, newdata = nd, nlpar = observed_curve_parameter(out, "nec"),
      re_formula = spec$re_formula, transform = TRUE
    )[, 1])
    if (!is.null(out$hurdle) &&
        identical(out$hurdle$ne_type, "NEC")) {
      hu_ne <- as.numeric(brms::posterior_linpred(
        out$fit, newdata = nd,
        nlpar = paste0(hurdle_dpar(out$fit$family), "nec"),
        re_formula = spec$re_formula, transform = TRUE
      )[, 1])
      ne <- pmin(ne, hu_ne)
    }
    bounds <- sub_x_transformation(level_read_span(out),
                                   out$bayesnecformula)
    attr(ne, "censored") <- censoring_record(
      max(bounds), min(bounds), ne >= max(bounds), ne <= min(bounds)
    )
    out$ne_posterior <- ne
  }
  out
}

#' @noRd
observed_curve_parameter <- function(object, par) {
  # A shared deviation may be named nec even when it shifts ec50. Read
  # the level's complete parameter, including the deviation where fitted.
  if (inherits(object, "bayesnecjointlevel")) {
    par <- paste0(par, object$level_spec$tags[[object$level]])
  }
  adjusted <- paste0("bnec", par)
  if (adjusted %in% names(object$fit$formula$pforms)) adjusted else par
}

#' Keep the control concentrations with a result that combines levels
#' @param result An estimate table, draw list or pooled estimate.
#' @param values Named control concentrations in level order.
#' @return The result with its control concentrations recorded.
#' @noRd
record_level_controls <- function(result, values) {
  attr(result, "x_control") <- values
  result
}

prepare_estimator_curve <- function(object, what, resolution, x_range,
                                    x_control, extrapolate) {
  if (identical(what, "ecx")) {
    control_reading <- resolve_x_control(object, x_control, x_range)
    lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                     "ECx")
    grid_lims <- ecx_grid_limits(lims, control_reading$value)
  } else {
    lims <- curve_extrapolate_limits(extrapolate, object, x_range, x_control,
                                     "NSEC")
    control_reading <- resolve_x_control(object, x_control, x_range)
    grid_lims <- lims
  }
  report_curve_read_lower_limit(extrapolate, lims, control_reading$value,
                                curve_start_label(object, x_control))
  newdata_list <- extended_newdata_eval(
    object, resolution, control_reading$x_range, grid_lims
  )
  list(control_reading = control_reading, newdata_list = newdata_list)
}

observed_curve_draws <- function(object, spec, what, fun, curve_args,
                                 control_value, range_override) {
  levels <- lapply(seq_len(nrow(spec$combinations)), function(i) {
    observed_level_fit(object, spec, i)
  })
  prepared <- lapply(levels, function(level) {
    prepare_estimator_curve(level, what, curve_args$resolution,
                            range_override, control_value,
                            curve_args$extrapolate)
  })
  rows <- lapply(seq_along(levels), function(i) {
    grid <- prepared[[i]]$newdata_list$newdata
    rbind(grid, control_newdata(levels[[i]], grid,
                                prepared[[i]]$control_reading$value))
  })
  max_elements <- getOption("bayesnec.epred_max_elements", 16e6)
  if (!is.numeric(max_elements) || length(max_elements) != 1L ||
      is.na(max_elements) || max_elements <= 0) {
    stop("`bayesnec.epred_max_elements` must be one positive number.",
         call. = FALSE)
  }
  max_rows <- max(1, floor(max_elements / brms::ndraws(object$fit)))
  row_counts <- vapply(rows, nrow, integer(1))
  starts <- ends <- integer()
  first <- 1L
  count <- 0L
  for (i in seq_along(rows)) {
    if (i > first && count + row_counts[i] > max_rows) {
      starts <- c(starts, first)
      ends <- c(ends, i - 1L)
      first <- i
      count <- 0L
    }
    count <- count + row_counts[i]
  }
  starts <- c(starts, first)
  ends <- c(ends, length(rows))
  draws <- vector("list", length(levels))
  for (block in seq_along(starts)) {
    ids <- seq.int(starts[block], ends[block])
    newdata <- do.call(rbind, rows[ids])
    prediction <- plot_cached_epred(
      object, newdata, curve_args$dpar,
      if (is.null(spec$re_formula)) NA else spec$re_formula
    )
    offset <- 0L
    for (i in ids) {
      n <- row_counts[i]
      part <- prediction[, offset + seq_len(n), drop = FALSE]
      level <- levels[[i]]
      level$batched_prediction <- list(
        prepared = prepared[[i]],
        prediction = list(curve = part[, seq_len(n - 1L), drop = FALSE],
                          control = part[, n])
      )
      draws[[i]] <- fun(level, control_value, range_override)
      offset <- offset + n
    }
  }
  draws
}

#' The concentrations one observed level is read over
#'
#' @param level One observed level, from \code{observed_level_fit()}.
#' @return Its control and its highest observed concentration, on the recorded
#' scale.
#' @noRd
level_read_span <- function(level) {
  c(control_x(level), max(level$level_x))
}

#' Each observed level's own control concentration
#'
#' @param object A fit with observed group levels.
#' @param spec Its observed level specification.
#' @return One number per level: the control recorded at fitting, or else the
#' level's lowest observed concentration.
#' @noRd
observed_level_controls <- function(object, spec) {
  lows <- vapply(spec$x, min, numeric(1))
  stated <- recorded_x_control(object)
  if (is.null(stated)) lows else rep(stated, length(lows))
}

#' Control record for a model set containing observed group levels
#' @param first The first equation's stored fit.
#' @param choice The validated control option.
#' @return A function that records the controls, or identity.
#' @noRd
model_set_control_recorder <- function(first, choice) {
  spec <- observed_level_spec(first)
  if (is.null(spec)) return(identity)
  labels <- level_labels(spec$combinations)
  values <- setNames(observed_level_controls(first, spec), labels)
  if (!identical(choice, "own")) values[] <- as.numeric(choice)
  function(x) record_level_controls(x, values)
}

#' Summarise estimates over the observed combinations of a fitted term
#' @param object The parent fit.
#' @param spec Its observed level specification.
#' @param what The estimator name.
#' @param fun A function that returns draws for one combination.
#' @param pool The requested pooling method.
#' @param posterior Whether to return draws.
#' @param prob_vals Summary probabilities.
#' @return A per-level table or list, or a pooled vector.
#' @noRd
estimate_observed_levels <- function(object, spec, what, fun, pool,
                                     posterior, prob_vals,
                                     x_control = "own", x_range = NA,
                                     curve_args = NULL) {
  if (is.null(pool)) pool <- "mixture"
  pool <- validate_pool(pool, what)
  # For nec(), the level draws below reset this before keep_metadata() runs.
  label <- what
  keep_metadata <- function(result) {
    attr(result, "toxicity_estimate") <- label
    if (what %in% c("ecx", "nsec", "epx")) {
      attr(result, "resolution") <- curve_args$resolution
      key <- if (identical(what, "ecx")) "ecx_val" else if (identical(what, "epx")) "x" else "sig_val"
      attr(result, key) <- curve_args[[key]]
    }
    result
  }
  note_excluded_levels(spec)
  labels <- level_labels(spec$combinations)
  controls <- setNames(observed_level_controls(object, spec), labels)
  control_value <- x_control
  range_override <- x_range
  if (identical(what, "nec")) {
    record_level_controls <- function(result, values) result
  } else if (identical(x_control, "shared") || is.numeric(x_control)) {
    control_value <- checked_shared_control(object, x_control, controls,
                                            vapply(spec$x, min, numeric(1)))
    controls[] <- as.numeric(control_value)
    if (is.na(x_range[1])) {
      range_override <- c(as.numeric(control_value),
                          max(unlist(spec$x, use.names = FALSE)))
    }
  }
  if (identical(pool, "mean_curve")) {
    fits <- lapply(seq_len(nrow(spec$combinations)), function(i) {
      observed_level_fit(object, spec, i)
    })
    curve_args$x_control <- control_value
    curve_args$x_range <- range_override
    curve_args$posterior <- posterior
    return(record_level_controls(keep_metadata(
      mean_curve_estimate(fits, spec$n, what, curve_args)), controls
    ))
  }
  with_ne <- identical(what, "nec") &&
    (is.null(object$hurdle) || identical(object$hurdle$ne_type, "NEC")) &&
    (!is_bayesnecfit(object) ||
       sampled_nec_is_no_effect(object$model, object$fit))
  # Batch only with curve_args: they define the grid each level would build.
  batch_curve <- what %in% c("ecx", "nsec") && !is.null(curve_args) &&
    (inherits(object, "bayesnecfit") ||
       inherits(object, "bayesnecjointlevel")) &&
    !inherits(object, "bayesmanecfit")
  draws <- if (batch_curve) {
    once_level_note(observed_curve_draws(
      object, spec, what, fun, curve_args, control_value, range_override
    ))
  } else {
    once_level_note(lapply(seq_along(labels), function(i) {
      fun(observed_level_fit(object, spec, i, with_ne = with_ne),
          control_value, range_override)
    }))
  }
  names(draws) <- labels
  if (identical(what, "nec")) {
    label <- ne_estimate_label(unlist(lapply(draws, attr,
                                             "toxicity_estimate")))
  }
  if (identical(pool, "none")) {
    if (posterior) return(record_level_controls(keep_metadata(draws), controls))
    summaries <- lapply(draws, function(x) {
      out <- summarise_censored(x, prob_vals)
      names(out) <- clean_names(out)
      out
    })
    return(record_level_controls(
      keep_metadata(estimate_table(summaries, labels, what)), controls
    ))
  }
  pooled <- pool_observed_draws(draws, spec, pool)
  if (posterior) return(record_level_controls(keep_metadata(pooled), controls))
  out <- summarise_censored(pooled, prob_vals)
  names(out) <- clean_names(out)
  if (identical(what, "nsec") &&
      !is.null(attr(pooled, "ecnsec_relativeP"))) {
    attr(out, "ecnsec_relativeP") <- stats::quantile(
      attr(pooled, "ecnsec_relativeP"), probs = prob_vals, na.rm = TRUE
    )
  }
  record_level_controls(keep_metadata(out), controls)
}

#' Control concentrations used when reading separate fitted levels
#' @param fits Named one-level fits.
#' @param choice The shared or own control option after validation.
#' @return A named numeric vector.
#' @noRd
level_control_values <- function(fits, choice) {
  if (is.null(choice) || identical(choice, "own")) {
    return(vapply(fits, control_x, numeric(1)))
  }
  setNames(rep(as.numeric(choice), length(fits)), names(fits))
}

#' Use one control concentration across separate or joint levels
#' @param fits A named list of one-level fits.
#' @param dots Arguments passed to the estimator.
#' @return Updated arguments with one control and one prediction range.
#' @noRd
shared_level_control <- function(fits, dots) {
  choice <- dots$x_control
  if (is.null(choice) || identical(choice, "own")) return(dots)
  if (!identical(choice, "shared") && !is.numeric(choice)) return(dots)
  controls <- unlist(lapply(fits, function(fit) {
    spec <- observed_level_spec(fit)
    if (is.null(spec)) control_x(fit) else observed_level_controls(fit, spec)
  }), use.names = FALSE)
  lows <- unlist(lapply(fits, function(fit) {
    spec <- observed_level_spec(fit)
    if (is.null(spec)) observed_low_x(fit) else
      vapply(spec$x, min, numeric(1))
  }), use.names = FALSE)
  value <- checked_shared_control(fits[[1]], choice, controls, lows)
  dots$x_control <- value
  if (is.null(dots$x_range) || is.na(dots$x_range[1])) {
    highs <- vapply(fits, function(f) level_x_bounds(f)[2], numeric(1))
    dots$x_range <- c(as.numeric(value), max(highs))
  }
  dots
}

#' Issue one shared-control warning for a model set
#' @param object A model set.
#' @param choice The requested control setting.
#' @return The control setting passed to each equation.
#' @noRd
model_set_control <- function(object, choice) {
  if (identical(choice, "own")) return(choice)
  if (!identical(choice, "shared") && !is.numeric(choice)) return(choice)
  spec <- observed_level_spec(object)
  if (is.null(spec)) {
    return(checked_shared_control(object, choice, control_x(object),
                                  observed_low_x(object)))
  }
  checked_shared_control(object, choice,
                         observed_level_controls(object, spec),
                         vapply(spec$x, min, numeric(1)))
}

#' Validate one control concentration for several levels
#'
#' Refuses a value the predictor transformation cannot take before warning
#' about levels observed only above it.
#'
#' @param object A fit whose formula names the predictor transformation.
#' @param choice \code{"shared"} or one number.
#' @param controls The control concentration of each level, from which
#' \code{"shared"} takes the lowest.
#' @param lows The lowest observed concentration of each level, which a
#' control below extrapolates.
#' @return The control concentration, marked so that it warns once.
#' @noRd
checked_shared_control <- function(object, choice, controls, lows) {
  if (isTRUE(attr(choice, "warned"))) return(choice)
  shared <- identical(choice, "shared")
  value <- if (shared) min(controls) else choice
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) {
    stop("`x_control` must be \"own\", \"shared\", or one finite number.",
         call. = FALSE)
  }
  check_control_finite(object, value)
  beyond <- value < lows & !is_recorded_control(object, value)
  if (any(beyond)) {
    warning(if (shared) "The shared control concentration, " else
              "The control concentration, ",
            signif(value, 3), ", is below the lowest observation of ",
            sum(beyond), " level(s), by up to ",
            signif(max(lows[beyond] - value), 3),
            ". Their curves are extrapolated down to it.", call. = FALSE)
  }
  value <- as.numeric(value)
  attr(value, "warned") <- TRUE
  value
}

#' Refuse a control concentration the predictor transformation maps off the
#' real line
#' @param object A single fit, model set, hurdle pair or joint level.
#' @param value The control concentration on the recorded scale.
#' @return Invisible NULL.
#' @noRd
check_control_finite <- function(object, value) {
  formula <- if (is_bayesnechurdlefit(object)) {
    object$formula
  } else if (inherits(object, "bayesmanecfit")) {
    object$mod_fits[[1]]$bayesnecformula
  } else {
    object$bayesnecformula
  }
  transformed <- tryCatch(
    suppressWarnings(sub_x_transformation(value, formula)),
    error = function(e) NA_real_
  )
  if (length(transformed) != 1L || !is.finite(transformed)) {
    stop("`x_control = ", value, "` is not finite under the crf()",
         " predictor transformation.", call. = FALSE)
  }
  invisible(NULL)
}

#' Number of draws each level of a weighted mixture receives
#' @param weights Observation counts at each level.
#' @param n Total number of draws.
#' @return Integer counts summing to \code{n}, by largest remainder.
#' @noRd
mixture_counts <- function(weights, n) {
  expected <- n * weights / sum(weights)
  counts <- floor(expected)
  remainder <- n - sum(counts)
  if (remainder > 0L) {
    ord <- order(expected - counts, decreasing = TRUE)
    counts[ord[seq_len(remainder)]] <- counts[ord[seq_len(remainder)]] + 1L
  }
  as.integer(counts)
}

#' Assign each posterior draw to one level of a weighted mixture
#'
#' Put a level's value for draw \emph{d} at position \emph{d} of the mixture.
#' For observed group levels use \code{observed_assignment()} instead, which
#' also matches the levels of a joint refit on their shared terms.
#'
#' @param lengths Number of available draws at each level.
#' @param weights Observation counts at each level.
#' @param n Total number of draws to keep, at most \code{min(lengths)}.
#' @param seed Seed for reproducible sampling.
#' @return Sorted integer indices, one vector per level, which together hold
#' each of \code{1:n} once.
#' @noRd
mixture_draw_indices <- function(lengths, weights, n, seed = 216) {
  if (n > min(lengths)) {
    stop("A mixture cannot keep more draws than its shortest level holds.",
         call. = FALSE)
  }
  counts <- mixture_counts(weights, n)
  shuffled <- with_preserved_rng_state({
    set.seed(as.integer(seed %% .Machine$integer.max),
             sample.kind = "Rejection")
    sample.int(n)
  })
  owner <- factor(rep(seq_along(lengths), counts), levels = seq_along(lengths))
  unname(lapply(split(shuffled, owner), sort))
}

#' Assign posterior draws to observed combinations, matched on shared terms
#'
#' Each set gives its keys draws in proportion to their counts, and each key's
#' draws to its combinations in proportion to theirs, at uniformly random
#' positions. A key held by two or more sets gets the smallest of those sets'
#' draw counts at random positions still free in all of them. Keys held by
#' more sets are matched first, ties in the byte order of the keys, and the
#' pass is repeated while any key has draws left in two or more sets. Each set
#' then puts its remaining draws at its free positions in a random order of its
#' own, so unmatched draws are paired independently. Two
#' sets are therefore matched at \code{sum(pmin(n1, n2))} draws, the most their
#' counts allow, and a set that lacks a key does not reduce the matching of the
#' others on it. Within a key, each set chooses its combinations independently
#' of the others.
#'
#' @param n Number of posterior draws.
#' @param weights A list with the observation counts of each set's
#' combinations, \code{NULL} for a set that is not read.
#' @param keys A list with the key of each combination, as weights.
#' @param seed Seed for reproducible sampling.
#' @return A list with, for each set, the combination at each of the \code{n}
#' draws, or \code{NULL}.
#' @noRd
coupled_draw_assignment <- function(n, weights, keys, seed = 216) {
  result <- vector("list", length(weights))
  present <- which(!vapply(weights, is.null, logical(1)))
  keys <- lapply(keys[present], as.character)
  weights <- weights[present]
  key_set <- unique(unlist(keys, use.names = FALSE))
  # Sort the bytes, so that the order does not depend on the locale and a
  # label that is not valid UTF-8 can be sorted.
  bytes <- key_set
  Encoding(bytes) <- "bytes"
  key_set <- key_set[order(bytes, method = "radix")]
  keys <- lapply(keys, match, table = key_set)
  # Round at the key first, so that sets with the same proportions over the
  # keys get the same number of draws on each key.
  left <- do.call(rbind, lapply(seq_along(present), function(j) {
    mixture_counts(vapply(seq_along(key_set), function(k) {
      sum(weights[[j]][keys[[j]] == k])
    }, numeric(1)), n)
  }))
  out <- vector("list", length(present))
  with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    position <- sample.int(n)
    key_at <- matrix(0L, nrow = n, ncol = length(present))
    # Repeat, because a key matched over three sets can still be matched over
    # the two of them that have draws left on it.
    repeat {
      holders <- colSums(left > 0L)
      matched <- 0L
      for (k in order(-holders, seq_along(key_set))) {
        who <- which(left[, k] > 0L)
        if (length(who) < 2L) next
        free <- position[rowSums(key_at[position, who, drop = FALSE]) == 0L]
        take <- free[seq_len(min(left[who, k], length(free)))]
        key_at[take, who] <- k
        left[who, k] <- left[who, k] - length(take)
        matched <- matched + length(take)
      }
      if (matched == 0L) break
    }
    for (j in seq_along(present)) {
      open <- which(key_at[, j] == 0L)
      key_at[open[sample.int(length(open))], j] <-
        rep(seq_along(key_set), left[j, ])
      combination <- integer(n)
      for (k in seq_along(key_set)) {
        draws <- which(key_at[, j] == k)
        if (!length(draws)) next
        own <- which(keys[[j]] == k)
        counts <- mixture_counts(weights[[j]][own], length(draws))
        combination[draws[sample.int(length(draws))]] <- rep(own, counts)
      }
      out[[j]] <- combination
    }
  })
  result[present] <- out
  result
}

#' The observed combination read at each posterior draw
#'
#' Every reader of observed levels takes its mixture from here, so that an
#' estimate, its stored summary and the plotted band use the same draws.
#'
#' @param spec An observed level specification.
#' @param n Number of posterior draws.
#' @return An integer vector of length \code{n} indexing
#' \code{spec$combinations}.
#' @noRd
observed_assignment <- function(spec, n) {
  coupling <- spec$coupling
  if (is.null(coupling)) {
    return(coupled_draw_assignment(
      n, list(spec$n), list(rep("", length(spec$n)))
    )[[1]])
  }
  coupled_draw_assignment(n, coupling$n, coupling$keys)[[coupling$which]]
}

#' Pool per-combination draws of one fit with its observed-level assignment
#' @param draws One posterior vector per combination of \code{spec}.
#' @param spec An observed level specification.
#' @param pool The pooling method, as \code{pool_estimate_draws()} takes it.
#' @return The pooled draws.
#' @noRd
pool_observed_draws <- function(draws, spec, pool = "mixture") {
  sizes <- unique(lengths(draws))
  assignment <- if (identical(pool, "mixture") && length(sizes) == 1L) {
    observed_assignment(spec, sizes)
  }
  pool_estimate_draws(draws, spec$n, pool, assignment = assignment)
}

#' Posterior of the observed-level mixture on one prediction grid
#' @param fit A brms fit.
#' @param formula Its bayesnec formula.
#' @param newdata Prediction rows on a common grid.
#' @param spec Observed level specification.
#' @param dpar \code{NULL} for the expected response, or one block of a joint
#' hurdle fit, as \code{block_epred()} takes it.
#' @param draw_ids Optional posterior draws to keep, in the order wanted.
#' @return A draws by grid matrix.
#' @noRd
observed_grid_posterior <- function(fit, formula, newdata, spec,
                                    dpar = NULL, draw_ids = NULL) {
  n <- brms::ndraws(fit)
  owner <- observed_assignment(spec, n)
  if (is.null(draw_ids)) draw_ids <- seq_len(n)
  out <- matrix(NA_real_, nrow = length(draw_ids), ncol = nrow(newdata))
  for (i in seq_len(nrow(spec$combinations))) {
    rows <- which(owner[draw_ids] == i)
    if (!length(rows)) next
    nd <- newdata
    for (v in names(spec$combinations)) {
      nd[[v]] <- spec$combinations[[v]][rep(i, nrow(nd))]
    }
    out[rows, ] <- block_epred(fit, formula, nd,
                              re_formula = spec$re_formula, dpar = dpar,
                              draw_ids = draw_ids[rows])
  }
  out
}

#' Curves and controls paired by posterior draw for curve pooling
#' @param object A single fit, model set, or joint level.
#' @param x_vec A common prediction grid.
#' @param x_control A number or \code{"own"}.
#' @param type ECx span type, for the asymptote.
#' @param dpar Optional hurdle block.
#' @return A curve matrix, control vector and asymptote vector.
#' @noRd
level_curve_draws <- function(object, x_vec, x_control = "own",
                              type = "absolute", dpar = NULL) {
  if (inherits(object, "bayesmanecfit")) {
    models <- names(object$mod_fits)
    idx <- pull_draw_index(object, models, object$sample_size)
    models <- models[lengths(idx[models]) > 0L]
    parts <- lapply(models, function(m) {
      part <- pull_equation(object, m)
      out <- level_curve_draws(part, x_vec, x_control, type, dpar)
      take <- idx[[m]]
      list(curve = out$curve[take, , drop = FALSE],
           control = out$control[take],
           asymptote = rep_len(out$asymptote, nrow(out$curve))[take])
    })
    return(list(curve = do.call(rbind, lapply(parts, `[[`, "curve")),
                control = unlist(lapply(parts, `[[`, "control")),
                asymptote = unlist(lapply(parts, `[[`, "asymptote"))))
  }
  spec <- if (is.null(object$observed_group)) {
    observed_level_spec(object)
  } else {
    NULL
  }
  if (!is.null(spec)) {
    n <- brms::ndraws(object$fit)
    owner <- observed_assignment(spec, n)
    curve <- matrix(NA_real_, nrow = n, ncol = length(x_vec))
    control <- numeric(n)
    asymptote <- numeric(n)
    for (i in seq_len(nrow(spec$combinations))) {
      take <- which(owner == i)
      if (!length(take)) next
      level <- observed_level_fit(object, spec, i)
      part <- level_curve_draws(level, x_vec, x_control, type, dpar)
      curve[take, ] <- part$curve[take, , drop = FALSE]
      control[take] <- part$control[take]
      asymptote[take] <- rep_len(part$asymptote, n)[take]
    }
    return(list(curve = curve, control = control,
                asymptote = asymptote))
  }
  nd <- newdata_eval(object, resolution = length(x_vec),
                     x_range = range(x_vec), x_values = x_vec)$newdata
  re_formula <- if (is.null(object$re_formula)) NA else object$re_formula
  epred <- function(data) joint_hurdle_epred(object, data, dpar,
                                               re_formula = re_formula)
  curve <- epred(nd)
  at <- if (identical(x_control, "own")) {
    control_x(object)
  } else {
    resolve_x_control(object, x_control, range(x_vec))$value
  }
  control <- control_posterior(object, nd, epred, x_at = at)
  asymptote <- if (identical(type, "relative")) {
    count_positive_asymptote(
      object, dpar, ecx_asymptote(object, type, dpar), nd
    )
  } else {
    0
  }
  list(curve = curve, control = control, asymptote = asymptote)
}

#' The tested predictor range of one level
#' @param object A single fit or model set.
#' @return The minimum and maximum observed predictor values.
#' @noRd
level_x_bounds <- function(object) {
  if (length(object$level_x)) return(range(object$level_x))
  if (is_bayesnechurdlefit(object)) object <- object$survival
  if (inherits(object, "bayesmanecfit")) object <- grid_equation(object)
  if (length(object$level_x)) return(range(object$level_x))
  frame <- stats::model.frame(object$bayesnecformula, data = object$fit$data)
  x_var <- attr(frame, "bnec_pop")[["x_var"]]
  range(object$fit$data[[x_var]])
}

#' Common observed range of one level
#' @param object A level fit, with or without observed plates.
#' @return Its control and upper concentration, shared by every plate.
#' @noRd
member_shared_bounds <- function(object) {
  bounds <- level_x_bounds(object)
  spec <- observed_level_spec(object)
  if (is.null(spec)) {
    stated <- recorded_x_control(object)
    return(c(if (is.null(stated)) bounds[1] else stated, bounds[2]))
  }
  c(max(observed_level_controls(object, spec)),
    min(vapply(spec$x, max, numeric(1))))
}

#' Resolve the control reference of a mean curve over levels
#' @param fits One fit per level.
#' @param sig_val The value supplied by the caller, or \code{NULL}.
#' @return The supplied value; otherwise the value the levels were fitted
#' with, or the \code{bnec()} default where no level records one.
#' @noRd
mean_curve_sig_val <- function(fits, sig_val) {
  args <- recorded_expand_args(fits, sig_val = sig_val)
  if ("sig_val" %in% attr(args, "disagree")) {
    stop("The levels were fitted with different `sig_val` values. Supply ",
         "`sig_val` to set the control reference of the mean curve.",
         call. = FALSE)
  }
  check_sig_val(args$sig_val)
  args$sig_val
}

#' Estimate the weighted mean of observed level curves
#' @param fits One fit per level.
#' @param weights Observation counts.
#' @param what \code{"ecx"} or \code{"nsec"}.
#' @param dots Estimator arguments.
#' @return Draws or their summary, with censoring retained.
#' @noRd
mean_curve_estimate <- function(fits, weights, what, dots) {
  if (!what %in% c("ecx", "nsec", "ecnsec", "epx")) {
    stop("`mean_curve` is unavailable for ", what, "().", call. = FALSE)
  }
  bounds <- t(vapply(fits, level_x_bounds, numeric(2)))
  x_control <- if (is.null(dots$x_control)) "own" else dots$x_control
  controls <- vapply(seq_along(fits), function(i) {
    stated <- recorded_x_control(fits[[i]])
    if (is.null(stated)) bounds[i, 1] else stated
  }, numeric(1))
  if (identical(x_control, "shared")) x_control <- min(controls)
  own <- identical(x_control, "own")
  shared_bounds <- if (own) t(vapply(fits, member_shared_bounds,
                                    numeric(2)))
  requested <- dots$x_range
  if (is.null(requested) || is.na(requested[1])) {
    low <- if (own) max(shared_bounds[, 1]) else as.numeric(x_control)
    high <- if (own) min(shared_bounds[, 2]) else max(bounds[, 2])
  } else {
    low <- min(requested)
    high <- max(requested)
  }
  if (own) {
    low <- max(low, max(shared_bounds[, 1]))
    high <- min(high, min(shared_bounds[, 2]))
  }
  if (!is.finite(low) || !is.finite(high) || low >= high) {
    stop("The levels have no common predictor range for mean_curve.",
         call. = FALSE)
  }
  resolution <- if (is.null(dots$resolution)) 500L else dots$resolution
  x_vec <- seq(low, high, length.out = resolution)
  original_range <- c(low, high)
  extrapolate <- if (is.null(dots$extrapolate)) FALSE else dots$extrapolate
  lims <- extrapolate_limits(extrapolate,
                             list(lower = low, upper = high),
                             toupper(what))
  if (!is.null(lims)) {
    for (fit in fits) {
      formula <- ne_grid_formula(fit)
      if (!is.null(formula)) {
        fitted_extrapolate_limits(lims,
                                  list(lower = low, upper = high), formula)
      }
    }
    grid_lims <- lims
    if (what %in% c("ecx", "nsec")) {
      # Extending the grid must not move the search start below the shared
      # control or the highest plate control.
      control_start <- if (own) max(shared_bounds[, 1]) else
        as.numeric(x_control)
      recorded <- vapply(fits, function(f) !is.null(recorded_x_control(f)),
                         logical(1))
      label <- if (!own) {
        curve_start_label(fits[[1]], x_control)
      } else if (all(recorded)) {
        "the recorded control concentration"
      } else if (!any(recorded)) {
        if (any(vapply(fits, function(f) !is.null(observed_level_spec(f)),
                       logical(1)))) {
          "the highest plate control shared by the levels"
        } else {
          "the highest of the levels' lowest observed concentrations"
        }
      } else {
        "the highest of the levels' control concentrations"
      }
      report_curve_read_lower_limit(extrapolate, lims, control_start, label)
      grid_lims <- ecx_grid_limits(grid_lims, control_start)
    }
    x_base <- x_vec
    x_vec <- extend_grid_values(x_vec, grid_lims)
    original <- original_columns(x_vec, x_base)
    low <- min(x_vec)
    high <- max(x_vec)
  } else {
    original <- rep(TRUE, length(x_vec))
  }
  first <- fits[[1]]
  if (inherits(first, "bayesmanecfit")) first <- grid_equation(first)
  if (!is.null(inline_x_transform(first))) {
    fitted_x <- fitted_curve_grid(
      first, list(x_vec = seq(original_range[1], original_range[2],
                              length.out = resolution)),
      if (is.null(lims)) NULL else grid_lims
    )
    if (!is.null(fitted_x)) {
      x_vec <- fitted_x
      original <- original_columns(x_vec, original_range)
      low <- min(x_vec)
      high <- max(x_vec)
    }
  }
  type <- if (is.null(dots$type)) "absolute" else dots$type
  if (what %in% c("ecnsec", "epx") && identical(type, "direct")) {
    stop("`type = \"direct\"` has no percent effect for ", what, "().",
         call. = FALSE)
  }
  dpar <- dots$dpar
  if (identical(type, "relative") && is.null(dpar) &&
      what %in% c("ecx", "ecnsec", "epx")) {
    for (fit in fits) {
      if (is_bayesnechurdlefit(fit)) {
        stop("type = \"relative\" is not defined for a hurdle fit.",
             call. = FALSE)
      }
      family <- if (inherits(fit, "bayesmanecfit")) {
        fit$mod_fits[[1]]$fit$family
      } else {
        fit$fit$family
      }
      check_combined_relative(family, what)
    }
  }
  x_epx <- NULL
  if (identical(what, "epx")) {
    x_epx <- epx_recorded_x(first, dots$x,
                             if (is.null(dots$x_scale)) "recorded" else dots$x_scale,
                             extrapolate, requested)
    check_epx_range(first, dots$x, x_epx, c(low, high), requested,
                    if (is.null(dots$x_scale)) "recorded" else dots$x_scale)
  }
  weights <- weights / sum(weights)
  at_epx <- NULL
  curve <- NULL
  control <- NULL
  asymptote <- NULL
  for (i in seq_along(fits)) {
    if (is_bayesnechurdlefit(fits[[i]])) {
      pred <- hurdle_component_preds(fits[[i]], resolution = length(x_vec),
                                     x_range = range(x_vec),
                                     x_control = x_control,
                                     x_values = x_vec)
      component <- if (is.null(dots$which)) "combined" else dots$which
      part <- list(curve = pred[[component]],
                   control = pred$control[[component]], asymptote = 0)
    } else {
      part <- level_curve_draws(fits[[i]], x_vec, x_control, type, dpar)
    }
    if (identical(what, "epx")) {
      control_at <- if (own) controls[i] else as.numeric(x_control)
      at_part <- if (isTRUE(x_epx == control_at)) {
        part$control
      } else if (is_bayesnechurdlefit(fits[[i]])) {
        epx_curve_at(part$curve, x_vec, x_epx)
      } else {
        level_curve_draws(fits[[i]], rep(x_epx, 2), x_control,
                          type, dpar)$curve[, 1]
      }
    }
    if (is.null(curve)) {
      curve <- part$curve * weights[i]
      control <- part$control * weights[i]
      asymptote <- rep_len(part$asymptote, length(control)) * weights[i]
      if (identical(what, "epx")) at_epx <- at_part * weights[i]
    } else {
      n <- min(nrow(curve), nrow(part$curve))
      curve <- curve[seq_len(n), , drop = FALSE] +
        part$curve[seq_len(n), , drop = FALSE] * weights[i]
      control <- control[seq_len(n)] + part$control[seq_len(n)] * weights[i]
      asymptote <- asymptote[seq_len(n)] +
        rep_len(part$asymptote, n)[seq_len(n)] * weights[i]
      if (identical(what, "epx")) {
        at_epx <- at_epx[seq_len(n)] + at_part[seq_len(n)] * weights[i]
      }
    }
  }
  xform <- dots$xform
  axis <- if (!is.null(inline_x_transform(first))) {
    inline_curve_axis(first, x_vec, xform)
  }
  x_search <- if (is.null(axis)) x_vec else axis$x
  if (identical(what, "epx")) {
    floor <- switch(type, absolute = 0, relative = asymptote,
                    range = apply(curve[, original, drop = FALSE], 1, min,
                                  na.rm = TRUE))
    out <- (control - at_epx) / (control - floor) * 100
    control_at <- if (own) controls else rep(as.numeric(x_control),
                                            length(controls))
    if (all(control_at == x_epx)) out[] <- 0
    if (isTRUE(dots$posterior)) return(out)
    probs <- if (is.null(dots$prob_vals)) c(0.5, 0.025, 0.975) else
      dots$prob_vals
    ans <- stats::quantile(out, probs = probs, na.rm = TRUE)
    names(ans) <- clean_names(ans)
    return(ans)
  }
  if (identical(what, "ecnsec")) {
    floor <- switch(type, absolute = 0, relative = asymptote,
                    range = apply(curve[, original, drop = FALSE], 1, min,
                                  na.rm = TRUE))
    sig <- if (is.null(dots$sig_val)) 0.01 else dots$sig_val
    reference <- stats::quantile(control, sig)
    start <- if (own) min(controls) else as.numeric(x_control)
    start_axis <- if (is.null(axis)) start else axis$at(start)
    crossing <- nsec_from_posterior(curve, reference, x_search,
                                    start_axis, control)
    out <- (control - reference) / (control - floor) * 100
    out[attr(crossing, "at_control")] <- 0
    if (identical(type, "range")) {
      above <- (is.na(crossing) & !attr(crossing, "below_range")) | out > 100
      return(ecnsec_range_result(out, above, isTRUE(dots$posterior),
                                 if (is.null(dots$prob_vals)) {
                                   c(0.5, 0.025, 0.975)
                                 } else dots$prob_vals))
    }
    if (isTRUE(dots$posterior)) return(out)
    probs <- if (is.null(dots$prob_vals)) c(0.5, 0.025, 0.975) else
      dots$prob_vals
    summary <- stats::quantile(out, probs = probs, na.rm = TRUE)
    names(summary) <- clean_names(summary)
    return(summary)
  }
  if (identical(what, "ecx")) {
    effect <- if (is.null(dots$ecx_val)) 10 else dots$ecx_val
    out <- ecx_from_posterior(curve, x_search, effect, type, control,
                              asymptote, original)
  } else {
    sig <- if (is.null(dots$sig_val)) 0.01 else dots$sig_val
    reference <- stats::quantile(control, sig)
    start <- if (own) min(controls) else as.numeric(x_control)
    start_axis <- if (is.null(axis)) start else axis$at(start)
    out <- nsec_from_posterior(curve, reference, x_search, start_axis,
                               control)
    at_control <- attr(out, "at_control")
    if (own && low > start) {
      # Averaged own controls have no single concentration. Put a draw already
      # below its reference at the first concentration shared by all levels.
      out[at_control] <-
        if (is.null(axis)) low else axis$at(low)
    }
    effect <- as.numeric((control - reference) / control * 100)
    effect[at_control] <- 0
    attr(out, "ecnsec_relativeP") <- effect
    attr(out, "at_control") <- NULL
  }
  below <- attr(out, "below_range")
  above <- is.na(out) & !below
  searched_from <- if (identical(what, "nsec")) {
    attr(out, "x_searched_from")
  } else {
    min(x_search)
  }
  effect_draws <- attr(out, "ecnsec_relativeP")
  cens <- censoring_record(max(x_search), searched_from, above, below)
  if (!is.null(axis)) {
    if (identical(what, "nsec")) {
      control_return <- if (own && low > start) low else start
    } else {
      at_control <- rep(FALSE, length(out))
    }
    out <- map_draws(out, axis$map, cens, toupper(what))
    if (is.null(xform) && any(at_control)) {
      out[at_control] <- control_return
    }
    cens <- xform_censoring(cens, axis$map)
  } else if (!returns_recorded(first, xform)) {
    to_fitted <- if (is_bayesnechurdlefit(first)) {
      function(value) hurdle_xform_x(first, value)
    } else {
      function(value) sub_x_transformation(value, first$bayesnecformula)
    }
    out <- to_fitted(out)
    cens <- xform_censoring(cens, to_fitted)
    if (!is.null(xform)) {
      out <- xform(out)
      cens <- xform_censoring(cens, xform)
    }
  }
  attr(out, "below_range") <- NULL
  attr(out, "n_below_range") <- NULL
  attr(out, "x_searched_from") <- NULL
  attr(out, "censored") <- cens
  if (!is.null(effect_draws)) attr(out, "ecnsec_relativeP") <- effect_draws
  attr(out, "resolution") <- resolution
  attr(out, "toxicity_estimate") <- what
  if (identical(what, "ecx")) {
    attr(out, "ecx_val") <- effect
  } else {
    attr(out, "sig_val") <- sig
  }
  if (isTRUE(dots$posterior)) return(censored_infinite(out))
  probs <- if (is.null(dots$prob_vals)) c(0.5, 0.025, 0.975) else
    dots$prob_vals
  summary <- summarise_censored(out, probs)
  names(summary) <- clean_names(summary)
  attr(summary, "resolution") <- resolution
  attr(summary, "toxicity_estimate") <- what
  if (identical(what, "ecx")) {
    attr(summary, "ecx_val") <- effect
  } else {
    attr(summary, "sig_val") <- sig
  }
  if (!is.null(effect_draws)) {
    attr(summary, "ecnsec_relativeP") <- stats::quantile(
      effect_draws, probs = probs, na.rm = TRUE
    )
  }
  summary
}

#' Combine observed-level posteriors across equations of a model set
#' @param object A model set.
#' @param what Estimator name.
#' @param fun Function returning per-level draws for one equation.
#' @param posterior Whether to return draws.
#' @param prob_vals Summary probabilities.
#' @return Per-level model-averaged draws or a table.
#' @noRd
model_set_level_estimates <- function(object, what, fun, posterior, prob_vals) {
  models <- names(object$mod_fits)
  idx <- pull_draw_index(object, models, object$sample_size)
  models <- models[lengths(idx[models]) > 0L]
  components <- once_level_note(lapply(models, function(m) {
    fun(pull_equation(object, m))
  }))
  levels <- names(components[[1]])
  if (is.null(levels) || any(!vapply(components, function(x) {
    identical(names(x), levels)
  }, logical(1)))) {
    stop("The equations do not have the same observed levels.",
         call. = FALSE)
  }
  if (anyDuplicated(levels)) {
    stop("Model averaging requires distinct labels for the observed groups. ",
         "Rename the group values that give the same label and refit.",
         call. = FALSE)
  }
  out <- lapply(levels, function(level) {
    parts <- lapply(seq_along(models), function(i) {
      subset_draws(components[[i]][[level]], idx[[models[i]]])
    })
    draws <- unlist(lapply(parts, as.numeric), use.names = FALSE)
    attr(draws, "censored") <- concat_censoring(
      lapply(parts, attr, "censored"), vapply(parts, length, integer(1)),
      draws
    )
    if (identical(what, "nsec")) {
      attr(draws, "ecnsec_relativeP") <- unlist(lapply(
        seq_along(models), function(i) {
          attr(components[[i]][[level]], "ecnsec_relativeP")[idx[[models[i]]]]
        }
      ), use.names = FALSE)
    }
    draws
  })
  names(out) <- levels
  if (posterior) return(lapply(out, censored_infinite))
  summaries <- lapply(out, function(draws) {
    ans <- summarise_censored(draws, prob_vals)
    names(ans) <- clean_names(ans)
    ans
  })
  estimate_table(summaries, levels, what)
}
