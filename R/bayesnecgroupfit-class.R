#' Class \code{bayesnecgroupfit} of models fitted separately at each level of a
#' factor
#'
#' Returned by \code{\link{bnec}} where \code{crf()} has \code{by} and
#' \code{factorise = TRUE}; see \code{\link{factorised_levels}}. Each element of
#' \code{fits} is a \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, so
#' the methods for those classes can be applied to each level.
#'
#' @name bayesnecgroupfit-class
#' @aliases bayesnecgroupfit bayesnecgroupfit-class
#' @docType class
#'
#' @details \code{methods(class = "bayesnecgroupfit")} lists the methods for
#' this class.
#'
#' \code{\link{nec}}, \code{\link{ecx}}, \code{\link{nsec}} and
#' \code{\link{ecnsec}} on a \code{bayesnecgroupfit} return a
#' \code{\link[base]{data.frame}} with one row per level: a \code{level}
#' column; one numeric column per quantile, named as on a single fit; and,
#' after those, one character column per quantile, named \code{bound_}
#' followed by that quantile's column name, for example \code{bound_Q97.5}. A
#' \code{bound_} entry is \code{">="} or \code{"<="} where the matching number
#' is the end of the prediction range and not a quantile, and \code{""} where
#' it is a quantile. These are the marks the level's own fit returns in the
#' attribute \code{"censored_summary"}. With \code{posterior = TRUE} and the
#' default \code{pool = "none"} they return a named list of per-level draws.
#' Another \code{pool} combines the levels into one estimate, or one vector of
#' draws (see \code{\link{ecx}}). \code{nec()} returns
#' \code{NA}, with a message, for a level whose equation has no \code{nec}
#' parameter; pooling is then refused, and so is a fit in which no level has
#' one.
#'
#' @slot fits A named \code{\link[base]{list}} of fits, one per level.
#' @slot group_var The name of the grouping column.
#' @slot levels The factor levels, in order.
#' @slot formula The \code{\link{bayesnecformula}} fitted at every level.
#' @slot data The full \code{\link[base]{data.frame}}, all levels.
#' @slot family The family, chosen once and used at every level.
#' @slot n The number of observations per level.
#' @slot weights_method The model-weighting method requested in the call to
#' \code{\link{bnec}}. \code{\link{crossed_group_weights}} uses the
#' method recorded on the fits where they record one, and this slot
#' otherwise.
#' @slot level_seeds The seed each level was fitted under, generated in the
#' calling session before any level was fitted, in the order of
#' \code{levels}. \code{NULL} after \code{update()} or \code{c()}.
#'
#' @seealso \code{\link{factorised_levels}},
#' \code{\link{crossed_group_weights}}, \code{\link{bayesnecfit}},
#' \code{\link{bayesmanecfit}}
NULL

#' @noRd
is_bayesnecgroupfit <- function(x) {
  inherits(x, "bayesnecgroupfit")
}

#' Apply a per-fit function across the levels of a bayesnecgroupfit
#'
#' Applies \code{fun} to the fit of each level, since every element of
#' \code{fits} is an ordinary bayesnec object.
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param fun A function taking a fit as its first argument.
#' @param ... Passed to \code{fun}.
#'
#' @return A named \code{\link[base]{list}}.
#'
#' @noRd
group_lapply <- function(object, fun, ...) {
  out <- lapply(object$fits, fun, ...)
  names(out) <- object$levels
  out
}

#' Label the messages and warnings raised on one level with that level
#'
#' @param level The level, a \code{\link[base]{character}} string.
#' @param expr An expression evaluated on the fit of that level.
#'
#' @details A prior-bound note carries its own label, and the stale no-effect
#' warning is raised once for the whole object, so both pass unchanged.
#'
#' @return The value of \code{expr}.
#'
#' @noRd
with_level_label <- function(level, expr) {
  skip <- c("bayesnec_level_labelled", "bayesnec_prior_bound_note",
            "bayesnec_stale_ne")
  label <- function(cond) {
    cond$message <- paste0("Level ", level, ": ", conditionMessage(cond))
    class(cond) <- c("bayesnec_level_labelled", class(cond))
    cond
  }
  withCallingHandlers(
    expr,
    message = function(m) {
      if (inherits(m, skip)) return()
      message(label(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      if (inherits(w, skip)) return()
      warning(label(w))
      invokeRestart("muffleWarning")
    }
  )
}

#' Prefix an error raised on one level with that level
#'
#' @param level The level, a \code{\link[base]{character}} string.
#' @param expr An expression evaluated on the fit of that level.
#'
#' @return The value of \code{expr}.
#'
#' @noRd
with_level_error <- function(level, expr) {
  tryCatch(expr, error = function(e) {
    stop("Level ", level, ": ", conditionMessage(e), call. = FALSE)
  })
}

#' Apply a per-fit function to each level, labelling what each level raises
#'
#' @inheritParams group_lapply
#'
#' @return A named \code{\link[base]{list}}.
#'
#' @noRd
group_lapply_labelled <- function(object, fun, ...) {
  out <- lapply(seq_along(object$fits), function(i) {
    with_level_error(object$levels[i],
                     with_level_label(object$levels[i],
                                      fun(object$fits[[i]], ...)))
  })
  names(out) <- object$levels
  out
}

#' Per-level toxicity estimates from a bayesnecgroupfit
#'
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#' @param what The name of the calling method, for the error message.
#' @param fun A function taking a fit as its first argument.
#' @param ... Passed to the underlying method.
#'
#' @details With \code{posterior = TRUE} and \code{pool = "none"}, returns a
#' named list of per-level draws. Pooling returns one posterior vector.
#'
#' @return A \code{\link[base]{data.frame}} with one row per level: the level,
#' one numeric column per entry of the estimate, and one \code{bound_} column
#' per entry from \code{estimate_marks()}.
#'
#' @noRd
group_estimate_table <- function(object, what, fun, ..., pool = "none",
                                 nsec = NULL) {
  if (is.null(pool)) pool <- "none"
  pool <- validate_pool(pool, what)
  dots <- shared_level_control(object$fits, list(...))
  posterior <- isTRUE(dots$posterior)
  finish <- if (identical(what, "nec")) identity else function(x) {
    record_level_controls(x, level_control_values(object$fits,
                                                   dots$x_control))
  }
  if (identical(pool, "mean_curve")) {
    # The other pools resolve sig_val in each level's own estimator.
    if (what %in% c("nsec", "ecnsec")) {
      dots$sig_val <- mean_curve_sig_val(object$fits, dots$sig_val)
    }
    return(finish(mean_curve_estimate(object$fits, object$n, what, dots)))
  }
  if (identical(pool, "none")) {
    est <- lapply(seq_along(object$fits), function(i) {
      with_level_error(object$levels[i], with_level_label(
        object$levels[i], with_prior_bound_label(
          paste("Level", object$levels[i]),
          do.call(fun, c(list(object$fits[[i]]), dots))
        )
      ))
    })
    names(est) <- object$levels
    if (posterior) return(finish(est))
    out <- estimate_table(est, object$levels, what)
    # The table's numeric columns drop each level's record.
    attr(out, "prior_bound_summary") <- bind_prior_records(
      lapply(est, attr, "prior_bound_summary"), object$levels
    )
    return(finish(out))
  }
  dots$posterior <- TRUE
  draws <- lapply(seq_along(object$fits), function(i) {
    with_level_error(object$levels[i], with_level_label(
      object$levels[i], do.call(fun, c(list(object$fits[[i]]), dots))
    ))
  })
  names(draws) <- object$levels
  pooled <- pool_estimate_draws(draws, object$n, pool,
                                seed = if (is.null(object$level_seeds)) 216 else
                                  sum(object$level_seeds))
  if (posterior) return(finish(pooled))
  probs <- if (is.null(dots$prob_vals)) c(0.5, 0.025, 0.975) else
    dots$prob_vals
  out <- summarise_censored(pooled, probs)
  names(out) <- clean_names(out)
  if (identical(what, "nsec") &&
      !is.null(attr(pooled, "ecnsec_relativeP"))) {
    attr(out, "ecnsec_relativeP") <- stats::quantile(
      attr(pooled, "ecnsec_relativeP"), probs = probs, na.rm = TRUE
    )
  }
  finish(out)
}

#' @noRd
validate_pool <- function(pool, what) {
  choices <- c("none", "mixture", "mean_estimate", "mean_curve")
  if (!is.character(pool) || length(pool) != 1L || is.na(pool) ||
      !pool %in% choices) {
    stop("`pool` must be one of ", paste(shQuote(choices), collapse = ", "),
         ".", call. = FALSE)
  }
  if (identical(pool, "mean_curve") && identical(what, "nec")) {
    stop("`mean_curve` is unavailable for nec(): the nec parameter has no",
         " curve to average.", call. = FALSE)
  }
  pool
}

#' Pool the draws of several levels into one posterior
#' @param draws One posterior vector per level.
#' @param weights Observation counts at each level.
#' @param pool \code{"mixture"} or \code{"mean_estimate"}.
#' @param seed Seed for the mixture where \code{assignment} is \code{NULL}.
#' @param assignment Optional level at each draw, as
#' \code{observed_assignment()} returns it, for levels of equal length.
#' @return The pooled draws.
#' @noRd
pool_estimate_draws <- function(draws, weights, pool, seed = 216,
                                assignment = NULL) {
  if (length(draws) != length(weights) || !length(draws) ||
      any(!is.finite(weights)) || any(weights <= 0)) {
    stop("Each level needs a positive observation count.", call. = FALSE)
  }
  n <- min(vapply(draws, length, integer(1)))
  if (n == 0L) stop("The levels have no posterior draws.", call. = FALSE)
  weights <- weights / sum(weights)
  if (identical(pool, "mixture")) {
    draw_lengths <- vapply(draws, length, integer(1))
    slots <- if (is.null(assignment)) {
      mixture_draw_indices(draw_lengths, weights, n, seed)
    } else {
      if (any(draw_lengths != length(assignment))) {
        stop("The assignment does not match the levels' draws.",
             call. = FALSE)
      }
      unname(split(seq_len(n), factor(assignment, levels = seq_along(draws))))
    }
    # With unequal lengths, sample each full posterior so longer levels do
    # not lose valid draws.
    indices <- if (all(draw_lengths == n)) slots else
      with_preserved_rng_state({
        set.seed(as.integer(seed %% .Machine$integer.max),
                 sample.kind = "Rejection")
        Map(function(length, count) sample.int(length, count),
            draw_lengths, lengths(slots))
      })
    counts <- lengths(slots)
    parts <- Map(subset_draws, draws, indices)
    stacked <- unlist(lapply(parts, as.numeric), use.names = FALSE)
    cens <- concat_censoring(
      lapply(parts, attr, "censored"), vapply(parts, length, integer(1)),
      stacked
    )
    # Restore output slots so equal-length levels pair by source draw.
    by_draw <- order(unlist(slots, use.names = FALSE))
    out <- stacked[by_draw]
    attr(out, "censored") <- subset_censoring(cens, by_draw)
    attr(out, "level") <- rep(names(draws), counts)[by_draw]
    attr(out, "draw_id") <- if (all(draw_lengths == n)) seq_len(n) else
      unlist(indices, use.names = FALSE)[by_draw]
    effects <- lapply(draws, attr, "ecnsec_relativeP")
    if (all(!vapply(effects, is.null, logical(1)))) {
      attr(out, "ecnsec_relativeP") <- unlist(Map(function(x, idx) x[idx],
                                                   effects, indices),
                                             use.names = FALSE)[by_draw]
    }
    return(censored_infinite(out))
  }
  if (identical(pool, "mean_curve")) {
    stop("`mean_curve` requires the level curves.", call. = FALSE)
  }
  aligned <- lapply(draws, subset_draws, idx = seq_len(n))
  values <- do.call(cbind, lapply(aligned, as.numeric))
  out <- as.numeric(values %*% weights)
  effects <- lapply(draws, attr, "ecnsec_relativeP")
  if (all(!vapply(effects, is.null, logical(1)))) {
    effect_values <- do.call(cbind, lapply(effects, function(x) x[seq_len(n)]))
    attr(out, "ecnsec_relativeP") <- as.numeric(effect_values %*% weights)
  }
  records <- lapply(aligned, attr, "censored")
  present <- !vapply(records, is.null, logical(1))
  if (any(present)) {
    upper <- min(vapply(records[present], function(r) r$upper, numeric(1)))
    lower <- max(vapply(records[present], function(r) r$lower, numeric(1)))
    above <- Reduce(`|`, lapply(records, function(r) {
      if (is.null(r)) rep(FALSE, n) else r$above
    }))
    below <- Reduce(`|`, lapply(records, function(r) {
      if (is.null(r)) rep(FALSE, n) else r$below
    }))
    above <- above | rowSums(values > upper, na.rm = TRUE) > 0
    below <- below | rowSums(values < lower, na.rm = TRUE) > 0
    if (any(above & below)) {
      stop("A draw is censored at opposite ends in different levels; its",
           " weighted mean has no known bound.", call. = FALSE)
    }
    out[above] <- Inf
    out[below] <- -Inf
    attr(out, "censored") <- censoring_record(
      upper, lower, above, below
    )
  }
  out
}

#' Stack per-level estimates into one row per level
#'
#' Shared with \code{\link{bayesnecjointfit}}, so that the grouped and joint
#' routes return the same columns.
#'
#' @param est A named \code{\link[base]{list}} of estimate vectors, one per
#' level.
#' @param levels The level names, in order.
#' @param what The name of the calling method, for the error message.
#'
#' @return A \code{\link[base]{data.frame}} with one row per level: the level,
#' one numeric column per entry of the estimate, and one \code{bound_} column
#' per entry from \code{estimate_marks()}.
#'
#' @noRd
estimate_table <- function(est, levels, what) {
  nms <- names(est[[1]])
  if (is.null(nms) || anyDuplicated(nms) > 0) {
    stop("The per-level ", what, " estimates are not uniquely named, so they",
         " cannot be tabulated. This should not happen; please report it.",
         call. = FALSE)
  }
  out <- do.call(rbind, lapply(seq_along(est), function(i) {
    e <- est[[i]]
    # Matched by name, so a level whose method returned the quantiles in a
    # different order cannot silently land in the wrong column.
    if (!identical(names(e), nms)) {
      stop("Level \"", levels[i], "\" returned ", what, " estimates",
           " named differently from level \"", levels[1], "\".",
           call. = FALSE)
    }
    cbind(data.frame(level = levels[i], stringsAsFactors = FALSE),
          as.data.frame(as.list(unclass(e)[nms])))
  }))
  # Building the numeric columns drops each level's "censored_summary"
  # attribute, so add the marks as separate columns. Writing them into the
  # numbers, as print() does, would turn the numeric columns into text.
  out <- cbind(out, estimate_marks(est, nms, levels, what))
  rownames(out) <- NULL
  out
}

#' The censoring marks of per-level estimates, as columns of a table
#'
#' One character column per entry of the estimate, named \code{bound_} followed
#' by the entry's own column name, holding the \code{bound} vector of that
#' level's \code{"censored_summary"} record: \code{">="} or \code{"<="} where
#' the entry is the end of the prediction range rather than a quantile, and
#' \code{""} where it is a quantile. A level whose estimate has no record
#' has \code{""} throughout, which is what its own \code{print()} shows.
#'
#' The marks are columns because an attribute does not print, and
#' \code{rbind()} and subsetting drop it. They follow the numeric columns, so
#' those keep their positions.
#'
#' @param est A \code{\link[base]{list}} of summarised estimates, one per
#' level, each named \code{nms}.
#' @param nms The names of the entries, which are the names of the numeric
#' columns.
#' @param levels The level names, in order, for the error message.
#' @param what The name of the calling method, for the error message.
#'
#' @return A \code{\link[base]{data.frame}} with one row per level.
#'
#' @noRd
estimate_marks <- function(est, nms, levels, what) {
  marks <- lapply(seq_along(est), function(i) {
    bound <- attr(est[[i]], "censored_summary")$bound
    if (is.null(bound)) {
      return(rep("", length(nms)))
    }
    # summarise_censored() writes one mark per entry. Refuse any other length:
    # recycling or truncating it would label a bound as a quantile.
    if (length(bound) != length(nms)) {
      stop("The censoring record of level \"", levels[i], "\" marks ",
           length(bound), " entries and its ", what, " estimate has ",
           length(nms), ". This should not happen; please report it.",
           call. = FALSE)
    }
    bound
  })
  out <- as.data.frame(do.call(rbind, marks), stringsAsFactors = FALSE)
  names(out) <- paste0("bound_", nms)
  out
}

#' @return The \code{bayesnecgroupfit}, invisibly, after printing its
#' level labels and equation names.
#' @noRd
#' @method print bayesnecgroupfit
#' @export
print.bayesnecgroupfit <- function(x, ...) {
  cat("Object of class bayesnecgroupfit\n\n")
  cat("  grouping variable :", x$group_var, "\n")
  cat("  family            :", x$family$family,
      paste0("(link = ", x$family$link, ")"), "\n\n")
  for (i in seq_along(x$levels)) {
    cat(sprintf("  %-14s (n = %3d) : %s\n", x$levels[i], x$n[i],
                group_model_label(x$fits[[i]])))
  }
  cat("\nEach level is a complete fit in its own right; use nec(), ecx() for\n",
      "per-level estimates and crossed_group_weights() for the model weights\n",
      "across levels.\n", sep = "")
  invisible(x)
}

#' Label the equations fitted at one grouped level
#'
#' @param fit An ordinary fit or model set.
#' @return A character label for the printed group summary.
#' @noRd
group_model_label <- function(fit) UseMethod("group_model_label")

#' @return The fitted equation name for a single fit.
#' @noRd
#' @export
group_model_label.bayesnecfit <- function(fit) fit$model

#' @return The number and names of a model set's equations.
#' @noRd
#' @export
group_model_label.bayesmanecfit <- function(fit) {
  paste0(length(fit$mod_fits), " models: ",
         paste(names(fit$mod_fits), collapse = ", "))
}

#' Whether a level's fit is a single equation with no nec parameter
#'
#' A model set or a hurdle fit always returns a no-effect estimate from
#' \code{\link{nec}}, so only a \code{\link{bayesnecfit}} can lack one.
#'
#' @param fit The fit of one level.
#'
#' @return A \code{\link[base]{logical}} of length 1.
#' @noRd
level_lacks_nec <- function(fit) {
  inherits(fit, "bayesnecfit") && !inherits(fit, "bayesnechurdlefit") &&
    !has_nec_parameter(fit$model, fit$fit)
}

#' Refuse quantile probabilities that are not central, lower, upper
#'
#' @param prob_vals A numeric vector, or \code{NULL} for the default.
#' @noRd
check_prob_vals <- function(prob_vals) {
  if (is.null(prob_vals)) return(invisible(TRUE))
  if (length(prob_vals) < 3 || prob_vals[1] < prob_vals[2] ||
      prob_vals[1] > prob_vals[3] || prob_vals[2] > prob_vals[3]) {
    stop("prob_vals must include central, lower and upper quantiles,",
         " in that order.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Name levels with the equation fitted at each
#'
#' @param levels,models The levels and the equation fitted at each.
#' @return One string, as in \code{"a" (ecx4param) and "b" (nec3param)}.
#' @noRd
level_model_list <- function(levels, models) {
  items <- paste0("\"", levels, "\" (", models, ")")
  if (length(items) < 2) return(items)
  paste(paste(items[-length(items)], collapse = ", "), "and",
        items[length(items)])
}

#' The message that levels with no nec parameter return NA
#'
#' @param levels,models The affected levels and the equation fitted at each.
#' @param no_effect Whether \code{nec(x, no_effect = TRUE)} is a remedy for the
#' class.
#' @noRd
message_levels_lack_nec <- function(levels, models, no_effect = FALSE) {
  message("No NEC is defined at ", level_model_list(levels, models),
          ", where the equation fitted has no nec parameter, so those ",
          "estimates are NA. ",
          if (no_effect) {
            paste0("nec(x, no_effect = TRUE) returns the no-effect estimate ",
                   "each level's equation supports -- a sampled NEC for a ",
                   "monotone threshold equation, or the NSEC of a hormesis ",
                   "threshold or smooth curve -- labelled by type.")
          } else {
            "nsec() returns the no-effect estimate read off the fitted curve."
          })
}

#' The refusal of nec() where no level has a nec parameter
#'
#' @param levels,models The levels and the equation fitted at each.
#' @param no_effect Whether \code{nec(x, no_effect = TRUE)} is a remedy for the
#' class.
#'
#' @noRd
refuse_every_level_lacks_nec <- function(levels, models, no_effect = FALSE) {
  several <- length(levels) > 1
  stop("nec() is not defined at any level: the ",
       if (several) "equations" else "equation", " fitted at ",
       level_model_list(levels, models), if (several) " have" else " has",
       " no nec parameter. Use nsec() for the no-effect estimate, read ",
       "off the fitted curve",
       if (no_effect) ", or nec(x, no_effect = TRUE) to label it by type",
       ".", call. = FALSE)
}

#' The no-effect table of a bayesnecgroupfit
#'
#' A level whose single equation has no \code{nec} parameter returns \code{NA}
#' and one message names those levels, as for a
#' \code{\link{bayesnecjointfit}}. Pooling refuses such a level, and so does a
#' fit in which every level lacks one.
#'
#' @noRd
#' @method nec bayesnecgroupfit
#' @importFrom brms ndraws
#' @export
nec.bayesnecgroupfit <- function(object, ...) {
  old <- warn_forwarded_xform(object, nec, list(...))
  if (!is.null(old)) on.exit(options(old), add = TRUE)
  # Check here, so that the error names this class rather than a level's.
  check_no_effect_arg(list(...), object)
  lacking <- vapply(object$fits, level_lacks_nec, logical(1))
  models <- vapply(object$fits, group_model_label, character(1))
  if (all(lacking)) {
    refuse_every_level_lacks_nec(object$levels, models)
  }
  dots <- list(...)
  if (any(lacking)) {
    if (!is.null(dots$pool) && !identical(dots$pool, "none")) {
      stop("Pooling NEC values needs a nec parameter at every level, and ",
           level_model_list(object$levels[lacking], models[lacking]),
           if (sum(lacking) > 1) " have" else " has",
           " none. Use nsec() to pool the NSEC.", call. = FALSE)
    }
    check_prob_vals(dots$prob_vals)
    message_levels_lack_nec(object$levels[lacking], models[lacking])
  }
  prob_vals <- if (is.null(dots$prob_vals)) c(0.5, 0.025, 0.975) else
    dots$prob_vals
  per_level <- function(f, ...) {
    if (!level_lacks_nec(f)) {
      return(nec(f, ...))
    }
    # NA per draw, not NULL or zeros: zeros would read as an estimate at the
    # origin.
    if (isTRUE(list(...)$posterior)) {
      return(rep(NA_real_, ndraws(f$fit)))
    }
    na_row <- stats::quantile(NA_real_, probs = prob_vals, na.rm = TRUE)
    names(na_row) <- clean_names(na_row)
    na_row
  }
  once_stale_ne_warning(
    object,
    group_estimate_table(object, "nec", per_level, ...)
  )
}

#' @noRd
#' @method ecx bayesnecgroupfit
#' @export
ecx.bayesnecgroupfit <- function(object, ...) {
  old <- warn_forwarded_xform(object, ecx, list(...))
  if (!is.null(old)) on.exit(options(old), add = TRUE)
  group_estimate_table(object, "ecx", function(f, ...) ecx(f, ...), ...)
}

#' @noRd
#' @method nsec bayesnecgroupfit
#' @export
nsec.bayesnecgroupfit <- function(object, ...) {
  check_nsec_no_type(list(...))
  old <- warn_forwarded_xform(object, nsec, list(...))
  if (!is.null(old)) on.exit(options(old), add = TRUE)
  group_estimate_table(object, "nsec", function(f, ...) nsec(f, ...), ...)
}

#' @noRd
#' @method ecnsec bayesnecgroupfit
#' @export
ecnsec.bayesnecgroupfit <- function(object, ...) {
  check_ecnsec_dots(list(...), forwarded = TRUE)
  group_estimate_table(object, "ecnsec", function(f, ...) {
    out <- ecnsec(f, ...)
    if (!isTRUE(list(...)$posterior)) names(out) <- clean_names(out)
    out
  }, ...)
}

#' @noRd
#' @method epx bayesnecgroupfit
#' @export
epx.bayesnecgroupfit <- function(object, x, ...) {
  dots <- epx_wrapper_dots(list(...))
  chk::chk_number(x)
  if (!is.finite(x)) stop("x must be finite.", call. = FALSE)
  fun <- function(f, ...) {
    out <- epx(f, ...)
    if (!isTRUE(list(...)$posterior)) names(out) <- clean_names(out)
    out
  }
  do.call(group_estimate_table,
          c(list(object = object, what = "epx", fun = fun, x = x), dots))
}

#' @noRd
#' @method summary bayesnecgroupfit
#' @export
summary.bayesnecgroupfit <- function(object, ...) {
  xform <- summary_ecx_xform(list(...))
  x_scale <- summary_ecx_x_scale(list(...))
  resolved <- resolve_estimator_xform(object, xform, x_scale)
  if (!is.null(attr(resolved, "bayesnec_recorded_xform"))) {
    old <- options(bayesnec.recorded_xform_warned = TRUE)
    on.exit(options(old), add = TRUE)
  }
  once_stale_ne_warning(object, group_lapply_labelled(object, summary, ...))
}

#' @noRd
#' @method plot bayesnecgroupfit
#' @importFrom graphics par title
#' @export
plot.bayesnecgroupfit <- function(x, ...) {
  old_options <- warn_forwarded_xform(x, plot.bayesnecfit, list(...))
  if (!is.null(old_options)) on.exit(options(old_options), add = TRUE)
  n <- length(x$levels)
  old <- par(mfrow = c(ceiling(n / 2), min(2, n)))
  on.exit(par(old), add = TRUE)
  # Let through only the first all_models deprecation warning. Each level maps
  # the argument itself, because the levels' equation sets can differ.
  deprecation_seen <- FALSE
  dots <- list(...)
  once_stale_ne_warning(x, for (i in seq_along(x$levels)) {
    with_level_error(x$levels[i], with_level_label(x$levels[i],
      withCallingHandlers(
        {
          fit <- x$fits[[i]]
          level_dots <- dots
          if (inherits(fit, "bayesnecfit") &&
              !inherits(fit, "bayesmanecfit") &&
              any(c("model", "average", "all_models") %in% names(dots))) {
            resolve_model_average(
              list(success_models = fit$model), dots[["model"]],
              if ("average" %in% names(dots)) dots$average else TRUE,
              dots[["all_models"]],
              new_supplied = any(c("model", "average") %in% names(dots))
            )
            level_dots[c("model", "average", "all_models")] <- NULL
          }
          do.call(plot, c(list(fit), level_dots))
        },
        bayesnec_all_models_deprecated = function(w) {
          if (deprecation_seen) {
            invokeRestart("muffleWarning")
          }
          deprecation_seen <<- TRUE
        }
      )
    ))
    title(main = paste0(x$group_var, " = ", x$levels[i]))
  })
  invisible(x)
}

#' Amends the fit of every level of a bayesnecgroupfit
#'
#' Each level is a complete fit, so \code{\link{amend}} is applied to each in
#' turn with the same arguments. An error, and each message and warning, names
#' the level that raised it.
#'
#' @inheritParams amend
#' @param object An object of class \code{\link{bayesnecgroupfit}}.
#'
#' @return An object of class \code{\link{bayesnecgroupfit}}.
#'
#' @noRd
#' @method amend bayesnecgroupfit
#' @export
amend.bayesnecgroupfit <- function(object, drop, add, loo_controls,
                                   x_range = NULL, resolution = NULL,
                                   sig_val = NULL, priors, prior_type = NULL,
                                   asymptote_observed = NULL, timeout = Inf,
                                   predictor_scale = NULL) {
  args <- list(x_range = x_range, resolution = resolution, sig_val = sig_val,
               prior_type = prior_type,
               asymptote_observed = asymptote_observed,
               predictor_scale = predictor_scale, timeout = timeout)
  if (!missing(drop)) args$drop <- drop
  if (!missing(add)) args$add <- add
  if (!missing(loo_controls)) args$loo_controls <- loo_controls
  if (!missing(priors)) {
    if (prior_list_by_level(priors, object$levels)) {
      stop("For a grouped fit, amend() takes `priors` as one brmsprior",
           " or a list named by equation for all levels.", call. = FALSE)
    }
    args$priors <- priors
  }
  for (i in seq_along(object$fits)) {
    object$fits[[i]] <- tryCatch(
      with_level_label(object$levels[i],
                       do.call(amend, c(list(object$fits[[i]]), args))),
      error = function(e) {
        stop("Could not amend level ", object$levels[i], ": ",
             conditionMessage(e), call. = FALSE)
      }
    )
  }
  object
}
