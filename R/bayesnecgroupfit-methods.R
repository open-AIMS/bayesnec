#' Select and apply a method to grouped level fits
#'
#' @param object A \code{bayesnecgroupfit}.
#' @param level One fitted level, or \code{NULL} for every level.
#' @param fun A function of a level fit and its level name.
#' @return One method result for a selected level, or a named list by level.
#' @noRd
group_method <- function(object, level, fun) {
  levels <- object$levels
  if (!identical(levels, names(object$fits))) {
    stop("The levels of this bayesnecgroupfit do not match its fits.",
         call. = FALSE)
  }
  if (!is.null(level)) {
    if (!is.character(level) || length(level) != 1L || is.na(level) ||
        !level %in% levels) {
      stop("The level of a bayesnecgroupfit must name one of ",
           paste(levels, collapse = ", "), ".", call. = FALSE)
    }
    return(group_method_one(object, level, fun))
  }
  out <- lapply(levels, function(lev) group_method_one(object, lev, fun))
  names(out) <- levels
  out
}

#' @noRd
group_method_one <- function(object, level, fun) {
  with_level_error(level,
                   with_level_label(level, fun(object$fits[[level]], level)))
}

#' Bind level tables with matching columns and classes
#'
#' @param tables A named list of data frames.
#' @return A data frame with a leading level column when schemas match;
#' otherwise \code{tables} unchanged.
#' @noRd
group_method_table <- function(tables) {
  if (!all(vapply(tables, is.data.frame, logical(1)))) return(tables)
  columns <- lapply(tables, names)
  if (!all(vapply(columns, identical, logical(1), columns[[1]]))) {
    return(tables)
  }
  schema <- lapply(tables, function(tab) {
    vapply(tab, function(column) paste(class(column), collapse = "/"),
           character(1))
  })
  if (!all(vapply(schema, identical, logical(1), schema[[1]]))) {
    return(tables)
  }
  out <- do.call(rbind, Map(function(tab, lev) {
    cbind(data.frame(level = rep(lev, nrow(tab)),
                     stringsAsFactors = FALSE), tab)
  }, tables, names(tables)))
  rownames(out) <- NULL
  out
}

#' Call a model-specific method on one level fit
#'
#' @param fit A \code{bayesnecfit} or \code{bayesmanecfit}.
#' @param model One equation, or \code{NULL} for every equation of a set.
#' @param fun The method to call.
#' @param ... Other method arguments.
#' @return One result for a single fit or named model, or a named list
#' of results by equation for a model set without \code{model}.
#' @noRd
group_model_method <- function(fit, model, fun, ...) {
  if (!is.null(model) &&
      (!is.character(model) || length(model) != 1L || is.na(model))) {
    stop("model must name one equation.", call. = FALSE)
  }
  if (inherits(fit, "bayesmanecfit")) {
    models <- names(fit$mod_fits)
    if (!is.null(model) && !model %in% models) {
      stop("The model must name one of ", paste(models, collapse = ", "),
           ".", call. = FALSE)
    }
    if (is.null(model)) {
      out <- lapply(models, function(m) fun(fit, model = m, ...))
      names(out) <- models
      return(out)
    }
    return(fun(fit, model = model, ...))
  }
  if (!is.null(model) && !identical(model, fit$model)) {
    stop("This bayesnecfit holds ", fit$model, ", not ", model, ".",
         call. = FALSE)
  }
  fun(fit, ...)
}

#' Match new data to one grouped level
#'
#' @param newdata A data frame or \code{NULL}.
#' @param level The selected level.
#' @param levels All fitted levels.
#' @return The rows for \code{level}, without the added level column, or
#' \code{newdata} unchanged when it has no level column.
#' @noRd
group_prediction_data <- function(newdata, level, levels) {
  if (is.null(newdata) || !is.data.frame(newdata) ||
      !"level" %in% names(newdata)) {
    return(newdata)
  }
  selected <- as.character(newdata$level)
  if (anyNA(selected) || any(!selected %in% levels)) {
    stop("The level column of newdata must name fitted levels: ",
         paste(levels, collapse = ", "), ".", call. = FALSE)
  }
  rows <- which(selected == level)
  if (!length(rows)) {
    stop("newdata has no row for level ", level, ".", call. = FALSE)
  }
  out <- newdata[rows, setdiff(names(newdata), "level"), drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Prediction grids for a grouped fit
#'
#' Builds the predictor grid of each level of a \code{\link{bayesnecgroupfit}}
#' with \code{\link{bnec_newdata}}.
#'
#' @param x A \code{\link{bayesnecgroupfit}}.
#' @param resolution The number of grid rows for each level.
#' @param x_range An optional range of predictor values, applied to every
#' level, as in \code{\link{bnec_newdata}}.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @param ... Unused; any argument is refused.
#' @return For one level, a data frame. For every level, a data frame with a
#' leading \code{level} column where the levels' grids have the same columns
#' and column classes, and otherwise a named list of data frames.
#' @method bnec_newdata bayesnecgroupfit
#' @export
bnec_newdata.bayesnecgroupfit <- function(x, resolution = 100, x_range = NA,
                                          level = NULL, ...) {
  check_unused_dots(list(...), "bnec_newdata")
  out <- group_method(x, level, function(fit, lev) {
    bnec_newdata(fit, resolution = resolution, x_range = x_range)
  })
  if (is.null(level)) group_method_table(out) else out
}

#' Fitted values at each level of a grouped fit
#'
#' Calls \code{fitted()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param newdata An optional data frame of predictor values. Where it has a
#' column \code{level}, each level is predicted at the rows that name it; every
#' row must name a fitted level, and every level predicted must have a row.
#' Without that column, every level is predicted at all rows.
#' @param ... Passed to the \code{fitted()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, a matrix; for every level, a named list of
#' matrices.
#' @method fitted bayesnecgroupfit
#' @importFrom stats fitted
#' @export
fitted.bayesnecgroupfit <- function(object, newdata = NULL, ...,
                                   level = NULL) {
  group_method(object, level, function(fit, lev) {
    fitted(fit, newdata = group_prediction_data(newdata, lev, object$levels),
           ...)
  })
}

#' Predictions at each level of a grouped fit
#'
#' Calls \code{predict()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}. The arguments \code{model} and
#' \code{average} (see \code{\link{predict}}) apply to a level fitted with a
#' model set; at a level fitted with one equation they are checked and then
#' not passed on.
#'
#' @inheritParams fitted.bayesnecgroupfit
#' @param ... Passed to the \code{predict()} method of each level's fit.
#' @return For one level, what \code{predict()} returns for its fit: a
#' matrix, or a list named by equation where \code{average} is \code{FALSE}
#' or \code{"add"} at a level fitted with a model set. For every level, a
#' named list of those results.
#' @method predict bayesnecgroupfit
#' @importFrom stats predict
#' @export
predict.bayesnecgroupfit <- function(object, newdata = NULL, ...,
                                    level = NULL) {
  dots <- list(...)
  group_method(object, level, function(fit, lev) {
    level_dots <- dots
    if (inherits(fit, "bayesnecfit") &&
        !inherits(fit, "bayesmanecfit") &&
        any(c("model", "average") %in% names(dots))) {
      resolve_model_average(
        list(success_models = fit$model), dots[["model"]],
        if ("average" %in% names(dots)) dots$average else TRUE
      )
      level_dots[c("model", "average")] <- NULL
    }
    do.call(predict, c(list(object = fit,
                            newdata = group_prediction_data(
                              newdata, lev, object$levels)), level_dots))
  })
}

#' Posterior draws of the expected response at each level of a grouped fit
#'
#' Calls \code{posterior_epred()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @inheritParams fitted.bayesnecgroupfit
#' @param ... Passed to the \code{posterior_epred()} method of each level's
#' fit.
#' @return For one level, a draws-by-observation matrix; for every level, a
#' named list of such matrices.
#' @method posterior_epred bayesnecgroupfit
#' @importFrom brms posterior_epred
#' @export
posterior_epred.bayesnecgroupfit <- function(object, newdata = NULL, ...,
                                             level = NULL) {
  group_method(object, level, function(fit, lev) {
    posterior_epred(fit,
                    newdata = group_prediction_data(newdata, lev,
                                                    object$levels), ...)
  })
}

#' Posterior predictive draws at each level of a grouped fit
#'
#' Calls \code{posterior_predict()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @inheritParams fitted.bayesnecgroupfit
#' @param ... Passed to the \code{posterior_predict()} method of each level's
#' fit.
#' @return For one level, a draws-by-observation matrix; for every level, a
#' named list of such matrices.
#' @method posterior_predict bayesnecgroupfit
#' @importFrom brms posterior_predict
#' @export
posterior_predict.bayesnecgroupfit <- function(object, newdata = NULL, ...,
                                               level = NULL) {
  group_method(object, level, function(fit, lev) {
    posterior_predict(fit,
                      newdata = group_prediction_data(newdata, lev,
                                                      object$levels), ...)
  })
}

#' Posterior predictive checks at each level of a grouped fit
#'
#' Calls \code{\link{pp_check}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param ... Passed to the \code{pp_check()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, a plot, or a named list of plots for a model set;
#' for every level, a named list of those results.
#' @method pp_check bayesnecgroupfit
#' @importFrom brms pp_check
#' @export
pp_check.bayesnecgroupfit <- function(object, ..., level = NULL) {
  group_method(object, level, function(fit, lev) pp_check(fit, ...))
}

#' Rhat diagnostics at each level of a grouped fit
#'
#' Calls \code{\link{rhat}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param x A \code{\link{bayesnecgroupfit}}.
#' @param ... Passed to the \code{rhat()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, the list \code{rhat()} returns for its fit; for
#' every level, a named list of those lists.
#' @method rhat bayesnecgroupfit
#' @importFrom brms rhat
#' @export
rhat.bayesnecgroupfit <- function(x, ..., level = NULL) {
  group_method(x, level, function(fit, lev) rhat(fit, ...))
}

#' Chain plots at each level of a grouped fit
#'
#' Calls \code{\link{check_chains}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @inheritParams rhat.bayesnecgroupfit
#' @param filename An optional name for the PDF file written for a level
#' fitted with a model set. For one level the file is
#' \code{<filename>.pdf}; where every level is plotted, each level's file is
#' \code{<filename>-<level>.pdf}.
#' @param ... Passed to the \code{check_chains()} method of each level's fit.
#' @return Invisibly, for one level, the result of \code{check_chains()} on
#' its fit; for every level, a named list of those results.
#' @method check_chains bayesnecgroupfit
#' @export
check_chains.bayesnecgroupfit <- function(x, filename = NA, ..., level = NULL) {
  invisible(group_method(x, level, function(fit, lev) {
    file <- plot_filename(filename, if (is.null(level)) lev)
    check_chains(fit, filename = file, ...)
  }))
}

#' Prior and posterior plots at each level of a grouped fit
#'
#' Calls \code{\link{check_priors}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param filename An optional name for the PDF file written for a level
#' fitted with a model set. Where every level is plotted, \code{"-"} and the
#' level's name are appended to it for each level.
#' @param ask Whether to prompt between pages.
#' @param ... Unused; any argument is refused.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, a plot, or a named list of plots for a model set;
#' for every level, a named list of those results.
#' @method check_priors bayesnecgroupfit
#' @export
check_priors.bayesnecgroupfit <- function(object, filename = NA, ask = TRUE,
                                         ..., level = NULL) {
  if (...length() > 0) {
    stop("check_priors() on a bayesnecgroupfit uses only filename, ask and",
         " level.", call. = FALSE)
  }
  group_method(object, level, function(fit, lev) {
    file <- plot_filename(filename, if (is.null(level)) lev)
    check_priors(fit, filename = file, ask = ask)
  })
}

#' The brmsfit objects of each level of a grouped fit
#'
#' Calls \code{\link{pull_brmsfit}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param model The name of one equation, or \code{NULL} (the default) for
#' every equation of a level fitted with a model set. Each level must include
#' the equation named.
#' @param ... Passed to the \code{pull_brmsfit()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, a \code{brmsfit}, or a named list of them by
#' equation; for every level, a named list of those results.
#' @method pull_brmsfit bayesnecgroupfit
#' @export
pull_brmsfit.bayesnecgroupfit <- function(object, model = NULL, ...,
                                         level = NULL) {
  group_method(object, level, function(fit, lev) {
    group_model_method(fit, model, pull_brmsfit, ...)
  })
}

#' Priors used at each level of a grouped fit
#'
#' Calls \code{\link{get_priors}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param ... Unused; any argument is refused.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @return For one level, a prior object, or a named list of them by
#' equation. With \code{level = NULL}, a list named by level that
#' \code{\link{bnec}} accepts as \code{prior} with \code{factorise = TRUE}.
#' If only one equation in a set fitted successfully, the entry for
#' that level keeps the equation name.
#' @method get_priors bayesnecgroupfit
#' @export
get_priors.bayesnecgroupfit <- function(object, ..., level = NULL) {
  refuse_fit_dots(...)
  group_method(object, level, function(fit, lev) {
    priors <- get_priors(fit)
    if (is.null(level) && inherits(fit, "bayesnecfit")) {
      # On retry, an unnamed prior would apply to the other equations too.
      record <- bnec_record(fit)
      if (length(record$requested) > 1L || length(record$attempted) > 1L) {
        return(stats::setNames(list(priors), fit$model))
      }
    }
    priors
  })
}

#' The highest-weighted equation at each level of a grouped fit
#'
#' Calls \code{\link{pull_best}} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @inheritParams get_priors.bayesnecgroupfit
#' @return For one level, a \code{\link{bayesnecfit}}; for every level, a
#' named list of them.
#' @method pull_best bayesnecgroupfit
#' @export
pull_best.bayesnecgroupfit <- function(object, ..., level = NULL) {
  if (...length() > 0) {
    stop("pull_best() on a bayesnecgroupfit uses only level.",
         call. = FALSE)
  }
  group_method(object, level, function(fit, lev) pull_best(fit))
}

#' Formulas fitted at each level of a grouped fit
#'
#' Calls \code{formula()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param x A \code{\link{bayesnecgroupfit}}.
#' @param ... Passed to the \code{formula()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @param model The name of one equation, or \code{NULL} (the default) for
#' every equation of a level fitted with a model set. Each level must include
#' the equation named.
#' @return For one level, a \code{\link{bayesnecformula}}, or a named list of
#' them by equation; for every level, a named list of those results.
#' @method formula bayesnecgroupfit
#' @export
formula.bayesnecgroupfit <- function(x, ..., level = NULL, model = NULL) {
  group_method(x, level, function(fit, lev) {
    group_model_method(fit, model, stats::formula, ...)
  })
}

#' Model frames at each level of a grouped fit
#'
#' Calls \code{model.frame()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}.
#'
#' @param formula A \code{\link{bayesnecgroupfit}}.
#' @param ... Passed to the \code{model.frame()} method of each level's fit.
#' @param level The name of one level, or \code{NULL} (the default) for
#' every level.
#' @param model The name of one equation, or \code{NULL} (the default) for
#' every equation of a level fitted with a model set. Each level must include
#' the equation named.
#' @return For one level, a data frame, or a named list of them by equation.
#' For every level, a data frame with a leading \code{level} column where the
#' levels' frames have the same columns and column classes, and otherwise a
#' named list by level.
#' @method model.frame bayesnecgroupfit
#' @importFrom stats model.frame
#' @export
model.frame.bayesnecgroupfit <- function(formula, ..., level = NULL,
                                         model = NULL) {
  out <- group_method(formula, level, function(fit, lev) {
    group_model_method(fit, model, stats::model.frame, ...)
  })
  if (is.null(level)) group_method_table(out) else out
}

#' Refit every level of a grouped fit
#'
#' Calls \code{update()} on the fit of each level of a
#' \code{\link{bayesnecgroupfit}}. Every level is refitted; to refit one
#' level, call \code{update()} on its element of \code{fits}. The per-level
#' seeds of the original call are not stored on the result.
#'
#' @param object A \code{\link{bayesnecgroupfit}}.
#' @param newdata Optional new data. It must contain the grouping column, with
#' every fitted level and no other level.
#' @param recompile Passed to the \code{update()} method of each level's fit.
#' @param ... Further arguments passed to the \code{update()} method of each
#' level's fit. Supply one \code{\link[brms]{brmsprior}} to update the
#' specified coefficients at all levels. Each level keeps its priors
#' for the other coefficients. To supply a list named by level, use
#' \code{\link{bnec}} with \code{factorise = TRUE}. \code{level} is refused.
#' @return A \code{\link{bayesnecgroupfit}} with every level refitted.
#' @method update bayesnecgroupfit
#' @importFrom stats update
#' @export
update.bayesnecgroupfit <- function(object, newdata = NULL,
                                    recompile = NULL, ...) {
  if ("level" %in% ...names()) {
    stop("update() on a bayesnecgroupfit refits every level. To refit one",
         " level, call update() on its fit in the fits list.", call. = FALSE)
  }
  if ("prior" %in% ...names()) {
    prior <- list(...)[["prior"]]
    if (!is.null(prior) && !inherits(prior, "brmsprior")) {
      stop("For a grouped fit, update() takes one brmsprior for all levels.",
           " Use bnec(..., factorise = TRUE) for a list named by level.",
           call. = FALSE)
    }
  }
  group_method(object, NULL, function(fit, lev) NULL)
  if (!is.null(newdata)) {
    if (!is.data.frame(newdata) || !object$group_var %in% names(newdata)) {
      stop("newdata for a bayesnecgroupfit must be a data frame with the",
           " grouping column ", object$group_var, ".", call. = FALSE)
    }
    observed <- as.character(newdata[[object$group_var]])
    if (anyNA(observed) || !setequal(unique(observed), object$levels)) {
      stop("newdata for a bayesnecgroupfit must contain every fitted level",
           " of ", object$group_var, " and no other level: ",
           paste(object$levels, collapse = ", "), ".", call. = FALSE)
    }
  }
  fits <- group_method(object, NULL, function(fit, lev) {
    rows <- if (is.null(newdata)) NULL else
      newdata[as.character(newdata[[object$group_var]]) == lev, ,
              drop = FALSE]
    update(fit, newdata = rows, recompile = recompile, ...)
  })
  out <- object
  out$fits <- fits
  if (!is.null(newdata)) {
    out$data <- newdata
    out$n <- as.integer(table(factor(as.character(newdata[[object$group_var]]),
                                     levels = object$levels)))
  }
  first <- fits[[1]]
  out$family <- if (inherits(first, "bayesmanecfit")) {
    first$mod_fits[[1]]$fit$family
  } else {
    first$fit$family
  }
  methods <- Filter(Negate(is.null), lapply(fits, fit_weights_method))
  if (length(methods)) out$weights_method <- methods[[1]]
  out$level_seeds <- NULL
  out
}

#' Check that grouped fits describe the same observations
#'
#' @param objects Grouped fits to combine.
#' @return Invisibly \code{TRUE}, or an error naming the mismatch.
#' @noRd
group_combination_check <- function(objects) {
  ordinary <- vapply(objects, inherits, logical(1), "bayesnecgroupfit")
  if (!all(ordinary)) {
    bad <- class(objects[[which(!ordinary)[1]]])[1]
    stop("A bayesnecgroupfit can combine only with another",
         " bayesnecgroupfit; the other object has class ", bad, ".",
         call. = FALSE)
  }
  first <- objects[[1]]
  for (other in objects[-1]) {
    if (!identical(first$group_var, other$group_var)) {
      stop("Grouped fits use different grouping variables. Fit both with",
           " the same group_var before combining them.", call. = FALSE)
    }
    if (!identical(first$levels, other$levels)) {
      stop("Grouped fits have different levels or level order. Fit both",
           " with the same levels before combining them.", call. = FALSE)
    }
    if (is.null(first$data) || is.null(other$data) ||
        !identical(sort(names(first$data)), sort(names(other$data))) ||
        !identical(first$data[sort(names(first$data))],
                   other$data[sort(names(other$data))])) {
      stop("Grouped fits use different data. Fit both on the same rows",
           " before combining them.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Combine grouped fits level by level
#'
#' Combines the fits of each level of two or more
#' \code{\link{bayesnecgroupfit}} objects with \code{c()} (see
#' \code{\link{c.bnecfit}}). The
#' objects must have the same grouping variable, the same levels in the same
#' order and the same data. The per-level seeds of the original calls are not
#' stored on the result.
#'
#' @param x A \code{\link{bayesnecgroupfit}}.
#' @param ... Further \code{bayesnecgroupfit} objects.
#' @return A \code{\link{bayesnecgroupfit}} whose fit at each level is the
#' \code{\link{bayesmanecfit}} formed from that level's fits.
#' @method c bayesnecgroupfit
#' @export
c.bayesnecgroupfit <- function(x, ...) {
  objects <- c(list(x), list(...))
  group_combination_check(objects)
  if (length(objects) == 1L) return(x)
  out <- x
  out$fits <- lapply(x$levels, function(lev) {
    do.call(c, lapply(objects, function(z) z$fits[[lev]]))
  })
  names(out$fits) <- x$levels
  methods <- Filter(Negate(is.null), lapply(out$fits, fit_weights_method))
  if (length(methods)) out$weights_method <- methods[[1]]
  out$level_seeds <- NULL
  out
}
