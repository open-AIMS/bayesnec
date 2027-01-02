#' Class \code{bayesnecjointfit} of one model fitted across the levels of a
#' factor
#'
#' Returned by \code{\link{bnec}} with \code{by} and
#' \code{factorise = FALSE}, or by \code{\link{refit_joint}} applied to a
#' \code{\link{bayesnecgroupfit}}. Each level has its own curve parameters
#' within one posterior. In a direct fit, the equations are specified in
#' \code{crf()} and \code{init_source}, \code{level_weights} and
#' \code{model_weights} are \code{NULL}. The \code{model_weight_share}
#' is \code{NA}.
#'
#' @name bayesnecjointfit-class
#' @aliases bayesnecjointfit bayesnecjointfit-class
#' @docType class
#'
#' @details The coefficients for the levels are population-level terms, so
#' \code{re_formula = NA} does not remove them, and a prediction grid must
#' name a level in the grouping column. \code{\link{bnec_newdata}} on a joint
#' refit returns \code{resolution} rows for each level, with the level varying
#' slowest. Each level's estimates are calculated from that level's own curve
#' and control, over the concentrations of that level.
#'
#' \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{nec}},
#' \code{\link{ecnsec}} and \code{\link{exceedance}} return a
#' \code{\link[base]{data.frame}} with one row per level, named in a
#' \code{level} column. For \code{\link{ecx}}, \code{\link{nsec}},
#' \code{\link{ecnsec}} and \code{\link{exceedance}} this is the table a
#' \code{\link{bayesnecgroupfit}} returns, so the two can be compared row by
#' row. \code{\link{ecnsec}} returns, for each level, the percent effect at
#' each posterior draw's own NSEC on that level's curve. Its quantile columns
#' are named as those of \code{\link{ecx}}, such as \code{Q50}, \code{Q2.5}
#' and \code{Q97.5}, and its \code{bound_} columns mark a value censored at
#' 100% under \code{type = "range"}. \code{autoplot()} draws one panel per
#' level, and \code{\link{ggbnec_data}} names the level in a \code{panel}
#' column.
#'
#' \code{\link{nec}} adds two columns: \code{model}, the equation fitted at
#' that level, and \code{ne_type}, the type of the estimate. By default the
#' estimate is the sampled \code{nec} parameter for a threshold equation
#' without hormesis (NEC), the NSEC for a hormesis threshold equation, and
#' \code{NA} for a smooth equation; \code{nec(x, no_effect = TRUE)} also
#' returns the NSEC of a smooth equation. Where no level fits a threshold
#' equation, \code{nec()} without \code{no_effect = TRUE} is refused.
#'
#' Where every level was fitted the same equation, the coefficient of a
#' parameter at one level is named \code{b_<parameter>_<group_var><level>} in
#' the draws, for example \code{b_top_sitea} for level \code{"a"} of a
#' grouping variable named \code{site}. The level part is the label as
#' \pkg{brms} renames it, which removes spaces and spells out some
#' punctuation, so level \code{"Site A"} gives \code{b_top_siteSiteA}. Where
#' the levels were fitted different equations, each level's parameters are
#' separate \pkg{brms} non-linear parameters, named
#' \code{b_<parameter><level tag>_Intercept}. The tag is the level name
#' reduced to letters and digits, followed by \code{Lv} and the rank of the
#' level in the sorted level set, as in \code{b_topCuLv1_Intercept}.
#' \code{print()} shows the tags.
#'
#' The methods of a joint refit return every level, and refuse the
#' \code{level} argument that the methods of a
#' \code{\link{bayesnecgroupfit}} take.
#'
#' @section Methods:
#'
#' A joint refit has the methods of a \code{\link{bayesnecfit}}. A method
#' that returns one result per fit returns one per level here, and a method
#' that describes the sampler or the data describes the one
#' \code{\link[brms]{brmsfit}} fitted to every level.
#'
#' \itemize{
#'   \item \code{summary()} prints the equations, the \pkg{brms} summary and
#'   the divergent transitions of the fit, then one row per level for the
#'   no-effect estimate (labelled as by \code{nec(x, no_effect = TRUE)}), for
#'   each ECx requested with \code{ecx = TRUE}, and for the Bayesian R-squared
#'   of that level's rows. \code{print()} on the summary warns where a level
#'   fails \code{rhat_cutoff} (default 1.01), or where the proportion of
#'   divergent transitions exceeds \code{divergence_cutoff} (default
#'   0.00125, as in \code{\link{check_sampling}}).
#'   \item \code{plot()} draws one base-graphics panel per level.
#'   \item \code{fitted()}, \code{predict()}, \code{posterior_epred()} and
#'   \code{posterior_predict()} predict the fitted rows of every level. A
#'   \code{newdata} must name the level of each row in the grouping column,
#'   as the grid from \code{\link{bnec_newdata}} does.
#'   \item \code{\link{residuals}} returns one matrix with a row for each
#'   fitted row of every level.
#'   \item \code{pp_check()} returns a list of one check per level, each
#'   against that level's own rows.
#'   \item \code{\link{rhat}} returns one element per level, with the Rhat
#'   of that level's coefficients and of the parameters the levels share,
#'   such as \code{lp__}.
#'   \item \code{\link{check_chains}} and \code{\link{check_priors}} draw one
#'   page per level, and a last page for any population-level parameter the
#'   levels share. \code{\link{check_priors}} also returns the plots
#'   invisibly, as a named list.
#'   \item \code{\link{check_sampling}} returns one row per level.
#'   \code{\link{screen_models}} returns the refit unchanged where every
#'   level passes, and stops where any level fails, because no level can be
#'   dropped. \code{\link{dispersion}} returns one statistic per level, and
#'   \code{\link{group_level_sd}} the group-level standard deviations of the
#'   fit.
#'   \item \code{\link{check_fit}} returns the \code{checkfit_group} object
#'   a \code{\link{bayesnecgroupfit}} returns, with one table per level, all
#'   from one simulation. A \code{group} supplied to it must have one value
#'   per fitted row.
#'   \item \code{\link{curve_params}} returns one table with a leading
#'   \code{level} column, or with \code{summary = FALSE} a list of draws per
#'   level. \code{wi} is 1, because each level is fitted one equation.
#'   \item \code{formula()} returns a list of one
#'   \code{\link{bayesnecformula}} per level. \code{model.frame()} returns
#'   the fitted rows in one data frame with a leading \code{level} column.
#'   \code{\link{pull_brmsfit}} returns the \code{\link[brms]{brmsfit}} of
#'   the whole fit.
#'   \item \code{\link{get_priors}} returns the priors the fit used.
#'   \item \code{\link{pull_best}} returns the fit unchanged.
#'   \code{\link{failed_models}} returns an empty record, because a joint
#'   refit that fails stops with an error.
#'   \item \code{update()} refits the same model with other \pkg{brms}
#'   arguments, such as \code{iter} or \code{control}, or to
#'   \code{newdata}, which must contain rows at every level. The family, the
#'   formula and the arguments that build the default priors are kept; refit
#'   with \code{\link{bnec}} or \code{\link{refit_joint}} to change them.
#' }
#'
#' \code{\link{amend}}, \code{\link{pull_out}}, \code{c()} and \code{+}
#' stop with a message, because each level of a joint refit has one equation
#' and the fit is not a model set. To change the equations, specify the new
#' choices in \code{crf()} when calling \code{\link{bnec}} or
#' \code{\link{refit_joint}}.
#'
#' @slot fit The \code{\link[brms]{brmsfit}}.
#' @slot model The equation fitted at every level, or \code{NA} where the
#' levels were fitted different equations.
#' @slot models A named \code{\link[base]{character}} vector of the equation
#' fitted at each level.
#' @slot level_spec The level structure the fit was built from: the grouping
#' variable and levels, and, where the equations differ, the level tags and
#' indicator columns.
#' @slot level_weights The model weight of the equation fitted at each level,
#' from the grouped fit. The weights of one level sum to one, so this is the
#' share of that level's model weight given to the equation used there.
#' @slot bayesnecformula The \code{\link{bayesnecformula}} the fit was built
#' from, naming the equation of the first level.
#' @slot init The initial values the fit was given.
#' @slot init_source A record of the initial values taken from the grouped
#' fit: the source draw at each level, the elements mapped and kept, and any
#' values excluded by a bound of the joint model.
#' @slot group_var The name of the grouping column.
#' @slot levels The factor levels, in the order of their coefficients.
#' @slot disp_by_level Whether the family's dispersion parameter was also
#' given a value per level; \code{FALSE} for a family without one.
#' @slot data The \code{\link[base]{data.frame}} fitted, all levels.
#' @slot family The response family of the joint model.
#' @slot x_control The control concentration, or \code{NULL} where none was
#' recorded.
#' @slot model_weights The summed model weight of every equation across the
#' levels of the grouped fit, in decreasing order.
#' @slot model_weight_share Where \code{crf()} named one equation, that
#' equation's share of the summed model weight across the levels, between 0
#' and 1. \code{NA} where each level was fitted the equation its own weights
#' favour, or where \code{crf()} named an equation no level fitted.
#'
#' @seealso \code{\link{refit_joint}}, \code{\link{factorised_levels}},
#' \code{\link{bayesnecgroupfit}}
NULL

#' How the dispersion of a joint fit is described in print() and summary()
#'
#' @param x A \code{\link{bayesnecjointfit}} or its summary, with
#' \code{family} and \code{disp_by_level}.
#'
#' @return \code{"none"} for a family without a dispersion parameter,
#' otherwise \code{"per level"} or \code{"shared"}.
#' @noRd
joint_disp_label <- function(x) {
  if (!is.null(x$family) && !has_disp_par(x$family)) {
    return("none")
  }
  if (isTRUE(x$disp_by_level)) "per level" else "shared"
}

#' @noRd
is_bayesnecjointfit <- function(x) {
  inherits(x, "bayesnecjointfit")
}

#' @noRd
#' @method print bayesnecjointfit
#' @export
print.bayesnecjointfit <- function(x, ...) {
  cat("Object of class bayesnecjointfit\n\n")
  if (length(unique(x$models)) == 1) {
    cat("  equation          :", unname(x$models[[1]]), "\n")
  } else {
    cat("  equations         :",
        paste0(x$levels, " = ", unname(x$models), collapse = ", "), "\n")
  }
  cat("  grouping variable :", x$group_var, "\n")
  cat("  levels            :", paste0(x$levels, collapse = ", "), "\n")
  cat("  family            :", x$family$family,
      paste0("(link = ", x$family$link, ")"), "\n")
  cat("  dispersion        :", joint_disp_label(x), "\n")
  if (!is.na(x$model_weight_share)) {
    cat("  summed weight     :", signif(x$model_weight_share, 3),
        "of the available weight across levels\n")
  }
  if (!is.null(x$level_weights)) {
    cat("  weight at level   :",
        paste0(x$levels, " ", signif(unname(x$level_weights), 3),
               collapse = ", "), "\n")
  }
  cat("  fitted by         :",
      describe_version(bnec_version(x)[1, , drop = FALSE]), "\n")
  if (length(unique(x$models)) == 1) {
    cat("\nEvery curve parameter takes a value per level in one posterior;\n",
        "read them from the draws as b_<parameter>_", x$group_var,
        "<level>.\n", sep = "")
  } else {
    cat("\nEach level has its own equation and its own curve parameters in\n",
        "one posterior; read them from the draws as\n",
        "b_<parameter><level tag>_Intercept, the tags being ",
        paste0(x$levels, " = ", unname(unlist(x$level_spec$tags)),
               collapse = ", "), ".\n", sep = "")
  }
  cat("ecx(), nsec() and nec() return one row per level, and autoplot()\n",
      "draws one panel per level.\n", sep = "")
  invisible(x)
}
