#' Class \code{bayesnecjointfit} of one model fitted across the levels of a
#' factor
#'
#' Returned by \code{\link{bnec_joint}} applied to a
#' \code{\link{bayesnecgroupfit}}. Each level is fitted the equation its own
#' weights favour, with every curve parameter taking a separate value per level
#' of the grouping factor within a single posterior.
#'
#' @name bayesnecjointfit-class
#' @aliases bayesnecjointfit bayesnecjointfit-class
#' @docType class
#'
#' @details The object holds the fit and the level structure and nothing
#' derived from a prediction grid. A level term is a population-level term, so
#' \code{re_formula = NA} does not drop it and the prediction grid has to name
#' a level: \code{\link{bnec_newdata}} on a joint refit returns
#' \code{resolution} rows for each level rather than \code{resolution} rows,
#' with the level varying slowest.
#'
#' \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{nec}} and
#' \code{\link{ecnsec}} therefore return a
#' \code{\link[base]{data.frame}} with one row per level, named in a
#' \code{level} column, rather than the named vector of three they return for a
#' \code{\link{bayesnecfit}}. For \code{\link{ecx}}, \code{\link{nsec}} and
#' \code{\link{ecnsec}} that is the same table a \code{\link{bayesnecgroupfit}}
#' returns, so the two routes can be read against each other.
#' \code{\link{ecnsec}} returns, at each level, the percent effect at the
#' \code{nsec} supplied, which is one value for every level, read off that
#' level's own curve as \code{\link{ecnsec}} reads it off a single fit.
#' Its columns are named as those of the \code{\link{ecx}} table ---
#' \code{Q50}, \code{Q2.5} and \code{Q97.5} under the default
#' \code{prob_vals} --- where \code{\link{ecnsec}} on a single fit keeps the
#' names \code{\link[stats]{quantile}} gives. Its \code{bound_} columns are
#' empty, because \code{\link{ecnsec}} records no censoring.
#' \code{\link{exceedance}} returns one row per level, preceded by a
#' \code{level} column, as it does for a \code{\link{bayesnecgroupfit}}.
#' \code{autoplot()} draws one panel per level and
#' \code{\link{ggbnec_data}} names the level in a \code{panel} column, again
#' matching the grouped fit.
#'
#' \code{\link{nec}} adds two columns, because a composed refit fits one
#' equation per level and only some equations estimate a \code{nec} parameter:
#' \code{model} names the equation fitted at that level and \code{ne_type} the
#' type of the estimate reported there. By default the estimate is the sampled
#' \code{nec} parameter for a monotone threshold equation, the curve-read NSEC
#' for a hormesis threshold equation and \code{NA} for a smooth equation;
#' \code{nec(x, no_effect = TRUE)} also returns the NSEC of a smooth equation.
#' One equation per level
#' is what makes that label possible: the model-averaged estimate of a
#' \code{\link{bayesmanecfit}} mixes NEC and NSEC draws in proportion to the
#' model weights and so has no single type to report.
#'
#' Each level is estimated on its own grid, one level at a time, rather than
#' from one prediction spanning them all. A control posterior, an ECx crossing
#' and an NSEC search each read a single monotone curve, and a grid holding
#' every level concatenated is not one: the crossing search would find the
#' first level's crossing and report it for the fit.
#'
#' The coefficient one level holds on one parameter is named
#' \code{b_<parameter>_<group_var><level>} in the draws --- \code{b_top_sitea}
#' for level \code{"a"} of a grouping variable named \code{site} --- where
#' every level was fitted the same equation. The level part is the label as
#' \pkg{brms} renames it, which drops a space and spells out some punctuation,
#' so level \code{"Site A"} is \code{b_top_siteSiteA}. Where the levels were
#' fitted different equations, each level's parameters are \pkg{brms}
#' non-linear parameters in their own right and the
#' name is \code{b_<parameter><level tag>_Intercept}, the tag being the level
#' name reduced to letters and digits followed by \code{Lv} and its rank in the
#' sorted level set. \code{print()} reports the tags.
#'
#' @section Methods:
#'
#' A joint refit has the methods of a \code{\link{bayesnecfit}}. A method
#' that returns one result per fit returns one per level here, and a method
#' that describes the sampler or the data describes the one
#' \code{\link[brms]{brmsfit}} fitted to every level.
#'
#' \itemize{
#'   \item \code{summary()} gives the equations, the \pkg{brms} summary and
#'   the divergent transitions of the fit. It then gives one row per level for
#'   the no-effect estimate, labelled NEC or NSEC as
#'   \code{nec(x, no_effect = TRUE)} labels it, for each ECx asked for with
#'   \code{ecx = TRUE}, and for the Bayesian R-squared of that level's rows.
#'   The estimate rows are the tables \code{\link{nec}} and \code{\link{ecx}}
#'   return. \code{print()} on the summary warns where a level fails
#'   \code{rhat_cutoff}, or where the divergent transitions of the fit are a
#'   larger proportion of its retained draws than \code{divergence_cutoff},
#'   0.00125 (0.125%) by default as in \code{\link{check_sampling}}.
#'   \item \code{plot()} draws one base-graphics panel per level, as it draws
#'   a \code{\link{bayesnecfit}}.
#'   \item \code{fitted()}, \code{predict()}, \code{posterior_epred()} and
#'   \code{posterior_predict()} predict the fitted rows of every level, as
#'   they do for a \code{\link{bayesnecfit}}. A \code{newdata} must name the
#'   level of each row in the grouping column, as the grid
#'   \code{\link{bnec_newdata}} returns does. Where the levels were fitted
#'   different equations, the indicator columns the model reads are added
#'   from that column.
#'   \item \code{pp_check()} returns a named list of one check per level,
#'   each made against that level's own rows.
#'   \item \code{\link{rhat}} returns one element per level, with the Rhat
#'   of that level's coefficients and of the parameters the levels share,
#'   such as \code{lp__}, with the verdict against \code{rhat_cutoff}.
#'   \item \code{\link{check_chains}} and \code{\link{check_priors}} draw one
#'   page per level, and a last page for any population-level parameter the
#'   levels share. \code{\link{check_priors}} also returns the plots
#'   invisibly, as a named list.
#'   \item \code{\link{check_sampling}} returns one row per level, and
#'   \code{\link{screen_models}} returns the refit unchanged where every level
#'   passes and stops where any fails, since no level can be dropped.
#'   \code{\link{dispersion}} returns one statistic per level, and
#'   \code{\link{group_level_sd}} the group-level standard deviations of the
#'   fit.
#'   \item \code{\link{check_fit}} returns the \code{checkfit_group} object a
#'   \code{\link{bayesnecgroupfit}} returns, with one table per level, all
#'   read from one simulation. An explicit \code{group} has one value per
#'   fitted row.
#'   \item \code{\link{curve_params}} returns one table with a leading
#'   \code{level} column, as for a \code{\link{bayesnecgroupfit}}, or with
#'   \code{summary = FALSE} a named list of draws per level. \code{wi} is 1,
#'   because each level is fitted a single equation.
#'   \item \code{formula()} returns a named list of one
#'   \code{\link{bayesnecformula}} per level, naming the equation fitted
#'   there. \code{model.frame()} returns the fitted rows in one data frame
#'   with a leading \code{level} column, as for a
#'   \code{\link{bayesnecgroupfit}}.
#'   The \pkg{brms} formula and data of the whole fit are those of the
#'   \code{\link[brms]{brmsfit}} that \code{\link{pull_brmsfit}} returns.
#'   \item \code{\link{get_priors}} returns the priors the fit used.
#'   \item \code{\link{pull_best}} returns the fit unchanged, since each
#'   level already has one equation. \code{\link{failed_models}} returns an
#'   empty record, since a joint refit that fails stops with an error.
#'   \item \code{update()} refits the same model with other \pkg{brms}
#'   arguments, such as \code{iter} or \code{control}, or to
#'   \code{newdata}, which must hold rows at every level. The family, the
#'   formula and the arguments that build the default priors are kept; to
#'   change them, refit with \code{\link{bnec_joint}}.
#'   \item \code{\link{ecx}}, \code{\link{nsec}}, \code{\link{nec}},
#'   \code{\link{ecnsec}}, \code{\link{exceedance}},
#'   \code{\link{compare_posterior}}, \code{\link{bnec_newdata}},
#'   \code{\link{ggbnec_data}} and \code{autoplot()} are described under
#'   Details.
#' }
#'
#' \code{\link{amend}}, \code{\link{pull_out}}, \code{c()} and \code{+}
#' stop with a message. Each level of a joint refit has one equation, and the
#' refit is not a model set, so it has no equation to add or drop, no level
#' can be taken out of it without refitting, and it cannot join a set of fits
#' to the same data. To change the equations, amend the
#' \code{\link{bnec_group}} fit and refit it, or fit one equation at every
#' level by naming it in \code{crf()} of the formula given to
#' \code{\link{bnec_joint}}.
#'
#' @slot fit The \code{\link[brms]{brmsfit}}.
#' @slot model The equation fitted at every level, or \code{NA} where the
#' levels favoured different equations.
#' @slot models A named \code{\link[base]{character}} vector, the equation
#' fitted at each level.
#' @slot level_spec The level structure the fit was built from: the level
#' tags, indicator columns and mask values where the equations differ, and the
#' grouping variable and levels either way.
#' @slot level_weights The weight the equation fitted at each level holds at
#' that level, from the grouped fit. A level's own weights sum to one, so this
#' is the share of that level's evidence behind the equation used there.
#' @slot bayesnecformula The \code{\link{bayesnecformula}} the fit was built
#' from, carrying the equation of the first level.
#' @slot init The initial values the fit was given.
#' @slot group_var The name of the grouping column.
#' @slot levels The factor levels, in the order their coefficients are in.
#' @slot disp_by_level Whether the family's dispersion parameter was also
#' given a value per level.
#' @slot data The \code{\link[base]{data.frame}} fitted, all levels.
#' @slot family The family, carried over from the grouped fit.
#' @slot model_weights The summed model weight of every equation across the
#' levels of the grouped fit, in decreasing order.
#' @slot model_weight_share The share of the summed weight the forced equation
#' holds, between 0 and 1, where \code{crf()} named one equation. \code{NA}
#' where each level was fitted the equation its own weights favour, because no
#' equation was imposed on the set for such a share to describe, and \code{NA}
#' where \code{crf()} named an equation no level fitted.
#'
#' @seealso \code{\link{bnec_joint}}, \code{\link{bnec_group}},
#' \code{\link{bayesnecgroupfit}}
NULL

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
  cat("  dispersion        :",
      if (isTRUE(x$disp_by_level)) "per level" else "shared", "\n")
  if (!is.na(x$model_weight_share)) {
    cat("  summed weight     :", signif(x$model_weight_share, 3),
        "of the available weight across levels\n")
  }
  cat("  weight at level   :",
      paste0(x$levels, " ", signif(unname(x$level_weights), 3),
             collapse = ", "), "\n")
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
