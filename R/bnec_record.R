#' The equations requested, attempted and excluded by bnec()
#'
#' Returns the record, stored on a fitted object, of the equations requested,
#' the equations attempted, the equations excluded with the reason for each,
#' and any substitution made in the response before fitting.
#'
#' @details \code{\link{bnec}} can exclude requested equations before fitting,
#' and can substitute response values that a family cannot represent, such as
#' a zero under \code{Gamma} or \code{Beta} or a one under \code{Beta}. The
#' record keeps both where the console output was not kept, as in a knitted
#' document or a call wrapped in \code{\link[base]{suppressMessages}}.
#'
#' @param x An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}, or a
#' \code{\link{bayesnecjointfit}}. For a joint fit the equations are in
#' level order and each substitution identifies the level affected.
#'
#' @return A \code{\link[base]{list}} with elements \code{requested} and
#' \code{attempted}, both \code{\link[base]{character}} vectors of equation
#' names; \code{excluded}, a \code{\link[base]{data.frame}} of the equations
#' that \code{\link{bnec}} did not attempt, with the reason for each; and
#' \code{substitutions}, a \code{\link[base]{data.frame}} of the changes made
#' to the response, or \code{NULL} where none were made. Each equation in
#' \code{requested} is in either \code{attempted} or \code{excluded$model},
#' with one exception: where the response does not vary, \code{\link{bnec}}
#' fits the constant equation \code{ecxflat} alone (a joint fit with
#' \code{by} and \code{factorise = FALSE} refuses instead), so
#' \code{attempted} is
#' \code{"ecxflat"} whether or not it was requested, and every other requested
#' equation is in \code{excluded} with that reason. See \emph{The response}
#' under Details in \code{\link{bnec}}.
#'
#' \code{attempted} includes equations that were attempted and failed to
#' fit. For \code{\link{bnec}} and \code{\link{amend}}, these are also listed
#' by \code{\link{failed_models}}. \code{\link[=update.bnecfit]{update}} does
#' not record failures, so an equation whose refit failed stays in
#' \code{attempted} and is not listed by \code{\link{failed_models}}.
#'
#' The record is kept through \code{\link[=update.bnecfit]{update}},
#' \code{\link{amend}}, \code{\link{pull_out}}, \code{\link[=c.bnecfit]{c}}
#' and \code{+}. \code{\link{pull_out}} lists each equation it does not keep
#' in \code{excluded} with the reason "not kept by pull_out()", and
#' \code{\link{amend}} lists each equation it drops with the reason "dropped
#' by amend()". An equation whose failure \code{\link{failed_models}} still
#' lists stays in \code{attempted}. \code{c()} and \code{+} join the records
#' of the objects they combine: \code{requested} and \code{attempted} are the
#' unions of theirs, an equation attempted in any of them is not in
#' \code{excluded}, an equation excluded by more than one keeps the reason
#' given by the first, and \code{substitutions} contains their distinct rows.
#' Where any of the objects combined has no record, the result has none.
#'
#' \code{NULL} for an object fitted by a version of \pkg{bayesnec} that did
#' not keep the record.
#'
#' @seealso \code{\link{bnec}}, \code{\link{models}},
#' \code{\link{bnec_version}}
#'
#' @examples
#' \donttest{
#' library(bayesnec)
#' data(manec_example)
#' bnec_record(manec_example)
#' }
#'
#' @export
bnec_record <- function(x) {
  if (!inherits(x, "bnecfit")) {
    stop("Object is not a bayesnecfit or bayesmanecfit.", call. = FALSE)
  }
  attr(x, "bnec_record")
}

#' Attach the record of what bnec() changed
#'
#' Follows \code{attach_failed_models()}, which stores the models that were
#' attempted and failed. This stores the ones that were never attempted, and
#' what was substituted in the data before any of them were.
#'
#' @param out The fitted object.
#' @param requested The equations the user asked for.
#' @param attempted The equations that were attempted.
#' @param excluded The \code{excluded} attribute from \code{check_models()}.
#' @param substitutions The \code{substitutions} element of
#' \code{check_data()}'s return.
#'
#' @return \code{out}, with the record attached.
#' @noRd
attach_bnec_record <- function(out, requested, attempted, excluded,
                               substitutions) {
  attr(out, "bnec_record") <- list(
    requested = as.character(requested),
    attempted = as.character(attempted),
    excluded = if (is.null(excluded)) {
      data.frame(model = character(), reason = character(),
                 stringsAsFactors = FALSE)
    } else {
      excluded
    },
    substitutions = substitutions
  )
  out
}

#' Copy the records of the objects a fitted set was built from
#'
#' For the functions that build a set from fitted objects: \code{c()},
#' \code{pull_out()} and \code{amend()}. Each attribute \pkg{bayesnec}
#' attaches to a fit is derived here, so give a new one its rule here too.
#' \code{amend()} then rebuilds the request record for the equations it
#' fitted. \code{bnec()} and \code{update()} attach their records themselves.
#'
#' @param out The set built. Attach its failures first: an equation that
#' failed stays attempted.
#' @param inputs A \code{\link[base]{list}} of the objects \code{out} was
#' built from.
#' @param reason The reason recorded for an equation that was attempted and
#' that \code{out} does not keep.
#' @param expand_args The arguments the estimates of \code{out} were computed
#' with, as \code{recorded_expand_args()} returns them.
#'
#' @return \code{out}, with attributes \code{"bnec_version"},
#' \code{"bnec_record"} and \code{"bnec_expand_args"}.
#' @noRd
copy_fit_records <- function(out, inputs, reason, expand_args) {
  out <- attach_version(out, do.call(rbind, lapply(inputs, stored_version)))
  kept <- c(fit_equations(out), names(out[["failed_models"]]))
  attr(out, "bnec_record") <- joined_record(
    lapply(inputs, attr, "bnec_record"), kept, reason
  )
  attach_expand_args(out, expand_args)
}

#' The request record of a set built from fitted objects
#'
#' @param records A \code{\link[base]{list}} of records, one per object the
#' set was built from.
#' @param kept The equations the set holds or reports as failed.
#' @param reason As for \code{copy_fit_records()}.
#'
#' @return A record, or \code{NULL} where any element of \code{records} is.
#' @noRd
joined_record <- function(records, kept, reason) {
  if (length(records) == 0 ||
        any(vapply(records, is.null, logical(1)))) {
    return(NULL)
  }
  field <- function(name) unique(unlist(lapply(records, `[[`, name)))
  requested <- field("requested")
  attempted <- intersect(field("attempted"), kept)
  # Drop the exclusions of an equation another record attempted: if the set
  # no longer keeps it, `reason` says why, not the earlier exclusion.
  excluded <- do.call(rbind, lapply(records, `[[`, "excluded"))
  if (!is.null(excluded)) {
    excluded <- excluded[!excluded$model %in% field("attempted"), ,
                         drop = FALSE]
  }
  substitutions <- do.call(rbind, lapply(records, `[[`, "substitutions"))
  if (!is.null(substitutions)) {
    substitutions <- unique(substitutions)
    rownames(substitutions) <- NULL
  }
  list(requested = requested, attempted = attempted,
       excluded = amend_exclusions(
         list(requested = requested, excluded = excluded), NULL, attempted,
         NULL, reason = reason
       ),
       substitutions = substitutions)
}

#' A value the caller supplied, else the one recorded, else the default
#'
#' @param supplied The caller's value, or \code{NULL} where none was supplied.
#' @param recorded The value the fit records, or \code{NULL}.
#' @param default The \code{\link{bnec}} default.
#'
#' @return One of the three.
#' @noRd
inherit_arg <- function(supplied, recorded, default) {
  if (!is.null(supplied)) {
    return(supplied)
  }
  if (!is.null(recorded)) recorded else default
}

#' The arguments that build the default priors of a refit or an added equation
#'
#' @param fit The fit whose record supplies the defaults: a
#' \code{\link{bayesnecfit}} or \code{\link{bayesmanecfit}}, one level of a
#' \code{\link{bayesnecgroupfit}}, or the growth component of a
#' \code{\link{bayesnechurdlefit}}.
#' @param prior_type,asymptote_observed,predictor_scale The values the caller
#' passed, or \code{NULL}.
#'
#' @details A \code{NULL} takes the value in the \code{call_args} record of
#' the first equation of \code{fit}, and the \code{\link{bnec}} default where
#' that records none.
#'
#' @return A named \code{\link[base]{list}} of the three, checked as
#' \code{\link{bnec}} checks them.
#'
#' @importFrom chk chk_flag
#'
#' @noRd
recorded_prior_args <- function(fit, prior_type = NULL,
                                asymptote_observed = NULL,
                                predictor_scale = NULL) {
  first <- if (is_bayesmanecfit(fit)) fit$mod_fits[[1]] else fit
  recorded <- first$call_args
  out <- list(
    prior_type = inherit_arg(prior_type, recorded$prior_type,
                             "uninformative"),
    asymptote_observed = inherit_arg(asymptote_observed,
                                     recorded$asymptote_observed, TRUE),
    predictor_scale = inherit_arg(predictor_scale, recorded$predictor_scale,
                                  "auto")
  )
  out$prior_type <- match.arg(out$prior_type,
                              c("uninformative", "regularizing"))
  chk_flag(out$asymptote_observed, x_name = "`asymptote_observed`")
  out$predictor_scale <- validate_predictor_scale(out$predictor_scale)
  out
}

#' Attach the arguments the stored estimates of a fitted set were computed with
#'
#' @param out The fitted object.
#' @param expand_args A \code{\link[base]{list}} holding \code{x_range},
#' \code{resolution}, \code{sig_val} and \code{loo_controls}, the arguments of
#' \code{\link{expand_nec}} and \code{\link{expand_manec}}.
#'
#' @return \code{out}, with attribute \code{"bnec_expand_args"}.
#' @noRd
attach_expand_args <- function(out, expand_args) {
  attr(out, "bnec_expand_args") <- expand_args[c("x_range", "resolution",
                                                 "sig_val", "loo_controls")]
  out
}

#' Whether the requested resolution requires a new prediction grid
#'
#' @param object A single fit or model set.
#' @param resolution The caller's resolution, or \code{NULL}.
#' @return A logical value.
#' @noRd
needs_grid_rebuild <- function(object, resolution) {
  # For an older fit the current default can differ from the stored grid.
  !is.null(resolution) && !isTRUE(nrow(ne_grid_data(object)) == resolution)
}

#' The arguments the estimates of a fitted set are recomputed with
#'
#' @param objects A \code{\link[base]{list}} of the fitted objects the set is
#' built from.
#' @param x_range,resolution,sig_val The values the caller passed, or
#' \code{NULL}.
#' @param loo_controls The \code{loo_controls} the caller passed, or
#' \code{NULL}.
#' @param method The weighting method the set keeps, or \code{NULL}.
#' @param fam_tag The family tag, for \code{validate_loo_controls()}.
#'
#' @details A value the caller passes is used. Otherwise the value the objects
#' record is used where every object that records one records the same, and
#' the \code{\link{bnec}} default where none does or they differ. The
#' \code{fitting} and \code{weights} elements of \code{loo_controls} are
#' inherited in the same way, each where the caller does not name it. A
#' recorded \code{weights} list is used only where it names \code{method}.
#' A \code{weights} list that names no method is given \code{method}, and the
#' default where \code{method} is \code{NULL}. \code{leave_out},
#' \code{refit} and \code{report_k} are read from model sets only, except
#' that single fits all holding K-fold criteria for one grouping and fold
#' assignment give \code{leave_out = "kfold"}. Where a
#' set's record names no \code{leave_out}, the attribute of its weights is read
#' instead, and a set whose weights carry none was scored by observation without
#' refits. An absent \code{report_k} takes the reporting default.
#'
#' @return A named \code{\link[base]{list}} of the four, with attribute
#' \code{"disagree"} naming each argument the objects record differently.
#' @noRd
recorded_expand_args <- function(objects, x_range = NULL, resolution = NULL,
                                 sig_val = NULL, loo_controls = NULL,
                                 method = NULL, fam_tag = NULL) {
  records <- lapply(objects, attr, "bnec_expand_args")
  is_set <- vapply(objects, is_bayesmanecfit, logical(1))
  set_objects <- objects[is_set]
  set_records <- records[is_set]
  records <- records[!vapply(records, is.null, logical(1))]
  disagree <- character()
  agreed <- function(name, values) {
    values <- unique(values)
    if (length(values) > 1) {
      disagree <<- c(disagree, name)
      return(NULL)
    }
    if (length(values) == 1) values[[1]] else NULL
  }
  pick <- function(supplied, name, default) {
    if (!is.null(supplied)) {
      return(supplied)
    }
    inherit_arg(NULL, agreed(name, lapply(records, `[[`, name)), default)
  }
  # Read the fallbacks from bnec(), so that they cannot drift from its defaults.
  defaults <- formals(bnec)
  out <- list(x_range = pick(x_range, "x_range", defaults$x_range),
              resolution = pick(resolution, "resolution", defaults$resolution),
              sig_val = pick(sig_val, "sig_val", defaults$sig_val))
  named <- names(loo_controls)
  loo <- if (is.null(loo_controls)) {
    list(fitting = list(), weights = list())
  } else {
    validate_loo_controls(loo_controls, fam_tag)
  }
  if (!"fitting" %in% named) {
    loo$fitting <- inherit_arg(NULL, agreed(
      "loo_controls$fitting",
      lapply(records, function(r) r$loo_controls$fitting)
    ), list())
  }
  if (!"weights" %in% named) {
    # Skip a record naming another method: it describes weights the set no
    # longer holds, or, for a bayesnecfit, none at all.
    weights <- lapply(records, function(r) r$loo_controls$weights)
    weights <- weights[vapply(weights, function(w) {
      identical(w$method, method)
    }, logical(1))]
    loo$weights <- inherit_arg(
      NULL, agreed("loo_controls$weights", weights), weights_controls(method)
    )
  } else if (is.null(loo$weights$method)) {
    loo$weights$method <- method
  }
  if (!"leave_out" %in% named) {
    # A set assembled without a record still marks its weights with what was
    # left out, so read that where the record is silent.
    loo$leave_out <- agreed("loo_controls$leave_out", Map(
      function(x, r) {
        if (!is.null(r$loo_controls$leave_out)) {
          r$loo_controls$leave_out
        } else if (identical(weights_leave_out(x), "observation")) {
          "observation"
        } else {
          "group"
        }
      }, set_objects, set_records
    ))
    # Equations pulled out of a set weighted by exact K-fold scores keep them.
    kfold <- lapply(objects, function(o) {
      if (inherits(o, "bayesnecfit")) o$fit$criteria$kfold
    })
    if (length(set_objects) == 0L && length(objects) > 0L &&
        all(vapply(kfold, inherits, logical(1), "kfold")) &&
        length(unique(lapply(kfold, attr, "group"))) == 1L &&
        length(unique(lapply(kfold, attr, "folds"))) == 1L) {
      loo$leave_out <- "kfold"
    }
  }
  if (!"refit" %in% named) {
    loo$refit <- agreed("loo_controls$refit", lapply(
      set_records, function(r) isTRUE(r$loo_controls$refit)
    ))
    # A set scored by observation records no refit to pass on.
    if (!identical(loo$leave_out, "group")) {
      loo$refit <- NULL
    }
  }
  if (!"report_k" %in% named) {
    loo$report_k <- agreed("loo_controls$report_k", lapply(
      set_records, function(r) r$loo_controls$report_k
    ))
  }
  # Fill in the default method here rather than in expand_manec(), so that
  # the record holds the method used. define_loo_controls() also fixes the
  # order of the elements, so that two records can be compared.
  out$loo_controls <- define_loo_controls(loo, fam_tag)
  attr(out, "disagree") <- disagree
  out
}
