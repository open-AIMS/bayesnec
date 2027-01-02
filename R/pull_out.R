#' Select equations from a model set
#'
#' Returns the selected equations of a \code{\link{bayesmanecfit}}, with the
#' model weights and model-averaged estimates calculated again for them.
#' Nothing is refitted.
#'
#' @inheritParams bnec
#'
#' @importFrom chk chk_character
#'
#' @param manec An object of class \code{\link{bayesmanecfit}} as returned by
#' \code{\link{bnec}}, or a \code{\link{bayesnechurdlefit}}.
#' @param model A character vector naming equations, groups of equations (see
#' \code{\link{models}}) or both. A named equation that is not in the set is
#' reported; equations of a named group that are not in the set are omitted.
#' @param x_range,resolution,sig_val As for \code{\link{bnec}}. Each is taken
#' from \code{manec} unless supplied.
#' @param ... Not used. An argument supplied here is refused.
#'
#' @details The equations kept are weighted with the scores and method of
#' \code{manec}, so only the "fitting" and "report_k" elements of
#' \code{loo_controls} are used. "weights", "leave_out" and "refit" are
#' ignored with a message; use \code{\link{amend}} to change them. The
#' estimates are computed with the \code{x_range}, \code{resolution},
#' \code{sig_val} and "fitting" arguments that \code{manec} was fitted with,
#' unless they are supplied, or with the \code{\link{bnec}} defaults where
#' \code{manec} records none, as for an object fitted by an earlier version of
#' \pkg{bayesnec}.
#'
#' The model weights and the model-averaging draw are drawn under the
#' \code{seed} recorded with the set, as \code{\link{amend}} draws them, and
#' from the session's random number stream where none is recorded.
#'
#' Each equation keeps its \code{\link{bnec_version}} record, the
#' \code{\link{failed_models}} record is kept unchanged, and
#' \code{\link{bnec_record}} lists each equation not kept as excluded, with the
#' reason "not kept by pull_out()".
#'
#' Where none of the named equations is in the set, or every equation of the
#' set is selected and no other setting changes, a message is printed and
#' \code{manec} is returned unchanged. For a \code{\link{bayesnechurdlefit}},
#' both components are reduced to the selected equations. A
#' \code{\link{bayesnecjointfit}} is refused, because no equation or level can
#' be removed from its single posterior without refitting.
#'
#' @return A \code{\link{bayesnecfit}} for one selected equation, or a
#' \code{\link{bayesmanecfit}} for several. For a
#' \code{\link{bayesnechurdlefit}}, a \code{bayesnechurdlefit}.
#'
#' @seealso \code{\link{bnec}}, \code{\link{models}},
#' \code{\link{pull_best}}.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' # "ecx" selects every ECx equation in the set; manec_example contains
#' # ecx4param alone
#' ecx_models <- pull_out(manec_example, model = "ecx")
#' two_models <- pull_out(manec_example, c("nec4param", "ecx4param"))
#' }
#'
#' @export
pull_out <- function(manec, model, loo_controls, x_range = NULL,
                      resolution = NULL, sig_val = NULL, ...) {
  if (...length() > 0) {
    supplied <- ...names()
    supplied <- supplied[!is.na(supplied) & nzchar(supplied)]
    stop("pull_out() takes no further arguments",
         if (length(supplied) > 0) {
           paste0(", so ", paste0("`", supplied, "`", collapse = ", "),
                  " cannot be passed here")
         },
         ". See ?pull_out for the arguments it accepts.", call. = FALSE)
  }
  if (inherits(manec, "bayesnecjointfit")) {
    refuse_joint_method(manec, "pull_out()", paste(
      "Each of its levels has one equation, and no equation or level can be",
      "taken out of it without refitting. To fit one equation at every",
      "level, name it in crf() in bnec() or in refit_joint(formula = ); to fit",
      "one level alone, call bnec() on that level's rows."
    ))
  }
  check_expand_args(x_range, resolution, sig_val)
  # Not an S3 generic, so a hurdle fit has to be handled here; registering a
  # pull_out.bayesnechurdlefit method would be inert. Reduces both components
  # to the requested model so the pair stays in step.
  if (is_bayesnechurdlefit(manec)) {
    args <- list(model = model, x_range = x_range, resolution = resolution,
                  sig_val = sig_val)
    if (!missing(loo_controls)) args$loo_controls <- loo_controls
    manec$growth <- do.call(pull_out, c(list(manec$growth), args))
    manec$survival <- do.call(pull_out, c(list(manec$survival), args))
    return(manec)
  }
  old_method <- fit_weights_method(manec)
  supplied_loo <- NULL
  fits <- recover_prebayesnecfit(manec)
  fam_tag <- fits[[1]]$fit$family$family
  if (!missing(loo_controls)) {
    validate_loo_controls(loo_controls, fam_tag)
    kept <- c("weights", "leave_out", "refit")
    ignored <- names(Filter(length, loo_controls[intersect(names(loo_controls),
                                                           kept)]))
    if (length(ignored) > 0) {
      message("pull_out() keeps the scores and model weights of the set, so ",
              paste0("loo_controls$", ignored, collapse = ", "),
              if (length(ignored) > 1) " are" else " is",
              " ignored here. Use ?amend first to change how the models are",
              " scored or weighted.")
    }
    # The set keeps its own weighting, but reporting can be chosen again.
    supplied_loo <- loo_controls[intersect(names(loo_controls),
                                            c("fitting", "report_k"))]
  }
  expand_args <- recorded_expand_args(
    list(manec), x_range = x_range,
    resolution = resolution, sig_val = sig_val,
    loo_controls = supplied_loo, method = old_method, fam_tag = fam_tag
  )
  expand_call <- expand_args[c("x_range", "resolution", "sig_val",
                               "loo_controls")]
  existing <- names(fits)
  direct <- setdiff(model, names(mod_groups))
  model <- expand_model_set(model)
  to_go <- intersect(existing, model)
  if (length(to_go) == 0) {
    message("Model(s) ", paste0(model, collapse = ", "),
            " non-existent in current set of models: ",
            paste0(existing, collapse = ", "), ".\n",
            "They may have been removed due to incompatibility with the",
            " modelled response distribution. If needed, add desired model(s)",
            " via function amend (see ?amend).\n Returning original object.")
    return(manec)
  } else if (!all(direct %in% existing)) {
    non_existing <- setdiff(direct, existing)
    message("Model(s) ", paste0(non_existing, collapse = ", "),
            " non-existent in current set of models: ",
            paste0(existing, collapse = ", "), ".\n",
            "They may have been removed due to incompatibility with the",
            " modelled response distribution. If needed, add desired model(s)",
            " via function amend (see ?amend).")
  }
  if (all(existing %in% to_go) &&
        !needs_grid_rebuild(manec, resolution) &&
        identical(expand_args, recorded_expand_args(
          list(manec), method = old_method, fam_tag = fam_tag
        ))) {
    message("Current model(s) are 100% contained ",
            "within target model(s) to pull out.\n",
            "Returning original object.")
    return(manec)
  } else if (all(!(to_go %in% existing))) {
    message("Target model(s) are 100% contained ",
            "within target model(s) to pull out.\n",
            "Returning original object.")
    return(manec)
  }
  formulas <- lapply(fits[to_go], extract_formula)
  # Use the seed recorded with the set, as amend() does.
  mod_fits <- withCallingHandlers(
    with_averaging_seed(fits[[1]]$call_args[["seed"]], do.call(
      expand_manec, c(list(fits[to_go], formula = formulas), expand_call)
    )),
    message = function(m) {
      if (!inherits(m, "bayesnec_pareto_k_message")) {
        invokeRestart("muffleMessage")
      }
    }
  )
  message("Pulling out model(s): ", paste0(to_go, collapse = ", "))
  if (length(mod_fits) > 1) {
    out <- allot_class(mod_fits, c("bayesmanecfit", "bnecfit"))
  } else {
    mod_fits <- do.call(expand_nec, c(list(
      mod_fits[[1]], model = to_go, formula = mod_fits[[1]]$bayesnecformula
    ), expand_call)) |>
    suppressMessages() |>
    suppressWarnings()
    out <- allot_class(mod_fits, c("bayesnecfit", "bnecfit"))
  }
  # Carry the record of failed models across, unlike amend(): pull_out()
  # refits nothing, so the record is still accurate. Read the element, not
  # failed_models(), so that an object fitted before the record existed is
  # left untouched.
  out <- attach_failed_models(out, manec[["failed_models"]])
  out <- copy_fit_records(out, list(manec), "not kept by pull_out()",
                          expand_args)
  carry_retained_data(out, manec)
}
