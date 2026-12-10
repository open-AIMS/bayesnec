#' pull_out
#'
#' Subsets model(s) from an existing object of class \code{\link{bayesmanecfit}}
#'
#' @inheritParams bnec
#' 
#' @importFrom chk chk_character
#'
#' @param manec An object of class \code{\link{bayesmanecfit}} as returned by
#' \code{\link{bnec}}.
#' @param model A \code{\link[base]{character}} string indicating
#' which model or suite of models to pull out.
#' @param x_range,resolution,sig_val As for \code{\link{bnec}}. Each is taken
#' from \code{manec} unless supplied.
#' @param ... Not used. An argument supplied here is refused.
#'
#' @details Nothing is refitted, so the records of the set are kept. Each
#' equation keeps its \code{\link{bnec_version}} record, the
#' \code{\link{failed_models}} record is kept unchanged, and
#' \code{\link{bnec_record}} lists each equation not kept as excluded, with the
#' reason "not kept by pull_out()".
#'
#' The estimates of the models kept are computed again with the
#' \code{x_range}, \code{resolution}, \code{sig_val} and
#' \code{loo_controls} "fitting" arguments \code{manec} was fitted with, unless
#' they are supplied. The \code{\link{bnec}} defaults are used where
#' \code{manec} records none, as an object fitted by an earlier version of
#' \pkg{bayesnec} does not.
#'
#' A \code{\link{bayesnecjointfit}} is refused. It fits one equation per
#' level in one posterior, so no equation or level can be taken out of it
#' without refitting.
#'
#' Of \code{loo_controls}, only "fitting" and "report_k" are used. The models
#' kept are scored and weighted as they were in \code{manec}, so "weights",
#' "leave_out" and "refit" are ignored, with a message; use
#' \code{\link{amend}} to change them.
#'
#' @return If \code{model} is a string representing a single model, an object
#' of class \code{\link{bayesnecfit}}; If \code{model} is instead a string
#' depicting a suite of models, and object of class \code{\link{bayesmanecfit}}.
#'
#' @seealso \code{\link{bnec}}, \code{\link{models}},
#' \code{\link{pull_best}}.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' nec4param <- pull_out(manec_example, model = "nec4param")
#' # use "ecx" to get all ECx-containing models
#' # (only one ["ecx4param"] in this minimal example)
#' ecx_models <- pull_out(manec_example, model = "ecx")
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
      "level, name it in crf() in bnec_joint(formula = ); to fit one level alone,",
      "call bnec() on that level's rows."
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
  if (length(model) > 1) {
    stop("Argument model can only take one value. See ?pull_out and ?models.")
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
  msets <- names(mod_groups)
  if (any(model %in% msets)) {
    group_mods <- intersect(model, msets)
    model <- union(model, unname(unlist(mod_groups[group_mods])))
    model <- setdiff(model, msets)
  }
  to_go <- intersect(model, existing)
  if (length(to_go) == 0) {
    message("Model(s) ", paste0(model, collapse = ", "),
            " non-existent in current set of models: ",
            paste0(existing, collapse = ", "), ".\n",
            "They may have been removed due to incompatibility with the",
            " modelled response distribution. If needed, add desired model(s)",
            " via function amend (see ?amend).\n Returning original object.")
    return(manec)
  } else if (!all(model %in% existing)) {
    non_existing <- setdiff(model, existing)
    message("Model(s) ", paste0(non_existing, collapse = ", "),
            " non-existent in current set of models: ",
            paste0(existing, collapse = ", "), ".\n",
            "They may have been removed due to incompatibility with the",
            " modelled response distribution. If needed, add desired model(s)",
            " via function amend (see ?amend).")
  }
  if (all(existing %in% to_go) &&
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
  mod_fits <- withCallingHandlers(
    do.call(expand_manec, c(list(fits[to_go], formula = formulas),
                            expand_call)),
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
