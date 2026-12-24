#' fit_bayesnec
#'
#' Fits a concentration–response (dose–response) model using brms
#'
#' @inheritParams bnec
#'
#' @param brm_args A named \code{\link[base]{list}} containing further
#' arguments to \code{\link[brms]{brm}}.
#' @param skip_check Should data check via \code{\link{check_data}}
#' be avoided? Only relevant to function \code{\link{amend}}.
#' Defaults to FALSE.
#' @param timeout A positive \code{\link[base]{numeric}} giving the maximum
#' number of seconds allowed for the underlying \code{\link[brms]{brm}} call.
#' The default \code{Inf} imposes no limit. See \code{\link{bnec}}.
#' @param prepare \code{NULL} to fit. \code{"formula"} returns the
#' \pkg{brms} formula with the data and family, \code{"priors"} the
#' \code{\link[brms]{brmsprior}}, and \code{"init"} the initial values
#' \code{\link[brms]{brm}} would be given. None of them samples.
#'
#' @importFrom brms brm
#' @importFrom stats model.frame
#'
#' @seealso \code{\link{bnec}}
#' @return An object of class \code{\link{prebayesnecfit}}, or what
#' \code{prepare} asks for.
#'
#' @noRd
fit_bayesnec <- function(formula, data, model = NA, brm_args,
                         skip_check = FALSE, prior_type = "uninformative",
                         asymptote_observed = TRUE,
                         timeout = Inf, model_survival = NULL,
                         predictor_scale = "auto", level_spec = NULL,
                         x_control = NULL, joint_source = NULL,
                         prepare = NULL) {
  init_supplied <- "init" %in% names(brm_args)
  formula <- single_model_formula(formula, model)
  # Read control and prior before add_brm_defaults() raises adapt_delta and
  # fills in the default priors, so that amend() decides both again for each
  # equation it adds.
  call_args <- list(model_survival = model_survival,
                    control = brm_args$control, seed = brm_args$seed,
                    prior_type = prior_type,
                    asymptote_observed = asymptote_observed,
                    predictor_scale = predictor_scale,
                    x_control = x_control,
                    prior = brm_args$prior)
  # A backstop: bnec(), its grouped fits and amend() exclude such an equation
  # before their loops, but refit_joint() fits through here directly.
  group_excluded <- group_term_exclusions(formula, model)
  if (nrow(group_excluded) > 0) {
    stop(group_terms_refusal(group_excluded), call. = FALSE)
  }
  bdat <- model.frame(formula, data = data, run_par_checks = TRUE)
  x <- retrieve_var(bdat, "x_var", error = TRUE)
  y <- retrieve_var(bdat, "y_var", error = TRUE)
  tr <- retrieve_var(bdat, "trials_var")
  denominator <- retrieve_var(bdat, "rate_var")
  family <- brm_args$family
  if (!is.null(level_spec)) {
    rows <- match(rownames(bdat), rownames(data))
    if (anyNA(rows)) {
      stop("The joint model frame cannot be aligned with grouped levels.",
           call. = FALSE)
    }
    level_spec$groups <- data[[level_spec$group_var]][rows]
  }
  substitutions <- NULL
  if (!skip_check) {
    if (is.null(level_spec)) {
      checked <- check_data(data = bdat, family = family, model = model)
      y <- checked$mod_dat$y
    } else {
      # A zero under Gamma or beta is replaced relative to the smallest
      # positive response at this level, as in a separate fit. Keep the
      # original order even where observations alternate between levels.
      for (level in level_spec$levels) {
        take <- level_spec$groups == level
        frame <- bdat[take, , drop = FALSE]
        attr(frame, "bnec_pop") <- attr(bdat, "bnec_pop")
        checked <- check_data(frame, family, level_spec$models[[level]])
        y[take] <- checked$mod_dat$y
        record <- checked$substitutions
        if (!is.null(record)) {
          record$level <- level
          message("At level \"", level, "\" of ", level_spec$group_var, ":")
          report_substitutions(record, on_fit = is.null(prepare),
                               prints_priors = identical(prepare, "priors"))
          substitutions <- rbind(substitutions, record)
        }
      }
    }
    # Write check_data()'s corrections back to the data brm() is given, one
    # variable at a time. check_data() does not correct a transformed
    # variable, so anything it changed can be written back.
    data <- write_back_checks(data, bdat, "y_var", y)
    # Write back the response only. check_data() corrects neither the predictor
    # nor the trials, and writing back `trials(n * 2)` would put the doubled
    # values into the user's `n`.
  }
  custom_name <- check_custom_name(family)
  if (family$family == "binomial" || family$family == "beta_binomial") {
    response <- y / tr
  } else {
    response <- y
  }
  # Divide counts by rate() exposure before calculating priors and initial
  # values. The fitted mean, top and bot are rates; nec stays on the predictor
  # scale. amend() divides the response in the same way.
  if (!is.null(denominator)) {
    response <- response / denominator
  }
  brms_bf <- wrangle_model_formula(model, formula, bdat, family,
                                   model_survival = model_survival,
                                   level_spec = level_spec)
  if (isTRUE(level_spec$composed)) {
    check_reserved_names(data, extra = names(brms_bf$pforms))
  }
  joint_cens <- prepare_joint_survivor_cens(formula, data, brms_bf)
  data <- joint_cens$data
  brms_bf <- joint_cens$formula
  if (identical(prepare, "formula")) {
    return(structure(list(joint = brms_bf), data = data, family = family,
                     class = "jointbrmsformula"))
  }
  if (identical(prepare, "priors")) {
    brm_args$init <- "random"
    brm_args$sample_prior <- "no"
  }
  group_spec <- parse_group_terms(formula, model)
  brm_args <- add_brm_defaults(brm_args, model, family, x, response,
                               skip_check, custom_name,
                               prior_type = prior_type,
                               asymptote_observed = asymptote_observed,
                               predictor_scale = predictor_scale,
                               x_control = x_control,
                               x_control_fitted = if (is.null(x_control)) NULL
                                 else sub_x_transformation(x_control, formula),
                               model_survival = model_survival,
                               disp_spec = parse_disp_term(formula),
                               group_spec = group_spec,
                               level_spec = level_spec,
                               rate_response = !is.null(denominator),
                               truncated_response = isTRUE(attr(
                                 formula, "bayesnec_internal_truncation")),
                               tested_range = attr(formula,
                                                   "bayesnec_tested_range"),
                               tested_levels = attr(formula,
                                                    "bayesnec_tested_levels"),
                               joint_source = joint_source,
                               brms_formula = brms_bf,
                               model_data = data)
  if (identical(prepare, "priors")) return(brm_args$prior)
  # A group-level term needs initial values as well as a prior: Stan's own
  # draw for a lower-bounded standard deviation ignores the prior, so the mean
  # can start outside a bounded response's support. Append them here, where
  # the brms formula and data make_standata() needs are available, and leave
  # names the caller supplied alone. Where the curve search fell back to
  # "random", `init` is a keyword with nothing to append to, so say so.
  if (!is.null(group_spec) && identical(brm_args$init, "random")) {
    message("bayesnec fell back to Stan's default initialisation for the curve",
            " parameters, so no initial values could be set for the",
            " group-level terms either. On a bounded response the fit may",
            " fail to initialise; see ?bayesnecformula for the group-level",
            " terms and ?brms::brm for supplying `init` directly.")
  }
  if (!is.null(group_spec) && is.list(brm_args$init)) {
    g_init <- group_inits(brms_bf, data, family, brm_args$prior,
                          group_spec = group_spec)
    # A deviation intercept fixed by a constant() prior is not declared by
    # Stan, so drop its init. add_brm_defaults() strips such inits before these
    # are appended, so strip them again here.
    const_prior <- as.data.frame(brm_args$prior)
    b_const <- is_constant_prior(const_prior$prior) &
      const_prior$class == "b" & nzchar(const_prior$nlpar)
    g_init <- g_init[!names(g_init) %in%
                       paste0("b_", const_prior$nlpar[b_const])]
    if (length(g_init) > 0) {
      brm_args$init <- lapply(brm_args$init, function(chain) {
        c(chain, g_init[setdiff(names(g_init), names(chain))])
      })
    }
  }
  init_source <- NULL
  if (!is.null(joint_source)) {
    starts <- joint_start_values(brm_args$init, joint_source, brms_bf,
                                 data, family, brm_args$prior,
                                 seed = brm_args$seed,
                                 chains = brm_args$chains,
                                 supplied = init_supplied)
    brm_args$init <- starts$init
    init_source <- starts$record
  }
  if (identical(prepare, "init")) return(brm_args$init)
  all_args <- c(list(formula = brms_bf, data = quote(data)), brm_args)
  # Re-raise any failure with the priors and initial values this attempt was
  # given. They are built here, so a caller that catches the error, as bnec()
  # does for a model set, cannot otherwise recover them. See ?failed_models.
  fit_failed <- function(e) {
    stop(fit_failure_condition(model, conditionMessage(e),
                               all_args$prior, all_args$init))
  }
  if (is.finite(timeout)) {
    # R.utils::withTimeout() aborts brm() after `timeout` seconds, including
    # chains on worker processes, so that a caller's try() can move on.
    # R.utils is in Suggests, so check for it.
    if (!requireNamespace("R.utils", quietly = TRUE)) {
      stop("Package \"R.utils\" is required to use the `timeout` argument. ",
           "Please install it.", call. = FALSE)
    }
    fit <- tryCatch(
      R.utils::withTimeout(
        with_fixed_notation(do.call(brm, all_args)), timeout = timeout,
        onTimeout = "error"
      ),
      error = fit_failed
    )
  } else {
    fit <- tryCatch(with_fixed_notation(do.call(brm, all_args)),
                    error = fit_failed)
  }
  fit <- restore_joint_survivor_data(fit, data, formula)
  pass <- are_chains_correct(fit, all_args$chains)
  if (!pass) {
    stop(fit_failure_condition(model,
                               paste0("Failed to fit model ", model, "."),
                               all_args$prior, all_args$init))
  }
  # amend() passes the family stored in the fit, which records Gamma as gamma.
  msg_tag <- canonical_fam_tag(family)
  if (is.null(level_spec)) {
    message(paste0("Response variable modelled as a ", model, " model using a ",
                   msg_tag, " distribution."))
  }
  out <- list(fit = fit, model = model, init = all_args$init,
              bayesnecformula = formula, call_args = call_args)
  if (!is.null(substitutions)) out$substitutions <- substitutions
  if (!is.null(joint_source)) out$init_source <- init_source
  allot_class(out, "prebayesnecfit")
}

#' Write a correction from \code{\link{check_data}} back into the fitted data
#'
#' Returns \code{data} unchanged where the variable is transformed in the
#' formula: \code{brm()} would re-evaluate the transformation from the column,
#' and \code{\link{check_data}} does not correct such a variable anyway.
#'
#' Rows are matched by name, because the model frame drops incomplete cases
#' and can be shorter than \code{data}.
#'
#' @noRd
write_back_checks <- function(data, bdat, var, values) {
  if (pop_var_is_transformed(bdat, var)) {
    return(data)
  }
  bnec_pop_vars <- attr(bdat, "bnec_pop")
  v_pos <- which(names(bnec_pop_vars) == var)
  if (length(v_pos) != 1) {
    return(data)
  }
  rows <- match(rownames(bdat), rownames(data))
  data[rows, bnec_pop_vars[[v_pos]]] <- values
  data
}
