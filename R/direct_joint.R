#' Fit or inspect a joint model specified by level
#'
#' Checks a formula with \code{by} in \code{crf()} and one equation per level,
#' then builds the joint model through \code{fit_joint_levels()}.
#'
#' @param formula A \code{\link{bayesnecformula}} with \code{by} in
#' \code{crf()}.
#' @param data The user's \code{\link[base]{data.frame}}.
#' @param brm_args Arguments for \code{\link[brms]{brm}}, including
#' \code{family} and \code{prior} where supplied.
#' @param link_source What \code{family_link_source()} read from the caller's
#' \code{family} argument.
#' @param prior_type,asymptote_observed,predictor_scale,x_control,timeout,x_range
#' As in \code{\link{bnec}}.
#' @param prepare \code{NULL} to fit, \code{"formula"} for
#' \code{\link{make_brmsformula}} or \code{"priors"} for
#' \code{\link{get_priors}}.
#'
#' @return A \code{\link{bayesnecjointfit}} where \code{prepare} is
#' \code{NULL}, otherwise what \code{fit_joint_levels()} returns for
#' \code{prepare}.
#'
#' @noRd
direct_joint <- function(formula, data, brm_args, link_source,
                         prior_type = "uninformative", asymptote_observed = TRUE,
                         predictor_scale = "auto", x_control = NULL,
                         timeout = Inf, x_range = NA, prepare = NULL) {
  check_syntactic_names(formula)
  check_crf_formula_operator(formula)
  by <- get_by_from_formula(formula)
  grp <- check_by_formula(formula, data, by)
  sets <- level_model_sets(formula, levels(grp))
  if (any(lengths(sets) != 1L)) {
    stop("A joint fit requires one equation per level of `", by,
         "`. Use factorise = TRUE to fit and average sets separately,",
         " then refit_joint() to refit the favoured equations.", call. = FALSE)
  }
  models <- vapply(sets, `[[`, character(1), 1L)
  # Only the first equation is needed to identify the response and predictor.
  # fit_joint_levels() checks each equation against its own observations.
  formula <- swap_crf_model(strip_by_from_formula(formula), models[[1]])
  formula <- narrow_formula_environment(formula, data)
  frame <- model.frame(formula, data = data)
  check_complete_cases(frame)
  check_finite_cases(frame)
  check_rate_denominator(frame)
  check_level_concentrations(frame, grp, by)
  x <- retrieve_var(frame, "x_var", error = TRUE)
  validate_predictor_scale(predictor_scale, x)
  check_disp_finite(formula, data)
  check_reserved_names(data)
  family <- unmark_family(retrieve_valid_family(brm_args, frame,
                                                link_source = link_source))
  if (is_hurdle_family(family)) {
    stop("A joint fit across levels of `by` cannot yet fit a two-block",
         " family. Use factorise = TRUE for separate fits by level.",
         call. = FALSE)
  }
  check_trials_term(frame, family)
  check_trials_values(frame, family)
  check_inline_boundary(frame, family)
  if (is.null(prepare)) check_normalisation(frame)
  prior_args <- list(prior_type = prior_type, predictor_scale = predictor_scale,
                     asymptote_observed = asymptote_observed)
  fit_joint_levels(formula, data, by, models, family,
                   is.null(parse_disp_term(formula)), prior_args, x_control,
                   brm_args, timeout = timeout, prepare = prepare,
                   x_range = x_range)
}
