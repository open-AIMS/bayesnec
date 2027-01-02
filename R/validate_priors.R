#' Check the class, names and parameter values of a supplied prior
#' @param priors The supplied prior argument.
#' @param arg The argument name used in an error.
#' @return Invisibly returns \code{NULL} for a valid input.
#' @noRd
check_prior_input <- function(priors, arg = "prior") {
  if (is.null(priors)) {
    return(invisible(NULL))
  }
  if (inherits(priors, "brmsprior")) {
    check_prior_values(priors)
    return(invisible(NULL))
  }
  named_list <- is.list(priors) && !is.data.frame(priors) &&
    length(priors) > 0 && !is.null(names(priors)) &&
    all(!is.na(names(priors)) & nzchar(names(priors)))
  received <- paste(class(priors), collapse = "/")
  if (named_list) {
    duplicate <- anyDuplicated(names(priors))
    if (duplicate) {
      stop("Argument `", arg, "` has duplicate model name `",
           names(priors)[duplicate], "`.", call. = FALSE)
    }
    valid <- vapply(priors, inherits, logical(1), "brmsprior")
    if (all(valid)) {
      for (model in names(priors)) {
        check_prior_values(priors[[model]], model)
      }
      return(invisible(NULL))
    }
    first_bad <- which(!valid)[1]
    received <- paste0("list with element `", names(priors)[first_bad],
                       "` of class ",
                       paste(class(priors[[first_bad]]), collapse = "/"))
  }
  stop("Argument `", arg, "` must be NULL, a brmsprior, or a named list ",
       "of brmsprior objects; received ", received, ".", call. = FALSE)
}

#' Distinguish a list named by level from a common prior
#'
#' @param prior A common prior or a list named by level.
#' @param levels The observed levels of the grouping factor.
#' @return Whether the caller named the list by level.
#' @noRd
prior_list_by_level <- function(prior, levels) {
  # A brmsprior is itself a named list of columns.
  if (!is.list(prior) || is.data.frame(prior)) return(FALSE)
  keys <- names(prior)
  if (!length(keys) || anyNA(keys) || any(!nzchar(trimws(keys)))) {
    stop("Name each prior by level or by equation.", call. = FALSE)
  }
  by_level <- keys %in% levels
  by_equation <- keys %in% equation_names()
  ambiguous <- keys[by_level & by_equation]
  if (length(ambiguous)) {
    stop("Ambiguous prior name \"", ambiguous[1],
         "\" is both a level and an equation. Rename the level.",
         call. = FALSE)
  }
  unknown <- keys[!by_level & !by_equation]
  if (length(unknown)) {
    stop("The prior name \"", unknown[1],
         "\" is neither an observed level nor an equation.", call. = FALSE)
  }
  if (any(by_level) && any(by_equation)) {
    stop("Do not mix level and equation names in a prior list. Put a list",
         " named by equation inside the entry for each level.", call. = FALSE)
  }
  all(by_level)
}

#' Resolve supplied priors in observed level order before fitting any level
#'
#' @inheritParams prior_list_by_level
#' @param prior_type,asymptote_observed The settings for the default priors.
#' @return A named list of prior arguments for the separate fits.
#' @noRd
level_priors <- function(prior, levels, prior_type, asymptote_observed) {
  if (!prior_list_by_level(prior, levels)) {
    check_prior_input(prior)
    return(setNames(rep(list(prior), length(levels)), levels))
  }
  keys <- names(prior)
  dup <- anyDuplicated(keys)
  if (dup) {
    stop("Duplicate level name \"", keys[dup], "\" in `prior`.", call. = FALSE)
  }
  for (level in keys) {
    supplied <- prior[[level]]
    if (is.null(supplied)) {
      stop("Omit level \"", level, "\" from `prior` to use its defaults.",
           call. = FALSE)
    }
    with_level_error(level, {
      check_prior_input(supplied)
      if (!inherits(supplied, "brmsprior")) {
        check_equation_names(names(supplied))
      }
    })
  }
  for (level in setdiff(levels, keys)) {
    message("No prior supplied for level \"", level,
            "\". Using bayesnec default priors under ",
            prior_switch_phrase(prior_type, asymptote_observed), ".")
  }
  setNames(prior[levels], levels)
}

#' Arguments that Stan requires to be positive, by distribution
#'
#' Each element names the positions of the positive arguments, labelled by
#' the name Stan gives them.
#' @noRd
positive_prior_args <- list(
  normal = c("2" = "scale"),
  lognormal = c("2" = "scale"),
  cauchy = c("2" = "scale"),
  logistic = c("2" = "scale"),
  double_exponential = c("2" = "scale"),
  student_t = c("1" = "degrees of freedom", "3" = "scale"),
  gamma = c("1" = "shape", "2" = "rate"),
  inv_gamma = c("1" = "shape", "2" = "scale"),
  weibull = c("1" = "shape", "2" = "scale"),
  beta = c("1" = "first shape", "2" = "second shape"),
  exponential = c("1" = "rate")
)

#' Refuse invalid uniform limits and non-positive scales, shapes and rates
#'
#' Stan rejects such a prior only after the initial-value search and a
#' compilation, and \code{bnec()} then reports a failed model without naming
#' the prior. The checks cover numeric limits of uniform priors and the
#' numeric arguments listed in \code{positive_prior_args}.
#'
#' @param priors A \code{\link[brms]{brmsprior}}.
#' @param model The equation the prior is supplied for, or \code{NULL} where
#' it applies to every equation of the call.
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_prior_values <- function(priors, model = NULL) {
  pr <- as.data.frame(priors)
  for (i in seq_len(nrow(pr))) {
    if (grepl("^\\s*uniform\\s*\\(", pr$prior[i])) {
      uniform_interval(pr$prior[i], require_numeric = FALSE)
      next
    }
    bad <- nonpositive_prior_arg(pr$prior[i])
    if (is.null(bad)) {
      next
    }
    stop("The prior \"", pr$prior[i], "\" supplied for ",
         prior_row_label(pr[i, , drop = FALSE]),
         if (!is.null(model)) paste0(" in model ", model),
         " has a ", bad$name, " of ", format(bad$value), ". The ", bad$name,
         " of a ", bad$dist, " prior must be finite and above zero.",
         call. = FALSE)
  }
  invisible(NULL)
}

# Leave Stan variables to brms unless we need the limits for a draw.
uniform_interval <- function(prior, require_numeric = TRUE) {
  check_integer_division(prior)
  args <- tryCatch(as.list(str2lang(prior))[-1], error = function(e) NULL)
  limits <- c(prior_constant(args, 1L), prior_constant(args, 2L))
  if (length(limits) != 2L) {
    if (!require_numeric) return(NULL)
    stop("Supply numeric limits or init for the prior ", prior, ".",
         call. = FALSE)
  }
  if (!all(is.finite(limits)) || limits[1] >= limits[2]) {
    stop("The prior ", prior, " must have finite, increasing limits.",
         call. = FALSE)
  }
  limits
}

#' The first argument of a prior that Stan requires positive and is not
#'
#' @param text One prior string, such as \code{"normal(10, -1)"}.
#' @return \code{NULL} where no checked argument is non-positive, otherwise a
#' list giving the distribution, the argument's name and its value.
#' @noRd
nonpositive_prior_arg <- function(text) {
  if (is.na(text) || !nzchar(trimws(text))) {
    return(NULL)
  }
  call <- tryCatch(str2lang(text), error = function(e) NULL)
  if (!is.call(call) || !is.name(call[[1]])) {
    return(NULL)
  }
  dist <- as.character(call[[1]])
  checked <- positive_prior_args[[dist]]
  if (is.null(checked)) {
    return(NULL)
  }
  args <- as.list(call)[-1]
  for (pos in names(checked)) {
    value <- prior_constant(args, as.integer(pos))
    if (!is.null(value) && !(is.finite(value) && value > 0)) {
      return(list(dist = dist, name = checked[[pos]], value = value))
    }
  }
  NULL
}

#' The value of one argument of a prior, where it is a numeric constant
#'
#' Only numbers and arithmetic operators are evaluated, so a Stan variable
#' or function call in the prior returns \code{NULL}.
#' @param args The arguments of the parsed prior call.
#' @param pos The position of the argument.
#' @return A single number, or \code{NULL}.
#' @noRd
prior_constant <- function(args, pos) {
  if (length(args) < pos) {
    return(NULL)
  }
  arg <- args[[pos]]
  operators <- c("-", "+", "*", "/", "^", "(")
  if (length(setdiff(all.names(arg), operators)) > 0) {
    return(NULL)
  }
  value <- tryCatch(eval(arg, baseenv()), error = function(e) NULL)
  if (length(value) != 1 || !(is.numeric(value) || is.logical(value))) {
    return(NULL)
  }
  as.numeric(value)
}

#' Name the parameter of one prior row for a message
#'
#' @param row A one-row data frame from a \code{\link[brms]{brmsprior}}.
#' @return \code{"top"} for a population-level prior on a non-linear
#' parameter, otherwise the non-empty fields of the row, as in
#' \code{class = "sd", nlpar = "top", group = "plate"}.
#' @noRd
prior_row_label <- function(row) {
  fields <- c(class = row$class, coef = row$coef, group = row$group,
              nlpar = row$nlpar, dpar = row$dpar)
  fields <- fields[!is.na(fields) & nzchar(fields)]
  if (identical(names(fields), c("class", "nlpar")) && fields[["class"]] == "b") {
    return(paste0("\"", fields[["nlpar"]], "\""))
  }
  paste0(names(fields), " = \"", fields, "\"", collapse = ", ")
}

#' Validate priors for one model
#' @param priors A \code{brmsprior}, a named list of them, or \code{NULL}.
#' @param model The model equation name.
#' @param prior_type,asymptote_observed The settings for the default priors.
#' @param report_missing Whether to announce a missing equation. A joint
#' refit can still supply the priors missing from an earlier fit.
#' @param may_inherit Whether a joint refit can use earlier priors.
#' @return A \code{brmsprior} for the model, or \code{NULL} when defaults
#' are needed.
#' @noRd
validate_priors <- function(priors, model, prior_type = "uninformative",
                            asymptote_observed = TRUE, report_missing = TRUE,
                            may_inherit = FALSE) {
  check_prior_input(priors)
  if (is.null(priors)) {
    return(NULL)
  }
  if (is.list(priors) && !inherits(priors, "brmsprior")) {
    if (!model %in% names(priors)) {
      if (report_missing) {
        action <- if (may_inherit) {
          "Parameters without inherited priors use bayesnec defaults under "
        } else {
          "Using bayesnec default priors under "
        }
        message("Named prior list does not contain ",
                "priors for model ", model, ".\n", action,
                prior_switch_phrase(prior_type, asymptote_observed), ".")
      }
      return(NULL)
    }
    priors <- priors[[model]]
  }
  priors
}
