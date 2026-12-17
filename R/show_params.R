#' The formulas and parameter names of the model equations
#'
#' Returns the \pkg{brms} formula of each named equation, which shows the
#' non-linear equation and the names of its parameters.
#'
#' @inheritParams bnec
#' @param model A \code{\link[base]{character}} vector naming equations,
#' groups of equations, or both; see \code{\link{models}}. Defaults to
#' \code{"all"}, every equation.
#'
#' @return A \code{\link[base]{list}} of \code{\link[brms]{brmsformula}}
#' objects, one per equation. The list is named by equation where
#' \code{model} includes a group.
#'
#' @examples
#' library(bayesnec)
#' # Every equation
#' show_params()
#' # nec3param alone
#' show_params(model = "nec3param")
#' # nec3param and the equations of the ecx group
#' show_params(model = c("nec3param", "ecx"))
#'
#' @export
show_params <- function(model = "all") {
  if (!is.character(model)) {
    stop("Not a valid model name")
  }
  display <- function(x) {
    get(paste0("bf_", x))
  }
  msets <- names(mod_groups)
  if (any(model %in% msets)) {
    group_mods <- intersect(model, msets)
    model <- union(model, unname(unlist(mod_groups[group_mods])))
    model <- setdiff(model, msets)
    names(model) <- model
  }
  if (length(model) > 1) {
    lapply(model, display)
  } else if (length(model) == 1) {
    list(display(model))
  }
}
