#' Prior and posterior densities of the parameters
#'
#' Plots the prior and posterior probability densities of each
#' population-level parameter of a \code{\link{bayesnecfit}}, or of each
#' equation of a \code{\link{bayesmanecfit}}.
#'
#' @param object An object of class \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} returned by \code{\link{bnec}}.
#' @param filename An optional \code{\link[base]{character}} string. For a
#' \code{\link{bayesmanecfit}}, the plots are written to the PDF file
#' \code{<filename>.pdf} instead of the current device. Ignored for a
#' \code{\link{bayesnecfit}}.
#' @param ask Whether to prompt before each new page. Defaults to
#' \code{TRUE}. Used only for a \code{\link{bayesmanecfit}} without
#' \code{filename}.
#' @param ... Class-specific arguments, including \code{level} for a
#' \code{bayesnecgroupfit}.
#'
#' @seealso \code{\link{bnec}}
#'
#' @return For a \code{\link{bayesnecfit}}, a \code{\link[ggplot2]{ggplot}} of
#' the prior and posterior densities of each parameter. For a
#' \code{\link{bayesmanecfit}}, a list of such plots named by equation,
#' returned invisibly after the plots are printed or written to the file.
#'
#' @examples
#' \dontrun{
#' library(bayesnec)
#' data(manec_example)
#' check_priors(manec_example)
#' }
#'
#' @export
check_priors <- function(object, filename = NA, ask = TRUE, ...) {
  UseMethod("check_priors")
}

#' Plots the prior and posterior parameter probability densities from an
#' object of class \code{\link{bayesnecfit}}.
#'
#' @inheritParams check_priors
#'
#' @param object An object of class \code{\link{bayesnecfit}} returned by
#' \code{\link{bnec}}.
#'
#' @inherit check_priors examples return
#' 
#' @importFrom ggplot2 ggplot geom_density facet_wrap scale_fill_manual theme_bw labs
#' @importFrom brms hypothesis
#' @importFrom rlang .data
#'
#' @noRd
#'
#' @export
check_priors.bayesnecfit <- function(object, filename = NA, ask = TRUE, ...) {
  check_unused_dots(list(...), "check_priors")
  if (!is.na(filename)) {
    chk_character(filename)
  }
  prior_posterior_plot(object$fit, rownames(brms::fixef(object$fit)))
}

#' Plot the prior and posterior densities of some parameters of a brmsfit
#'
#' @param brms_fit A \code{\link[brms]{brmsfit}}.
#' @param all_pars Population-level parameter names, as the row names of
#' \code{\link[brms]{fixef}} give them.
#'
#' @return A \code{\link[ggplot2]{ggplot}}.
#'
#' @importFrom ggplot2 ggplot geom_density facet_wrap scale_fill_manual theme_bw labs
#' @importFrom brms hypothesis
#' @importFrom rlang .data
#'
#' @noRd
prior_posterior_plot <- function(brms_fit, all_pars) {
  all_data <- vector(mode = "list", length = length(all_pars))
  for (i in seq_along(all_pars)) {
    hyp <- hypothesis(brms_fit, paste0(all_pars[i], " = 0"))
    dat <- plot(hyp, plot = FALSE)[[1]]$data
    dat$ind <- gsub("_Intercept", "", all_pars[i], fixed = TRUE)
    all_data[[i]] <- dat
  }
  all_data <- do.call("rbind.data.frame", all_data)
  ggplot(data = all_data) +
    geom_density(mapping = aes(x = .data$values, fill = .data$Type), adjust = 2,
                 alpha = 0.5) +
    facet_wrap(~.data$ind, scales = "free") +
    scale_fill_manual(values = c(Prior = "grey90", Posterior = "grey30")) +
    labs(x = "Value", y = "Density") +
    theme_bw()
}

#' Plots the prior and posterior parameter probability densities from an
#' object of class \code{\link{bayesmanecfit}}.
#'
#' @inheritParams check_priors
#'
#' @param object An object of class \code{\link{bayesmanecfit}} returned by
#' \code{\link{bnec}}.
#'
#' @inherit check_priors examples return
#'
#' @importFrom ggplot2 ggtitle
#' @importFrom grDevices devAskNewPage pdf dev.cur dev.list dev.off
#'
#' @noRd
#'
#' @export
check_priors.bayesmanecfit <- function(object, filename = NA, ask = TRUE,
                                      ...) {
  check_unused_dots(list(...), "check_priors")
  if (!is.na(filename)) {
    chk_character(filename)
  }
  # Leave the devices as they were found, even when a plot stops the call:
  # close the PDF on exit, and restore the page prompt, as autoplot() does.
  if (!is.na(filename)) {
    pdf(file = paste(filename, ".pdf", sep = ""), onefile = TRUE,
        width = 12, height = 4)
    pdf_dev <- dev.cur()
    on.exit(if (pdf_dev %in% dev.list()) dev.off(pdf_dev), add = TRUE)
  } else {
    default_ask <- devAskNewPage()
    on.exit(devAskNewPage(default_ask), add = TRUE)
    devAskNewPage(ask = ask)
  }
  plots <- lapply(names(object$mod_fits), function(model) {
    fit <- object$mod_fits[[model]]$fit
    out_plot <- prior_posterior_plot(fit, rownames(brms::fixef(fit))) +
      ggtitle(model)
    print(out_plot)
    out_plot
  })
  names(plots) <- names(object$mod_fits)
  if (!is.na(filename)) {
    dev.off(pdf_dev)
    message("Probability density plots saved to file ", filename, ".pdf")
  }
  invisible(plots)
}
