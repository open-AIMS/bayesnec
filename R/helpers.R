#' linear_rescale
#' @param x A \code{\link[base]{numeric}} vector.
#' @param r_out A \code{\link[base]{numeric}} vector of length 2 containing
#' the new range of values in x.
#' @return A \code{\link[base]{numeric}} vector.
#' @noRd
linear_rescale <- function(x, r_out) {
  p <- (x - min(x)) / (max(x) - min(x))
  r_out[[1]] + p * (r_out[[2]] - r_out[[1]])
}

#' check_custom_name
#' @param family An object of class \code{\link[stats]{family}} or
#' \code{\link[brms]{brmsfamily}}.
#' @return A \code{\link[base]{character}} vector containing the brms
#' custom family or NA.
#' @noRd
check_custom_name <- function(family) {
  custom_name <- "none"
  if (inherits(family, "customfamily")) {
    custom_name <- family$name
  }
  custom_name
}

#' extract_pars
#' @param x A \code{\link[base]{character}} vector.
#' @param model_fit An object of class \code{\link[brms]{brmsfit}}.
#' @return A named \code{\link[base]{numeric}} vector or NA.
#' @importFrom brms fixef
#' @noRd
extract_pars <- function(x, model_fit, prefix = "") {
  fef <- fixef(model_fit, robust = TRUE)
  # Anchor the pattern: unanchored, "top" also matches "hutop_Intercept" in a
  # hurdle fit, every parameter comes back NA, and expand_nec() then reports
  # an NSEC as the NEC.
  tt <- fef[grep(paste0("^", prefix, x, "_"), rownames(fef)),
            c("Estimate", "Q2.5", "Q97.5")]
  if (length(tt) == 0 || is.na(tt["Estimate"])) {
    NA
  } else {
    tt
  }
}

#' min_abs
#' @param x A \code{\link[base]{numeric}} vector.
#' @return A \code{\link[base]{numeric}} vector.
#' @noRd
min_abs <- function(x) {
  which.min(abs(x))
}

#' paste_normal_prior
#'
#' Creates prior string given a number
#'
#' @param mean A \code{\link[base]{numeric}} vector.
#' @param param A \code{\link[base]{character}} vector indicating the
#' target non-linear parameter.
#' @param sd A \code{\link[base]{numeric}} vector indicating the
#' standard deviation.
#' @param ... Additional arguments of \code{\link[brms]{prior_string}}.
#'
#' @return A \code{\link[base]{character}} vector.
#' @importFrom brms prior_string
#' @noRd
paste_normal_prior <- function(mean, param, sd = 1, ...) {
  prior_string(paste0("normal(", mean, ", ", sd, ")"), nlpar = param, ...)
}

#' @noRd
extract_dispersion <- function(x) {
  x$dispersion
}

#' @noRd
extract_loo <- function(x) {
  x$fit$criteria$loo
}

#' Evaluate an expression with the caller's RNG state restored
#'
#' Saves the generator kinds and \code{.Random.seed} on entry and restores
#' them on exit, whether \code{expr} returns or errors. Use it wherever
#' \pkg{bayesnec} calls \code{\link[base]{set.seed}} outside of fitting, so
#' that the user's random stream is left where it was.
#'
#' Restore the kind before the seed: the kind is encoded in
#' \code{.Random.seed[1]}, so restoring it second would overwrite the seed.
#' Where the session had no seed, \code{.Random.seed} is removed rather than
#' assigned, and \code{\link[base]{RNGkind}} restores \code{sample.kind}. The
#' cached normal variate of \code{normal.kind = "Box-Muller"} cannot be
#' restored, so subsequent normal draws can change. Use
#' \code{normal.kind = "Inversion"} when those draws must be preserved.
#'
#' \code{expr} is evaluated in the calling frame, so a \code{return()} inside
#' it returns from the caller.
#'
#' @param expr An expression to evaluate.
#'
#' @return The value of \code{expr}.
#' @noRd
with_preserved_rng_state <- function(expr) {
  old_kind <- RNGkind()
  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (has_seed) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
  on.exit({
    # suppressWarnings for the sample.kind = "Rounding" notice, which a session
    # set to the pre-3.6.0 sampler would otherwise have relayed once per call.
    suppressWarnings(RNGkind(old_kind[1], old_kind[2], old_kind[3]))
    if (is.null(old_seed)) {
      suppressWarnings(rm(".Random.seed", envir = globalenv()))
    } else {
      assign(".Random.seed", old_seed, envir = globalenv())
    }
  }, add = TRUE)
  expr
}

#' Realise the model-averaging draw once, reproducibly
#'
#' Model averaging apportions \code{sample_size} draws by model weight. The
#' draw is seeded from a value stored on the
#' \code{bayesmanecfit}, so that every quantity computed from one object uses
#' the same draws, and the caller's RNG state is restored afterwards.
#'
#' \code{sample.kind} is pinned to \code{"Rejection"}, because the same seed
#' gives a different index under another \code{sample()} algorithm, and a
#' saved object would then disagree with its own stored summaries.
#'
#' @param model_set A \code{\link[base]{character}} vector of model names.
#' @param sample_size A \code{\link[base]{numeric}} vector of length 1, the
#' number of draws in the model-averaged mixture.
#' @param mod_stats A \code{\link[base]{data.frame}} with a \code{wi} column
#' and model names as row names.
#' @param seed A \code{\link[base]{numeric}} vector of length 1, or NULL.
#' @param draw_counts Optional named draw counts for each component. If omitted,
#' each component has \code{sample_size} available draws.
#' @param exact_total Whether rounding must preserve \code{sample_size}. Set
#' to \code{FALSE} only when rebuilding an older object without a stored index.
#'
#' @return A named \code{\link[base]{list}} of integer vectors, the draw
#' indices kept for each model.
#' @noRd
weighted_draw_index <- function(model_set, sample_size, mod_stats, seed,
                                draw_counts = NULL, exact_total = TRUE) {
  if (is.null(seed)) {
    # Objects saved before the seed was stored have none. Any fixed value
    # makes every call on such an object agree.
    seed <- 216
  }
  shares <- sample_size * mod_stats[model_set, "wi"]
  sizes <- as.integer(round(shares))
  remainder <- as.integer(sample_size - sum(sizes))
  if (exact_total && remainder != 0L) {
    # Adjust the largest rounding errors so the mixture has sample_size rows.
    adjust <- order(shares - sizes, decreasing = remainder > 0L)[
      seq_len(abs(remainder))]
    sizes[adjust] <- sizes[adjust] + sign(remainder)
  }
  names(sizes) <- model_set
  with_preserved_rng_state({
    set.seed(seed, sample.kind = "Rejection")
    out <- lapply(model_set, function(index) {
      n <- if (is.null(draw_counts)) sample_size else draw_counts[[index]]
      sample(seq_len(n), sizes[[index]])
    })
  })
  names(out) <- model_set
  out
}

#' The model-averaging index to use for a given number of available draws
#'
#' Returns the index stored on the object, which does not depend on the R
#' version. Rebuilds it from the seed where the caller thins to another
#' number of draws (\code{ndraws}, \code{draw_ids}), or where the object
#' predates the stored index.
#'
#' @param object An object of class \code{\link{bayesmanecfit}}.
#' @param model_set A \code{\link[base]{character}} vector of model names.
#' @param sample_size A \code{\link[base]{numeric}} vector of length 1, the
#' number of draws in the model-averaged mixture.
#' @param draw_counts Optional named counts of the draws available to the
#' caller for each component.
#'
#' @return A named \code{\link[base]{list}} of integer vectors.
#' @noRd
pull_draw_index <- function(object, model_set, sample_size, draw_counts = NULL) {
  idx <- object$w_draw_index
  # `==`, not identical(): sample_size is a double on the object and an integer
  # from nrow(), and identical() would always take the fallback.
  same_n <- isTRUE(object$sample_size == sample_size)
  if (!same_n && undercounted_set(object, sample_size)) {
    # Rebuild from the stored count too when an older set has no index.
    sample_size <- object$sample_size
    same_n <- TRUE
  }
  fit_counts <- if (!is.null(object$mod_fits)) {
    vapply(object$mod_fits[model_set], function(x) brms::ndraws(x$fit),
           numeric(1))
  } else NULL
  if (!is.null(idx) && same_n && all(model_set %in% names(idx)) &&
      (is.null(draw_counts) ||
       (!is.null(fit_counts) &&
        isTRUE(all(draw_counts[model_set] == fit_counts[model_set]))))) {
    idx[model_set]
  } else {
    legacy_n <- !is.null(fit_counts) && same_n &&
      isTRUE(object$sample_size < min(fit_counts)) &&
      undercounted_set(object, min(fit_counts))
    if (legacy_n) {
      # An older set used its recorded count even when the fits held one more.
      draw_counts <- NULL
    } else if (is.null(draw_counts) && !is.null(fit_counts)) {
      draw_counts <- if (same_n) fit_counts else pmin(fit_counts, sample_size)
    }
    weighted_draw_index(model_set, sample_size, object$mod_stats,
                        object$w_draw_seed, draw_counts = draw_counts,
                        exact_total = !is.null(idx))
  }
}

#' Whether an undercounted set is asked for every draw its fits hold
#'
#' Sets saved by earlier versions store as \code{sample_size} the count
#' \code{ceiling((iter - warmup) / thin * chains)}, which falls short of the
#' draws the fits hold when \code{thin} does not divide \code{iter - warmup}.
#' The stored index of such a set draws from its first \code{sample_size}
#' rows, so it remains valid for a caller holding every draw, and the stored
#' summaries were built from it.
#'
#' @param object An object of class \code{\link{bayesmanecfit}}.
#' @param sample_size A \code{\link[base]{numeric}} vector of length 1, the
#' number of draws available per component.
#'
#' @return A \code{\link[base]{logical}} of length 1.
#' @noRd
undercounted_set <- function(object, sample_size) {
  fits <- object$mod_fits
  if (length(fits) == 0) {
    return(FALSE)
  }
  sim <- extract_simdat(fits[[1]])
  formula_n <- ceiling((sim$iter - sim$warmup) / sim$thin * sim$chains)
  isTRUE(object$sample_size == formula_n) &&
    isTRUE(sample_size == set_draw_count(fits))
}

#' @noRd
w_nec_calc <- function(index, mod_fits, draw_index) {
  mod_fits[[index]]$ne_posterior[draw_index[[index]]]
}

#' Take one model's weighted share of rows from its posterior matrix
#'
#' Keep \code{drop = FALSE}. With a one-row \code{newdata} the matrix has one
#' column, which would drop to a vector and be bound by \code{rbind} as a row,
#' so the summary would be taken across models rather than over draws.
#'
#' @noRd
w_pred_list_calc <- function(index, pred_list, draw_index) {
  pred_list[[index]][draw_index[[index]], , drop = FALSE]
}

#' Compute one model's grid posterior and thin it to its weight at once
#'
#' Only one model's full matrix then exists at a time. Thins through
#' \code{w_pred_list_calc()}, so that this and
#' \code{posterior_epred.bayesmanecfit()} keep the same draws.
#'
#' @noRd
w_grid_pred_calc <- function(index, mod_fits, formulas, x_range, resolution,
                             draw_index) {
  pred_list <- list(posterior_on_grid(mod_fits[[index]]$fit, formulas[[index]],
                                      x_range = x_range,
                                      resolution = resolution,
                                      x_control = recorded_x_control(
                                        mod_fits[[index]])))
  names(pred_list) <- index
  w_pred_list_calc(index, pred_list, draw_index)
}

#' @noRd
do_wrapper <- function(..., fct = "cbind") {
  do.call(fct, lapply(...))
}

#' @noRd
#' @importFrom stats median quantile
estimates_summary <- function(x) {
  cens <- attr(x, "censored")
  if (!has_censoring(cens)) {
    # No draw is recorded as censored, so na.rm drops only a draw with no
    # value, as summarise_censored() does. Keep median() rather than routing
    # this through summarise_censored(): quantile() can differ from it in the
    # last bit, and archived analyses are compared against this value.
    x <- c(median(x, na.rm = TRUE), quantile(x, c(0.025, 0.975), na.rm = TRUE))
    names(x) <- c("Estimate", "Q2.5", "Q97.5")
    return(x)
  }
  # A beyond-range draw keeps its rank but has no value, so a quantile that
  # falls among such draws is reported, and flagged, as the bound it lies
  # beyond.
  out <- summarise_censored(x, c(0.5, 0.025, 0.975), cens)
  names(out) <- c("Estimate", "Q2.5", "Q97.5")
  out
}

#' A record of which draws of a posterior lie beyond the prediction range
#'
#' Carried as attribute \code{"censored"} on the per-draw vector, from the
#' point the posterior is realised to the point it is summarised. The two ends
#' are recorded separately because an \code{NA} on its own does not say which
#' one produced it.
#'
#' @param upper,lower A \code{\link[base]{numeric}} value, the end of the
#' prediction grid on the \emph{fitted} predictor scale, which is the scale the
#' draws are on.
#' @param above,below A \code{\link[base]{logical}} vector, one element per
#' draw.
#'
#' @return A \code{\link[base]{list}}.
#' @noRd
censoring_record <- function(upper, lower, above, below) {
  above[is.na(above)] <- FALSE
  below[is.na(below)] <- FALSE
  list(upper = upper, lower = lower, above = above, below = below)
}

#' @noRd
has_censoring <- function(cens) {
  !is.null(cens) && (any(cens$above) || any(cens$below))
}

#' Return censored draws at the appropriate infinite end
#'
#' The record, not a missing value or the sign of a transformation, identifies
#' censored draws. Leave an unrecorded missing draw unchanged.
#'
#' @param values A numeric posterior vector.
#' @param cens Its censoring record.
#' @return The vector with recorded draws at infinite ends.
#' @noRd
censored_infinite <- function(values, cens = attr(values, "censored")) {
  if (is.null(cens)) return(values)
  values[cens$above] <- Inf
  values[cens$below] <- -Inf
  values
}

#' Quantiles of a posterior whose beyond-range draws have no value
#'
#' Places a censored draw at \code{Inf} or \code{-Inf} before the quantile is
#' taken, so that it contributes its rank and no value. A quantile that lands
#' on one is reported as the bound and flagged in the
#' \code{"censored_summary"} attribute of the result.
#'
#' @param x A \code{\link[base]{numeric}} vector of per-draw estimates.
#' @param probs A \code{\link[base]{numeric}} vector of probabilities.
#' @param cens A record from \code{censoring_record()}.
#'
#' @return A named \code{\link[base]{numeric}} vector, with attribute
#' \code{"censored_summary"} where any entry is a bound.
#' @noRd
#' @importFrom stats quantile
summarise_censored <- function(x, probs, cens = attr(x, "censored")) {
  vals <- as.numeric(x)
  if (!has_censoring(cens)) {
    return(quantile(vals, probs = probs, na.rm = TRUE))
  }
  if (length(cens$above) != length(vals) ||
      length(cens$below) != length(vals)) {
    stop("The censoring record covers ", length(cens$above), " draws and the ",
         "posterior has ", length(vals), ".", call. = FALSE)
  }
  ranked <- vals
  ranked[cens$above] <- Inf
  ranked[cens$below] <- -Inf
  # type = 1 returns an order statistic. The default type = 7 interpolates,
  # and an interpolation ending at a censored draw is infinite, so a quantile
  # only partly inside the censored draws would be reported as the bound.
  out <- quantile(ranked, probs = probs, na.rm = TRUE, type = 1)
  at_upper <- is.infinite(out) & out > 0
  at_lower <- is.infinite(out) & out < 0
  bound <- rep("", length(out))
  bound[at_upper] <- ">="
  bound[at_lower] <- "<="
  out[at_upper] <- cens$upper
  out[at_lower] <- cens$lower
  attr(out, "censored_summary") <- list(
    bound = bound, upper = cens$upper, lower = cens$lower,
    n_above = sum(cens$above), n_below = sum(cens$below),
    # Count only the draws the quantile was taken over. An NA the record does
    # not explain is dropped by na.rm; warn_censored_draws() reports it.
    n_draws = sum(!is.na(ranked))
  )
  out
}

#' Take one model's share of a censoring record
#'
#' @param cens A record from \code{censoring_record()}, or \code{NULL}.
#' @param idx An integer vector of draw positions.
#'
#' @return A record covering \code{idx}, or \code{NULL}.
#' @noRd
subset_censoring <- function(cens, idx) {
  if (is.null(cens)) {
    return(NULL)
  }
  cens$above <- cens$above[idx]
  cens$below <- cens$below[idx]
  cens
}

#' Take a subset of posterior draws together with their censoring record
#'
#' \code{[} drops every attribute but names, so a posterior subset with it
#' loses the record of which draws lie beyond the prediction range, and a
#' censored draw can no longer be told from one that is merely missing. This
#' keeps the share of the record that belongs to the draws taken.
#'
#' @param m A posterior vector, optionally carrying attribute
#' \code{"censored"}.
#' @param idx An integer vector of draw positions.
#'
#' @return \code{m[idx]}, with attribute \code{"censored"} where \code{m}
#' carries one.
#' @noRd
subset_draws <- function(m, idx) {
  out <- m[idx]
  # Assigning NULL leaves m[idx] unchanged where m has no record.
  attr(out, "censored") <- subset_censoring(attr(m, "censored"), idx)
  out
}

#' Put a censoring record on another predictor scale
#'
#' Maps the bounds through \code{xform}: the \code{crf()} transformation, or a
#' caller's \code{xform}. Which draws are censored does not change, but under
#' a decreasing map \code{above} and \code{below} exchange.
#'
#' Remap every record with this function. Transforming the bounds by hand
#' leaves \code{above} and \code{below} naming the ends of the old scale,
#' which is wrong under \code{crf(-x)}.
#'
#' @param cens A record from \code{censoring_record()}, or \code{NULL}.
#' @param xform A monotone \code{\link[base]{function}}.
#'
#' @return A record on the new scale, or \code{NULL}.
#' @noRd
xform_censoring <- function(cens, xform) {
  if (is.null(cens)) {
    return(NULL)
  }
  new_upper <- xform(cens$upper)
  new_lower <- xform(cens$lower)
  swapped <- isTRUE(attr(cens, "swapped"))
  if (record_map_decreasing(xform, cens$lower, cens$upper, new_lower,
                            new_upper)) {
    # A decreasing map takes the top of the old scale to the bottom of the new
    # one, so the draws censored above are now censored below.
    out <- censoring_record(new_lower, new_upper, cens$below, cens$above)
    swapped <- !swapped
  } else {
    out <- censoring_record(new_upper, new_lower, cens$above, cens$below)
  }
  # Toggle the flag rather than set it: a record can be remapped twice, and
  # two decreasing maps cancel. censored_end() reads it to name the end of the
  # reported scale the draws lie beyond.
  attr(out, "swapped") <- swapped
  out
}

#' Whether a map reverses the two ends of a censoring record
#'
#' Reads the map at two points strictly inside the range, not at the ends: a
#' range starting at 0 under \code{function(x) -log(x)} maps its lower end to
#' \code{Inf}. Where the probe gives no answer, the images of the two ends
#' decide, infinite values included.
#'
#' @param xform A monotone \code{\link[base]{function}}.
#' @param lower,upper The two ends of the record, on the scale \code{xform}
#' takes values from.
#' @param new_lower,new_upper Their images under \code{xform}.
#'
#' @return A \code{\link[base]{logical}} value.
#' @noRd
record_map_decreasing <- function(xform, lower, upper, new_lower, new_upper) {
  probe <- interior_probe(lower, upper)
  if (!is.null(probe)) {
    # Muffle the NaN warning of a map undefined at the probe, such as log()
    # below 0; the ends then decide.
    img <- suppressWarnings(xform(probe))
    if (length(img) == 2 && all(is.finite(img)) && img[[1]] != img[[2]]) {
      return(img[[2]] < img[[1]])
    }
  }
  isTRUE(new_upper < new_lower)
}

#' Two points in increasing order strictly inside a range
#'
#' @param lower,upper The ends of the range, either of which may be infinite.
#'
#' @return A \code{\link[base]{numeric}} vector of length 2, or \code{NULL}
#' where the range is a single point or an end is missing.
#' @noRd
interior_probe <- function(lower, upper) {
  lo <- min(lower, upper)
  hi <- max(lower, upper)
  if (!isTRUE(hi > lo)) {
    return(NULL)
  }
  # Any two interior points will do for a monotone map, so where one end is
  # infinite the probe sits one and two units from the finite end.
  if (is.finite(lo) && is.finite(hi)) {
    lo + (hi - lo) * c(1, 2) / 3
  } else if (is.finite(hi)) {
    hi - c(2, 1)
  } else if (is.finite(lo)) {
    lo + c(1, 2)
  } else {
    c(-1, 1)
  }
}

#' The bound a class of beyond-range draw is reported at
#'
#' \code{end} names the class as the search saw it: \code{"above"} for draws
#' the curve did not reach within the range, \code{"below"} for draws it had
#' already passed where the range began. Read the bound through this function,
#' not from \code{upper} or \code{lower}: after a reversing remap, those
#' classes lie at the opposite ends of the reported scale.
#'
#' @param cens A record from \code{censoring_record()}.
#' @param end Either \code{"above"} or \code{"below"}.
#'
#' @return A \code{\link[base]{numeric}} value.
#' @noRd
censored_end <- function(cens, end = c("above", "below")) {
  end <- match.arg(end)
  if (xor(identical(end, "above"), isTRUE(attr(cens, "swapped")))) {
    cens$upper
  } else {
    cens$lower
  }
}

#' Combine per-component censoring records into one, in draw order
#'
#' Concatenating in draw order weights the censored fraction by each
#' component's share of the draws. The shared range takes the smallest upper
#' and largest lower bound, including records with no censored draw.
#'
#' @param parts A \code{\link[base]{list}} of records, one per component, each
#' already subset to the draws that component contributes, with \code{NULL}
#' for a component carrying no record.
#' @param n_draws An \code{\link[base]{integer}} vector, the number of draws
#' each component contributes, used where its record is \code{NULL}.
#'
#' @return A record whenever a component has one, or \code{NULL} when every
#' component lacks a record.
#' @noRd
concat_censoring <- function(parts, n_draws, values = NULL) {
  present <- !vapply(parts, is.null, logical(1))
  if (!any(present)) {
    return(NULL)
  }
  above <- unlist(lapply(seq_along(parts), function(i) {
    if (present[i]) parts[[i]]$above else logical(n_draws[i])
  }))
  below <- unlist(lapply(seq_along(parts), function(i) {
    if (present[i]) parts[[i]]$below else logical(n_draws[i])
  }))
  uppers <- vapply(parts[present], function(p) p$upper, numeric(1))
  lowers <- vapply(parts[present], function(p) p$lower, numeric(1))
  upper <- min(uppers)
  lower <- max(lowers)
  if (!is.null(values)) {
    if (length(values) != sum(n_draws)) {
      stop("The values and censoring records have different lengths.",
           call. = FALSE)
    }
    # A finite draw outside a component's wider range is censored when the
    # components are combined over their common range.
    above <- above | (!is.na(values) & values > upper)
    below <- below | (!is.na(values) & values < lower)
  }
  out <- censoring_record(upper, lower, above, below)
  # Components from one bnec() call share a formula, so take the flag from the
  # first. A set assembled from separate fits must use a common orientation.
  # censored_end() and warn_censored_draws() read it from the combined record.
  attr(out, "swapped") <- isTRUE(attr(parts[present][[1]], "swapped"))
  out
}

#' Report the censoring of a summarised estimate
#'
#' One line stating how many draws lie beyond each end of the prediction range
#' and where that end is, printed beside the estimate it qualifies. The count
#' is what a reader needs in order to decide whether the estimate is usable,
#' and it is not recoverable from the printed quantiles.
#'
#' @param cens The \code{"censored_summary"} attribute of a summary.
#' @param label A \code{\link[base]{character}} naming the quantity.
#'
#' @return \code{NULL}, invisibly. Called for the output.
#' @noRd
print_censoring_note <- function(cens, label = "estimate") {
  if (is.null(cens)) {
    return(invisible(NULL))
  }
  if (cens$n_above > 0) {
    cat("NB: ", cens$n_above, " of ", cens$n_draws, " draws of the ", label,
        " lie above ", signif(cens$upper, 3), ", the upper bound\n",
        "    of the prediction range. An entry marked >= is that bound and",
        " not a quantile.\n", sep = "")
  }
  if (cens$n_below > 0) {
    cat("NB: ", cens$n_below, " of ", cens$n_draws, " draws of the ", label,
        " lie below ", signif(cens$lower, 3), ", the lower bound\n",
        "    of the prediction range. An entry marked <= is that bound and",
        " not a quantile.\n", sep = "")
  }
  invisible(NULL)
}

#' @noRd
handle_set <- function(x, add, drop) {
  msets <- names(mod_groups)
  tmp <- x
  if (!missing(add)) {
    y <- add
    if (any(add %in% msets)) {
      y <- unname(unlist(mod_groups[intersect(add, msets)]))
      y <- setdiff(union(y, add), msets)
    }
    tmp <- union(tmp, y)
  }
  if (!missing(drop)) {
    y <- drop
    if (any(drop %in% msets)) {
      y <- unname(unlist(mod_groups[intersect(drop, msets)]))
    }
    tmp <- setdiff(tmp, y)
    if (length(tmp) == 0) {
      stop(
        "All models removed, nothing to return;\n",
        "Perhaps try calling function bnec with another ",
        "model set."
      )
    }
  }
  if (identical(sort(x), sort(tmp))) {
    message(
      "Nothing to amend, please specify a model to ",
      "either add or drop that differs from the original set."
    )
    "wrong_model_output"
  } else {
    tmp
  }
}

#' allot_class
#'
#' Assigns class to an object.
#'
#' @param x An object.
#' @param new_class The new object class.
#'
#' @return An object of class new_class.
#' @noRd
allot_class <- function(x, new_class) {
  class(x) <- new_class
  x
}

#' @noRd
expand_and_assign_nec <- function(x, ...) {
  allot_class(expand_nec(x, ...), c("bayesnecfit", "bnecfit"))
}

#' are_chains_correct
#'
#' Checks if number of chains in a \code{\link[brms]{brmsfit}} object are
#' correct.
#'
#' @param brms_fit An object of class \code{\link[brms]{brmsfit}}.
#' @param chains The expected number of correct chains.
#'
#' @return A \code{\link[base]{logical}} vector.
#' @noRd
are_chains_correct <- function(brms_fit, chains) {
  fit_chs <- brms_fit$fit@sim$chains
  if (is.null(fit_chs)) {
    FALSE
  } else {
    fit_chs == chains
  }
}

#' @noRd
get_init_predictions <- function(y, x, fct, .args) {
  y <- y[match(.args, names(y))]
  y <- lapply(y, as.numeric)
  y[["x"]] <- x
  do.call("fct", y)
}

#' Whether one chain's initial curve is a usable starting point
#'
#' @param x A \code{\link[base]{numeric}} vector, the initial curve evaluated
#' over the sorted predictor.
#' @param limits A \code{\link[base]{numeric}} vector of length 2, the band
#' from \code{\link{init_limits}}.
#'
#' @details \code{isTRUE()} because the first two clauses are \code{NA} on a
#' curve containing \code{NA}, and \code{\link{refine_inits}} reads the value
#' in an \code{if}.
#'
#' @return A \code{\link[base]{logical}} of length 1.
#'
#' @noRd
check_init_predictions <- function(x, limits) {
  isTRUE(
    min(x) > min(limits) &
      max(x) < max(limits) &
      !any(is.na(x)) &
      !any(is.infinite(x)) &
      !any(is.nan(x)) &
      x[1] > x[length(x)] &
      length(unique(x)) > 3
  )
}

#' @noRd
clean_names <- function(x) {
  paste0("Q", gsub("%", "", names(x), fixed = TRUE))
}


#' The ">= " or "<= " that marks one entry of a summarised estimate
#'
#' Empty where the entry is an ordinary quantile, which is every entry of an
#' estimate that carries no censoring record.
#'
#' @param values A summarised estimate.
#' @param i The entry to mark.
#'
#' @return A \code{\link[base]{character}} value.
#' @noRd
bound_prefix <- function(values, i) {
  cens <- attr(values, "censored_summary")
  if (is.null(cens) || !nzchar(cens$bound[i])) {
    return("")
  }
  paste0(cens$bound[i], " ")
}

#' Collect the censoring records of estimates that are about to be stacked
#'
#' \code{rbind()} keeps the numbers and drops every attribute, so a table built
#' by stacking one estimate per row loses the marks that say which entries are
#' bounds. This returns the records in row order, for
#' \code{attr(mat, "censored_summary")}, and \code{NULL} where no row carries
#' one.
#'
#' @param estimates A \code{\link[base]{list}} of summarised estimates, in the
#' order their rows appear.
#'
#' @return A \code{\link[base]{list}} of records, or \code{NULL}.
#' @noRd
row_censoring <- function(estimates) {
  recs <- lapply(estimates, attr, "censored_summary")
  if (all(vapply(recs, is.null, logical(1)))) {
    return(NULL)
  }
  recs
}

#' Print a note for each row of a stacked table that carries a bound
#'
#' @param recs The \code{"censored_summary"} attribute of a stacked matrix.
#' @param labels The row names of that matrix.
#'
#' @return \code{NULL}, invisibly. Called for the output.
#' @noRd
print_row_censoring_notes <- function(recs, labels) {
  if (is.null(recs) || !is.null(recs$bound)) {
    return(invisible(NULL))
  }
  for (i in seq_along(recs)) {
    print_censoring_note(recs[[i]], labels[i])
  }
  invisible(NULL)
}

#' Print a matrix of estimates, marking any entry that is a bound
#'
#' A one-row matrix carrying a \code{"censored_summary"} attribute has each
#' censored entry prefixed with \code{">="} or \code{"<="}. The number printed
#' is then the end of the prediction range rather than a quantile of the
#' posterior, and the prefix is what says so.
#'
#' @noRd
print_mat <- function(x, digits = 2) {
  fmt <- paste0("%.", digits, "f")
  out <- x
  for (i in seq_len(ncol(x))) {
    out[, i] <- sprintf(fmt, x[, i])
  }
  # One record for a one-row matrix, or a list of one record per row for a
  # stacked table. rbind() drops the records, so a caller that stacks
  # estimates attaches them with row_censoring().
  cens <- attr(x, "censored_summary")
  if (!is.null(cens)) {
    recs <- if (is.null(cens$bound)) cens else list(cens)
    if (length(recs) == nrow(out)) {
      for (i in seq_len(nrow(out))) {
        b <- recs[[i]]$bound
        if (is.null(b) || length(b) != ncol(out)) {
          next
        }
        marked <- nzchar(b)
        out[i, marked] <- paste0(b[marked], " ", out[i, marked])
      }
    }
  }
  # Drop the record before printing, or print.default() lists it under the
  # matrix.
  attr(out, "censored_summary") <- NULL
  attr(out, "prior_bound_summary") <- NULL
  print(out, quote = FALSE, right = TRUE)
  invisible(x)
}

#' @noRd
clean_mod_weights <- function(x) {
  a <- x$mod_stats[, !sapply(x$mod_stats, function(z) all(is.na(z)))]
  as.matrix(a[, -1])
}

#' @noRd
clean_nec_vals <- function(x, all_models, ecx_models, vals = NULL) {
  if (!is_bayesnecfit(x) && !is_bayesmanecfit(x)) {
    stop("Wrong input class.")
  }
  # The stored summary, unless summary() supplies one transformed by an xform.
  # See summary_ne_vals().
  if (is.null(vals)) {
    vals <- if (is_bayesnecfit(x)) x$ne else x$w_ne
  }
  mat <- t(as.matrix(vals))
  # as.matrix() drops the censoring record, so copy it by hand, or summary()
  # prints the bound as though it were a quantile.
  attr(mat, "censored_summary") <- attr(vals, "censored_summary")
  attr(mat, "prior_bound_summary") <- attr(vals, "prior_bound_summary")
  # Prefer the recorded ne_type: for a hurdle fit the estimate's type depends
  # on the equations of both blocks, not on the model name alone.
  if (!is.null(x$ne_type)) {
    neclab <- x$ne_type
  } else {
    neclab <- "NEC"
    if (all(all_models %in% ecx_models)) {
      neclab <- "NSEC"
    } else if (!is.null(ecx_models)) {
      neclab <- "N(S)EC"
    }
  }
  rownames(mat) <- neclab
  mat
}

#' @noRd
nice_ecx_out <- function(ec, ecx_tag) {
  cat(ecx_tag)
  cat("\n")
  mat <- t(as.matrix(ec))
  rownames(mat) <- "Estimate"
  # as.matrix() keeps names and drops everything else, so the record ecx() set
  # is copied onto the matrix by hand, exactly as in clean_nec_vals().
  attr(mat, "censored_summary") <- attr(ec, "censored_summary")
  print_mat(mat)
  print_censoring_note(attr(ec, "censored_summary"), sub(" estimate:$", "",
                                                         ecx_tag))
}

#' @noRd
contains_zero <- function(x) {
  sum(x == 0, na.rm = TRUE) >= 1
}

#' @noRd
contains_one <- function(x) {
  sum(x == 1, na.rm = TRUE) >= 1
}

#' @noRd
contains_negative <- function(x) {
  any(x < 0, na.rm = TRUE)
}

#' @importFrom stats binomial
#' @noRd
response_link_scale <- function(response, family) {
  link_tag <- family$link
  # Shift a response with every observation at one bound inside the support
  # by 1 / (2n), as survival_by_x() does, so that its top prior and initial
  # value are finite. Only ecxflat reaches here with such a response.
  if (isTRUE(family$family %in% c("bernoulli", "binomial", "beta_binomial",
                                  "beta")) &&
        length(response) > 0 && !anyNA(response) &&
        !is.na(response_bound_reached(response))) {
    eps <- 1 / (2 * length(response))
    response <- pmin(pmax(response, eps), 1 - eps)
  }
  # A function, so that it is evaluated only where used: on an all-zero
  # response, valid for a zero-inflated family, it warns and returns Inf.
  min_z_val <- function() min(response[which(response > 0)]) / 100
  if (link_tag == "logit") {
    max_o_val <- max(response[which(response < 1)]) +
      (1 - max(response[which(response < 1)])) * 0.99
  }
  lr <- linear_rescale
  custom_name <- check_custom_name(family)
  if (link_tag %in% c("logit", "log")) {
    if (family$family %in% c("bernoulli", "binomial", "beta_binomial")) {
      if (contains_zero(response)) {
        response <- lr(response, r_out = c(min_z_val(), max(response)))
      }
      if (contains_one(response)) {
        response <- lr(response, r_out = c(min(response), max_o_val))
      }
      response <- family$linkfun(response)
    } else {
      if (contains_zero(response)) {
        response <- lr(response, r_out = c(min_z_val(), max(response)))
      }
      response <- family$linkfun(response)
    }
  } else if (
    link_tag == "identity" &&
      family$family %in% c("bernoulli", "binomial", "beta_binomial", "beta")
  ) {
    # For identity-link bounded families, mu must be strictly in (0, 1).
    # Clamp response away from the boundaries so that initial values
    # derived from it stay within the valid support.
    if (contains_zero(response)) {
      response <- lr(response, r_out = c(min_z_val(), max(response)))
    }
    if (contains_one(response)) {
      max_o_val <- max(response[which(response < 1)]) +
        (1 - max(response[which(response < 1)])) * 0.99
      response <- lr(response, r_out = c(min(response), max_o_val))
    }
  }
  response
}

#' @noRd
rounded <- function(value, resolution = 1) {
  sprintf(paste0("%.", resolution, "f"), round(value, resolution))
}

#' @noRd
return_x_range <- function(x) {
  return_x <- function(object) {
    if (is_bayesmanecfit(object)) {
      object$w_pred_vals$data$x
    } else if (is_bayesnecfit(object)) {
      object$pred_vals$data$x
    } else if (is_bayesnechurdlefit(object)) {
      # The survival component sees every row, so it carries the full exposed
      # predictor range; the growth component stops short of any concentration
      # where nothing survived.
      return_x_range(list(object$survival))
    } else {
      stop("Not all objects in x are of class bayesnecfit, bayesmanecfit or",
           " bayesnechurdlefit.")
    }
  }
  lapply(x, return_x) |>
    unlist() |>
    range(na.rm = TRUE)
}

#' Guard against the two component-selection arguments being confused
#'
#' A \code{\link{bayesnechurdlefit}} takes \code{which} and a joint two-block
#' fit takes \code{dpar}. Either argument passed to the other's method would
#' fall into \code{...} and be ignored, returning the default component with
#' no warning, so it is refused.
#'
#' @param dots The \code{...} of the calling method, as a list.
#' @param object The object the method was called on.
#'
#' @return Invisibly \code{TRUE}, or an error.
#'
#' @noRd
check_component_arg <- function(dots, object) {
  if (is_bayesnechurdlefit(object)) {
    if ("dpar" %in% names(dots)) {
      stop("`dpar` names a parameter block of a joint two-block fit. This is",
           " a bayesnechurdlefit, which holds two separate fits: use",
           " `which = \"growth\"`, \"survival\" or \"combined\".",
           call. = FALSE)
    }
  } else if ("which" %in% names(dots)) {
    stop("`which` selects a component of a bayesnechurdlefit, as returned by",
         " bnec(..., factorise = TRUE). This object is a ", class(object)[1],
         ". For a joint two-block fit, name the parameter block instead:",
         " `dpar = \"mu\"` for the response block or `dpar = \"hu\"`",
         " (\"zi\" for zero-inflated families) for the survival block.",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Guard against `dpar` being passed to nec()
#'
#' \code{\link{nec}} has no block selection for a joint two-block fit: it
#' returns the combined threshold, the per-draw minimum of the two blocks. A
#' supplied \code{dpar} would otherwise be ignored.
#'
#' @param dots The \code{...} of the calling method, as a list.
#'
#' @return Invisibly \code{TRUE}, or an error.
#'
#' @noRd
check_nec_no_dpar <- function(dots) {
  if ("dpar" %in% names(dots)) {
    stop("nec() has no block selection for a joint two-block fit; what it",
         " returns is the combined threshold, the per-draw minimum of the",
         " two blocks (see ?nec.bayesnechurdlefit). Use ecx() or nsec() with",
         " `dpar` for a single block.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Guard against `no_effect` being passed to a class that cannot use it
#'
#' \code{no_effect} applies only where exactly one equation is fitted per
#' level, which is a \code{\link{bayesnecjointfit}}. A
#' \code{\link{bayesmanecfit}}, or a \code{\link{bayesnecgroupfit}} holding
#' one per level, averages over equations of both kinds and has no single type
#' to label. The argument is refused rather than ignored.
#'
#' @param dots The \code{...} of the calling method, as a list.
#' @param object The object the method was called on.
#'
#' @return Invisibly \code{TRUE}, or an error.
#'
#' @noRd
check_no_effect_arg <- function(dots, object) {
  if ("no_effect" %in% names(dots)) {
    stop("`no_effect` adds the curve-read NSEC for smooth equations to a",
         " bayesnecjointfit, where exactly one equation is fitted per level.",
         " This object is a ", class(object)[1], ", whose no-effect estimate",
         " has one type already: see ?nec for what that type is, and nsec()",
         " for a NSEC from every model regardless of type.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Resolve which equations and whether the model average a method shows
#'
#' \code{predict()}, \code{plot()} and \code{autoplot()} on a
#' \code{\link{bayesmanecfit}} take \code{model}, naming equations or groups,
#' and \code{average}, choosing which predictions are included. The
#' deprecated \code{all_models} is mapped onto the two.
#'
#' @param x A \code{\link{bayesmanecfit}}.
#' @param model \code{NULL}, or a character vector of equation or group names.
#' @param average \code{TRUE}, \code{FALSE} or \code{"add"}.
#' @param all_models \code{NULL}, or the deprecated argument as supplied.
#' @param new_supplied Whether the calling method was given \code{model} or
#' \code{average} explicitly.
#' @param expand_single Whether to build a fit for one selected equation.
#' \code{predict()} uses the stored component directly.
#'
#' @return A list with selected equation names in set order, flags for the
#' average and equations, and the selected fit when needed.
#'
#' @importFrom chk chk_flag
#'
#' @noRd
resolve_model_average <- function(x, model, average, all_models = NULL,
                                  new_supplied = FALSE, expand_single = TRUE) {
  if (!is.null(all_models)) {
    # Refused rather than resolved in favour of one side: a call giving both
    # asks for two things, and neither argument can be read as overriding the
    # other without guessing which the caller meant.
    if (new_supplied) {
      stop("`all_models` cannot be combined with `model` or `average`, ",
           "which replace it. Remove `all_models` from the call.",
           call. = FALSE)
    }
    chk_flag(all_models)
    # lifecycle is not in Imports, so this is a plain warning(). Its class
    # lets plot.bayesnecgroupfit(), which calls this once per level, muffle
    # all but the first.
    warning(structure(
      class = c("bayesnec_all_models_deprecated", "warning", "condition"),
      list(message = paste0(
        "`all_models` is deprecated and will be removed in a later ",
        "release. Use `model` to select equations or groups and ",
        "`average` to choose the average, equations or both. ",
        "`all_models = TRUE` is `model = NULL, ",
        "average = FALSE`, and `all_models = FALSE` is the default, ",
        "`model = NULL, average = TRUE`."
      ), call = NULL)
    ))
    average <- !all_models
    model <- NULL
  }
  if (!identical(average, TRUE) && !identical(average, FALSE) &&
      !identical(average, "add")) {
    stop("`average` must be TRUE, FALSE or \"add\".", call. = FALSE)
  }
  if (!is.null(model)) {
    if (!is.character(model) || length(model) == 0 || anyNA(model) ||
        !all(nzchar(model))) {
      stop("`model` must be NULL or a character vector naming equations or ",
           "groups.", call. = FALSE)
    }
    model <- unique(model)
    unknown <- setdiff(model, c(mod_groups$all, names(mod_groups)))
    if (length(unknown)) {
      stop("Unknown model equation or group: ",
           paste0("\"", unknown, "\"", collapse = ", "),
           ". See ?models.", call. = FALSE)
    }
    absent <- setdiff(setdiff(model, names(mod_groups)), x$success_models)
    if (length(absent)) {
      message("Equation(s) not in this set: ",
              paste0("\"", absent, "\"", collapse = ", "),
              ". See failed_models() for equations that failed fitting.")
    }
    selected <- intersect(x$success_models, expand_model_set(model))
  } else {
    selected <- x$success_models
  }
  if (!length(selected)) {
    stop("No selected equation is in this set.", call. = FALSE)
  }
  include_average <- !identical(average, FALSE)
  # A single equation is its own average; drawing it twice adds no information.
  include_equations <- identical(average, FALSE) ||
    (identical(average, "add") && length(selected) > 1L)
  selected_fit <- if (include_average && (expand_single || length(selected) > 1L)) {
    if (identical(selected, x$success_models)) x else
      suppressMessages(pull_out(x, selected))
  } else {
    NULL
  }
  list(model = selected, average = include_average,
       equations = include_equations, fit = selected_fit)
}

#' The stored no-effect posterior of a fit, on the recorded scale
#'
#' What \code{\link{compare_estimates}} compares under \code{"n(s)ec"}. Read
#' from the stored posterior rather than through \code{\link{nec}}, which
#' refuses a single fit of an ECx equation.
#'
#' @param m A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnechurdlefit}}.
#'
#' @return A \code{\link[base]{numeric}} vector of draws, with its censoring
#' record.
#' @noRd
return_nec_post <- function(m) {
  if (is_bayesnechurdlefit(m)) {
    # Defaults to the combined threshold, matching nec() on the same object.
    return(unname(nec(m, posterior = TRUE)))
  }
  out <- unname(if (is_bayesnecfit(m)) m$ne_posterior else m$w_ne_posterior)
  map <- recorded_xform(m, NULL)
  if (identical(map, identity)) {
    return(censored_infinite(out))
  }
  cens <- attr(out, "censored")
  out <- map_draws(out, map, cens, "no-effect estimate")
  attr(out, "censored") <- xform_censoring(cens, map)
  censored_infinite(out)
}

#' @noRd
summarise_posterior <- function(mat, x_vec) {
  cbind(x = x_vec, data.frame(t(apply(mat, 2, estimates_summary))))
}

#' @noRd
is_character <- function(x) {
  if (is.na(x)) {
    x <- as.character(x)
  }
  is.character(x)
}

#' @noRd
expand_model_set <- function(model) {
  msets <- names(mod_groups)
  if (any(model %in% msets)) {
    group_mods <- intersect(model, msets)
    model <- union(model, unname(unlist(mod_groups[group_mods])))
    model <- setdiff(model, msets)
  }
  model
}

#' @noRd
retrieve_valid_family <- function(named_list, data, link_source = "none") {
  if (!"family" %in% names(named_list)) {
    y <- retrieve_var(data, "y_var", error = TRUE)
    tr <- retrieve_var(data, "trials_var")
    family <- set_distribution(y, support_integer = TRUE, trials = tr)
    # Chosen by bayesnec, so the link is bayesnec's to assign too.
    link_source <- "none"
  } else {
    family <- named_list$family
  }
  validate_family(family, link_source = link_source)
}

#' The LOO controls a model-averaged fit is built with
#'
#' Supplies the default weighting method, pseudo-BMA, wherever the caller has
#' not named one. Every route that assembles a model set calls this, so that
#' the weighting does not depend on which function assembled the set.
#'
#' @param loo_controls The caller's \code{loo_controls}, which may be missing.
#' @param family_str A \code{\link[base]{character}} string naming the family,
#' used only by \code{validate_loo_controls()}.
#'
#' @return A named \code{\link[base]{list}} of \code{fitting},
#' \code{weights}, \code{leave_out}, \code{refit} and \code{report_k}, in that
#' order, whose defaults are always set.
#'
#' @noRd
define_loo_controls <- function(loo_controls, family_str) {
  if (missing(loo_controls)) {
    loo_controls <- list(fitting = list(), weights = list(method = "pseudobma"))
  } else {
    loo_controls <- validate_loo_controls(loo_controls, family_str)
    # is.null(), not a test for the name: a caller may pass method = NULL,
    # which loo::loo_model_weights() would resolve to stacking.
    if (is.null(loo_controls$weights$method)) {
      loo_controls$weights$method <- "pseudobma"
    }
  }
  if (is.null(loo_controls$leave_out)) {
    loo_controls$leave_out <- "group"
  }
  if (is.null(loo_controls$refit)) {
    loo_controls$refit <- FALSE
  }
  if (is.null(loo_controls$report_k)) {
    loo_controls$report_k <- TRUE
  }
  if (loo_controls$refit && loo_controls$leave_out != "group") {
    stop("Element \"refit\" of loo_controls applies only where \"leave_out\"",
         " is \"group\". See ?bnec")
  }
  check_weight_controls(loo_controls$weights)
  loo_controls[c("fitting", "weights", "leave_out", "refit", "report_k")]
}

#' \code{loo_controls$weights} for a method that may be unknown
#'
#' An empty list where the method is \code{NULL}, so that
#' \code{define_loo_controls()} supplies the default rather than the
#' caller passing \code{method = NULL} down to \code{loo}.
#'
#' @param method A length-1 \code{\link[base]{character}}, or \code{NULL}.
#'
#' @return A named \code{\link[base]{list}}, possibly empty.
#'
#' @noRd
weights_controls <- function(method) {
  if (is.null(method)) list() else list(method = method)
}

#' @noRd
retrieve_var <- function(data, var, error = FALSE) {
  bnec_vars <- attr(data, "bnec_pop")
  bnec_pop <- names(bnec_vars)
  v_pos <- which(bnec_pop == var)
  # A role the formula does not include has no entry in bnec_pop, and indexing
  # bnec_vars with it below would fail with "subscript out of bounds". Name
  # the missing term instead.
  if (length(v_pos) == 0) {
    if (error) {
      stop("The formula has no ", pop_var_role(var),
           ". See ?bayesnecformula", call. = FALSE)
    }
    return(NULL)
  }
  out <- try(data[[v_pos]], silent = TRUE)
  if (inherits(out, "try-error")) {
    if (error) {
      stop(
        "The input variable \"",
        bnec_vars[[var]],
        "\" was not properly specified in formula. See ?bayesnecformula"
      )
    }
    NULL
  } else if (is.numeric(out)) {
    if (!is.vector(out)) {
      message(
        "You most likely provided a function to transform your \"",
        bnec_vars[[var]],
        "\" that does not return a vector. This is",
        " likely to cause issues with sampling in Stan. ",
        " Forcing it to be a vector..."
      )
    }
    as.vector(out)
  } else {
    stop("The input variable \"", bnec_vars[[var]], "\" is not numeric.")
  }
}

#' The term of a formula that a role in \code{bnec_pop} stands for
#'
#' @param var The name of an entry of \code{attr(data, "bnec_pop")}, such as
#' \code{"trials_var"}.
#'
#' @return A \code{\link[base]{character}} string naming the term as a user
#' writes it, or \code{var} in quotes where the role is not one of these.
#'
#' @noRd
pop_var_role <- function(var) {
  roles <- c(y_var = "response", x_var = "predictor in crf()",
             trials_var = "trials() term", cens_var = "cens() term",
             cens_y2_var = "upper bound in its cens() term",
             rate_var = "rate() term")
  if (var %in% names(roles)) roles[[var]] else paste0("\"", var, "\"")
}

#' Retrieve the censoring indicator from a model frame, as -1/0/1/2
#'
#' Returns \code{NULL} when the formula carried no \code{cens()} term. Unlike
#' \code{\link{retrieve_var}} this cannot go through the numeric coercion there,
#' because a censoring indicator is usually a character or factor.
#'
#' @noRd
retrieve_cens <- function(data) {
  bnec_vars <- attr(data, "bnec_pop")
  v_pos <- which(names(bnec_vars) == "cens_var")
  if (length(v_pos) != 1) {
    return(NULL)
  }
  normalise_cens(data[[v_pos]])
}

#' Normalise a brms censoring indicator to the integer codes brms uses
#'
#' Accepts the encodings \code{brms:::prepare_cens} accepts: partially matched
#' strings, logicals, or the integer codes. Reimplemented so that bayesnec
#' does not depend on a brms internal. An unrecognised value is returned as
#' \code{NA}, for brms to reject.
#'
#' @noRd
normalise_cens <- function(x) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.logical(x)) {
    return(ifelse(is.na(x), NA_integer_, ifelse(x, 1L, 0L)))
  }
  if (is.numeric(x)) {
    return(ifelse(x %in% c(-1, 0, 1, 2), as.integer(x), NA_integer_))
  }
  codes <- c(left = -1L, none = 0L, right = 1L, interval = 2L)
  vapply(as.character(x), function(i) {
    if (is.na(i) || !nzchar(i)) {
      return(NA_integer_)
    }
    hit <- which(startsWith(names(codes), i))
    if (length(hit) == 1) codes[[hit]] else NA_integer_
  }, integer(1), USE.NAMES = FALSE)
}

#' @noRd
add_brm_defaults <- function(
  brm_args,
  model,
  family,
  predictor,
  response,
  skip_check,
  custom_name,
  prior_type = "uninformative",
  asymptote_observed = TRUE,
  predictor_scale = "auto",
  x_control = NULL,
  x_control_fitted = NULL,
  model_survival = NULL,
  disp_spec = NULL,
  group_spec = NULL,
  level_spec = NULL,
  rate_response = FALSE,
  truncated_response = FALSE,
  tested_range = NULL,
  joint_source = NULL,
  brms_formula = NULL,
  model_data = NULL,
  tested_levels = NULL
) {
  # Recorded before anything below fills them in. A composed joint refit
  # rebuilds both from the per-level equations, and it must not overwrite a set
  # the caller wrote themselves. See compose_level_defaults().
  init_supplied <- "init" %in% names(brm_args)
  prior_supplied <- !is.null(brm_args$prior)
  if (!("chains" %in% names(brm_args))) {
    brm_args$chains <- 4
  }
  prior_draws_supplied <- "sample_prior" %in% names(brm_args)
  if (!prior_draws_supplied) brm_args$sample_prior <- "yes"
  if (!("iter" %in% names(brm_args))) {
    brm_args$iter <- 1e4
  }
  if (!("warmup" %in% names(brm_args))) {
    brm_args$warmup <- floor(brm_args$iter / 5) * 4
  }
  # Raise adapt_delta where a group-level offset can carry mu outside its
  # support: the likelihood then throws and Stan counts a divergent
  # transition. Raising adapt_delta reduces boundary crossings, but remains a
  # costly mitigation, so apply it only where needed.
  #
  # It is not needed where every deviation is applied on a scale it cannot
  # leave and the equation's mean lies between bot and top. Test that with
  # mu_confined_by_pars(), not ogl_transform_kind(), which misses the hormesis
  # equations on (0, Inf). An ogl term is the exception: ogl is untransformed
  # where ogl_transform_kind() refuses, so its answer decides.
  equations <- if (isTRUE(level_spec$composed)) level_spec$models else model
  group_is_bounded <- all(vapply(equations, function(m) {
    mu_confined_by_pars(m) &&
      (!isTRUE(group_spec$ogl) || !identical(ogl_transform_kind(m, family), "none"))
  }, logical(1)))
  if (!is.null(group_spec) && mu_is_constrained(family) && !group_is_bounded) {
    ctrl <- if ("control" %in% names(brm_args)) brm_args$control else list()
    if (!("adapt_delta" %in% names(ctrl))) {
      ctrl$adapt_delta <- 0.99
      brm_args$control <- ctrl
    }
  }
  # One bound covers a coefficient vector across the levels of a joint fit,
  # and the initial values drawn here must fall inside it. Take the smallest
  # gap over the levels, which gives the bound add_level_defaults() sets.
  if (is.null(tested_levels) && !is.null(level_spec) &&
        length(level_spec$groups) == length(predictor)) {
    tested_levels <- joint_level_predictors(level_spec, predictor)
  }
  hurdle_refit <- identical(joint_source$route, "hurdle")
  build_defaults <- function(supplied_pars = character(0)) {
    # The pooled equation must allow the asymptote priors inherited by the
    # first level or by each hurdle component. Each level is checked again
    # on its own data in joint_level_priors().
    if (!is.null(level_spec)) {
      earlier <- validate_priors(level_spec$source_priors[[1]], model,
                                 report_missing = FALSE)
      supplied_pars <- c(supplied_pars, supplied_curve_pars(earlier))
    } else if (hurdle_refit) {
      supplied_pars <- c(supplied_pars,
                         hurdle_inherited_pars(joint_source, family))
    }
    define_prior(
      model,
      family,
      predictor,
      response,
      prior_type = prior_type,
      asymptote_observed = asymptote_observed,
      predictor_scale = predictor_scale,
      x_control = x_control,
      x_control_fitted = x_control_fitted,
      model_survival = model_survival,
      disp_spec = disp_spec,
      group_spec = group_spec,
      rate_response = rate_response,
      truncated_response = truncated_response,
      tested_range = tested_range,
      supplied_pars = supplied_pars,
      tested_levels = tested_levels
    )
  }
  may_inherit <- hurdle_refit || (!is.null(level_spec) &&
                                   !isTRUE(level_spec$direct))
  priors <- validate_priors(brm_args$prior, model, prior_type,
                            asymptote_observed, may_inherit = may_inherit)
  if (is.null(priors)) {
    brm_args$prior <- build_defaults()
  } else {
    # A failure to build the defaults must not block a user's own prior.
    supplied <- supplied_curve_pars(priors)
    if (isTRUE(level_spec$composed)) {
      supplied <- supplied_curve_pars(level_spec$overrides[[1L]])
    }
    # Joint fits resolve the curve priors separately for each level or
    # component. Only the shared terms use the pooled defaults below.
    rebuild_curves <- !is.null(level_spec) || hurdle_refit
    default_priors <- try(build_defaults(supplied), silent = TRUE)
    brm_args$prior <- if (inherits(default_priors, "try-error")) {
      warn_unfilled_prior(priors, model, family, model_survival,
                          disp_spec, group_spec, rebuild_curves)
      priors
    } else {
      if (isTRUE(level_spec$composed)) {
        # add_level_defaults() supplies the curve priors under their tagged
        # names. Only shared terms can be missing from these pooled defaults.
        curve <- names(get(paste0("bf_", model))[[2]])
        default_priors <- default_priors[
          !(default_priors$class == "b" & default_priors$nlpar %in% curve), ]
      }
      report <- !rebuild_curves | default_priors$class != "b" |
        default_priors$nlpar %in% c(disp_pars(disp_spec), "ogl")
      # joint_hurdle_group_priors() resolves the inherited group priors.
      if (hurdle_refit && !is.null(group_spec) && !is.null(brms_formula) &&
          !is.null(model_data)) {
        report[default_priors$class == "sd"] <- FALSE
      }
      fill_missing_priors(
        priors, default_priors, model, prior_type, asymptote_observed,
        report = report,
        group_terms = if (!is.null(brms_formula) && !is.null(model_data)) {
          brms::get_prior(brms_formula, model_data, family = family)
        })
    }
  }
  if (hurdle_refit) {
    brm_args$prior <- joint_hurdle_priors(
      brm_args$prior, joint_source, family, predictor, response,
      prior_type, asymptote_observed, predictor_scale, x_control,
      x_control_fitted, tested_range, priors, brms_formula, model_data,
      group_spec, tested_levels = tested_levels)
  }
  # level_curve_starts() checks these bounds after resolving each level's
  # overrides, including where the caller supplied starting values.
  by_level <- needs_level_starts(level_spec, priors)
  if (!by_level) {
    check_transformed_par_bounds(brm_args$prior, group_spec, family)
  }
  # Search only where no `init` was supplied, whatever skip_check says: the
  # search result would overwrite the caller's values.
  if (!init_supplied && !by_level) {
    # amend() passes the family stored in the fit, which records Gamma as gamma.
    msg_tag <- canonical_fam_tag(family)
    model_tag <- if (is.null(model_survival) || identical(model_survival,
                                                          model)) {
      model
    } else {
      paste0(model, " (response) and ", model_survival, " (survival)")
    }
    message(paste0(
      "Finding initial values which allow the response to be",
      " fitted using a ",
      model_tag,
      " model and a ",
      msg_tag,
      " distribution."
    ))
    response_link <- response_link_scale(response, family)
    init_seed <- NULL
    if ("seed" %in% names(brm_args)) {
      init_seed <- brm_args$seed
    }
    # Remove the disp() parameters before the init search, which evaluates
    # only the mean curve. disp_inits() adds them back below; leaving them to
    # Stan's own random initialisation is not safe.
    # An Intercept can override the distribution but shares the vector's
    # bounds. Draw one start from the distribution brms uses.
    all_priors <- as.data.frame(brm_args$prior)
    all_priors <- shared_prior_bounds(all_priors[all_priors$class == "b", ])
    init_priors <- all_priors
    disp_par_names <- disp_pars(disp_spec)
    if (length(disp_par_names) > 0) {
      init_priors <- init_priors[!init_priors$nlpar %in% disp_par_names, ]
    }
    # The deviation intercepts (ogl, topgl, botgl) also have class "b".
    init_priors <- init_priors[!init_priors$nlpar %in%
                                 generated_term_names(), ]
    inits <- if (is_hurdle_family(family)) {
      # Two blocks with differently-scaled responses, primed separately then
      # merged. response_link_scale() is a no-op for hurdle_gamma under an
      # identity link, so the raw response is what the split needs.
      make_good_hurdle_inits(
        model,
        predictor,
        response,
        priors = init_priors,
        chains = brm_args$chains,
        family = family,
        dpar = hurdle_dpar(family),
        seed = init_seed,
        model_survival = model_survival,
        asymptote_observed = asymptote_observed
      )
    } else {
      make_good_inits(
        model,
        predictor,
        response_link,
        family = family,
        priors = init_priors,
        chains = brm_args$chains,
        seed = init_seed,
        asymptote_observed = asymptote_observed
      )
    }
    if (length(inits) == 1 && "random" %in% names(inits)) {
      inits <- inits$random
    }
    # Add the disp() inits only where the search returned per-chain values.
    # Pass the priors in force, the user's included, so that a bounded slope
    # starts inside its bounds: Stan refuses an initial value on the bound.
    if (length(disp_par_names) > 0 && !is.character(inits)) {
      d_init <- disp_inits(disp_spec, family, response, predictor = predictor,
                           prior_type = prior_type, priors = brm_args$prior,
                           rate_response = rate_response,
                           truncated_response = truncated_response)
      inits <- lapply(inits, function(chain) c(chain, d_init))
    }
    # Drop the init of a parameter whose prior is constant: Stan declares it a
    # transformed parameter, so the init initialises nothing. Include any
    # constant disp() prior too.
    if (!is.character(inits)) {
      # nzchar(), not !is.na(): brms records an absent nlpar as "", never NA.
      is_const <- is_constant_prior(all_priors$prior) & nzchar(all_priors$nlpar)
      const_pars <- paste0("b_", all_priors$nlpar[is_const])
      if (length(const_pars) > 0) {
        inits <- lapply(inits, function(chain) {
          chain[!names(chain) %in% const_pars]
        })
      }
    }
    brm_args$init <- inits
  }
  # Last, so that the curve coefficients it replicates are whatever the search
  # above settled on and the dispersion prior it appends cannot reach
  # make_inits(). See add_level_defaults().
  if (!is.null(level_spec)) {
    brm_args <- add_level_defaults(brm_args, level_spec, family, response,
                                   predictor = predictor,
                                   prior_type = prior_type,
                                   predictor_scale = predictor_scale,
                                   group_spec = group_spec,
                                   disp_spec = disp_spec,
                                   rate_response = rate_response,
                                   truncated_response = truncated_response,
                                   init_supplied = init_supplied,
                                   prior_supplied = prior_supplied,
                                   user_prior = priors,
                                   asymptote_observed = asymptote_observed,
                                   x_control = x_control,
                                   x_control_fitted = x_control_fitted)
  }
  # brms accepts partial matches and logical values for sample_prior.
  # A prior supplied from get_priors() can carry the same bound.
  sampling <- brm_args$sample_prior
  draws <- if (is.character(sampling)) {
    isTRUE(pmatch(sampling, "yes") == 1L)
  } else {
    isTRUE(as.logical(sampling))
  }
  if (draws && rare_beta_prior(brm_args$prior, level_spec)) {
    reason <- paste0("The upper bound on beta for ", model, " admits fewer",
                     " than one in a million draws from its normal prior.")
    if (prior_draws_supplied) {
      stop(reason, " Use sample_prior = \"no\" to avoid rejection sampling",
           " in Stan, or rescale the predictor.", call. = FALSE)
    }
    message(reason, " Setting sample_prior = \"no\" to avoid rejection",
            " sampling in Stan. The fitted prior is unchanged. Use",
            " sample_priors() for independent prior draws.")
    brm_args$sample_prior <- "no"
  }
  brm_args
}

#' @noRd
extract_formula <- function(x) {
  out <- try(x[["bayesnecformula"]], silent = TRUE)
  if (inherits(out, "try-error")) {
    NA
  } else {
    out
  }
}

#' Check new data against the family a refit uses, and correct them for it
#'
#' @param x A \code{\link[base]{list}} of \code{\link{prebayesnecfit}}
#' objects, one per model of the set being refitted.
#' @param data The data the refit is given: the caller's \code{newdata}, or
#' the fit's stored data where only a family was supplied.
#' @param family The family passed to \code{update()}, or \code{NULL}.
#' @param on_fit Whether the caller returns an object that stores the
#' substitution record; see \code{report_substitutions()}.
#' @param report Whether to print the substitution messages here.
#' \code{FALSE} leaves them to the caller, for example to name each level.
#'
#' @details Every check follows one family, the one the refit uses (see
#' \code{refit_family()}). No family is read off the data, so new data never
#' produce a change of family, and \code{changed_family} is \code{TRUE} only
#' where the caller supplied a family that differs from the fitted one.
#'
#' @return A named \code{\link[base]{list}}: \code{changed_family}, the
#' corrected \code{data}, and the \code{substitutions} record.
#'
#' @noRd
#' @importFrom stats model.frame
check_update_data <- function(x, data, family = NULL, on_fit = TRUE,
                              report = TRUE) {
  # Validate once, before the loop. A family update.bnecfit() has validated
  # already is returned unchanged.
  if (!is.null(family)) {
    family <- validate_family(family)
  }
  substitutions <- NULL
  for (i in seq_along(x)) {
    formula <- extract_formula(x[[i]])
    bdat <- model.frame(formula, data = data, run_par_checks = TRUE)
    model <- get_model_from_formula(formula)
    # Check against the family the refit uses: the one supplied, otherwise the
    # fit's own, which brms::update() keeps. Never read a family off the data.
    fam <- refit_family(x[[i]]$fit$family, family)
    # Refuse missing values before the bound check, so that a missing value is
    # reported as one and not as a response at a bound. Pass the fit's own
    # equation: an ecxflat fit may be refitted to a response at a bound, and a
    # curve equation may not.
    check_complete_cases(bdat)
    check_response_at_bound(bdat, fam, model = model)
    model <- check_models(model, fam, bdat)
    checked_df <- check_data(data = bdat, family = fam, model = model)
    # Write the corrections back to `data`, which is what brms::update() is
    # given. Take the record from the first model only: after the write-back,
    # later models see a response already off the boundary and record nothing.
    if (i == 1) {
      substitutions <- checked_df$substitutions
    }
    data <- write_back_checks(data, bdat, "y_var", checked_df$mod_dat$y)
  }
  # Report once, outside the loop. on_fit says whether the returned object
  # stores the record: a fit saved before bnec_record() existed does not, and
  # the message must not point to it. A refit reuses the fitted priors.
  if (report) {
    report_substitutions(substitutions, on_fit = on_fit, prints_priors = FALSE)
  }
  list(
    changed_family = family_changed(family, x[[1]]$fit$family),
    data = data,
    substitutions = substitutions
  )
}

#' Whether a family supplied to a refit differs from the fitted one
#'
#' @param supplied The validated family passed to \code{update()}, or
#' \code{NULL}.
#' @param fitted The family stored in the \code{brmsfit} being refitted.
#'
#' @details Takes no data, because only a supplied family can differ from the
#' fitted one. Families are compared through \code{family_signature()}.
#'
#' @return A \code{\link[base]{logical}} of length 1.
#'
#' @noRd
family_changed <- function(supplied, fitted) {
  !is.null(supplied) &&
    !identical(family_signature(supplied), family_signature(fitted))
}

#' The family a refit uses, under the tag bayesnec's checks key on
#'
#' @param fitted The family stored in the \code{brmsfit} being refitted.
#' @param supplied The validated family passed to \code{update()}, or
#' \code{NULL}.
#'
#' @details \code{brms::update()} keeps the stored family unless given
#' another, so new data are checked against that family. Nothing is read off
#' the data.
#'
#' The stored \code{brmsfamily} records Gamma as \code{gamma}, while
#' \code{check_data()} and \code{check_models()} key on \code{Gamma}, so the
#' tag is rewritten through \code{canonical_fam_tag()} on a copy. Only those
#' checks read the copy; it is never handed to \code{brms}.
#'
#' The stored family is not passed through \code{validate_family()}, which
#' would refuse a fit made by an earlier version on a link this version does
#' not support.
#'
#' @return An object of class \code{\link[stats]{family}}.
#'
#' @noRd
refit_family <- function(fitted, supplied = NULL) {
  if (!is.null(supplied)) {
    return(supplied)
  }
  fitted$family <- canonical_fam_tag(fitted)
  fitted
}

#' Refuse a refit family that the stored formula and priors cannot follow
#'
#' @param formula The \code{\link{bayesnecformula}} of the fit being refitted.
#' @param fitted The family stored in its \code{brmsfit}.
#' @param family The family the refit uses, from \code{refit_family()}.
#' @param data The data the refit is given, or \code{NULL}. Read only for a
#' variance-function \code{disp()} term, as \code{\link{bnec}} reads it.
#'
#' @details \code{update()} hands \pkg{brms} the stored formula and priors,
#' which name the distributional parameters of the fitted family. A
#' \code{disp()} term is checked as \code{\link{bnec}} checks it, and is also
#' refused where the refit family names its dispersion parameter differently,
#' because the stored sub-model names a parameter that family does not have. A
#' change that adds, removes or replaces the second block of a two-block family
#' is refused, because the stored formula holds the blocks of the fitted
#' family only.
#'
#' @return \code{NULL}, invisibly. Called for its error.
#'
#' @noRd
check_refit_family <- function(formula, fitted, family, data = NULL) {
  fit_tag <- canonical_fam_tag(fitted)
  fam_tag <- canonical_fam_tag(family)
  spec <- parse_disp_term(formula)
  if (!is.null(spec)) {
    response <- if (identical(spec$route, "B") && !is.null(data)) {
      disp_response(model.frame(formula, data = data), family)
    }
    check_disp_spec(spec, family, response = response)
    if (!identical(disp_dpar(fitted), disp_dpar(family))) {
      stop("The disp() term of this fit models \"", disp_dpar(fitted),
           "\", the dispersion parameter of the ", fit_tag, " family it was",
           " fitted with. update() reuses the stored formula and priors of",
           " that sub-model, and the ", fam_tag, " family names its",
           " dispersion parameter \"", disp_dpar(family), "\", so the",
           " sub-model cannot be refitted under it. Fit the model with bnec()",
           " and the new family, which builds the sub-model and its priors",
           " for that family.", call. = FALSE)
    }
    if (shape_in_reported_mean(formula, family)) {
      check_disp_count_truncation(formula, family)
    }
  }
  block_of <- function(tag) {
    if (is_hurdle_family(tag)) hurdle_dpar(tag) else NULL
  }
  if (!identical(block_of(fit_tag), block_of(fam_tag))) {
    describe <- function(tag) {
      if (is.null(block_of(tag))) {
        "a single block"
      } else {
        paste0("a second block, \"", block_of(tag), "\"")
      }
    }
    stop("The ", fit_tag, " family this model was fitted with has ",
         describe(fit_tag), ", and the ", fam_tag, " family has ",
         describe(fam_tag), ". update() reuses the stored formula and",
         " priors, which describe the blocks of the fitted family only, so",
         " the refit would not be the model bnec() builds for ", fam_tag,
         ". Fit the model with bnec() and the new family.", call. = FALSE)
  }
  invisible(NULL)
}

#' The tag and the links, which is what "a different family" means here
#'
#' @param family A \code{\link[stats]{family}}.
#'
#' @details The whole objects cannot be compared: \pkg{brms} stores a
#' \code{brmsfamily}, while \code{mod_fams} builds some families from
#' \pkg{stats}, and the two carry different components and closures.
#'
#' The tag is read through \code{canonical_fam_tag()}, because \pkg{brms}
#' records Gamma as \code{gamma}. A link the object does not record takes its
#' \pkg{brms} default: \code{stats::Gamma(link = "identity")} records no
#' \code{link_shape}, while the stored \code{brmsfamily} records
#' \code{link_shape = "log"}.
#'
#' @return A named \code{\link[base]{character}} vector.
#'
#' @importFrom brms brmsfamily
#'
#' @noRd
family_signature <- function(family) {
  tag <- canonical_fam_tag(family)
  char_links <- function(f) {
    links <- f[grepl("^link", names(f))]
    unlist(links[vapply(links, is.character, logical(1))])
  }
  links <- char_links(family)
  # NULL for a tag brms does not know, in which case the links are compared as
  # recorded.
  stock <- tryCatch(brmsfamily(tag), error = function(e) NULL)
  if (!is.null(stock)) {
    stock_links <- char_links(stock)
    unset <- setdiff(names(stock_links), names(links))
    links <- c(links, stock_links[unset])
  }
  c(family = tag, links[order(names(links))])
}

#' @noRd
clean_aterms <- function(data) {
  aterms <- c("^trials\\(", "^me\\(", "^mi\\(", "^mo\\(", "^se\\(", "^cs\\(")
  for (i in seq_along(aterms)) {
    has_aterm <- grepl(aterms[i], names(data))
    if (any(has_aterm)) {
      names(data)[has_aterm] <- names(data)[has_aterm] |>
        str2lang() |>
        (`[[`)(2) |>
        all.vars()
    }
  }
  data
}

#' @noRd
find_transformations <- function(data) {
  bnec_pop_vars <- attr(data, "bnec_pop")
  # remove aterms from data name
  data <- clean_aterms(data)
  unname(bnec_pop_vars[!bnec_pop_vars %in% names(data)])
}

#' Is one population variable written into the formula as a transformation?
#'
#' Answers for one variable, where \code{\link{find_transformations}} answers
#' for the whole formula: \code{crf(log(x))} must not mark the response as
#' transformed. The comparison is by position in \code{bnec_pop}, as
#' \code{\link{retrieve_var}} finds a variable; a test by name would call
#' \code{y} transformed in \code{y ~ crf(log(y))}.
#'
#' @noRd
pop_var_is_transformed <- function(data, var) {
  bnec_pop_vars <- attr(data, "bnec_pop")
  v_pos <- which(names(bnec_pop_vars) == var)
  if (length(v_pos) != 1 || v_pos > length(data)) {
    return(FALSE)
  }
  # trials(n) and the other brms aterms wrap a variable without transforming
  # it, so they are stripped before the comparison, as find_transformations()
  # does.
  !identical(names(clean_aterms(data))[v_pos], bnec_pop_vars[[v_pos]])
}

#' @noRd
cleaned_brms_summary <- function(brmsfit) {
  brmssummary <- summary(brmsfit, robust = TRUE)
  rownames(brmssummary$fixed) <- gsub(
    "\\_Intercept$",
    "",
    rownames(brmssummary$fixed)
  )
  brmssummary
}

#' @noRd
identical_value <- function(x, y) {
  if (identical(x, y)) {
    x
  } else {
    FALSE
  }
}

#' @noRd
#' @importFrom stats model.frame
check_data_equality <- function(mod_fits) {
  data_are_equal <- lapply(mod_fits, function(x) {
    fit_data <- x$fit$data
    # brms orders stored columns by their first appearance in the equation.
    # Hormesis and non-hormesis equations can therefore store the same data in
    # different orders, so compare columns by name rather than by position.
    fit_data <- fit_data[, order(names(fit_data)), drop = FALSE]
    as.matrix(fit_data)
  }) |>
    Reduce(f = identical_value) |>
    is.matrix()
  if (!data_are_equal) {
    stop(
      "Dataset values differ across fits. Datasets need to be identical ",
      "across the multiple fits."
    )
  }
  # this second check is needed for cases where a function is passed onto
  # one of the model variables via the formula, e.g. crf(log(x), ...)
  cols_are_equal <- lapply(mod_fits, function(x) {
    model.frame(x$bayesnecformula, x$fit$data) |>
      attr("terms") |>
      attr("factors") |>
      rownames() |>
      sort()
  }) |>
    Reduce(f = identical_value) |>
    is.character()
  if (!cols_are_equal) {
    stop(
      "Dataset column names differ across fits. Datasets need to be ",
      "identical across the multiple fits."
    )
  }
}

#' Retain columns omitted from a brms fit
#'
#' \code{brm()} stores only columns used by its model frame. Plotting may still
#' need a categorical design variable that the curve was pooled over, so keep
#' those omitted columns once on the returned bayesnec object. The rows are put
#' in fitted-data order here, while both frames are available, rather than left
#' for a later plotting call to align by position.
#'
#' @param object A \code{\link{bayesnecfit}} or
#' \code{\link{bayesmanecfit}} under construction.
#' @param data The data frame supplied for fitting.
#'
#' @return \code{object}, with a \code{retained_data} element when \code{data}
#' contains columns absent from the stored \code{brmsfit} data.
#' @noRd
retain_unused_data <- function(object, data) {
  fit_data <- if (is_bayesmanecfit(object)) {
    object$mod_fits[[1]]$fit$data
  } else {
    object$fit$data
  }
  unused <- setdiff(names(data), names(fit_data))
  if (length(unused) == 0) {
    object$retained_data <- NULL
    return(object)
  }
  rows <- match(rownames(fit_data), rownames(data))
  if (anyNA(rows)) {
    stop("The fitted rows could not be matched to the supplied data while ",
         "retaining unused columns. This should not happen; please report it.",
         call. = FALSE)
  }
  object$retained_data <- data[rows, unused, drop = FALSE]
  object
}

#' Retained columns on a derived fit
#'
#' Subsetting or reweighting a fitted model set does not change its rows. Keep
#' the unused columns without rebuilding them from a component \code{brmsfit},
#' where they are deliberately absent.
#'
#' @noRd
carry_retained_data <- function(object, source) {
  if (!is.null(source[["retained_data"]])) {
    object$retained_data <- source$retained_data
  }
  object
}

#' Retained columns shared by separately fitted models
#'
#' A reconstructed model set has one observation frame only when the retained
#' columns from its fitted models are identical. Keep that frame once on the
#' result. Different frames are reported and omitted because plotting could not
#' align one of them with every model in the set.
#'
#' Missing retained columns are ignored. This preserves the behaviour of
#' \code{c.bnecfit()} for objects saved before retained columns were introduced.
#'
#' @noRd
retain_shared_data <- function(object, fits) {
  retained <- Filter(Negate(is.null), lapply(fits, function(fit) {
    fit[["retained_data"]]
  }))
  if (length(retained) > 0 &&
      all(vapply(retained[-1], identical, logical(1), retained[[1]]))) {
    object$retained_data <- retained[[1]]
  } else if (length(retained) > 1) {
    message("The objects retain different unused data columns; the combined ",
            "fit will not retain them for plotting groups.")
  }
  object
}

#' @noRd
#' @importFrom chk chk_numeric
check_args_newdata <- function(resolution, x_range) {
  if (!is.numeric(resolution) || length(resolution) != 1 ||
      !is.finite(resolution) || resolution < 1 ||
      resolution != round(resolution)) {
    stop("Argument `resolution` must be a single whole number of at least 1,",
         " the number of predictor values in the grid.", call. = FALSE)
  }
  # The documented "not supplied" value, and the only NA accepted.
  if (length(x_range) == 1 && is.na(x_range)) {
    return(invisible(NULL))
  }
  chk_numeric(x_range)
  # A range with one end missing has no meaningful reading, so refuse it.
  if (any(is.na(x_range))) {
    stop("x_range must be either NA or fully specified; ",
         "it cannot contain NA alongside a value.", call. = FALSE)
  }
  invisible(NULL)
}

#' @noRd
newdata_eval <- function(object, resolution, x_range, x_values = NULL) {
  # Every model of a set shares the data, so one model gives the grid. A
  # hurdle fit takes it from the survival component, which sees every row and
  # so the full predictor range, and adds the growth component's disp()
  # columns, which the combined prediction needs.
  hurdle <- NULL
  if (is_bayesnechurdlefit(object)) {
    hurdle <- object
    object <- object$survival
  }
  if (inherits(object, "bayesmanecfit")) {
    model_set <- names(object$mod_fits)
    object <- grid_equation(object)
  }
  data <- model.frame(object$bayesnecformula, object$fit$data)
  bnec_pop_vars <- attr(data, "bnec_pop")
  if (!is.null(object$observed_group) && length(x_range) == 1L &&
      is.na(x_range)) {
    x_range <- c(control_x(object), max(object$level_x, na.rm = TRUE))
  }
  if (!is.null(x_values)) {
    resolution <- length(x_values)
    x_range <- range(x_values)
  }
  newdata <- bnec_newdata(object, resolution = resolution, x_range = x_range)
  if (!is.null(x_values)) {
    if (nrow(newdata) != length(x_values)) {
      stop("The requested grid has ", length(x_values), " points but ",
           "bnec_newdata() returned ", nrow(newdata), " rows.",
           call. = FALSE)
    }
    newdata[[bnec_pop_vars[["x_var"]]]] <- x_values
  }
  if (!is.null(object$observed_group)) {
    for (v in names(object$observed_group)) {
      newdata[[v]] <- object$observed_group[[v]][rep(1L, nrow(newdata))]
    }
  }
  if (!is.null(hurdle)) {
    newdata <- hurdle_disp_placeholders(newdata, hurdle)
  }
  x_vec <- newdata[[bnec_pop_vars[["x_var"]]]]
  list(newdata = newdata, x_vec = x_vec)
}

#' @noRd
newdata_eval_fitted <- function(
  object,
  resolution,
  x_range,
  make_newdata,
  fct_eval,
  ...
) {
  # One model gives the grid, as in newdata_eval(), and a hurdle fit takes it
  # from its survival component.
  hurdle <- NULL
  if (is_bayesnechurdlefit(object)) {
    hurdle <- object
    object <- object$survival
  }
  if (inherits(object, "bayesmanecfit")) {
    model_set <- names(object$mod_fits)
    object <- suppressMessages(pull_out(object, model = model_set[1]))
  }
  data <- model.frame(object$bayesnecformula, object$fit$data)
  bnec_pop_vars <- attr(data, "bnec_pop")
  dot_list <- list(...)
  if ("newdata" %in% names(dot_list) && make_newdata) {
    stop(
      "You cannot provide a \"newdata\" argument and set",
      " make_newdata = TRUE at the same time. Please use one or another.",
      " See details in help file ?",
      fct_eval
    )
  }
  if (!("newdata" %in% names(dot_list))) {
    if (make_newdata) {
      newdata <- bnec_newdata(
        object,
        resolution = resolution,
        x_range = x_range
      )
      if (!is.null(hurdle)) {
        newdata <- hurdle_disp_placeholders(newdata, hurdle)
      }
      x_vec <- newdata[[bnec_pop_vars[["x_var"]]]]
      if ("re_formula" %in% names(dot_list)) {
        message(
          "Argument \"re_formula\" ignored and set to NA because",
          " function bnec_newdata cannot guess random effect structure."
        )
      }
      re_formula <- NA
    } else {
      newdata <- NULL
      x_vec <- pull_brmsfit(object)$data[[bnec_pop_vars[["x_var"]]]]
      resolution <- "from raw data"
      if (!("re_formula" %in% names(dot_list))) {
        re_formula <- NULL
      } else {
        re_formula <- dot_list$re_formula
      }
    }
  } else {
    newdata <- dot_list$newdata
    x_vec <- newdata[[bnec_pop_vars[["x_var"]]]]
    resolution <- "from user-specified newdata"
    if (!("re_formula" %in% names(dot_list))) {
      re_formula <- NULL
    } else {
      re_formula <- dot_list$re_formula
    }
  }
  list(
    newdata = newdata,
    x_vec = x_vec,
    resolution = resolution,
    re_formula = re_formula
  )
}

#' Step function
#'
#' Returns 1 where \code{x} is above zero and 0 elsewhere. The ten equations
#' whose names begin \code{nec} use it in their formulas, as in
#' \code{step(x - nec)}, and it is exported so that \pkg{brms} can evaluate
#' those formulas in R. It masks \code{\link[stats:step]{stats::step()}}
#' while \pkg{bayesnec} is attached.
#'
#' @param x A \code{\link[base]{numeric}} vector.
#' @return A \code{\link[base]{numeric}} vector of 0 and 1, the length of
#' \code{x}.
#'
#' @examples
#' library(bayesnec)
#' step(c(-1, 0, 2))
#'
#' @export
step <- function(x) {
  as.numeric(x > 0)
}

#' Refuse a transformed parameter whose prior does not bound it to the support
#'
#' @param priors The prior set the fit will use, after any user rows have been
#' merged with the defaults.
#' @param group_spec The output of \code{\link{parse_group_terms}}.
#' @param family A \code{\link[stats]{family}} object.
#'
#' @details A group-level deviation on a transformed parameter is applied
#' multiplicatively. On \code{(0, 1)} the form is
#' \code{m e^o / (1 - m + m e^o)}, which is safe only while \code{m} is inside
#' \code{(0, 1)}. \code{\link{define_prior}} bounds the priors it generates,
#' but \code{\link{fill_missing_priors}} keeps a user row as written, so a user
#' prior with no \code{lb} or \code{ub} leaves the parameter unbounded.
#' Outside \code{[0, 1]} the form has a pole and returns large finite values
#' that Stan accepts, so such a prior is refused.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_transformed_par_bounds <- function(priors, group_spec, family) {
  kind <- par_transform_kind(family)
  if (is.null(group_spec) || identical(kind, "none") || is.null(priors)) {
    return(invisible(NULL))
  }
  transformed <- Filter(function(p) par_is_transformed(p, kind),
                        intersect(group_spec$nlpars, par_transform_pars()))
  if (length(transformed) == 0) {
    return(invisible(NULL))
  }
  pr <- as.data.frame(priors)
  support <- mu_support(family)
  need_ub <- is.finite(support[2])
  bad <- character(0)
  for (p in transformed) {
    row <- pr[pr$class == "b" & pr$nlpar == p, , drop = FALSE]
    if (nrow(row) == 0) {
      next
    }
    has_lb <- any(nzchar(row$lb) & !is.na(row$lb))
    has_ub <- any(nzchar(row$ub) & !is.na(row$ub))
    if (!has_lb || (need_ub && !has_ub)) {
      bad <- c(bad, p)
    }
  }
  if (length(bad) > 0) {
    bounds <- if (need_ub) "lb = 0 and ub = 1" else "lb = 0"
    stop("The prior(s) for ", paste0("\"", bad, "\"", collapse = "; "),
         " do not bound the parameter to the range the ",
         canonical_fam_tag(family),
         " mean is defined on. A group-level term on ",
         paste0("\"", bad, "\"", collapse = "; "),
         " applies its deviation multiplicatively, which is only defined while",
         " the parameter is inside that range. Add ", bounds,
         " to the prior, or drop the group-level term on it. See",
         " ?bayesnecformula.", call. = FALSE)
  }
  invisible(NULL)
}

#' Format the settings used to build default priors
#'
#' @param prior_type The \code{prior_type} of the call.
#' @param asymptote_observed The \code{asymptote_observed} of the call.
#'
#' @return A \code{\link[base]{character}} string.
#' @noRd
prior_switch_phrase <- function(prior_type, asymptote_observed) {
  paste0("prior_type = \"", prior_type, "\" and asymptote_observed = ",
         asymptote_observed)
}

#' Warn when a non-linear coefficient would have a flat prior
#'
#' @param priors A \code{\link[brms]{brmsprior}} supplied by the user.
#' @param model A \code{\link[base]{character}} string naming the model.
#' @param family The validated response family.
#' @param model_survival The survival equation, if different from \code{model}.
#' @param disp_spec,group_spec The dispersion and group terms of the formula.
#' @param rebuild_curves Whether the joint fit builds curve priors separately.
#'
#' @return \code{NULL}, invisibly. Called for the warning.
#' @noRd
warn_unfilled_prior <- function(priors, model, family, model_survival = NULL,
                                disp_spec = NULL, group_spec = NULL,
                                rebuild_curves = FALSE) {
  required <- if (!rebuild_curves) equation_par_names(model)
  if (!rebuild_curves && is_hurdle_family(family)) {
    if (is.null(model_survival)) model_survival <- model
    survival <- paste0(hurdle_dpar(family), equation_par_names(model_survival))
    required <- c(required, survival)
  }
  required <- c(required, disp_pars(disp_spec), if (isTRUE(group_spec$ogl)) "ogl")
  # A row can set bounds without specifying a distribution.
  supplied <- priors[!is.na(priors$prior) & nzchar(priors$prior), ]
  unset <- setdiff(required, supplied_curve_pars(supplied))
  if (length(unset) == 0) {
    return(invisible(NULL))
  }
  warning("The bayesnec default priors for model ", model,
          " could not be built. The supplied prior is used as written.",
          " It sets no prior for ", paste(unset, collapse = ", "),
          ". If fitting proceeds, brms uses a flat prior for each of them.",
          " Specify the missing priors in the prior argument.",
          call. = FALSE)
  invisible(NULL)
}

#' Fill a user-supplied prior set from the bayesnec defaults
#'
#' @param priors A \code{\link[brms]{brmsprior}} supplied by the user.
#' @param defaults A \code{\link[brms]{brmsprior}} from
#' \code{define_prior()}.
#' @param model A \code{\link[base]{character}} string naming the model.
#' @param prior_type The \code{prior_type} the defaults were built with.
#' @param asymptote_observed The \code{asymptote_observed} the defaults were
#' built with.
#' @param report Which rows of \code{defaults} to name in the warning. Joint
#' fits report curve priors after applying the overrides for each component.
#' @param group_terms The prior table from \code{brms::get_prior()}, evaluated
#' only for a supplied standard deviation specific to one grouping factor.
#'
#' @return An object of class \code{\link[brms]{brmsprior}}.
#' @noRd
fill_missing_priors <- function(priors, defaults, model,
                                prior_type = "uninformative",
                                asymptote_observed = TRUE, report = TRUE,
                                group_terms = NULL) {
  if (is.null(defaults) || nrow(defaults) == 0) {
    return(priors)
  }
  # Group-level standard deviations can share a name with a curve parameter.
  key <- function(p) paste(p$class, p$nlpar, p$dpar, p$group, sep = "\r")
  # A bound on an sd limits the distribution inherited from its parent.
  has_prior <- priors$class != "sd" | nzchar(priors$prior)
  missing <- !key(defaults) %in% key(priors)[has_prior]
  # A prior for one grouping factor leaves the pooled default in force for
  # any other factor on the same parameter. brms expands nested groups here.
  terms <- uncovered <- NULL
  if (any(priors$class == "sd" & nzchar(priors$group)) &&
      !is.null(group_terms)) {
    sd <- priors[priors$class == "sd" & has_prior, ]
    terms <- sd_group_terms(group_terms)
    group_key <- function(p) paste(p$nlpar, p$group, sep = "\r")
    uncovered <- !group_key(terms) %in% group_key(sd)
    missing <- missing & (defaults$class != "sd" |
                            defaults$nlpar %in% terms$nlpar[uncovered])
  }
  if (!any(missing)) {
    return(priors)
  }
  add <- defaults[missing & report, , drop = FALSE]
  named <- add$nlpar
  sd_rows <- add$class == "sd" & nzchar(named)
  named[sd_rows] <- sd_prior_labels(named[sd_rows], terms, uncovered)
  named[!nzchar(named)] <- add$class[!nzchar(named)]
  warn_default_priors(named, model, prior_type, asymptote_observed)
  # Retain user bounds on the pooled sd without duplicating its row.
  fill <- match(key(priors), key(defaults))
  bounded <- !has_prior & !is.na(fill) & missing[fill]
  if (any(bounded)) {
    priors$prior[bounded] <- defaults$prior[fill[bounded]]
    missing[fill[bounded]] <- FALSE
  }
  out <- rbind(priors, defaults[missing, , drop = FALSE])
  rownames(out) <- NULL
  out
}

# brms lists each group and its Intercept separately.
sd_group_terms <- function(terms) {
  terms <- as.data.frame(terms)
  terms[terms$class == "sd" & nzchar(terms$group) & !nzchar(terms$coef),
        , drop = FALSE]
}

# Name the grouping factors when only some of them use the default.
sd_prior_labels <- function(nlpar, terms, used) {
  labels <- paste0("sd(", nlpar, ")", recycle0 = TRUE)
  if (is.null(terms)) return(labels)
  for (i in seq_along(nlpar)) {
    rows <- terms$nlpar == nlpar[i]
    if (all(used[rows])) next
    groups <- unique(terms$group[rows & used])
    labels[i] <- paste0(labels[i], " for ", paste(groups, collapse = ", "))
  }
  labels
}

#' @noRd
warn_default_priors <- function(named, model, prior_type, asymptote_observed) {
  if (!length(named)) return(invisible(NULL))
  warning("The prior supplied for model ", model, " has no entry for ",
          paste0(named, collapse = ", "),
          ". Using the bayesnec default for ",
          if (length(named) > 1) "those parameters" else "that parameter",
          " under ", prior_switch_phrase(prior_type, asymptote_observed),
          ". See ?get_priors to inspect the full set.",
          call. = FALSE)
  invisible(NULL)
}

#' The predictor of a formula's crf() term, as the model frame reads it
#'
#' Shared by \code{sub_x_transformation()}, which applies it to an estimate,
#' and \code{inline_x_transform()}, which decides whether the estimators
#' invert it, so that an estimate is inverted exactly where it was put on a
#' transformed scale.
#'
#' The predictor is read by \code{formula_x_reading()}, as the model frame
#' and the \pkg{brms} formula read it, so \code{crf((log(x)))} gives
#' \code{log(x)}. Do not evaluate the written text instead: the estimates
#' would then be put on a different scale from the one the model was fitted
#' on.
#'
#' @param formula A \code{\link{bayesnecformula}}.
#'
#' @return The expression as a call, such as \code{log(x + 1)}, or a symbol
#' where the predictor is named untransformed. Where the reading names no
#' single variable, the expression as written.
#'
#' @importFrom stats terms
#' @noRd
crf_x_call <- function(formula) {
  x_str <- grep("crf(", labels(terms(formula)), fixed = TRUE, value = TRUE)
  x_call <- str2lang(eval(parse(text = x_str)))
  reading <- formula_x_reading(x_call)
  if (is.null(reading)) x_call else reading
}

#' A crf() predictor as a model formula reads it
#'
#' The variable \code{stats::terms()} finds in the predictor, which is the
#' column \code{stats::model.frame()} builds and the expression the
#' \pkg{brms} formula is written in. Enclosing parentheses and a unary plus
#' are dropped, so \code{(log(x))} and \code{+x} give \code{log(x)} and
#' \code{x}. An operator at the top is formula syntax: \code{x - 1},
#' \code{x^2} and \code{-x} all give \code{x}. Inside a call, or under
#' \code{I()}, it is arithmetic.
#'
#' @param expr The predictor, as a call or a symbol.
#'
#' @return A call or a symbol, or \code{NULL} where the reading names no
#' variable or more than one. An error where \code{stats::terms()} refuses
#' \code{expr}, as it refuses \code{x^0.5}.
#'
#' @importFrom stats terms as.formula
#' @noRd
formula_x_reading <- function(expr) {
  vars <- attr(terms(as.formula(call("~", expr))), "variables")
  vars <- as.list(vars)[-1]
  if (length(vars) == 1) vars[[1]] else NULL
}

#' Put an estimate read off the prediction grid back on the fitted scale
#'
#' The prediction grid is built on the raw predictor column, so an x value
#' read off it is on the raw scale. Applying the formula's own transformation
#' puts it on the fitted scale, so that an inline \code{crf(log(x))} and a
#' pre-computed \code{log_x} column agree.
#'
#' Substitute for the predictor variable, not for the first argument of the
#' call: in \code{crf(log(x + 1))} that argument is \code{x + 1}. A
#' \code{crf()} call naming more than one variable is refused, because there
#' is no single predictor to substitute for.
#'
#' @param value A \code{\link[base]{numeric}} vector on the raw predictor
#' scale.
#' @param formula A \code{\link{bayesnecformula}}.
#'
#' @return A \code{\link[base]{numeric}} vector on the fitted scale.
#'
#' @importFrom stats setNames
#' @noRd
sub_x_transformation <- function(value, formula) {
  x_call <- crf_x_call(formula)
  if (!inherits(x_call, "call")) {
    return(value)
  }
  x_vars <- all.vars(x_call)
  if (length(x_vars) != 1) {
    stop("The crf() term ", deparse(x_call), " names ", length(x_vars),
         " variables, so there is no single predictor to put the estimate ",
         "back on the scale of. Compute the transformation into its own ",
         "column and name that column in crf() instead.", call. = FALSE)
  }
  sub_list <- setNames(list(quote(.bnec_x_value)), x_vars)
  # Evaluate in the formula's environment, so that a function the user
  # defined, as in crf(squared(x)), is found.
  eval(do.call("substitute", list(x_call, sub_list)),
       list(.bnec_x_value = value), enclos = formula_env(formula))
}

#' The x value at which a curve first crosses a reference response
#'
#' Interpolates linearly between the two grid points that bracket the
#' crossing. Returns \code{NA} where the curve does not reach the reference
#' within the predictor range, since the estimate is not identified there.
#'
#' A curve at or below the reference at the first grid point returns
#' \code{x_start}: a search for a sign change cannot tell it from a curve that
#' never reaches the reference. This also covers a hormetic curve that starts
#' below the reference, whose first crossing would be on its rising limb. A
#' curve that starts above a reference anchored on the control crosses only on
#' its descending limb.
#'
#' @param y A \code{\link[base]{numeric}} vector, one draw's predicted curve
#' over \code{x_vec}.
#' @param reference A \code{\link[base]{numeric}} value, the response level
#' sought.
#' @param x_vec A \code{\link[base]{numeric}} vector of predictor values.
#' @param x_start The value returned where the curve has already reached the
#' reference at the first grid point. The default \code{NA_real_} suits an ECx
#' reference, which cannot be met before the grid begins. The NSEC callers pass
#' the control concentration, which is the estimate for such a draw.
#' @return A \code{\link[base]{numeric}} value, or \code{NA}.
#'
#' @noRd
crossing_x <- function(y, reference, x_vec, x_start = NA_real_) {
  if (all(is.na(y)) || is.na(reference)) {
    return(NA_real_)
  }
  # Check y[1]: x_start applies only when the curve meets the reference at
  # the grid start. A missing first prediction cannot establish that.
  if (!is.na(y[1]) && y[1] <= reference) {
    return(x_start)
  }
  # nsec_from_posterior() can pass a single value where x_range leaves one
  # grid point, which has no interval to search.
  if (length(y) < 2) {
    return(NA_real_)
  }
  val <- suppressWarnings(min(zero_crossings(y - reference)))
  if (!is.finite(val)) {
    return(NA_real_)
  }
  floor_x <- x_vec[floor(val)]
  ceiling_x <- x_vec[ceiling(val)]
  floor_x + (val - floor(val)) * (ceiling_x - floor_x)
}

#' The positions at which a series crosses zero
#'
#' Finds the roots of the linear interpolant of \code{v} over its index. The
#' interpolant is evaluated at 101 equally spaced positions, a root is sought
#' with \code{\link[stats]{uniroot}} between each pair that change sign, and
#' a position at which it is exactly zero is a root too.
#'
#' @param v A \code{\link[base]{numeric}} vector of length 2 or more.
#'
#' @return A \code{\link[base]{numeric}} vector of positions on the index
#' scale of \code{v}, or \code{NA} where there is none.
#' @noRd
zero_crossings <- function(v) {
  # Keep this identical to modelbased::zero_crossings(), which it replaces:
  # any change to the search moves every ECx and NSEC.
  f <- stats::approxfun(seq_along(v), v)
  positions <- seq(1, length(v), length.out = 101)
  values <- f(positions)
  roots <- positions[which(values == 0)]
  sign_change <- which(values[1:100] * values[2:101] < 0)
  for (i in sign_change) {
    roots <- c(roots, stats::uniroot(f, lower = positions[i],
                                     upper = positions[i + 1])$root)
  }
  if (length(roots) == 0) {
    return(NA)
  }
  roots
}

#' Refuse a resolution that defines no interval
#'
#' A grid of one point has no interval, so no estimate can be read off it.
#' Call this where a call that will build such a grid is first seen, so that
#' \code{bnec()} refuses before any model is fitted. It does not belong in
#' \code{check_args_newdata()}: \code{bnec_newdata()} accepts
#' \code{resolution = 1}.
#'
#' @param resolution The number of grid points requested.
#'
#' @return \code{NULL}, invisibly.
#' @noRd
check_resolution <- function(resolution) {
  if (!is.numeric(resolution) || length(resolution) != 1L ||
      !is.finite(resolution) || resolution != round(resolution)) {
    stop("Argument `resolution` must be one whole number, the number of ",
         "grid points.", call. = FALSE)
  }
  if (resolution < 2) {
    stop("Argument `resolution` must be at least 2; a single grid point ",
         "defines no interval to read an estimate from.", call. = FALSE)
  }
  invisible(NULL)
}

#' The predictor value the control is read at
#'
#' The control recorded at fitting, or else the lowest \emph{observed} value
#' of the predictor named in \code{crf()}, on the scale the user supplied it
#' on. It is read from the data, not from the
#' prediction grid, so that \code{x_range} does not change it or any estimate
#' anchored on it. A \code{\link{bayesnechurdlefit}} reads it from the
#' survival component, which sees every concentration tested.
#'
#' @param object A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}} or
#' \code{\link{bayesnechurdlefit}}.
#'
#' @return A \code{\link[base]{numeric}} value.
#'
#' @noRd
control_x <- function(object) {
  recorded <- recorded_x_control(object)
  if (!is.null(recorded)) {
    return(recorded)
  }
  observed_low_x(object)
}

#' Whether a call-time control is the one recorded at fitting
#'
#' \code{bnec()} reported that control if it lies below the data, so the
#' estimators do not warn about it again.
#'
#' @param object A fitted bayesnec object.
#' @param value One number.
#' @return A \code{\link[base]{logical}} value.
#' @noRd
is_recorded_control <- function(object, value) {
  stated <- recorded_x_control(object)
  !is.null(stated) && isTRUE(as.numeric(value) == as.numeric(stated))
}

#' The lowest observed concentration of a fit, whatever its control
#'
#' @param object A \code{\link{bayesnecfit}}, \code{\link{bayesmanecfit}},
#' \code{\link{bayesnechurdlefit}}, observed level or joint level.
#' @return A \code{\link[base]{numeric}} value on the recorded scale.
#' @noRd
observed_low_x <- function(object) {
  if (!is.null(object$observed_group) && length(object$level_x)) {
    return(min(object$level_x))
  }
  grid_obj <- object
  if (is_bayesnechurdlefit(grid_obj)) {
    grid_obj <- grid_obj$survival
  }
  if (inherits(grid_obj, "bayesmanecfit")) {
    grid_obj <- grid_equation(grid_obj)
  }
  lowest_observed_x(grid_obj)
}

#' The control concentration explicitly recorded at fitting
#'
#' An older fit has no such record and continues to use its lowest observed
#' concentration. A model set reads its first equation after the controls of
#' its equations have been checked for agreement.
#'
#' @param object A fitted bayesnec object.
#' @return A number, or \code{NULL} for the observed-data default.
#' @noRd
recorded_x_control <- function(object) {
  if (!is.list(object)) return(NULL)
  if (is_bayesnechurdlefit(object)) {
    object <- object$survival
  }
  if (inherits(object, "bayesmanecfit")) {
    if (is.null(object$mod_fits[[1]])) return(NULL)
    object <- grid_equation(object)
  }
  if (!is.null(object$x_control)) {
    return(object$x_control)
  }
  object$call_args$x_control
}

#' A stated control on the fitted predictor scale
#'
#' A model frame holds the predictor after the \code{crf()} transformation, so
#' compare a stated control with it only through this.
#'
#' @param x_control The stated control on the recorded scale, or \code{NULL}.
#' @param formula The formula whose \code{crf()} term gives the transformation.
#' @return A number, or \code{NULL}.
#' @noRd
fitted_x_control <- function(x_control, formula) {
  if (is.null(x_control)) {
    return(NULL)
  }
  as.numeric(sub_x_transformation(x_control, formula))
}

#' Validate a control concentration before fitting
#'
#' @param x_control The requested control on the recorded scale, or
#' \code{NULL}.
#' @param formula The formula whose predictor transformation is fitted.
#' @param predictor The observed predictor on the fitted scale, as read from
#' the model frame.
#' @param x_range The requested prediction range, on the recorded scale.
#' @param predictor_scale The predictor-scale declaration.
#' @param report Whether to report extrapolation below the data.
#' @return The control, invisibly, or \code{NULL}.
#' @noRd
check_fit_x_control <- function(x_control, formula, predictor, x_range = NA,
                                predictor_scale = "auto", report = TRUE) {
  if (is.null(x_control)) {
    return(invisible(NULL))
  }
  if (!is.numeric(x_control) || length(x_control) != 1L ||
      !is.finite(x_control)) {
    stop("`x_control` must be NULL or one finite number.", call. = FALSE)
  }
  transformed <- tryCatch(
    suppressWarnings(fitted_x_control(x_control, formula)),
    error = function(e) NA_real_
  )
  if (length(transformed) != 1L || !is.finite(transformed)) {
    stop("`x_control = ", x_control, "` is not finite under the crf()",
         " predictor transformation.", call. = FALSE)
  }
  predictor_scale <- validate_predictor_scale(predictor_scale,
                                              c(transformed, predictor))
  # define_prior() clamps the nec and ec50 lower bound at 0 on a concentration
  # predictor, so a negative control there would not be the bound.
  if (transformed < 0 && !predictor_is_logged(predictor, predictor_scale)) {
    stop("`x_control = ", x_control, "` is ",
         if (isTRUE(all.equal(transformed, as.numeric(x_control)))) "negative"
         else paste0(signif(transformed, 3),
                     " on the transformed predictor scale"),
         ", but the predictor is",
         " treated as a concentration, which has no value below zero. Use",
         " `predictor_scale = \"log\"` if the predictor is already logged.",
         call. = FALSE)
  }
  if (transformed >= max(predictor)) {
    stop("`x_control` must be below the highest observed concentration.",
         call. = FALSE)
  }
  if (!all(is.na(x_range)) &&
      !isTRUE(all.equal(min(x_range), as.numeric(x_control)))) {
    stop("The lower end of `x_range` must equal `x_control` when both are",
         " supplied.", call. = FALSE)
  }
  if (report && transformed < min(predictor)) {
    message("The control at ", signif(x_control, 3), " is below the lowest",
            " observed concentration; the curve from the control to the data",
            " is extrapolated.")
  }
  invisible(as.numeric(x_control))
}

#' The first equation of a model set, for reading its data and grid
#'
#' Every equation of a set shares the data, so the first gives the grid. It is
#' not expanded, so it holds only the brms fit and the formula.
#'
#' @param object A model set.
#' @return A single fit without stored summaries.
#' @noRd
grid_equation <- function(object) {
  allot_class(object$mod_fits[[1]], c("bayesnecfit", "bnecfit"))
}

#' Choose the control concentration and search grid
#' @param object A single fit or one observed level.
#' @param x_control \code{"own"}, \code{"shared"}, or one number.
#' @param x_range The requested prediction range.
#' @return A list with the control value and prediction range.
#' @noRd
resolve_x_control <- function(object, x_control, x_range) {
  if (is.character(x_control) && length(x_control) == 1L &&
      !is.na(x_control) && x_control %in% c("own", "shared")) {
    return(list(value = control_x(object), x_range = x_range))
  }
  if (!is.numeric(x_control) || length(x_control) != 1L ||
      !is.finite(x_control)) {
    stop("`x_control` must be \"own\", \"shared\", or one finite number.",
         call. = FALSE)
  }
  grid_obj <- object
  if (is_bayesnechurdlefit(grid_obj)) {
    grid_obj <- grid_obj$survival
  }
  if (inherits(grid_obj, "bayesmanecfit")) {
    grid_obj <- grid_equation(grid_obj)
  }
  check_control_finite(object, x_control)
  low <- observed_low_x(object)
  high <- if (length(grid_obj$level_x)) max(grid_obj$level_x) else {
    frame <- stats::model.frame(grid_obj$bayesnecformula,
                                data = grid_obj$fit$data)
    x_var <- attr(frame, "bnec_pop")[["x_var"]]
    max(grid_obj$fit$data[[x_var]])
  }
  if (!is.na(x_range[1])) high <- max(x_range)
  if (x_control >= high) {
    stop("`x_control` must be below the highest concentration in the",
         " prediction range.", call. = FALSE)
  }
  if (x_control < low && !isTRUE(attr(x_control, "warned")) &&
      !is_recorded_control(object, x_control)) {
    warning("The control at ", signif(x_control, 3), " is below the lowest",
            " observed concentration, ", signif(low, 3),
            "; the curve from the control to the data is extrapolated.",
            call. = FALSE)
  }
  if (!is.na(x_range[1]) &&
      !isTRUE(all.equal(min(x_range), as.numeric(x_control))) &&
      first_in_call("x_control_range")) {
    message("The prediction range starts at `x_control` = ",
            signif(x_control, 3), ", which replaces the lower end of ",
            "`x_range`, ", signif(min(x_range), 3), ".")
  }
  list(value = as.numeric(x_control), x_range = c(x_control, high))
}

#' The lowest observed predictor value of one fit
#'
#' The control where none was recorded at fitting, and the value a call-time
#' control is compared with. One level of a joint refit reads its own lowest
#' concentration, not the lowest of every level together. See
#' \code{joint_level_x()}.
#'
#' @param grid_obj A \code{\link{bayesnecfit}}, already taken from its model
#' set or hurdle fit.
#' @param x_var The predictor's column name, or \code{NULL} to find it from the
#' formula.
#'
#' @return A \code{\link[base]{numeric}} value.
#'
#' @importFrom stats model.frame
#' @noRd
lowest_observed_x <- function(grid_obj, x_var = NULL) {
  if (!is.null(grid_obj$observed_group)) {
    return(min(grid_obj$level_x))
  }
  if (inherits(grid_obj, "bayesnecjointlevel") && length(grid_obj$level_x)) {
    return(min(grid_obj$level_x))
  }
  if (is.null(x_var)) {
    mod_dat <- model.frame(grid_obj$bayesnecformula, grid_obj$fit$data)
    x_var <- attr(mod_dat, "bnec_pop")[["x_var"]]
  }
  min(grid_obj$fit$data[[x_var]])
}

#' The NSEC of each draw
#'
#' The concentration at which each draw's curve reaches the reference, sought
#' from the control upward.
#'
#' A draw whose control is at or below the reference takes a later decreasing
#' crossing if it has one. With no crossing, it takes the control concentration
#' unless its response first changes away from the effect and later rises above
#' the reference. That draw shows no decreasing effect in the searched range.
#'
#' Only the grid above the control is searched, because the reference is
#' defined there. Where the grid reaches the control, the control posterior
#' becomes the first column, so that a draw crossing within the first grid
#' step is not lost.
#'
#' @param post A draws by grid \code{\link[base]{matrix}} of predicted means.
#' @param reference A \code{\link[base]{numeric}} value, the \code{sig_val}
#' quantile of the control posterior.
#' @param x_vec A \code{\link[base]{numeric}} vector of predictor values, the
#' columns of \code{post}.
#' @param x_control A \code{\link[base]{numeric}} value, the predictor value
#' the control is read at, from \code{control_x()}.
#' @param control A \code{\link[base]{numeric}} vector, the control posterior,
#' one value per row of \code{post}, being the predicted mean at
#' \code{x_control} and the vector \code{reference} is a quantile of.
#'
#' @return A \code{\link[base]{numeric}} vector, one value per draw, \code{NA}
#' where the curve does not reach the reference at any tested concentration.
#' The \code{at_control} attribute flags draws assigned to the control by
#' this rule.
#' @noRd
nsec_from_posterior <- function(post, reference, x_vec, x_control, control) {
  if (length(control) != nrow(post)) {
    stop("The control posterior has ", length(control), " values and the ",
         "prediction has ", nrow(post), " draws.", call. = FALSE)
  }
  keep <- x_vec > x_control
  if (!any(keep)) {
    # Reached by an x_range at or below the control value, or by a
    # resolution of 1. Refuse rather than return a vector of NA.
    stop("The prediction grid holds no concentration above ",
         signif(x_control, 3), ", the control value of the predictor, ",
         "so there is nothing above the control to read the NSEC from. Check ",
         "x_range, and that resolution is at least 2.", call. = FALSE)
  }
  if (min(x_vec) <= x_control) {
    # The grid reaches the control, so start the search there, with the
    # control posterior as the first column.
    x_kept <- c(x_control, x_vec[keep])
    post <- cbind(control, post[, keep, drop = FALSE])
  } else {
    # The grid begins above the control. The stretch between the two was not
    # asked for, so it is not searched and not interpolated across: a draw that
    # crossed there is NA, reported separately from the draws that never cross.
    x_kept <- x_vec
  }
  below_range <- logical(nrow(post))
  at_control <- logical(nrow(post))
  out <- vapply(seq_len(nrow(post)), function(i) {
    y <- post[i, ]
    val <- nsec_decreasing_crossing(y, reference, x_kept)
    if (!is.na(val)) {
      return(val)
    }
    if (!is.na(control[i]) && control[i] <= reference) {
      if (nsec_first_change_away(c(control[i], y)) &&
          any(is.finite(y) & y > reference)) {
        return(NA_real_)
      }
      at_control[i] <<- TRUE
      return(x_control)
    }
    if (!is.na(post[i, 1]) && post[i, 1] <= reference) {
      below_range[i] <<- TRUE
    }
    NA_real_
  }, numeric(1))
  attr(out, "n_below_range") <- sum(below_range)
  # A censoring record needs to know which draws, not only how many.
  attr(out, "below_range") <- below_range
  attr(out, "at_control") <- at_control
  attr(out, "x_searched_from") <- x_kept[1]
  out
}

#' The first decreasing crossing of an NSEC reference
#'
#' @param y One predicted curve.
#' @param reference The control-response quantile.
#' @param x_vec The concentrations used for `y`.
#'
#' @return The interpolated concentration, or `NA`.
#' @noRd
nsec_decreasing_crossing <- function(y, reference, x_vec) {
  d <- y - reference
  n <- length(d)
  if (n < 2L || is.na(reference)) {
    return(NA_real_)
  }
  j <- which(is.finite(d[-n]) & is.finite(d[-1L]) &
             d[-n] >= 0 & d[-1L] < 0)
  if (!length(j)) {
    return(NA_real_)
  }
  j <- j[1L]
  x_vec[j] + d[j] / (d[j] - d[j + 1L]) * (x_vec[j + 1L] - x_vec[j])
}

#' Whether a curve first changes away from a decreasing effect
#'
#' @param y One predicted curve.
#'
#' @return A flag.
#' @noRd
nsec_first_change_away <- function(y) {
  y <- y[is.finite(y)]
  tolerance <- 1e-8 * max(0, abs(y))
  step <- diff(y)
  step <- step[abs(step) > tolerance]
  length(step) > 0L && step[1L] > 0
}

#' Does the family have a lower bound on the response?
#'
#' Used to decide whether \code{type = "relative"} has a finite denominator
#' for an equation with no \code{bot} parameter. Such an equation tends to
#' zero, so its theoretical asymptote is 0 under any family whose support is
#' bounded below; under a family whose support is not, there is no bound and
#' no denominator. Of the families \code{\link{bnec}} accepts, \code{gaussian}
#' is the only one unbounded below.
#'
#' @param family A \code{\link[stats]{family}} object.
#'
#' @return A \code{\link[base]{logical}} value.
#' @noRd
family_has_lower_bound <- function(family) {
  !(family$family %in% c("gaussian", "student"))
}

# The control row must retain grid columns such as trials and rate denominators.
control_newdata <- function(object, newdata, x_at = NULL) {
  grid_obj <- object
  if (is_bayesnechurdlefit(grid_obj)) {
    grid_obj <- grid_obj$survival
  }
  if (inherits(grid_obj, "bayesmanecfit")) {
    grid_obj <- grid_equation(grid_obj)
  }
  mod_dat <- model.frame(grid_obj$bayesnecformula, grid_obj$fit$data)
  x_var <- attr(mod_dat, "bnec_pop")[["x_var"]]
  control_nd <- newdata[1, , drop = FALSE]
  if (is.null(x_at)) {
    x_at <- control_x(object)
  }
  control_nd[[x_var]] <- x_at
  control_nd
}

#' The posterior of the fitted control, one value per draw, read at
#' \code{control_x()} rather than at the first grid point.
#'
#' @param object A \code{\link{bayesnecfit}}.
#' @param newdata The prediction grid, used as the template for the control row.
#' @param epred_fun A function taking a \code{newdata} and returning the
#' posterior expectation matrix.
#' @param x_at The concentration to read the control at. \code{NULL} means
#' \code{control_x(object)}. A two-block fit must pass the same value for both
#' blocks, or their product is not a prediction at one concentration.
#'
#' @return A \code{\link[base]{numeric}} vector, one value per draw.
#' @noRd
control_posterior <- function(object, newdata, epred_fun, x_at = NULL) {
  epred_fun(control_newdata(object, newdata, x_at))[, 1]
}

curve_control_prediction <- function(object, newdata, dpar, re_formula,
                                     x_at) {
  control_nd <- control_newdata(object, newdata, x_at)
  both <- plot_cached_epred(object, rbind(newdata, control_nd), dpar,
                            re_formula)
  # Keep the control last so grid columns retain their original order.
  list(curve = both[, seq_len(nrow(newdata)), drop = FALSE],
       control = both[, nrow(newdata) + 1L])
}

start_plot_epred_cache <- function(add_ecx, add_nsec) {
  if (!add_ecx || !add_nsec ||
      !is.null(getOption("bayesnec.plot_epred_cache"))) return(NULL)
  cache <- new.env(parent = emptyenv())
  cache$entries <- list()
  cache$mode <- NULL
  cache$dir <- tempfile("bayesnec-plot-epred-")
  dir.create(cache$dir)
  options(bayesnec.plot_epred_cache = cache)
  cache
}

stop_plot_epred_cache <- function(cache) {
  if (is.null(cache)) return(invisible(NULL))
  options(bayesnec.plot_epred_cache = NULL)
  unlink(cache$dir, recursive = TRUE)
  invisible(NULL)
}

plot_cached_epred <- function(object, newdata, dpar, re_formula) {
  cache <- getOption("bayesnec.plot_epred_cache")
  if (!is.null(cache) && identical(cache$mode, "replay")) {
    for (entry in cache$entries) {
      if (identical(entry$fit, object$fit) &&
          identical(entry$newdata, newdata) &&
          identical(entry$dpar, dpar) &&
          identical(entry$re_formula, re_formula)) {
        return(readRDS(entry$path))
      }
    }
  }
  out <- joint_hurdle_epred(object, newdata, dpar, re_formula = re_formula)
  if (!is.null(cache) && identical(cache$mode, "record")) {
    # Keep plot blocks on disk so large fits do not retain every matrix.
    path <- file.path(cache$dir, paste0(length(cache$entries) + 1L, ".rds"))
    saveRDS(out, path, compress = FALSE)
    cache$entries[[length(cache$entries) + 1L]] <- list(
      fit = object$fit, newdata = newdata, dpar = dpar,
      re_formula = re_formula, path = path
    )
  }
  out
}

#' Bring an estimate onto the scale the predictor axis is drawn on
#'
#' Where the predictor is not transformed, \code{xform} is applied as it is to
#' the axis. Where it is, the estimate is mapped with the caller's
#' \code{xform}, or with \code{recorded_x_map()} where that is
#' \code{identity}. The plots take a default estimate from the estimators
#' instead, which return it on the recorded scale already; see
#' \code{plot_reads_recorded()}.
#'
#' The map is applied through \code{remap_summary()}, so that a decreasing one
#' keeps the interval in order and the censoring marks correct.
#'
#' @param values A \code{\link[base]{numeric}} vector on the fitted scale.
#' @param bdat A model frame carrying the \code{bnec_pop} attribute.
#' @param formula A \code{\link{bayesnecformula}}.
#' @param x_grid_raw The prediction grid's predictor values, on the recorded
#' scale.
#' @param xform A function supplied by the caller.
#'
#' @return A \code{\link[base]{numeric}} vector on the axis scale.
#'
#' @noRd
to_axis_scale <- function(values, bdat, formula, x_grid_raw,
                          xform = identity) {
  if (!pop_var_is_transformed(bdat, "x_var")) {
    return(remap_summary(values, xform, x_grid_raw))
  }
  if (identical(xform, identity)) {
    tr <- inline_x_transform(list(bayesnecformula = formula))
    if (!is.null(tr)) {
      xform <- recorded_x_map(formula, x_grid_raw, tr)
    }
  }
  # Detect a decreasing map on the grid of the scale the values are on.
  remap_summary(values, xform, sub_x_transformation(x_grid_raw, formula))
}

#' Whether a map reverses the order of a grid
#'
#' @param map A monotone \code{\link[base]{function}}.
#' @param grid A \code{\link[base]{numeric}} vector on the scale \code{map}
#' takes values from.
#'
#' @return A \code{\link[base]{logical}} value.
#' @noRd
map_is_decreasing <- function(map, grid) {
  grid <- grid[is.finite(grid)]
  if (length(grid) < 2) {
    return(FALSE)
  }
  ends <- map(range(grid))
  # isTRUE(): where the map gives NaN at an end, leave the order unchanged.
  isTRUE(ends[[1]] > ends[[2]])
}

#' Put a summarised estimate on another predictor scale
#'
#' The counterpart, for a summary, of \code{xform_censoring()}. A summary is
#' an estimate followed by the lower and upper limits of its interval. Under a
#' decreasing map the limits exchange, and so do the censoring marks: a draw
#' beyond the top of the old range lies below the foot of the new one.
#'
#' The direction is read from the mapped ends of the grid, not from the
#' record's bounds, because an uncensored summary has no record but its
#' interval must still be put in order. The summary is remapped rather than
#' the draws, so an unmarked entry can differ by one order statistic from the
#' estimator run with the same map.
#'
#' @param values A summarised estimate: the estimate, then the lower and upper
#' limits of its interval.
#' @param map A monotone \code{\link[base]{function}} taking \code{values} to
#' the new scale.
#' @param grid The prediction grid, on the scale \code{values} are on.
#'
#' @return \code{values} on the new scale, with the interval in order and the
#' record remapped.
#' @noRd
remap_summary <- function(values, map, grid) {
  decreasing <- map_is_decreasing(map, grid)
  out <- map(values)
  if (decreasing && length(out) >= 3) {
    out[2:3] <- out[3:2]
  }
  # Remap the record explicitly. Left to travel through the map, it would keep
  # the old scale's marks, or be dropped by a map that is not arithmetic.
  cens <- remap_censored_summary(attr(values, "censored_summary"), map,
                                 decreasing, summary_probs(values))
  if (decreasing && !is.null(cens) && length(cens$bound) == length(out)) {
    # A recomputed mark can fall on an entry whose value is a draw. Set every
    # marked entry to its bound, as summarise_censored() does.
    out[cens$bound == ">="] <- cens$upper
    out[cens$bound == "<="] <- cens$lower
  }
  attr(out, "censored_summary") <- cens
  out
}

#' The probability each entry of a summary is the quantile at
#'
#' Read from the names a summary is given: \code{"Estimate"} for the median
#' of \code{estimates_summary()}, \code{"Q"} followed by a percentage from
#' \code{clean_names()}, and a percentage followed by \code{"%"} as
#' \code{quantile()} writes it before \code{clean_names()} is applied. The
#' record does not keep the probabilities, and the names are the only place
#' they survive.
#'
#' @param values A summarised estimate.
#'
#' @return A \code{\link[base]{numeric}} vector, one probability per entry, or
#' \code{NULL} where any name is missing or of none of those forms.
#' @noRd
summary_probs <- function(values) {
  nms <- names(values)
  if (is.null(nms)) {
    return(NULL)
  }
  num <- "[0-9]*\\.?[0-9]+(e[-+]?[0-9]+)?"
  pct <- rep(NA_character_, length(nms))
  pct[nms == "Estimate"] <- "50"
  q_form <- grepl(paste0("^Q", num, "$"), nms)
  pct[q_form] <- sub("^Q", "", nms[q_form])
  pct_form <- grepl(paste0("^", num, "%$"), nms)
  pct[pct_form] <- sub("%$", "", nms[pct_form])
  probs <- as.numeric(pct) / 100
  if (anyNA(probs)) {
    return(NULL)
  }
  probs
}

#' The marks a censored summary gives each entry, from the counts alone
#'
#' Runs \code{quantile(type = 1)} over a sample holding only the ranks the
#' record states, \code{-Inf} for each draw below the range, \code{Inf} for
#' each above it and a finite value for the rest, so the index rule is the one
#' \code{summarise_censored()} applied and is not rewritten here.
#'
#' @param n_below,n_above,n_draws \code{\link[base]{integer}} counts from the
#' record.
#' @param probs The probability of each entry.
#'
#' @return A \code{\link[base]{character}} vector of marks.
#' @importFrom stats quantile
#' @noRd
marks_from_counts <- function(n_below, n_above, n_draws, probs) {
  ranked <- c(rep(-Inf, n_below), numeric(n_draws - n_below - n_above),
              rep(Inf, n_above))
  q <- quantile(ranked, probs = probs, type = 1, names = FALSE)
  out <- rep("", length(q))
  out[q == Inf] <- ">="
  out[q == -Inf] <- "<="
  out
}

#' Put the censoring record of a summary on another predictor scale
#'
#' Applies the rule of \code{xform_censoring()} to the record
#' \code{summarise_censored()} leaves on a summary. Under a decreasing map the
#' two bounds exchange, and so do the counts above and below.
#'
#' The marks are then recomputed from the exchanged counts, not reversed in
#' place, because a type 1 quantile is not symmetric under reflection where
#' the number of draws times the probability is a whole number. Where the
#' probabilities cannot be read from the names, the marks are reversed
#' instead.
#'
#' @param cens The \code{"censored_summary"} attribute of a summary, or
#' \code{NULL}.
#' @param map A monotone \code{\link[base]{function}}.
#' @param decreasing A \code{\link[base]{logical}} value, whether \code{map}
#' reverses the order of the grid.
#' @param probs The probability of each entry, from \code{summary_probs()}, or
#' \code{NULL}.
#'
#' @return A record on the new scale, or \code{NULL}.
#' @noRd
remap_censored_summary <- function(cens, map, decreasing, probs = NULL) {
  if (is.null(cens)) {
    return(NULL)
  }
  out <- cens
  new_upper <- map(cens$upper)
  new_lower <- map(cens$lower)
  if (!decreasing) {
    out$upper <- new_upper
    out$lower <- new_lower
    return(out)
  }
  out$upper <- new_lower
  out$lower <- new_upper
  out$n_above <- cens$n_below
  out$n_below <- cens$n_above
  counts <- c(out$n_below, out$n_above, cens$n_draws)
  if (length(probs) == length(cens$bound) && length(counts) == 3 &&
      all(is.finite(counts)) && counts[3] >= counts[1] + counts[2]) {
    out$bound <- marks_from_counts(out$n_below, out$n_above, cens$n_draws,
                                   probs)
    return(out)
  }
  reversed <- c(">=" = "<=", "<=" = ">=")
  bound <- cens$bound
  marked <- nzchar(bound)
  bound[marked] <- reversed[bound[marked]]
  if (length(bound) >= 3) {
    bound[2:3] <- bound[3:2]
  }
  out$bound <- unname(bound)
  out
}

#' Refuse an argument that has been removed, by name
#'
#' \code{\link{ecx}}, \code{\link{nsec}} and \code{\link{ecnsec}} take
#' \code{...}, so a removed argument such as \code{hormesis_def} would
#' otherwise be accepted and ignored.
#'
#' @param dots \code{list(...)} from the calling method.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_removed_args <- function(dots) {
  if ("hormesis_def" %in% names(dots)) {
    stop("hormesis_def has been removed. Every ECx, NSEC and ECNSEC is now ",
         "measured from the control -- the predicted mean at the control ",
         "concentration -- which is what hormesis_def = \"control\" selected. ",
         "There is no longer an option to measure from the maximum of the ",
         "predicted curve. Drop the argument.", call. = FALSE)
  }
  invisible(NULL)
}

#' Refuse a sig_val that is not a probability strictly between 0 and 1
#'
#' @param sig_val The quantile of the control posterior the NSEC reference is
#' taken at.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_sig_val <- function(sig_val) {
  if (!is.numeric(sig_val) || length(sig_val) != 1L || is.na(sig_val) ||
      sig_val <= 0 || sig_val >= 1) {
    stop("`sig_val` must be one number strictly between 0 and 1: the ",
         "quantile of the control posterior that the NSEC reference is ",
         "taken at.", call. = FALSE)
  }
  invisible(NULL)
}

#' Refuse arguments an estimator does not use
#'
#' The estimators take \code{...}, so a misspelt argument would otherwise be
#' accepted and ignored. Call this after the checks that refuse a named
#' argument with a message of its own.
#'
#' @param dots \code{list(...)} from the calling method.
#' @param fun The name of the estimator, for the message.
#' @param allowed Names the method reads from \code{...}.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_unused_dots <- function(dots, fun, allowed = character()) {
  if (!length(dots)) {
    return(invisible(NULL))
  }
  given <- names(dots)
  if (is.null(given)) given <- rep("", length(dots))
  bad <- !nzchar(given) | !given %in% allowed
  if (any(bad)) {
    named <- unique(ifelse(nzchar(given[bad]), paste0("`", given[bad], "`"),
                           "an unnamed argument"))
    # The class lets a function that passes on its own ... name itself.
    stop(structure(
      class = c("bayesnec_unused_args", "error", "condition"),
      list(message = paste0(fun, "() does not use ",
                            paste(named, collapse = ", "), ". See ?", fun,
                            " for its arguments."),
           call = NULL, args = named)
    ))
  }
  invisible(NULL)
}

#' Whether a report is the first of its kind in the current estimator call
#'
#' The estimators call one another for each equation and observed level. A
#' report keyed here is made once for the outermost estimator call on the
#' stack, and again in the next call the user makes.
#'
#' @param what A \code{\link[base]{character}} key naming the report.
#'
#' @return \code{TRUE} the first time in the call, \code{FALSE} after.
#' @noRd
first_in_call <- function(what) {
  heads <- vapply(sys.calls(), function(cl) {
    head <- cl[[1]]
    if (is.call(head) && length(head) == 3 &&
        as.character(head[[1]]) %in% c("::", ":::")) {
      head <- head[[3]]
    }
    if (is.name(head)) as.character(head) else ""
  }, character(1))
  outer <- match(TRUE, heads %in% c("nec", "nsec", "ecx", "ecnsec",
                                    "exceedance", "summary"))
  if (is.na(outer)) {
    return(TRUE)
  }
  # Mark the outermost frame with an id rather than keep the frame, which
  # would hold the fitted object in memory after the call returns.
  frame <- sys.frame(outer)
  id <- get0(".bnec_call_id", envir = frame, inherits = FALSE)
  if (is.null(id)) {
    id <- (if (is.null(bnec_state$call_id)) 0 else bnec_state$call_id) + 1
    bnec_state$call_id <- id
    assign(".bnec_call_id", id, envir = frame)
  }
  key <- paste(what, id)
  if (key %in% bnec_state$reported) {
    return(FALSE)
  }
  bnec_state$reported <- c(utils::tail(bnec_state$reported, 49), key)
  TRUE
}

#' Refuse the type argument of ecx() in a call to nsec()
#'
#' \code{nsec()} takes \code{...}, so a \code{type} copied from an
#' \code{ecx()} call would otherwise be accepted and ignored.
#'
#' @param dots \code{list(...)} from the calling method.
#'
#' @return \code{NULL}, invisibly. Called for the error.
#' @noRd
check_nsec_no_type <- function(dots) {
  if ("type" %in% names(dots)) {
    stop("nsec() has no `type` argument. An NSEC is the concentration at ",
         "which the fitted curve falls below the sig_val quantile of the ",
         "control. Use ecx() for an effect of a given type.", call. = FALSE)
  }
  invisible(NULL)
}

#' Report the draws whose estimate is not identified
#'
#' A no-effect or ECx estimate has no value for any draw whose curve does not
#' reach the reference within the predictor range, so its summary is censored.
#' \code{ecx()} and \code{nsec()} warn as they build such a posterior. This
#' reports it for a path that summarises a posterior built elsewhere, such as
#' \code{nec()}, which reads what \code{expand_nec()} stored at fit time.
#'
#' @param values A \code{\link[base]{numeric}} vector of per-draw estimates.
#' @param estimate A \code{\link[base]{character}} label naming the quantity.
#' @param range_label A \code{\link[base]{character}} naming what the two
#' bounds are the ends of. Where \code{extrapolate} has replaced the bounds
#' they are not the ends of the prediction range, and the caller must say
#' what they are.
#'
#' @return \code{NULL}, invisibly. Called for the warning.
#' @noRd
warn_censored_draws <- function(values, estimate = "estimate", n_below = 0,
                               x_from = NULL, cens = attr(values, "censored"),
                               range_label = "prediction range") {
  # Classed, so that a method reporting its own censoring can muffle these
  # reports from its internal calls and nothing else they raise.
  raise <- function(msg) {
    warning(structure(class = c("bayesnec_censored", "warning", "condition"),
                      list(message = msg, call = NULL)))
  }
  if (is.null(cens)) {
    # Without a record, report from the count of NA draws.
    n_missing <- sum(is.na(values)) - n_below
    if (n_missing > 0) {
      raise(paste0("The ", estimate, " is not identified for ", n_missing,
                   " of ", length(values), " draws, whose curve does not ",
                   "reach the reference anywhere in the predictor range. Those ",
                   "draws return NA and are excluded from the summary."))
    }
    if (n_below > 0) {
      raise(paste0("The ", estimate, " is not identified for ", n_below,
                   " of ", length(values), " draws, whose curve reached the ",
                   "reference below ", signif(x_from, 3), ", the lowest ",
                   "concentration in the prediction range. Those draws return ",
                   "NA and are excluded from the summary."))
    }
    return(invisible(NULL))
  }
  # Key each report on the end of the reported scale the draws lie beyond,
  # read from the same fields as print_censoring_note(), so that the two agree
  # after a decreasing crf() or xform. An NA the record does not explain is
  # reported on its own and left out of the denominator, as there.
  unexplained <- is.na(values) & !cens$above & !cens$below
  n_draws <- length(values) - sum(unexplained)
  if (sum(cens$above) > 0) {
    raise(paste0("The ", estimate, " is not identified for ",
                 sum(cens$above), " of ", n_draws, " draws, which lie at or ",
                 "above ", signif(cens$upper, 3), ", the upper bound of the ",
                 range_label, ". The summary is censored there: those ",
                 "draws keep their rank in it and are given no value, so a ",
                 "quantile falling among them is reported as a bound."))
  }
  # After the upper report, matching the order nsec.bayesnecfit() raises the
  # two in, so a call producing both reads the same way whichever method it
  # came through.
  if (sum(cens$below) > 0) {
    raise(paste0("The ", estimate, " is not identified for ",
                 sum(cens$below), " of ", n_draws, " draws, which lie at or ",
                 "below ", signif(cens$lower, 3), ", the lower bound of the ",
                 range_label, ". The summary is censored there: those ",
                 "draws keep their rank in it and are given no value, so a ",
                 "quantile falling among them is reported as a bound."))
  }
  if (sum(unexplained) > 0) {
    raise(paste0("The ", estimate, " could not be computed for ",
                 sum(unexplained), " of ", length(values), " draws, which lie ",
                 "beyond neither end of the prediction range. Those draws ",
                 "return NA and are left out of the summary and out of the ",
                 "fraction reported beside it."))
  }
  invisible(NULL)
}

#' Evaluate an expression, muffling only the censoring report
#'
#' For a method that raises its own \code{warn_censored_draws()} report about
#' the vector it returns, and reaches that vector through calls that each raise
#' one of their own about a part of it.
#'
#' @param expr An expression.
#'
#' @return The value of \code{expr}.
#' @noRd
without_censored_warning <- function(expr) {
  withCallingHandlers(
    expr,
    bayesnec_censored = function(w) invokeRestart("muffleWarning")
  )
}

#' The label a fit gives its no-effect estimate
#'
#' \code{expand_nec()} records whether the stored no-effect posterior is a
#' \emph{NEC}, an \emph{NSEC} or an N(S)EC, and which it is depends on the
#' equation and, for a two-block fit, on both blocks. Read it rather than
#' re-deriving it, and fall back only for an object built by an earlier version
#' that has no such slot.
#'
#' @param object A \code{\link{bnecfit}}.
#'
#' @return A \code{\link[base]{character}} value.
#' @noRd
ne_label <- function(object) {
  out <- object$ne_type
  if (is.null(out) || !is.character(out) || length(out) != 1) {
    return("no-effect estimate")
  }
  out
}

#' The ECx a plotting method annotates
#'
#' \code{plot()} and \code{autoplot()} annotate an EC10. For a gaussian response
#' they annotate the control-to-minimum span, \code{type = "range"}, rather than
#' the control-to-zero one: 0 is not a meaningful floor for a response that can
#' go negative, and a declining equation with no \code{bot} has no finite
#' asymptote to measure towards under that family either, so \code{"relative"}
#' is refused for it.
#'
#' A \code{type} named by the caller always wins.
#'
#' @param object A \code{\link{bnecfit}}.
#' @param family The response family name.
#' @param dots The calling method's \code{list(...)}, forwarded to
#' \code{\link{ecx}}.
#' @param xform The caller's predictor transform, or \code{identity} for a
#' fitted axis.
#'
#' @return The \code{\link{ecx}} return value.
#' @noRd
plot_ecx <- function(object, family, dots = list(), xform = identity) {
  cache <- getOption("bayesnec.plot_epred_cache")
  if (!is.null(cache)) {
    old_mode <- cache$mode
    cache$mode <- "record"
    on.exit(cache$mode <- old_mode, add = TRUE)
  }
  if (!("type" %in% names(dots)) && identical(family, "gaussian")) {
    dots$type <- "range"
  }
  x_scale <- if (identical(xform, identity)) "fitted" else "recorded"
  do.call(ecx, c(list(object), dots, list(xform = xform, x_scale = x_scale)))
}

#' Evaluate an expression with numbers deparsed in fixed notation
#'
#' brms writes a non-linear formula into Stan code with spaces around every
#' operator, so a constant that R deparses as 7.5e-05 becomes 7.5e - 05, which
#' Stan cannot parse. Wrap every call that makes brms write Stan code.
#'
#' @param expr The expression to evaluate.
#'
#' @return The value of \code{expr}.
#'
#' @noRd
with_fixed_notation <- function(expr) {
  op <- options(scipen = 999)
  on.exit(options(op), add = TRUE)
  expr
}

#' @noRd
plot_filename <- function(filename, suffix) {
  if (isTRUE(is.na(filename))) return(NA)
  # Validate before paste0() can turn a logical or number into a path.
  chk::chk_string(filename)
  if (is.null(suffix)) filename else paste0(filename, "-", suffix)
}
