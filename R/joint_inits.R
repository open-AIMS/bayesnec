#' Select the earlier fit of one equation for joint initial values
#'
#' @param object A single or model-averaged bayesnec fit.
#' @param model The equation selected for the joint fit.
#' @return A brms fit, or \code{NULL} when the equation was not fitted.
#' @noRd
joint_posterior_fit <- function(object, model) {
  if (inherits(object, "bayesmanecfit")) {
    if (!model %in% names(object$mod_fits)) return(NULL)
    return(object$mod_fits[[model]]$fit)
  }
  if (!identical(object$model, model)) return(NULL)
  pull_brmsfit(object)
}

#' Replace joint initial values with draws from the earlier fits
#'
#' @param init The initial values built for the joint model.
#' @param source The selected earlier fits and their level mapping.
#' @param formula The joint brms formula.
#' @param data The joint model data.
#' @param family The joint model family.
#' @param priors The joint model priors.
#' @param seed The optional fitting seed.
#' @param chains The number of chains, used when the existing start is random.
#' @param supplied Whether the caller supplied init.
#' @return A list with init and its provenance record.
#' @noRd
joint_start_values <- function(init, source, formula, data, family, priors,
                               seed = NULL, chains = NULL,
                               supplied = FALSE) {
  if (supplied) {
    return(list(init = init, record = list(origin = "user")))
  }
  code <- with_fixed_notation(
    brms::make_stancode(formula, data = data, family = family, prior = priors)
  )
  sdata <- brms::make_standata(formula, data = data, family = family,
                               prior = priors)
  declarations <- joint_stan_parameters(code, sdata)
  groups <- joint_stan_groups(formula, family, sdata, data)
  random_baseline <- !is.list(init)
  if (random_baseline) {
    if (!identical(init, "random") || is.null(chains)) {
      stop("The joint initial values could not be mapped to chains.",
           call. = FALSE)
    }
    if (!is.null(seed)) set.seed(seed)
    init <- replicate(chains, joint_random_starts(declarations),
                      simplify = FALSE)
  }
  # A posterior draw may satisfy the vector bounds but have zero density
  # under a new prior on an individual coefficient.
  limits <- list()
  if (identical(source$route, "grouped")) {
    dpar <- if (isTRUE(source$disp_identity)) disp_dpar(family)
    curve <- priors$class == "b" & nzchar(priors$nlpar) & !nzchar(priors$dpar)
    for (par in unique(c(priors$nlpar[curve], dpar))) {
      name <- paste0("b_", par)
      coefs <- colnames(sdata[[paste0("X_", par)]])
      if (!length(coefs)) next
      bounds <- level_prior_limits(priors, par, coefs,
                                   dispersion = identical(par, dpar))
      if (!is.null(declarations[[name]])) {
        limits[[name]] <- bounds
      } else {
        # brms declares the free coefficients as scalars when another
        # coefficient of the same vector has a constant prior.
        free <- paste0("par_", name, "_", seq_along(coefs))
        for (i in which(free %in% names(declarations))) {
          limits[[free[i]]] <- bounds[, i, drop = FALSE]
        }
      }
    }
    if (random_baseline) init <- lapply(init, function(chain) {
      for (name in names(limits)) {
        chain[[name]] <- starts_inside_limits(chain[[name]], limits[[name]])
      }
      chain
    })
  }
  fits <- lapply(source$fits, function(fit) {
    if (is.null(fit) || !inherits(fit, "brmsfit")) return(NULL)
    list(draws = brms::as_draws_df(fit),
         effects = tryCatch(brms::ranef(fit, summary = FALSE),
                            error = function(e) list()),
         variation = tryCatch(brms::VarCorr(fit, summary = FALSE),
                              error = function(e) list()))
  })
  available <- names(fits)[!vapply(fits, is.null, logical(1))]
  centres <- list(joint = joint_disp_centre(formula, family),
                  fits = lapply(source$fits, function(fit) {
                    if (inherits(fit, "brmsfit")) {
                      joint_disp_centre(fit$formula, fit$family)
                    }
                  }))
  if (!length(available)) {
    if (random_baseline && !length(limits)) init <- "random"
    return(list(init = init,
                record = list(origin = "current", reason = "no matching fit")))
  }
  too_short <- available[vapply(fits[available], function(x) {
    nrow(x$draws) < length(init)
  }, logical(1))]
  if (length(too_short)) {
    stop("The earlier fit has fewer posterior draws than the joint refit's",
         " chains for ", paste(too_short, collapse = ", "),
         ". Fit the earlier model for more iterations or use fewer joint",
         " chains.", call. = FALSE)
  }
  if (!is.null(seed)) set.seed(seed)
  selected <- lapply(fits[available], function(x) {
    sample.int(nrow(x$draws), length(init))
  })
  records <- vector("list", length(init))
  for (chain in seq_along(init)) {
    draws <- lapply(selected, `[[`, chain)
    values <- init[[chain]]
    mapped <- character(0)
    outside <- character(0)
    put <- function(name, index, value) {
      key <- joint_start_key(name, index)
      decl <- declarations[[name]]
      if (is.null(decl) || !is.finite(value)) return(invisible(FALSE))
      bounds <- limits[[name]]
      if (value <= decl$lower || value >= decl$upper ||
          (!is.null(bounds) && (value <= bounds[1, index] ||
                                value >= bounds[2, index]))) {
        outside <<- c(outside, key)
        return(invisible(FALSE))
      }
      if (is.null(values[[name]])) {
        values[[name]] <<- if (length(decl$dim)) {
          array(0, dim = decl$dim)
        } else 0
      }
      item <- values[[name]]
      item[index] <- value
      values[[name]] <<- item
      mapped <<- c(mapped, key)
      invisible(TRUE)
    }
    fixed <- names(declarations)[grepl("^b_", names(declarations))]
    for (name in fixed) {
      p <- substring(name, 3)
      n <- prod(declarations[[name]]$dim)
      if (!n) next
      for (i in seq_len(n)) {
        candidates <- joint_fixed_sources(source, p, i, n, fits, draws,
                                          centres)
        if (length(candidates)) put(name, i, mean(candidates))
      }
    }
    for (name in intersect(c("sigma", "shape", "phi"), names(declarations))) {
      candidates <- vapply(names(draws), function(label) {
        if (identical(source$route, "hurdle") && label != "growth")
          return(NA_real_)
        joint_draw_value(fits[[label]], draws[[label]], name)
      }, numeric(1))
      candidates <- candidates[is.finite(candidates)]
      if (length(candidates)) put(name, 1L, mean(candidates))
    }
    for (k in names(groups)) {
      meta <- groups[[k]]
      sd_name <- paste0("sd_", k)
      z_name <- paste0("z_", k)
      if (!all(c(sd_name, z_name) %in% names(declarations))) next
      n_terms <- sdata[[paste0("M_", k)]]
      n_levels <- sdata[[paste0("N_", k)]]
      n_by <- if (is.null(sdata[[paste0("Nby_", k)]])) 1L else
        sdata[[paste0("Nby_", k)]]
      sd_values <- matrix(NA_real_, n_terms, n_by)
      for (j in seq_len(n_by)) {
        for (m in seq_len(n_terms)) {
          labels <- joint_group_sources(source, fits, meta$by_labels[[j]],
                                        meta$parameters[[m]], meta$by_var)
          candidates <- vapply(labels, function(label) {
            p <- joint_source_parameter(source, meta$parameters[[m]], label)
            joint_group_sd(fits[[label]], draws[[label]], meta$group, p)
          }, numeric(1))
          candidates <- candidates[is.finite(candidates) & candidates > 0]
          if (length(candidates)) {
            # One joint SD represents the typical variance of the level SDs.
            sd_values[m, j] <- sqrt(mean(candidates^2))
            put(sd_name, m + (j - 1L) * n_terms, sd_values[m, j])
          }
        }
      }
      if (is.null(values[[sd_name]])) next
      l_name <- paste0("L_", k)
      corr <- diag(n_terms)
      if (l_name %in% names(declarations)) {
        corr <- joint_group_cholesky(source, fits, draws, meta, n_terms)
        if (is.null(corr)) next
        for (index in seq_along(corr)) put(l_name, index, corr[[index]])
      }
      for (j in seq_len(n_levels)) {
        label <- meta$labels[[j]]
        by <- meta$group_by[[j]]
        by_index <- match(by, meta$by_labels)
        if (is.na(by_index)) next
        effects <- vapply(seq_len(n_terms), function(m) {
          source_labels <- joint_group_sources(source, fits, by,
                                               meta$parameters[[m]],
                                               meta$by_var)
          candidates <- vapply(source_labels, function(src) {
            p <- joint_source_parameter(source, meta$parameters[[m]], src)
            joint_group_effect(fits[[src]], draws[[src]], meta$group,
                               label, p)
          }, numeric(1))
          candidates <- candidates[is.finite(candidates)]
          if (length(candidates)) mean(candidates) else NA_real_
        }, numeric(1))
        sd_here <- as.numeric(values[[sd_name]])[
          seq_len(n_terms) + (by_index - 1L) * n_terms]
        ok <- is.finite(effects) & is.finite(sd_here) & sd_here > 0
        if (!any(ok)) next
        z_current <- if (is.null(values[[z_name]])) rep(0, n_terms) else
          as.numeric(values[[z_name]])[seq_len(n_terms) +
                                           (j - 1L) * n_terms]
        scaled <- corr %*% z_current
        scaled[ok] <- effects[ok] / sd_here[ok]
        z <- as.vector(solve(corr, scaled))
        for (m in which(ok)) {
          put(z_name, m + (j - 1L) * n_terms, z[[m]])
        }
      }
    }
    all_keys <- unlist(lapply(names(declarations), function(name) {
      n <- prod(declarations[[name]]$dim)
      if (!n) return(character(0))
      vapply(seq_len(n), function(i) joint_start_key(name, i), character(1))
    }), use.names = FALSE)
    init[[chain]] <- values
    records[[chain]] <- list(draws = unlist(draws), mapped = unique(mapped),
                             kept = setdiff(all_keys, mapped),
                             outside_bounds = unique(outside))
  }
  list(init = init, record = list(origin = "posterior", route = source$route,
                                  equations = source$models,
                                  fallback = if (random_baseline)
                                    "Stan random" else "generated",
                                  chains = records))
}

joint_random_starts <- function(declarations) {
  out <- list()
  for (name in names(declarations)) {
    if (!grepl("^(b_|par_b_|sd_|z_|sigma$|shape$|phi$)", name)) next
    decl <- declarations[[name]]
    n <- prod(decl$dim)
    if (!n) next
    value <- stats::runif(n, -2, 2)
    if (is.finite(decl$lower) && is.finite(decl$upper)) {
      value <- decl$lower + (decl$upper - decl$lower) *
        stats::plogis(value)
    } else if (is.finite(decl$lower)) {
      value <- decl$lower + exp(value)
    } else if (is.finite(decl$upper)) {
      value <- decl$upper - exp(value)
    }
    out[[name]] <- if (length(decl$dim)) array(value, dim = decl$dim) else
      value[[1]]
  }
  out
}

joint_start_key <- function(name, index) paste0(name, "[", index, "]")

joint_draw_value <- function(fit, draw, parameter) {
  if (is.null(fit)) return(NA_real_)
  names <- c(paste0("b_", parameter, "_Intercept"),
             paste0("b_", parameter), parameter)
  found <- intersect(names, colnames(fit$draws))
  if (!length(found)) return(NA_real_)
  as.numeric(fit$draws[[found[[1]]]][[draw]])
}

joint_source_parameter <- function(source, parameter, level = NULL) {
  # The shared horizontal deviation may shift nec at one level and ec50
  # at another. Read the parameter that the source fit used for that level.
  if (!is.null(level) && !is.null(source$shared[[parameter]])) {
    return(source$shared[[parameter]][[level]])
  }
  if (identical(source$route, "hurdle") && grepl("^(hu|zi)", parameter)) {
    substring(parameter, 3)
  } else {
    parameter
  }
}

joint_fixed_sources <- function(source, parameter, index, n, fits, draws,
                                centres = NULL) {
  if (identical(source$route, "hurdle")) {
    label <- if (grepl("^(hu|zi)", parameter)) "survival" else "growth"
    p <- joint_source_parameter(source, parameter)
    value <- joint_disp_value(fits[[label]], draws[[label]], p,
                              centres$joint, centres$fits[[label]])
    return(if (is.finite(value)) value else numeric(0))
  }
  tag <- if (length(source$tags)) {
    hits <- names(source$tags)[vapply(source$tags, function(x) {
      endsWith(parameter, x)
    }, logical(1))]
    if (length(hits)) hits[[1]] else NULL
  } else NULL
  labels <- if (!is.null(tag)) tag else if (n == length(source$levels))
    source$levels[[index]] else source$levels
  p <- if (!is.null(tag)) {
    substring(parameter, 1L,
              nchar(parameter) - nchar(source$tags[[tag]]))
  } else parameter
  values <- vapply(labels, function(label) {
    value <- joint_disp_value(fits[[label]], draws[[label]], p,
                              centres$joint, centres$fits[[label]])
    if (p %in% c("shape", "sigma", "phi") && is.finite(value)) {
      if (isTRUE(source$disp_identity)) return(value)
      if (paste0("b_", p, "_Intercept") %in% colnames(fits[[label]]$draws))
        return(value)
      return(log(value))
    }
    value
  }, numeric(1))
  values[is.finite(values)]
}

# The centring constants of a disp() variance function in a brms formula, or
# NULL where the formula has none.
joint_disp_centre <- function(formula, family) {
  dpar <- disp_dpar(family)
  if (is.null(dpar) || !inherits(formula, "brmsformula")) return(NULL)
  rhs <- formula$pforms[[dpar]][[3]]
  for (vf in disp_functions) {
    centre <- disp_fitted_centre(rhs, vf)
    if (!is.null(centre)) return(centre)
  }
  NULL
}

# The coefficient that multiplies each centring constant in disp_functions.
joint_centre_coefs <- c(LOGREF = "c1", REF = "c1", LOG1MREF = "c2")

# A draw of a parameter, with a variance function's c0 moved to the joint
# model's centring constants: c0 + c1 * (joint centre - source centre).
# A variance function of another form maps none of its parameters.
joint_disp_value <- function(fit, draw, parameter, joint_centre,
                             source_centre) {
  value <- joint_draw_value(fit, draw, parameter)
  if (is.null(joint_centre) || !parameter %in% c("c0", "c1", "c2")) {
    return(value)
  }
  if (!identical(sort(names(joint_centre)), sort(names(source_centre)))) {
    return(NA_real_)
  }
  if (identical(parameter, "c0")) {
    for (nm in names(joint_centre)) {
      coef <- joint_draw_value(fit, draw, joint_centre_coefs[[nm]])
      value <- value + coef * (joint_centre[[nm]] - source_centre[[nm]])
    }
  }
  value
}

# R and Stan disagree on 1/2. Keep the spelling of the literals so that
# 1/2.0 still works, and check each division in a longer expression.
check_integer_division <- function(text) {
  if (!grepl("/", text, fixed = TRUE)) return(invisible(NULL))
  parsed <- tryCatch(parse(text = text, keep.source = TRUE),
                     error = function(e) NULL)
  if (is.null(parsed)) return(invisible(NULL))
  tokens <- utils::getParseData(parsed, includeText = TRUE)
  divisions <- tokens$parent[tokens$text == "/"]
  expressions <- tokens$text[tokens$id %in% divisions]
  if (any(grepl("^[0-9()*/+[:space:]-]+$", expressions))) {
    stop("Stan uses integer division in ", text, ". Use a decimal value",
         " such as 0.5 or preserve 1.0/2.0 with brms::prior_string().",
         call. = FALSE)
  }
  invisible(NULL)
}

# For automatic starts, read only numeric constants and arithmetic.
prior_bound_number <- function(bound) {
  value <- suppressWarnings(as.numeric(bound))
  if (!is.na(value) || is.na(bound)) return(value)
  check_integer_division(bound)
  value <- tryCatch(prior_constant(list(str2lang(bound)), 1L),
                    error = function(e) NULL)
  if (is.null(value)) NA_real_ else value
}

joint_stan_parameters <- function(code, data, sd_only = FALSE) {
  lines <- strsplit(code, "\n", fixed = TRUE)[[1]]
  first <- which(trimws(lines) == "parameters {")[[1]]
  last <- first + which(trimws(lines[(first + 1L):length(lines)]) == "}")[[1]]
  lines <- lines[(first + 1L):(last - 1L)]
  out <- list()
  for (line in lines) {
    match <- regmatches(line, regexec(" ([A-Za-z][A-Za-z0-9_]*)\\s*;", line))[[1]]
    if (length(match) < 2L) next
    name <- match[[2]]
    if (sd_only && !grepl("^sd_[0-9]+$", name)) next
    dim <- if (startsWith(name, "b_")) {
      data[[paste0("K_", substring(name, 3))]]
    } else if (grepl("^(sd|z|L)_[0-9]+$", name)) {
      k <- sub("^[A-Za-z]+_", "", name)
      m <- data[[paste0("M_", k)]]
      if (startsWith(name, "sd_")) {
        by <- data[[paste0("Nby_", k)]]
        if (is.null(by)) m else c(m, by)
      } else if (startsWith(name, "z_")) c(m, data[[paste0("N_", k)]]) else
        c(m, m)
    } else integer(0)
    if (is.null(dim)) next
    bounds <- regmatches(line, regexec("<([^>]*)>", line))[[1]]
    bounds <- if (length(bounds) > 1L) bounds[[2]] else ""
    read_bound <- function(which, fallback) {
      part <- regmatches(bounds, regexec(paste0(which, "=([^,]+)"),
                                       bounds))[[1]]
      if (length(part) < 2L) return(fallback)
      value <- if (sd_only) {
        prior_bound_number(part[[2]])
      } else {
        try(eval(parse(text = part[[2]]), envir = data), silent = TRUE)
      }
      if (inherits(value, "try-error") || length(value) != 1L ||
          !is.finite(as.numeric(value))) {
        if (sd_only) return(NA_real_)
        stop("Could not read the joint Stan ", which, " bound for ", name,
             ".", call. = FALSE)
      }
      as.numeric(value)
    }
    out[[name]] <- list(dim = dim, lower = read_bound("lower", -Inf),
                        upper = read_bound("upper", Inf))
  }
  out
}

joint_stan_groups <- function(formula, family, sdata, data) {
  formula$family <- brms::brmsfamily(tolower(family$family),
                                     link = family$link)
  terms <- brms::brmsterms(formula)
  z_names <- grep("^Z_[0-9]+_", names(sdata), value = TRUE)
  indices <- as.integer(sub("^Z_([0-9]+)_.*", "\\1", z_names))
  all_parameters <- sub("^Z_[0-9]+_(.*)_[0-9]+$", "\\1", z_names)
  out <- list()
  for (k in sort(unique(indices))) {
    keys <- z_names[indices == k]
    pars <- sub("^Z_[0-9]+_(.*)_[0-9]+$", "\\1", keys)
    positions <- as.integer(sub("^.*_([0-9]+)$", "\\1", keys))
    parameter <- pars[[1]]
    group_keys <- sort(unique(indices[all_parameters == parameter]))
    ordinal <- match(k, group_keys)
    part <- terms$nlpars[[parameter]]
    if (is.null(part)) part <- terms$dpars[[parameter]]
    re <- part$re
    if (!is.data.frame(re) || nrow(re) < ordinal) next
    group <- re$group[[ordinal]]
    by_var <- re$gcall[[ordinal]]$by
    j <- sdata[[paste0("J_", k)]]
    labels <- vapply(seq_len(sdata[[paste0("N_", k)]]), function(i) {
      unique(as.character(data[[group]][j == i]))[[1]]
    }, character(1))
    # Jby_k has one entry per group level, while J_k has one per observation.
    jby <- sdata[[paste0("Jby_", k)]]
    group_by <- if (is.null(jby)) rep("", length(labels)) else
      vapply(seq_along(labels), function(i) {
        unique(as.character(data[[by_var]][j == i]))[[1]]
      }, character(1))
    by_labels <- if (is.null(jby)) "" else vapply(
      seq_len(sdata[[paste0("Nby_", k)]]), function(i) {
        group_by[jby == i][[1]]
      }, character(1))
    out[[as.character(k)]] <- list(group = group, by_var = by_var,
                                   by_labels = by_labels,
                                   group_by = group_by, labels = labels,
                                   parameters = pars[order(positions)])
  }
  out
}

joint_group_sources <- function(source, fits, by, parameter = "",
                                by_var = NULL) {
  labels <- names(fits)[!vapply(fits, is.null, logical(1))]
  if (identical(source$route, "hurdle")) {
    label <- if (grepl("^(hu|zi)", parameter)) "survival" else "growth"
    return(intersect(labels, label))
  }
  if (identical(by_var, source$group_var)) intersect(labels, by) else labels
}

joint_group_sd <- function(fit, draw, group, parameter) {
  if (is.null(fit) || is.null(fit$variation[[group]]$sd)) return(NA_real_)
  sd <- fit$variation[[group]]$sd
  column <- match(paste0(parameter, "_Intercept"), colnames(sd))
  if (is.na(column)) return(NA_real_)
  as.numeric(sd[draw, column])
}

joint_group_effect <- function(fit, draw, group, label, parameter) {
  if (is.null(fit) || is.null(fit$effects[[group]])) return(NA_real_)
  effect <- fit$effects[[group]]
  level <- match(label, dimnames(effect)[[2]])
  column <- match(paste0(parameter, "_Intercept"), dimnames(effect)[[3]])
  if (is.na(level) || is.na(column)) return(NA_real_)
  as.numeric(effect[draw, level, column])
}

joint_group_cholesky <- function(source, fits, draws, meta, n_terms) {
  for (label in joint_group_sources(source, fits, "")) {
    cor <- fits[[label]]$variation[[meta$group]]$cor
    if (is.null(cor)) next
    pars <- vapply(meta$parameters, function(p) {
      joint_source_parameter(source, p, label)
    }, character(1))
    terms <- paste0(pars, "_Intercept")
    if (!all(terms %in% dimnames(cor)[[2]])) next
    index <- match(terms, dimnames(cor)[[2]])
    correlations <- cor[draws[[label]], index, index, drop = TRUE]
    if (n_terms == 1L) return(matrix(1, 1, 1))
    return(t(chol(correlations)))
  }
  NULL
}
