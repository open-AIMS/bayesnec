# Extracted from test-bnec_joint.R:1413

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "bayesnec", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
skip_unless_full_suite()
mock_manec <- function(models, weights) {
  mod_stats <- data.frame(model = models, wi = weights,
                          row.names = models)
  structure(list(mod_fits = stats::setNames(vector("list", length(models)),
                                            models),
                 success_models = models, mod_stats = mod_stats,
                 ne_type = "N(S)EC"),
            class = c("bayesmanecfit", "bnecfit"))
}
mock_crossed <- function() {
  structure(list(growth = mock_manec(c("nec3param", "ecx4param"),
                                     c(0.3, 0.7)),
                 survival = mock_manec(c("nec3param", "ecx4param"),
                                       c(0.8, 0.2)),
                 data = data.frame(x = 1:4, y = c(2, 1, 0, 0)),
                 formula = bnf(y ~ crf(x, c("nec3param", "ecx4param"))),
                 y_var = "y", n_exposed = 4L, n_dead = 2L),
            class = c("bayesnechurdlefit", "bnecfit"))
}
mock_disp_crossed <- function(formula, growth_family, scale = 1) {
  o <- mock_crossed()
  d <- nec_data[, c("x", "y")]
  d$y[d$x > 1.8] <- 0
  d$y <- d$y * scale
  o$data <- d
  o$formula <- bnf(formula)
  o$growth$mod_fits[[1]] <- list(
    fit = structure(list(family = validate_family(growth_family)),
                    class = "brmsfit")
  )
  o
}
capture_joint_call <- function(env = parent.frame()) {
  captured <- new.env()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      captured$formula <- formula
      captured$data <- data
      captured$family <- family
      invisible(NULL)
    },
    .package = "bayesnec", .env = env
  )
  captured
}
mock_group_fit <- function(weights) {
  fits <- lapply(weights, function(w) mock_manec(names(w), unname(w)))
  structure(
    list(fits = fits, group_var = "site", levels = names(weights),
         formula = bnf(y ~ crf(x, c("nec3param", "nec4param", "ecx4param"))),
         data = data.frame(x = c(1, 2, 3, 4), site = c("a", "a", "b", "b"),
                           stringsAsFactors = FALSE),
         family = gaussian(), n = c(2L, 2L), weights_method = "pseudobma"),
    class = c("bayesnecgroupfit", "bnecfit")
  )
}
spread_group_fit <- function() {
  mock_group_fit(list(
    a = c(nec3param = 0.4, nec4param = 0.35, ecx4param = 0.25),
    b = c(nec4param = 0.45, nec3param = 0.3, ecx4param = 0.25)
  ))
}
prior_record <- function(prior_type = "regularizing", asymptote_observed = FALSE,
                         predictor_scale = "concentration") {
  list(model_survival = NULL, control = NULL, seed = NULL,
       prior_type = prior_type, asymptote_observed = asymptote_observed,
       predictor_scale = predictor_scale, x_control = NULL, prior = NULL)
}
capture_joint_fit <- function(env = parent.frame()) {
  captured <- new.env()
  local_mocked_bindings(
    fit_bayesnec = function(formula, data, model, brm_args, ...) {
      captured$formula <- formula
      captured$data <- data
      captured$brm_args <- brm_args
      captured$dots <- list(...)
      stop("fit reached")
    },
    .package = "bayesnec", .env = env
  )
  captured
}
composed_spec <- function(models = list(a = "nec3param", b = "ecxll5"),
                          disp = TRUE) {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  f <- bnf(y ~ crf(x, "nec3param"))
  cd <- compose_level_data(f, d, c("a", "b"), "site")
  spec <- list(group_var = "site", levels = c("a", "b"), models = models,
               composed = TRUE, disp = disp, tags = cd$tags, inds = cd$inds,
               x_ref = cd$x_ref)
  list(data = cd$data, formula = f, spec = spec,
       family = validate_family("beta"))
}
level_term_formulas <- function() {
  d <- rbind(transform(nec_data[, c("x", "y")], site = "a"),
             transform(nec_data[, c("x", "y")], site = "b"))
  d$site <- factor(d$site)
  f <- bnf(y ~ crf(x, "nec3param"))
  bdat <- model.frame(f, data = d)
  fam <- validate_family("beta")
  plain <- wrangle_model_formula("nec3param", f, bdat, fam)
  spec <- list(group_var = "site", levels = c("a", "b"),
               nlpars = names(plain[[2]]), disp = TRUE)
  shared_spec <- spec
  shared_spec$disp <- FALSE
  list(data = d, family = fam, plain = plain,
       by_level = wrangle_model_formula("nec3param", f, bdat, fam,
                                        level_spec = spec),
       shared_disp = wrangle_model_formula("nec3param", f, bdat, fam,
                                           level_spec = shared_spec))
}
joint_gate_fixture <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) {
      return(cached)
    }
    d <- rbind(
      transform(nec_data[, c("x", "y")], site = "a"),
      transform(nec_data[, c("x", "y")],
                y = pmin(pmax(y * 0.6, 0.001), 0.999), site = "b")
    )
    d$site <- factor(d$site)
    grouped <- suppressWarnings(suppressMessages(
      bnec_group(y ~ crf(x, "nec3param"), data = d, group_var = "site",
                 iter = 2000, warmup = 1000, chains = 2, seed = 7,
                 refresh = 0)
    ))
    joint <- suppressWarnings(suppressMessages(
      bnec_joint(grouped, iter = 2000, warmup = 1000, chains = 2, seed = 7,
                 refresh = 0)
    ))
    cached <<- list(data = d, grouped = grouped, joint = joint)
    cached
  }
})
composed_gate_fixture <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) {
      return(cached)
    }
    set.seed(101)
    xb <- nec_data$x
    mu_b <- 0.05 + (0.9 - 0.05) / (1 + exp(2 * (xb - 1.4)))
    yb <- pmin(pmax(stats::rnorm(length(xb), mu_b, 0.05), 0.001), 0.999)
    d <- rbind(data.frame(x = nec_data$x, y = nec_data$y, site = "a"),
               data.frame(x = xb, y = yb, site = "b"))
    d$site <- factor(d$site)
    grouped <- mock_group_fit(list(a = c(nec3param = 0.8, ecx4param = 0.2),
                                   b = c(ecx4param = 0.9, nec3param = 0.1)))
    grouped$data <- d
    grouped$formula <- bnf(y ~ crf(x, c("nec3param", "ecx4param")))
    grouped$family <- validate_family("beta")
    brm_opts <- list(iter = 2000, warmup = 1000, chains = 2, seed = 7,
                     refresh = 0)
    joint <- suppressWarnings(suppressMessages(
      do.call(bnec_joint, c(list(grouped), brm_opts))
    ))
    singles <- list(
      a = suppressWarnings(suppressMessages(do.call(bnec, c(
        list(y ~ crf(x, "nec3param"), data = d[d$site == "a", ]), brm_opts)))),
      b = suppressWarnings(suppressMessages(do.call(bnec, c(
        list(y ~ crf(x, "ecx4param"), data = d[d$site == "b", ]), brm_opts))))
    )
    cached <<- list(data = d, joint = joint, singles = singles)
    cached
  }
})

# test -------------------------------------------------------------------------
o <- structure(list(group_var = "site", levels = c("a", "b"),
                      models = list(a = "ecx4param", b = "ecxll5"),
                      level_spec = list(composed = TRUE)),
                 class = c("bayesnecjointfit", "bnecfit"))
expect_error(nec(o), "nec\\(\\) is not defined at any level")
expect_error(nec(o), "\"a\" \\(ecx4param\\), \"b\" \\(ecxll5\\)")
