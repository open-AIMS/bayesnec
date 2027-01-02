test_that("is_hurdle_family recognises tags and family objects", {
  expect_true(bayesnec:::is_hurdle_family("hurdle_gamma"))
  expect_true(bayesnec:::is_hurdle_family(
    brms::hurdle_gamma(link = "identity", link_hu = "identity")
  ))
  expect_false(bayesnec:::is_hurdle_family("Gamma"))
  expect_false(bayesnec:::is_hurdle_family(Gamma(link = "identity")))
  expect_false(bayesnec:::is_hurdle_family(brms::bernoulli()))
})

test_that("a saved zero-inflation block must match a known curve", {
  forms <- list(zi ~ 1 - (0 + (zitop - 0)/(1 + exp(exp(zibeta) * (x - ziec50)))),
                zi ~ 1 - (zitop * x), NULL)
  expect_identical(bayesnec:::match_hu_models(forms, "x", "zi"),
                   c("ecxll3", NA_character_, NA_character_))
})

test_that("earlier powered and complementary log-log expressions match", {
  forms <- list(
    hu ~ 1 - (hubot + (hutop - hubot)/(1 + exp(exp(hubeta) * (x - huec50)))^exp(huf)),
    hu ~ 1 - (hubot + (hutop - hubot) * (1 - inv_cloglog(exp(hubeta) * (x - huec50)))),
    hu ~ 1 - (0 + (hutop - 0) * (1 - inv_cloglog(exp(hubeta) * (x - huec50)))),
    hu ~ 1 - (hubot + (hutop - hubot) * inv_cloglog(-exp(hubeta) * (x - huec50))),
    hu ~ 1 - (0 + (hutop - 0) * inv_cloglog(-exp(hubeta) * (x - huec50)))
  )
  expect_identical(bayesnec:::match_hu_models(forms, "x", "hu"),
                   c("ecxll5", "ecxwb1", "ecxwb1p3", "ecxwb2", "ecxwb2p3"))
})

test_that("make_hu_block prefixes every parameter and inverts the curve", {
  hb <- bayesnec:::make_hu_block("nec3param", "hu")
  expect_equal(sort(hb$pars), sort(c("hutop", "hubeta", "hunec")))
  rhs <- deparse1(hb$nlf[[3]])
  expect_true(grepl("^1 - ", rhs))
  for (p in c("hutop", "hubeta", "hunec")) expect_true(grepl(p, rhs, fixed = TRUE))
  expect_false(grepl("(?<![[:alnum:]_])top(?![[:alnum:]_])", rhs, perl = TRUE))
  expect_false(grepl("(?<![[:alnum:]_])nec(?![[:alnum:]_])", rhs, perl = TRUE))
})

test_that("make_hu_block does not double-prefix overlapping names", {
  # Unanchored replacement can prefix an already prefixed parameter again.
  hb <- bayesnec:::make_hu_block("nec4param", "hu")
  rhs <- deparse1(hb$nlf[[3]])
  expect_false(grepl("huhu", rhs, fixed = TRUE))
  expect_setequal(hb$pars, c("hubot", "hutop", "hubeta", "hunec"))
})

test_that("make_hu_block produces a formula brms accepts for every model", {
  skip_on_cran()
  for (m in models()$all) {
    hb <- bayesnec:::make_hu_block(m, "hu")
    comb <- try(
      get(paste0("bf_", m), envir = asNamespace("bayesnec")) +
        brms::nlf(hb$nlf) + brms::lf(hb$lf),
      silent = TRUE
    )
    expect_false(inherits(comb, "try-error"), label = m)
    expect_false(grepl("huhu", deparse1(hb$nlf[[3]]), fixed = TRUE), label = m)
  }
})

test_that("add_hu_block substitutes the real predictor name", {
  bb <- bayesnec:::add_hu_block(
    get("bf_nec3param", envir = asNamespace("bayesnec")), "nec3param", "log_x",
    "hu"
  )
  hu_rhs <- deparse1(bb$pforms$hu[[3]])
  expect_true(grepl("log_x", hu_rhs, fixed = TRUE))
  # The generic x must not remain as a bare variable.
  expect_false(grepl("(?<![[:alnum:]_])x(?![[:alnum:]_])", hu_rhs, perl = TRUE))
})

test_that("survival_by_x returns proportions clamped inside (0, 1)", {
  x <- rep(1:3, each = 4)
  y <- c(1, 2, 3, 4, 1, 2, 0, 0, 0, 0, 0, 0)   # 4/4, 2/4, 0/4 alive
  s <- bayesnec:::survival_by_x(x, y)
  expect_equal(s$x, 1:3)
  expect_equal(unname(s$y[2]), 0.5)
  # exact 0 and 1 are unusable under an identity link, so they are clamped
  expect_true(all(s$y > 0 & s$y < 1))
  expect_gt(s$y[1], s$y[2])
  expect_gt(s$y[2], s$y[3])
})

test_that("split_hurdle_response separates survivors from the survival curve", {
  x <- rep(1:3, each = 4)
  y <- c(1, 2, 3, 4, 1, 2, 0, 0, 0, 0, 0, 0)
  p <- bayesnec:::split_hurdle_response(x, y)
  expect_equal(p$mu$y, c(1, 2, 3, 4, 1, 2))
  expect_equal(p$mu$x, c(1, 1, 1, 1, 2, 2))
  expect_false(any(p$mu$y == 0))
  expect_equal(length(p$hu$x), 3)
})

test_that("validate_family sets identity links for the character form", {
  fam <- bayesnec:::validate_family("hurdle_gamma")
  expect_equal(fam$family, "hurdle_gamma")
  expect_equal(fam$link, "identity")
  expect_equal(fam$link_hu, "identity")
})

test_that("validate_family rejects a non-identity link_hu the caller chose", {
  # The second block is written as 1 - survival. A logit link_hu would apply
  # inv_logit to that probability, so reject it whether or not link is supplied.
  src <- bayesnec:::family_link_source
  expect_error(
    bayesnec:::validate_family(
      brms::hurdle_gamma(link_hu = "logit"),
      link_source = src(quote(hurdle_gamma(link_hu = "logit")))
    ),
    "link_hu"
  )
  expect_error(
    bayesnec:::validate_family(
      brms::hurdle_gamma(link = "identity", link_hu = "logit"),
      link_source = src(quote(
        hurdle_gamma(link = "identity", link_hu = "logit")
      ))
    ),
    "link_hu"
  )
})

test_that("a link is read per block, not for the family as a whole", {
  # Choosing link_hu does not choose the mean link. Resolve the link of each
  # block separately.
  v <- bayesnec:::validate_family
  src <- bayesnec:::family_link_source
  hu <- v(brms::hurdle_gamma(link_hu = "identity"),
          link_source = src(quote(hurdle_gamma(link_hu = "identity"))))
  expect_equal(hu$link, "identity")
  expect_equal(hu$link_hu, "identity")
  # Choosing only the mean link must leave link_hu at the package default.
  mu <- v(brms::hurdle_gamma(link = "identity"),
          link_source = src(quote(hurdle_gamma(link = "identity"))))
  expect_equal(mu$link, "identity")
  expect_equal(mu$link_hu, "identity")
  zi <- v(brms::zero_inflated_beta(link_zi = "identity"),
          link_source = src(quote(zero_inflated_beta(link_zi = "identity"))))
  expect_equal(zi$link, "identity")
  expect_equal(zi$link_zi, "identity")
})

test_that("a hurdle family named without a link gets both links assigned", {
  # Naming the family without links lets bayesnec assign both links.
  fam <- bayesnec:::validate_family(brms::hurdle_gamma())
  expect_equal(fam$family, "hurdle_gamma")
  expect_equal(fam$link, "identity")
  expect_equal(fam$link_hu, "identity")

  zib <- bayesnec:::validate_family(brms::zero_inflated_beta())
  expect_equal(zib$link, "identity")
  expect_equal(zib$link_zi, "identity")
})

test_that("check_data preserves zeros for a hurdle family", {
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(10, 15), rep(3, 3), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(x, "nec3param")), data = dat)
  out <- bayesnec:::check_data(
    bdat, bayesnec:::validate_family("hurdle_gamma"), "nec3param"
  )
  expect_equal(sum(out$mod_dat$y == 0), 2)
})

test_that("check_data still nudges zeros for Gamma, and now says so", {
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(10, 15), rep(3, 3), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(x, "nec3param")), data = dat)
  # check_data() shifts the zeros; report_substitutions() reports the shift
  # once at the entry point.
  expect_silent(
    out <- bayesnec:::check_data(bdat, Gamma(link = "identity"), "nec3param")
  )
  expect_equal(sum(out$mod_dat$y == 0), 0)
  expect_message(bayesnec:::report_substitutions(out$substitutions),
                 "hurdle_gamma")
})

test_that("extract_pars anchors on the parameter name", {
  # Anchor parameter names so top does not also select hutop and produce
  # missing summaries from a two-row match.
  rn <- c("top_Intercept", "beta_Intercept", "nec_Intercept",
          "hutop_Intercept", "hubeta_Intercept", "hunec_Intercept")
  fef <- matrix(seq_along(rn), nrow = length(rn), ncol = 3,
                dimnames = list(rn, c("Estimate", "Q2.5", "Q97.5")))
  fake <- structure(list(), class = "brmsfit")
  local_mocked_bindings(fixef = function(...) fef)
  out <- bayesnec:::extract_pars("top", fake)
  expect_length(out, 3)
  expect_false(anyNA(out))
  expect_equal(unname(out["Estimate"]), 1)
  hu_out <- bayesnec:::extract_pars("top", fake, prefix = "hu")
  expect_equal(unname(hu_out["Estimate"]), 4)
})

test_that("extract_pars returns NA when nothing matches", {
  rn <- c("top_Intercept")
  fef <- matrix(1, nrow = 1, ncol = 3,
                dimnames = list(rn, c("Estimate", "Q2.5", "Q97.5")))
  fake <- structure(list(), class = "brmsfit")
  local_mocked_bindings(fixef = function(...) fef)
  expect_true(is.na(bayesnec:::extract_pars("ec50", fake)))
})

test_that("check_models applies both sets of restrictions to a hurdle family", {
  dat <- data.frame(x = as.numeric(1:10), y = c(rep(5, 8), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(x, "nec3param")), data = dat)
  fam <- bayesnec:::validate_family("hurdle_gamma")
  out <- suppressMessages(
    bayesnec:::check_models(models()$all, fam, bdat)
  )
  # zero-bounded rules (from Gamma/identity) plus 0-1 rules (from the hu block)
  expect_false(any(c("neclin", "neclinhorme", "ecxlin", "nechormepwr01")
                   %in% out))
  expect_true("nec3param" %in% out)
})

test_that("define_prior builds both blocks for a hurdle family", {
  x <- c(-9, -5, -2, 0, 2, 3)
  y <- c(20, 18, 15, 9, 4, 0)
  pr <- as.data.frame(
    bayesnec:::define_prior("nec3param", bayesnec:::validate_family("hurdle_gamma"), x, y)
  )
  expect_setequal(pr$nlpar, c("top", "beta", "nec", "hutop", "hubeta", "hunec"))
  # hu block is a probability: 0-1 bounded
  hutop <- pr[pr$nlpar == "hutop", ]
  expect_equal(hutop$lb, "0"); expect_equal(hutop$ub, "1")
  # Both thresholds are built from the whole predictor, not just the part their
  # own block was primed from, so the two entries are the same string and are
  # bounded to the whole series. The survivors stop at 2.
  whole <- bayesnec:::predictor_prior(x)
  for (p in c("nec", "hunec")) {
    row <- pr[pr$nlpar == p, ]
    expect_equal(row$prior, whole)
    expect_match(row$prior, "^normal\\(")
    expect_equal(as.numeric(row$lb), -9)
    expect_equal(as.numeric(row$ub), 3)
  }
})

test_that("hurdle mu priors are built from survivors, not from the zeros", {
  x <- c(-9, -5, -2, 0, 2, 3)
  y <- c(20, 18, 15, 9, 4, 0)
  hurdle <- as.data.frame(
    bayesnec:::define_prior("nec3param", bayesnec:::validate_family("hurdle_gamma"), x, y)
  )
  survivors <- as.data.frame(
    bayesnec:::define_prior("nec3param", Gamma(link = "identity"),
                            x[y > 0], y[y > 0])
  )
  expect_equal(hurdle$prior[hurdle$nlpar == "top"],
               survivors$prior[survivors$nlpar == "top"])
  # Including zeros would change the positive-component prior.
  with_zeros <- as.data.frame(
    bayesnec:::define_prior("nec3param", Gamma(link = "identity"), x, y + 1e-6)
  )
  expect_false(identical(hurdle$prior[hurdle$nlpar == "top"],
                         with_zeros$prior[with_zeros$nlpar == "top"]))
})

test_that("make_good_hurdle_inits returns both blocks per chain", {
  set.seed(1)
  x <- rep(c(-4, -2, 0, 2, 3), each = 8)
  y <- c(rep(20, 8), rep(18, 8), rep(12, 8), c(rep(5, 6), 0, 0), rep(0, 8))
  pr <- bayesnec:::define_prior(
    "nec3param", bayesnec:::validate_family("hurdle_gamma"), x, y
  )
  inits <- bayesnec:::make_good_hurdle_inits(
    "nec3param", x, y, priors = pr, chains = 2, seed = 1,
    family = bayesnec:::validate_family("hurdle_gamma")
  )
  skip_if(length(inits) == 1 && "random" %in% names(inits),
          "init search fell back to random")
  expect_length(inits, 2)
  expect_setequal(names(inits[[1]]),
                  c("b_top", "b_beta", "b_nec", "b_hutop", "b_hubeta", "b_hunec"))
  expect_gte(inits[[1]]$b_hutop, 0)
  expect_lte(inits[[1]]$b_hutop, 1)
})

test_that("wrangle_model_formula only adds a hu block for hurdle families", {
  dat <- data.frame(lx = as.numeric(1:10), y = c(rep(5, 8), 0, 0))
  f <- bnf(y ~ crf(lx, "nec3param"))
  bdat <- model.frame(f, data = dat)
  plain <- bayesnec:::wrangle_model_formula("nec3param", f, bdat)
  expect_null(plain$pforms$hu)
  hurdle <- bayesnec:::wrangle_model_formula(
    "nec3param", f, bdat, bayesnec:::validate_family("hurdle_gamma")
  )
  expect_false(is.null(hurdle$pforms$hu))
  expect_true(all(c("hutop", "hubeta", "hunec") %in% names(hurdle$pforms)))
})

# zero_inflated_beta uses zi for the second block instead of hu.

test_that("hurdle_dpar reports the name brms uses for the second block", {
  expect_equal(bayesnec:::hurdle_dpar("hurdle_gamma"), "hu")
  expect_equal(bayesnec:::hurdle_dpar("zero_inflated_beta"), "zi")
  expect_equal(
    bayesnec:::hurdle_dpar(brms::zero_inflated_beta(link = "identity",
                                                    link_zi = "identity")),
    "zi"
  )
})

test_that("zero_inflated_beta is recognised as a two-block family", {
  expect_true(bayesnec:::is_hurdle_family("zero_inflated_beta"))
  expect_true(bayesnec:::is_hurdle_family(
    brms::zero_inflated_beta(link = "identity", link_zi = "identity")
  ))
  expect_false(bayesnec:::is_hurdle_family(brms::Beta()))
})

test_that("hurdle_mu_family picks the right family for the non-zero subset", {
  expect_equal(bayesnec:::hurdle_mu_family("hurdle_gamma")$family, "Gamma")
  expect_equal(bayesnec:::hurdle_mu_family("zero_inflated_beta")$family, "beta")
})

test_that("hurdle_mu_family uses the mean link the caller chose", {
  # A tag names a family and nothing more, so it takes the link bnec assigns.
  expect_equal(bayesnec:::hurdle_mu_family("hurdle_gamma")$link, "identity")
  expect_equal(bayesnec:::hurdle_mu_family("zero_inflated_beta")$link,
               "identity")
  expect_equal(
    bayesnec:::hurdle_mu_family(
      brms::hurdle_gamma(link = "identity", link_hu = "identity")
    )$link,
    "identity"
  )
  # The inverse mean link applies to the whole curve, so top and bot priors
  # must use the chosen log or logit scale.
  expect_equal(
    bayesnec:::hurdle_mu_family(
      brms::hurdle_gamma(link = "log", link_hu = "identity")
    )$link,
    "log"
  )
  expect_equal(
    bayesnec:::hurdle_mu_family(
      brms::zero_inflated_beta(link = "logit", link_zi = "identity")
    )$link,
    "logit"
  )
})

test_that("make_hu_block prefixes with zi for zero-inflated families", {
  hb <- bayesnec:::make_hu_block("nec3param", "zi")
  expect_setequal(hb$pars, c("zitop", "zibeta", "zinec"))
  expect_equal(deparse1(hb$nlf[[2]]), "zi")
  rhs <- deparse1(hb$nlf[[3]])
  expect_true(grepl("^1 - ", rhs))
  expect_false(grepl("zizi", rhs, fixed = TRUE))
  expect_false(grepl("hu", rhs, fixed = TRUE))
})

test_that("validate_family sets both identity links for zero_inflated_beta", {
  fam <- bayesnec:::validate_family("zero_inflated_beta")
  expect_equal(fam$family, "zero_inflated_beta")
  expect_equal(fam$link, "identity")
  expect_equal(fam$link_zi, "identity")
})

test_that("validate_family names the right link argument in its error", {
  # Name link_zi in this family's refusal, not link_hu.
  expect_error(
    bayesnec:::validate_family(brms::zero_inflated_beta(link = "identity"),
                               link_source = "chosen"),
    "link_zi"
  )
})

test_that("wrangle_model_formula builds a zi block for zero_inflated_beta", {
  dat <- data.frame(lx = as.numeric(1:10), y = c(rep(0.6, 8), 0, 0))
  f <- bnf(y ~ crf(lx, "nec3param"))
  bdat <- model.frame(f, data = dat)
  bb <- bayesnec:::wrangle_model_formula(
    "nec3param", f, bdat, bayesnec:::validate_family("zero_inflated_beta")
  )
  expect_false(is.null(bb$pforms$zi))
  expect_null(bb$pforms$hu)
  expect_true(all(c("zitop", "zibeta", "zinec") %in% names(bb$pforms)))
})

test_that("define_prior builds zi-prefixed blocks bounded on (0, 1)", {
  x <- c(-4, -2, 0, 2, 3)
  y <- c(0.8, 0.7, 0.5, 0.2, 0)
  pr <- as.data.frame(
    bayesnec:::define_prior("nec3param",
                            bayesnec:::validate_family("zero_inflated_beta"),
                            x, y)
  )
  expect_setequal(pr$nlpar, c("top", "beta", "nec", "zitop", "zibeta", "zinec"))
  # both blocks are probabilities here, so both top parameters are 0-1 bounded
  for (p in c("top", "zitop")) {
    row <- pr[pr$nlpar == p, ]
    expect_equal(row$lb, "0")
    expect_equal(row$ub, "1")
  }
})

test_that("check_models keeps nechormepwr01 for zero_inflated_beta", {
  # nechormepwr01 is the 0-1 bounded hormesis equation, so it is valid where the
  # mu block is Beta but not where it is Gamma.
  dat <- data.frame(x = as.numeric(1:10), y = c(rep(0.5, 8), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(x, "nec3param")), data = dat)
  zib <- suppressMessages(bayesnec:::check_models(
    models()$all, bayesnec:::validate_family("zero_inflated_beta"), bdat
  ))
  hg <- suppressMessages(bayesnec:::check_models(
    models()$all, bayesnec:::validate_family("hurdle_gamma"), bdat
  ))
  expect_true("nechormepwr01" %in% zib)
  expect_false("nechormepwr01" %in% hg)
  for (m in c("neclin", "neclinhorme", "ecxlin")) {
    expect_false(m %in% zib)
    expect_false(m %in% hg)
  }
})

test_that("check_data keeps zeros but nudges ones for zero_inflated_beta", {
  dat <- data.frame(x = as.numeric(rep(1:4, each = 5)),
                    y = c(rep(0.5, 13), 1, 1, rep(0.2, 3), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(x, "nec3param")), data = dat)
  out <- bayesnec:::check_data(
    bdat, bayesnec:::validate_family("zero_inflated_beta"), "nec3param"
  )
  expect_equal(sum(out$mod_dat$y == 0), 2)   # zeros are the signal, kept
  expect_equal(sum(out$mod_dat$y == 1), 0)   # ones are outside Beta support
  expect_true(all(out$mod_dat$y < 1))
})

test_that("make_good_hurdle_inits uses the zi prefix", {
  set.seed(1)
  x <- rep(c(-4, -2, 0, 2, 3), each = 8)
  y <- c(rep(0.8, 8), rep(0.7, 8), rep(0.5, 8), c(rep(0.3, 6), 0, 0), rep(0, 8))
  pr <- bayesnec:::define_prior(
    "nec3param", bayesnec:::validate_family("zero_inflated_beta"), x, y
  )
  inits <- bayesnec:::make_good_hurdle_inits(
    "nec3param", x, y, priors = pr, chains = 2, dpar = "zi", seed = 1,
    family = bayesnec:::validate_family("zero_inflated_beta")
  )
  skip_if(length(inits) == 1 && "random" %in% names(inits),
          "init search fell back to random")
  expect_setequal(names(inits[[1]]),
                  c("b_top", "b_beta", "b_nec", "b_zitop", "b_zibeta", "b_zinec"))
})

# The survival equation selects a separate equation for the second block.

test_that("wrangle_model_formula uses the survival equation for the hu block", {
  dat <- data.frame(lx = as.numeric(1:10), y = c(rep(5, 8), 0, 0))
  f <- bnf(y ~ crf(lx, "nec3param", survival = "ecx4param"))
  bdat <- model.frame(f, data = dat)
  mixed <- bayesnec:::wrangle_model_formula(
    "nec3param", f, bdat, bayesnec:::validate_family("hurdle_gamma"),
    model_survival = bayesnec:::get_survival_from_formula(f)
  )
  previous <- bayesnec:::wrangle_model_formula(
    "nec3param", bayesnec:::drop_crf_survival(f), bdat,
    bayesnec:::validate_family("hurdle_gamma"), model_survival = "ecx4param"
  )
  expect_equal(mixed, previous, ignore_formula_env = TRUE)
  expect_true(all(c("top", "beta", "nec") %in% names(mixed$pforms)))
  expect_true(all(c("hutop", "hubot", "huec50", "hubeta") %in%
                    names(mixed$pforms)))
  expect_false("hunec" %in% names(mixed$pforms))
  expect_true(grepl("^1 - ", deparse1(mixed$pforms$hu[[3]])))
})

test_that("define_prior builds hu priors for the survival equation", {
  x <- as.numeric(rep(1:5, each = 6))
  y <- c(rep(c(3, 2.5, 2, 1), each = 6), rep(0, 6))
  prs <- as.data.frame(
    bayesnec:::define_prior("nec3param",
                            bayesnec:::validate_family("hurdle_gamma"), x, y,
                            model_survival = "ecx4param")
  )
  expect_true(all(c("top", "beta", "nec") %in% prs$nlpar))
  expect_true(all(c("hutop", "hubot", "huec50", "hubeta") %in% prs$nlpar))
  expect_false("hunec" %in% prs$nlpar)
})

test_that("make_good_hurdle_inits primes each block with its own equation", {
  x <- as.numeric(rep(1:5, each = 6))
  y <- c(rep(c(3, 2.5, 2, 1), each = 6), rep(0, 6))
  pr <- bayesnec:::define_prior("nec3param",
                                bayesnec:::validate_family("hurdle_gamma"),
                                x, y, model_survival = "ecx4param")
  inits <- bayesnec:::make_good_hurdle_inits(
    "nec3param", x, y, priors = pr, chains = 2,
    model_survival = "ecx4param",
    family = bayesnec:::validate_family("hurdle_gamma")
  )
  skip_if(length(inits) == 1 && "random" %in% names(inits),
          "init search fell back to random")
  expect_length(inits, 2)
  expect_setequal(names(inits[[1]]),
                  c("b_top", "b_beta", "b_nec", "b_hutop", "b_hubot",
                    "b_huec50", "b_hubeta"))
})

test_that("check_model_survival validates against the survival block", {
  dat <- data.frame(lx = as.numeric(1:10), y = c(rep(5, 8), 0, 0))
  bdat <- model.frame(bnf(y ~ crf(lx, "nec3param")), data = dat)
  hurdle_fam <- bayesnec:::validate_family("hurdle_gamma")
  expect_null(bayesnec:::check_model_survival(NULL, hurdle_fam, bdat))
  expect_equal(
    bayesnec:::check_model_survival("ecx4param", hurdle_fam, bdat), "ecx4param"
  )
  expect_error(
    bayesnec:::check_model_survival("ecx4param", Gamma(link = "identity"),
                                    bdat),
    "only applies to the two-block families"
  )
  # A set would require fitting and averaging every pair of equations.
  expect_error(
    bayesnec:::check_model_survival(c("nec3param", "ecx4param"), hurdle_fam,
                                    bdat),
    "must name a single equation"
  )
  expect_error(
    suppressMessages(
      bayesnec:::check_model_survival("ecxlin", hurdle_fam, bdat)
    ),
    "valid for a bernoulli"
  )
})

test_that("factorise = TRUE chooses the two-block family, with a message", {
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1, 3, length.out = 15), rep(0, 5)))
  families <- list()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      families[[length(families) + 1L]] <<- family
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  msgs <- testthat::capture_messages(
    bnec_unmocked(y ~ crf(x, "nec3param"), data = dat, factorise = TRUE)
  )
  expect_true(any(grepl(
    "Family chosen from the non-zero responses: hurdle_gamma", msgs
  )))
  expect_identical(families[[1]]$family, "Gamma")
  expect_identical(families[[1]]$link, "identity")
  expect_identical(families[[2]]$family, "bernoulli")
})

test_that("the growth family takes the links of the two-block family", {
  dat <- data.frame(x = rep(1:4, each = 5),
                    y = c(seq(1, 3, length.out = 15), rep(0, 5)))
  families <- list()
  local_mocked_bindings(
    bnec = function(formula, data, family, ...) {
      families[[length(families) + 1L]] <<- family
      structure(list(), class = c("bayesnecfit", "bnecfit"))
    },
    .package = "bayesnec"
  )
  # The family is written in each call: the link policy reads the call.
  # ecx4param is fitted because a log link drops the zero-bounded equations.
  suppressMessages(bnec_unmocked(y ~ crf(x, "ecx4param"), data = dat,
                                 family = hurdle_gamma(), factorise = TRUE))
  expect_identical(families[[1]]$link, "identity")
  suppressMessages(bnec_unmocked(y ~ crf(x, "ecx4param"), data = dat,
                                 family = hurdle_gamma(link = "log"),
                                 factorise = TRUE))
  expect_identical(families[[3]]$link, "log")
  expect_error(
    bnec_unmocked(y ~ crf(x, "ecx4param"), data = dat,
                  family = hurdle_gamma(link_shape = "identity"),
                  factorise = TRUE),
    "link_shape on the Gamma family"
  )
  # A stored family object keeps its links, and the logit hurdle link of
  # hurdle_gamma() is refused, as in bnec() without factorise.
  fam <- hurdle_gamma()
  expect_error(bnec_unmocked(y ~ crf(x, "nec3param"), data = dat,
                             family = fam, factorise = TRUE),
               "requires link_hu = \"identity\"")
  expect_error(bnec_unmocked(y ~ crf(x, "nec3param"), data = dat,
                             family = fam),
               "requires link_hu = \"identity\"")
})

test_that("a joint count hurdle mean is finite where the count mean is 0", {
  # In the first three columns brms's denominator
  # 1 - (shape / (mu + shape))^shape rounds to 0.
  mu <- matrix(c(0, 6.5e-43, 1.7e-14, 2), nrow = 1)
  shape <- matrix(c(473.6, 300.3, 306.5, 5), nrow = 1)
  hu <- matrix(c(0.9, 0.95, 0.8, 0.1), nrow = 1)
  brms_mean <- mu / (1 - (shape / (mu + shape))^shape) * (1 - hu)
  local_mocked_bindings(
    posterior_epred = function(object, dpar = NULL, ...) {
      if (is.null(dpar)) {
        return(brms_mean)
      }
      switch(dpar, mu = mu, shape = shape, hu = hu)
    },
    .package = "bayesnec"
  )
  formula <- bnf(y ~ crf(x, "nec3param"))
  fit <- list(family = validate_family("hurdle_negbinomial"))
  expect_false(any(is.finite(brms_mean[1:3])))
  got <- bayesnec:::factorised_count_epred(fit, formula)
  expect_true(all(is.finite(got)))
  # The zero-truncated mean tends to 1 as mu tends to 0.
  expect_equal(got[1:3], 1 - hu[1:3])
  expect_equal(got[4], brms_mean[4])
  # fitted() reads the same draws rather than brms's fitted().
  object <- structure(list(fit = fit, bayesnecformula = formula),
                      class = c("bayesnecfit", "bnecfit"))
  expect_equal(fitted(object, summary = FALSE), got)

  mu <- matrix(c(0, 1e-20, 2), nrow = 1)
  hu <- matrix(c(0.9, 0.8, 0.1), nrow = 1)
  brms_mean <- mu / (1 - exp(-mu)) * (1 - hu)
  fit <- list(family = validate_family("hurdle_poisson"))
  expect_false(any(is.finite(brms_mean[1:2])))
  got <- bayesnec:::factorised_count_epred(fit, formula)
  expect_equal(got[1:2], 1 - hu[1:2])
  expect_equal(got[3], brms_mean[3])
})

test_that("a joint count hurdle mean takes every block from the same draws", {
  fit <- list(family = validate_family("hurdle_negbinomial"))
  seen_ids <- list()
  local_mocked_bindings(
    ndraws = function(object) 6L,
    posterior_epred = function(object, dpar, ndraws = NULL,
                               draw_ids = NULL, ...) {
      seen_ids[[dpar]] <<- draw_ids
      matrix(0.5, nrow = length(draw_ids), ncol = 1)
    },
    .package = "bayesnec"
  )
  set.seed(705)
  bayesnec:::factorised_count_epred(fit, bnf(y ~ crf(x, "nec3param")),
                                    ndraws = 3)
  expect_setequal(names(seen_ids), c("mu", "shape", "hu"))
  expect_length(seen_ids$mu, 3)
  expect_identical(seen_ids$shape, seen_ids$mu)
  expect_identical(seen_ids$hu, seen_ids$mu)
})

test_that("other families and single blocks take posterior_epred() as is", {
  calls <- list()
  local_mocked_bindings(
    posterior_epred = function(object, dpar = NULL, ...) {
      calls <<- c(calls, list(dpar))
      matrix(7, nrow = 1)
    },
    .package = "bayesnec"
  )
  formula <- bnf(y ~ crf(x, "nec3param"))
  for (tag in c("zero_inflated_negbinomial", "negbinomial", "hurdle_gamma")) {
    fit <- list(family = validate_family(tag))
    expect_equal(bayesnec:::factorised_count_epred(fit, formula),
                 matrix(7, nrow = 1))
  }
  fit <- list(family = validate_family("hurdle_negbinomial"))
  expect_equal(bayesnec:::factorised_count_epred(fit, formula, dpar = "mu"),
               matrix(7, nrow = 1))
  expect_identical(calls, list(NULL, NULL, NULL, "mu"))
})

test_that("bayesnec computes the expected response of a count hurdle", {
  formula <- bnf(y ~ crf(x, "nec3param"))
  truncated <- bayesnec:::add_hurdle_truncation(formula)
  for (tag in c("hurdle_poisson", "hurdle_negbinomial")) {
    expect_true(bayesnec:::computes_count_mean(formula, validate_family(tag)),
                label = tag)
  }
  for (tag in c("poisson", "negbinomial")) {
    fam <- validate_family(tag)
    expect_true(bayesnec:::computes_count_mean(truncated, fam), label = tag)
    expect_false(bayesnec:::computes_count_mean(formula, fam), label = tag)
  }
  for (tag in c("hurdle_gamma", "zero_inflated_beta", "zero_inflated_poisson",
                "zero_inflated_negbinomial", "gaussian")) {
    expect_false(bayesnec:::computes_count_mean(formula, validate_family(tag)),
                 label = tag)
  }
})
