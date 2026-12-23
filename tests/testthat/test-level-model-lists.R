level_choice_data <- function() {
  data.frame(
    x = rep(c(0.1, 0.5, 1, 2, 4, 8), 2),
    y = rep(c(0.96, 0.91, 0.85, 0.5, 0.37, 0.12), 2),
    metal = factor(rep(c("Cu", "Zn"), each = 6),
                   levels = c("Zn", "Cu", "unused")),
    batch = rep(letters[1:3], 4)
  )
}

test_that("equation sets match observed level names in factor order", {
  d <- level_choice_data()
  f <- bnf(y ~ crf(x, list(Cu = "decline", Zn = c("nec3param", "nec4param")),
                   by = metal) + hgl(batch))
  expect_identical(check_formula(f, d), f)
  expect_false("metal" %in% names(stats::model.frame(f, d)))
  expect_identical(level_model_sets(f, levels(factor(d$metal))),
                   list(Zn = c("nec3param", "nec4param"),
                        Cu = mod_groups$decline))
  d$metal <- stats::relevel(d$metal, "Cu")
  expect_identical(level_model_sets(f, levels(factor(d$metal))),
                   list(Cu = mod_groups$decline,
                        Zn = c("nec3param", "nec4param")))
})

test_that("models() supplies either a common set or an entry in a list", {
  levs <- c("Zn", "Cu")
  eqs <- models("decline", max_pars = 3)
  f <- bnf(y ~ crf(x, eqs, by = metal))
  expect_identical(level_model_sets(f, levs),
                   list(Zn = names(eqs), Cu = names(eqs)))
  f <- bnf(y ~ crf(x, list(Cu = eqs, Zn = "ecxll5"), by = metal))
  expect_identical(level_model_sets(f, levs),
                   list(Zn = "ecxll5", Cu = names(eqs)))
})

test_that("observed grouping levels need non-blank labels", {
  for (label in c("", " \t ")) {
    d <- level_choice_data()
    levels(d$metal)[1] <- label
    expect_error(check_formula(bnf(y ~ crf(x, "nec3param", by = metal)), d),
                 'grouping column "metal" has a blank level')
    choices <- stats::setNames(list("nec3param", "ecxll4"), c("Cu", label))
    expect_error(check_formula(bnf(y ~ crf(x, choices, by = metal)), d),
                 'grouping column "metal" has a blank level')
  }
})

test_that("a list needs one unique name per observed level and valid choices", {
  d <- level_choice_data()
  for (choices in list(
    list("nec3param", "ecxll4"), list(Cu = "nec3param", "ecxll4"),
    list(Cu = "nec3param", Cu = "ecxll4"), list(Cu = "nec3param"),
    list(Cu = "nec3param", Zn = "nec4param", unused = "ecxll4"),
    list(Cu = "nec3param", Ag = "ecxll4"),
    stats::setNames(list("nec3param", "ecxll4"), c("Cu", NA_character_))
  )) {
    expect_error(check_formula(bnf(y ~ crf(x, choices, by = metal)), d),
                 'one named entry.*"metal".*"Zn".*"Cu"')
  }
  for (bad in list(character(0), NULL, NA_character_, 42, "wrong")) {
    choices <- list(Cu = bad, Zn = "nec4param")
    expect_error(check_formula(bnf(y ~ crf(x, choices, by = metal)), d),
                 'At level "Cu" of "metal"')
  }
  expect_error(check_formula(bnf(y ~ crf(x, list(Cu = "nec3param"))), d),
               "requires `by`", fixed = TRUE)
})

test_that("a vector named by level is refused on both routes", {
  d <- level_choice_data()
  choices <- c(Cu = "ecxll5", Zn = "nec3param")
  f <- y ~ crf(x, choices, by = metal)
  msg <- 'list(Cu = "ecxll5", Zn = "nec3param"), not with c()'
  expect_error(check_formula(bnf(f), d), msg, fixed = TRUE)
  expect_error(bnec_unmocked(f, d, family = "Beta"), msg, fixed = TRUE)
  expect_error(bnec_unmocked(f, d, family = "Beta", factorise = TRUE),
               msg, fixed = TRUE)
  expect_error(check_formula(bnf(y ~ crf(x, c(Cu = "ecxll5", "nec3param"),
                                          by = metal)), d),
               'list with one entry for each level of "metal" ("Zn", "Cu")',
               fixed = TRUE)
  # Names that are not levels leave the vector a common set.
  same <- c(a = "nec3param", b = "nec4param")
  expect_identical(level_model_sets(bnf(y ~ crf(x, same, by = metal)),
                                    c("Zn", "Cu")),
                   list(Zn = same, Cu = same))
})

test_that("factorised fits use each level's choices and retain the by formula", {
  d <- level_choice_data()
  # crf() reads eqs from the caller even when a data column has that name.
  d$eqs <- "unused"
  local_mocked_bindings(
    bnec = function(formula, data, ...) {
      list(formula = formula, rows = rownames(data))
    },
    .package = "bayesnec"
  )
  run <- function() {
    eqs <- list(Cu = "ecxll5", Zn = c("nec3param", "nec4param"))
    bnec_unmocked(y ~ crf(log(x), eqs, by = metal) + hgl(batch) + disp(~x),
                  d, family = "Beta", seed = 48, factorise = TRUE)
  }
  fit <- suppressMessages(run())
  expect_named(fit$fits, c("Zn", "Cu"))
  expect_identical(get_by_from_formula(fit$formula), "metal")
  expect_identical(attr(stats::model.frame(fit$formula, d), "bnec_group"),
                   "batch")
  choices <- level_model_sets(fit$formula, fit$levels)
  expect_identical(choices, list(Zn = c("nec3param", "nec4param"),
                                 Cu = "ecxll5"))
  for (lev in fit$levels) {
    part <- fit$fits[[lev]]
    expect_identical(part$rows, rownames(d)[d$metal == lev])
    expect_null(get_by_from_formula(part$formula))
    expect_identical(get_model_from_formula(part$formula), choices[[lev]])
    expect_match(deparse1(part$formula), "log(x)", fixed = TRUE)
    expect_match(deparse1(part$formula), "hgl(batch)", fixed = TRUE)
    expect_match(deparse1(part$formula), "disp(~x)", fixed = TRUE)
  }
})

test_that("an invalid later set stops a factorised call before fitting", {
  d <- level_choice_data()
  local_mocked_bindings(
    bnec = function(...) stop("started a fit"), .package = "bayesnec"
  )
  for (bad in c("neclin", "ecxflat", "necsigm")) {
    eqs <- list(Cu = bad, Zn = "nec3param")
    expect_error(suppressMessages(bnec_unmocked(
      y ~ crf(log(x), eqs, by = metal) + hgl(batch),
      d, family = "Beta", factorise = TRUE
    )), 'At level "Cu" of "metal"')
  }
})

test_that("only substitutions are reported for levels at a bound", {
  d <- level_choice_data()
  d$y <- as.integer(d$metal == "Cu")
  f <- bnf(y ~ crf(x, list(Cu = "ecxflat", Zn = "nec4param"), by = metal))
  grp <- factor(d$metal)
  msg <- capture_messages(flat <- constant_fallback_levels(
    stats::model.frame(f, d), brms::bernoulli(), grp, "metal",
    model = level_model_sets(f, levels(grp))
  ))
  expect_setequal(flat, c("Cu", "Zn"))
  expect_match(msg, '1 level(s) of "metal": "Zn"', fixed = TRUE)
  expect_false(any(grepl("Cu", msg, fixed = TRUE)))
})
