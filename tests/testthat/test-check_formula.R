nec3param <- function(beta, nec, top, x) {
  top * exp(-exp(beta) * (x - nec) *
    ifelse(x - nec < 0, 0, 1))
}

data <- data.frame(x = seq(1, 20, length.out = 10), tr = 100, wght = c(1, 2),
                   group_1 = sample(c("a", "b"), 10, replace = TRUE),
                   group_2 = sample(c("c", "d"), 10, replace = TRUE))
data$y <- nec3param(beta = -0.2, nec = 4, top = 100, data$x)

test_that("correct classes", {
  f_0 <- y ~ crf(x, "nec3param")
  expect_s3_class(check_formula(bnf(f_0), data), "bayesnecformula")
  expect_error(check_formula(f_0, data))
  expect_error(check_formula(bnf(f_0), as.matrix(data)))
  data_x_char <- data
  data_x_char$x <- as.character(data_x_char$x)
  expect_s3_class(check_formula(bnf(f_0), data_x_char), "bayesnecformula")
})

test_that("all variables actually exist in the data frame", {
  # population-level covariates are not allowed
  f_1 <- y ~ crf(x, "nec3param") + z
  expect_error(check_formula(bnf(f_1), data),
               "not allowed in a bayesnec formula")
})

test_that("Parameter checks", {
  # Not every NEC equation has bot, so several exclusions can be reported.
  f_2 <- y | trials(tr) ~ crf(x, "nec") + (nec + bot | group_1)
  expect_s3_class(check_formula(bnf(f_2), data, run_par_checks = FALSE),
                  "bayesnecformula")
  check_formula(bnf(f_2), data, run_par_checks = TRUE) |>
    expect_message("Performing single parameter checks on all models...") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters") |>
    expect_message("\"bot\" not valid parameters")
  f_3 <- "log(y) | trials(tr) ~ crf(sqrt(x), \"nec3param\")"
  expect_s3_class(check_formula(bnf(f_3), data), "bayesnecformula")
  f_4 <- y | trials(tr) ~ crf(x, "nec3param") + ogl(group_1) + pgl(group_2)
  expect_s3_class(check_formula(bnf(f_4), data), "bayesnecformula")
  # There can only be one variable inside crf
  f_5 <- y | trials(tr) ~ crf(x + tr, "nec3param")
  expect_error(check_formula(bnf(f_5), data), "can only have one variable")
  f_6 <- y | trials(tr) ~ crf(sqrt(x + tr), "nec3param")
  expect_error(check_formula(bnf(f_6), data), "can only have one variable")
  # right hand side is either predictor or random variable
  f_7 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + tr
  expect_error(check_formula(bnf(f_7), data),
               "not allowed in a bayesnec formula")
  f_8 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + ogl(group_1)
  expect_s3_class(check_formula(bnf(f_8), data), "bayesnecformula")
  f_9 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + kgl(group_1)
  expect_error(check_formula(bnf(f_9), data),
               "not allowed in a bayesnec formula")
  # group-level cannot be numeric
  f_10 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + pgl(tr)
  expect_error(check_formula(bnf(f_10), data), "variables cannot be numeric")
  f_11 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + ogl(tr)
  expect_error(check_formula(bnf(f_11), data), "variables cannot be numeric")
  f_12 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + (nec | tr)
  expect_error(check_formula(bnf(f_12), data), "variables cannot be numeric")
  f_13 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + (nec + top | tr)
  expect_error(check_formula(bnf(f_13), data), "variables cannot be numeric")
  f_14 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + (nec + top | tr) +
    (beta | x)
  expect_error(check_formula(bnf(f_14), data), "variables cannot be numeric")
  # nested/interacting random effects accepted as long as variables exist
  f_15 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + ogl(group_1 / group_2)
  f_16 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + ogl(group_1:group_2)
  f_17 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + pgl(group_1 / group_2)
  f_18 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + pgl(group_1:group_2)
  f_19 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + (nec | group_1 / group_2)
  f_20 <- y | trials(tr) ~ crf(sqrt(x), "nec3param") + (nec | group_1:group_2)
  expect_s3_class(check_formula(bnf(f_15), data), "bayesnecformula")
  expect_s3_class(check_formula(bnf(f_16), data), "bayesnecformula")
  expect_s3_class(check_formula(bnf(f_17), data), "bayesnecformula")
  expect_s3_class(check_formula(bnf(f_18), data), "bayesnecformula")
  expect_s3_class(check_formula(bnf(f_19), data), "bayesnecformula")
  expect_s3_class(check_formula(bnf(f_20), data), "bayesnecformula")
  # complex nested inline functions for x are allowed (but will fail internally)
  f_21 <- y ~ crf(scale(sqrt(x), scale = FALSE), "nec3param")
  expect_s3_class(check_formula(bnf(f_21), data), "bayesnecformula")
})

test_that("every (par | group) term has its grouping checked against the data", {
  # Only the first bar term was checked, so a missing variable in a later one
  # passed here and failed inside brms instead.
  f <- y ~ crf(x, "nec3param") + (nec | group_1) + (top | not_here)
  expect_error(check_formula(bnf(f), data), "\"not_here\" not found")
  f <- y ~ crf(x, "nec3param") + (nec | group_1) + (top | group_1 / not_here)
  expect_error(check_formula(bnf(f), data), "\"not_here\" not found")
  f <- y ~ crf(x, "nec3param") + (nec | group_1) + (top | group_1:group_2)
  expect_s3_class(check_formula(bnf(f), data), "bayesnecformula")
})

# Duplicate measured columns under syntactic and spreadsheet-style names
# to compare each refusal with the accepted formula.
odd_data <- data.frame(x = seq(0.5, 10, length.out = 12),
                       y = rep(c(0, 4, 7, 2), 3),
                       hours = rep(c(1, 2), 6),
                       status = rep(c("none", "left"), 6),
                       grp = rep(c("a", "b"), each = 6))
odd_data[["conc mg"]] <- odd_data$x
odd_data[["growth (mm)"]] <- odd_data$y
odd_data[["exposure hours"]] <- odd_data$hours
odd_data[["cens code"]] <- odd_data$status

test_that("a non-syntactic name is refused by name in each term (#398)", {
  expect_error(
    check_formula(bnf(y ~ crf(`conc mg`, "nec3param")), odd_data),
    "\"conc mg\" in crf(`conc mg`, \"nec3param\")", fixed = TRUE
  )
  expect_error(
    check_formula(bnf(y ~ crf(log(`conc mg`), "nec3param")), odd_data),
    "\"conc mg\" in crf(log(`conc mg`), \"nec3param\")", fixed = TRUE
  )
  # Reach the predictor-name check through model.frame().
  expect_error(
    model.frame(bnf(y | rate(`exposure hours`) ~ crf(x, "nec3param")),
                data = odd_data),
    "\"exposure hours\" in rate(`exposure hours`)", fixed = TRUE
  )
  expect_error(
    check_formula(bnf(y | cens(`cens code`) ~ crf(x, "nec3param")), odd_data),
    "\"cens code\" in cens(`cens code`)", fixed = TRUE
  )
  expect_error(
    check_formula(bnf(`growth (mm)` ~ crf(x, "nec3param")), odd_data),
    "\"growth (mm)\" in the response", fixed = TRUE
  )
  expect_error(
    check_formula(bnf(y ~ crf(x, "nec3param") + pgl(`cens code`)), odd_data),
    "\"cens code\" in pgl(`cens code`)", fixed = TRUE
  )
})

test_that("the same formulas with syntactic names are unchanged (#398)", {
  f_list <- list(
    bnf(y ~ crf(x, "nec3param")),
    bnf(y ~ crf(log(x), "nec3param")),
    bnf(y | rate(hours) ~ crf(x, "nec3param")),
    bnf(y | cens(status) ~ crf(x, "nec3param")),
    bnf(y ~ crf(x, "nec3param") + pgl(status))
  )
  for (f in f_list) {
    expect_identical(check_formula(f, odd_data), f)
  }
  mf <- model.frame(bnf(y | rate(hours) ~ crf(x, "nec3param")), data = odd_data)
  expect_identical(mf$hours, odd_data$hours)
})

test_that("every offending name is reported in one refusal (#398)", {
  f <- bnf(`growth (mm)` | cens(`cens code`) ~ crf(`conc mg`, "nec3param"))
  err <- expect_error(check_formula(f, odd_data), "not syntactic R names")
  msg <- conditionMessage(err)
  expect_match(msg, "\"growth (mm)\" in the response", fixed = TRUE)
  expect_match(msg, "\"cens code\" in cens(`cens code`)", fixed = TRUE)
  expect_match(msg, "\"conc mg\" in crf(`conc mg`, \"nec3param\")",
               fixed = TRUE)
  # The suggested replacements are make.names()'s own, in the same order.
  expect_match(msg, "\"growth..mm.\"", fixed = TRUE)
  expect_match(msg, "\"cens.code\"", fixed = TRUE)
  expect_match(msg, "\"conc.mg\"", fixed = TRUE)
  # A name used in two terms is reported once, with both terms.
  f_2 <- bnf(y | cens(status, `conc mg`) ~ crf(`conc mg`, "nec3param"))
  expect_error(
    check_formula(f_2, odd_data),
    "\"conc mg\" in cens(status, `conc mg`) and crf(`conc mg`, \"nec3param\")",
    fixed = TRUE
  )
  # make.names() also rejects a leading digit and a reserved word.
  digit_data <- odd_data
  digit_data[["1st"]] <- digit_data$x
  expect_error(check_formula(bnf(y ~ crf(`1st`, "nec3param")), digit_data),
               "\"1st\" in crf(`1st`, \"nec3param\")", fixed = TRUE)
  # Two names that make.names() maps to the same name are given distinct
  # suggestions.
  clash_data <- odd_data
  clash_data[["conc-mg"]] <- clash_data$hours
  err <- expect_error(
    check_formula(bnf(y | rate(`conc-mg`) ~ crf(`conc mg`, "nec3param")),
                  clash_data),
    "not syntactic R names"
  )
  expect_match(conditionMessage(err), "gives \"conc.mg\", \"conc.mg.1\".",
               fixed = TRUE)
})

test_that("a model set held in a non-syntactic variable is accepted (#398)", {
  # Only the predictor of crf() is checked. The model argument is evaluated by
  # get_model_from_formula() and never reaches brms, so this call already
  # worked, and the refusal must not take it away.
  `nec models` <- c("nec3param", "nec4param")
  f <- bnf(y ~ crf(x, `nec models`))
  expect_identical(check_formula(f, odd_data), f)
  expect_named(make_brmsformula(f, data = odd_data),
               c("nec3param", "nec4param"))
})

test_that("disp() given a non-syntactic variable is accepted (#398)", {
  # disp() given anything but a one-sided formula names a variance function,
  # which parse_disp_term() evaluates in the formula's environment, as it does
  # the crf() model set. It names no column and never reaches brms by name.
  pos_data <- odd_data
  pos_data$y <- pos_data$y + 1
  `my vf` <- "power"
  f <- bnf(y ~ crf(x, "nec3param") + disp(`my vf`))
  expect_identical(check_formula(f, pos_data), f)
  expect_named(make_brmsformula(f, data = pos_data,
                                family = Gamma(link = "identity")),
               "nec3param")
  # A one-sided formula in disp() is a sub-model on columns, and is checked.
  expect_error(
    check_formula(bnf(y ~ crf(x, "nec3param") + disp(~ `conc mg`)), pos_data),
    "\"conc mg\" in disp(~`conc mg`)", fixed = TRUE
  )
})

test_that("bnec(), make_brmsformula() and get_priors() refuse first (#398)", {
  fits <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      fits <<- fits + 1L
      stop("a model fit was started")
    },
    .package = "bayesnec"
  )
  # A model set, because bnec() wraps each model's fit in try(): a refusal
  # raised per model would be printed once for each and the call would end on
  # "None of the models fit successfully" instead of this message.
  expect_error(
    bnec(y | rate(`exposure hours`) ~ crf(x, c("nec3param", "ecx4param")),
         data = odd_data),
    "\"exposure hours\" in rate(`exposure hours`)", fixed = TRUE
  )
  expect_error(
    bnec(`growth (mm)` ~ crf(x, c("nec3param", "ecx4param")),
         data = odd_data),
    "\"growth (mm)\" in the response", fixed = TRUE
  )
  expect_error(
    bnec(y ~ crf(`conc mg`, c("nec3param", "ecx4param")), data = odd_data),
    "\"conc mg\" in crf(`conc mg`, c(\"nec3param\", \"ecx4param\"))",
    fixed = TRUE
  )
  expect_equal(fits, 0L)
  expect_error(
    make_brmsformula(y | cens(`cens code`) ~
                       crf(x, c("nec3param", "ecx4param")),
                     data = odd_data),
    "\"cens code\" in cens(`cens code`)", fixed = TRUE
  )
  # A bare predictor, singly and in a set. make_brmsformula() rebuilds the
  # crf() term from deparsed text in single_model_formula() before it reaches
  # model.frame(), so these reach the refusal only through its own call.
  expect_error(
    make_brmsformula(y ~ crf(`conc mg`, "nec3param"), data = odd_data),
    "\"conc mg\" in crf(`conc mg`, \"nec3param\")", fixed = TRUE
  )
  expect_error(
    make_brmsformula(y ~ crf(`conc mg`, c("nec3param", "ecx4param")),
                     data = odd_data),
    "\"conc mg\" in crf(`conc mg`, c(\"nec3param\", \"ecx4param\"))",
    fixed = TRUE
  )
  # get_priors() builds the same per-model formula, after its own
  # model.frame().
  expect_error(
    get_priors(y ~ crf(`conc mg`, c("nec3param", "ecx4param")),
               data = odd_data),
    "\"conc mg\" in crf(`conc mg`, c(\"nec3param\", \"ecx4param\"))",
    fixed = TRUE
  )
})

test_that("grouped and factorised hurdle fits refuse before any fit (#398)", {
  fits <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      fits <<- fits + 1L
      stop("a component or level fit was started")
    },
    .package = "bayesnec"
  )
  expect_error(
    bnec_unmocked(y ~ crf(`conc mg`, "nec3param", by = grp), data = odd_data,
                  factorise = TRUE),
    "\"conc mg\" in crf(`conc mg`, \"nec3param\")", fixed = TRUE
  )
  expect_error(
    bnec_unmocked(y ~ crf(`conc mg`, "nec3param"), data = odd_data,
                  factorise = TRUE),
    "\"conc mg\" in crf(`conc mg`, \"nec3param\")", fixed = TRUE
  )
  expect_error(
    bnec_unmocked(`growth (mm)` ~ crf(x, "nec3param"), data = odd_data,
                  factorise = TRUE),
    "\"growth (mm)\" in the response", fixed = TRUE
  )
  expect_equal(fits, 0L)
})

# A crf() predictor written with a leading minus.

# x runs above 1 so that log(x - 1) is finite at every row.
minus_data <- data.frame(x = seq(1.5, 12, length.out = 12),
                         y = seq(9, 2, length.out = 12),
                         grp = rep(c("a", "b"), each = 6))

test_that("a crf() predictor with a leading minus is refused (#438)", {
  # The model frame and the brms formula read the minus as the formula
  # operator and fitted on x, while the estimators evaluated it as a negation.
  err <- expect_error(
    check_formula(bnf(y ~ crf(-x, "nec3param")), minus_data),
    "is written with a leading minus"
  )
  msg <- conditionMessage(err)
  expect_match(msg, "crf(-x, \"nec3param\")", fixed = TRUE)
  expect_match(msg, "fitted on x, not on -x.", fixed = TRUE)
  expect_match(msg, "as in crf(I(-x), \"nec3param\")", fixed = TRUE)
  # The outermost call is a unary minus, so it is refused, and the message
  # names the expression the frame would have held.
  err <- expect_error(
    check_formula(bnf(y ~ crf(-log(x), "nec3param")), minus_data),
    "is written with a leading minus"
  )
  expect_match(conditionMessage(err), "fitted on log(x), not on -log(x).",
               fixed = TRUE)
  expect_match(conditionMessage(err), "crf(I(-log(x)), \"nec3param\")",
               fixed = TRUE)
  # Parentheses do not hide it: the formula drops them and fits on x.
  expect_error(check_formula(bnf(y ~ crf((-x), "nec3param")), minus_data),
               "as in crf(I(-x), \"nec3param\")", fixed = TRUE)
  expect_error(check_formula(bnf(y ~ crf(-(x), "nec3param")), minus_data),
               "is written with a leading minus")
  err <- expect_error(
    check_formula(bnf(y ~ crf(+(-x), "nec3param")), minus_data),
    "contains a negation outside I()", fixed = TRUE
  )
  expect_match(conditionMessage(err), "fitted on x, not on -x.", fixed = TRUE)
  expect_match(conditionMessage(err), "crf(I(-x), \"nec3param\")",
               fixed = TRUE)
  expect_error(check_formula(bnf(y ~ crf((+(-x)), "nec3param")), minus_data),
               "contains a negation outside I()", fixed = TRUE)
  # Parentheses around the whole crf() term also disappear in model.frame().
  expect_error(check_formula(bnf(y ~ (crf(-x, "nec3param"))), minus_data),
               "is written with a leading minus")
  expect_error(
    model.frame(bnf(y ~ (crf(-x, "nec3param"))), data = minus_data),
    "is written with a leading minus"
  )
  expect_error(model.frame(bnf(y ~ crf(+(-x), "nec3param")),
                           data = minus_data),
               "contains a negation outside I()", fixed = TRUE)
  expect_error(
    check_formula(bnf(y ~ (crf(-x, "nec3param")) + ogl(grp)), minus_data),
    "is written with a leading minus"
  )
  # The argument named, and the model set before it.
  expect_error(
    check_formula(bnf(y ~ crf(model = "nec3param", x = -x)), minus_data),
    "crf(model = \"nec3param\", x = I(-x))", fixed = TRUE
  )
  # Reached through model.frame(), which every route builds.
  expect_error(model.frame(bnf(y ~ crf(-x, "nec3param")), data = minus_data),
               "is written with a leading minus")
})

test_that("a minus inside the predictor or under I() is not refused (#438)", {
  # I() is read as a negation on every path, and a minus inside a call is an
  # argument of that call rather than a formula operator.
  for (f in list(bnf(y ~ crf(I(-x), "nec3param")),
                 bnf(y ~ crf(log(x - 1), "nec3param")),
                 bnf(y ~ crf(I(-log(x)), "nec3param")),
                 bnf(y ~ crf(exp(-x), "nec3param")),
                 bnf(y ~ crf(+(x), "nec3param")),
                 bnf(y ~ (crf(x, "nec3param"))))) {
    expect_identical(check_formula(f, minus_data), f)
  }
  mf <- model.frame(bnf(y ~ crf(I(-x), "nec3param")), data = minus_data)
  expect_equal(as.numeric(mf[[2]]), -minus_data$x)
})

test_that("bnec(), make_brmsformula() and get_priors() refuse crf(-x) (#438)", {
  fits <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      fits <<- fits + 1L
      stop("a model fit was started")
    },
    .package = "bayesnec"
  )
  # A model set, because bnec() wraps each model's fit in try(): a refusal
  # raised per model would be printed once for each and the call would end on
  # "None of the models fit successfully" instead of this message.
  err <- expect_error(
    bnec(y ~ crf(-x, c("nec3param", "ecx4param")), data = minus_data),
    "is written with a leading minus"
  )
  expect_false(grepl("None of the models", conditionMessage(err)))
  expect_error(
    bnec(y ~ crf(-log(x), "nec3param"), data = minus_data),
    "is written with a leading minus"
  )
  expect_equal(fits, 0L)
  expect_error(
    make_brmsformula(y ~ crf(-x, c("nec3param", "ecx4param")),
                     data = minus_data),
    "is written with a leading minus"
  )
  expect_error(
    get_priors(y ~ crf(-x, c("nec3param", "ecx4param")), data = minus_data),
    "is written with a leading minus"
  )
  # The same formulas written with I() build as before.
  expect_named(make_brmsformula(y ~ crf(I(-x), c("nec3param", "ecx4param")),
                                data = minus_data),
               c("nec3param", "ecx4param"))
})

test_that("grouped and factorised hurdle fits refuse crf(-x) before any fit (#438)", {
  fits <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      fits <<- fits + 1L
      stop("a component or level fit was started")
    },
    .package = "bayesnec"
  )
  expect_error(
    bnec_unmocked(y ~ crf(-x, "nec3param", by = grp), data = minus_data,
                  factorise = TRUE),
    "is written with a leading minus"
  )
  hurdle_data <- minus_data
  hurdle_data$y[c(6, 12)] <- 0
  expect_error(
    bnec_unmocked(y ~ crf(-x, "nec3param"), data = hurdle_data,
                  factorise = TRUE),
    "is written with a leading minus"
  )
  expect_equal(fits, 0L)
})

test_that("a fit holding crf(-x) is refused where its frame is rebuilt (#438)", {
  # A fit made before the refusal was fitted on x. ecx() and nsec() stop at
  # the model frame they rebuild from the stored formula. The packaged fit is
  # relabelled, so that nothing is fitted.
  f <- nec4param
  f$bayesnecformula <- bayesnecformula(y ~ crf(-x, model = "nec4param"))
  expect_error(suppressMessages(ecx(f)), "is written with a leading minus")
  expect_error(suppressMessages(nsec(f)), "is written with a leading minus")
})

# ---- a formula operator at the top of a crf() predictor ----------------------

operator_forms <- c("x - 1", "log(x) - 1", "x^2", "log(x) + 1", "x * 2",
                    "x/2", "x:x", "x %in% x", "(x - 1)", "+(x - 1)")

crf_formula <- function(predictor, model = "\"nec3param\"", rest = "") {
  bnf(stats::as.formula(paste0("y ~ crf(", predictor, ", ", model, ")", rest)))
}

test_that("a formula operator at the top of the predictor is refused (#479)", {
  # A model formula reads the operator as formula syntax, so x - 1 and x^2
  # would be fitted on x. Each form is refused with the I() remedy.
  for (p in operator_forms) {
    err <- expect_error(check_formula(crf_formula(p), minus_data),
                        "at its top level", info = p)
    expect_match(conditionMessage(err), "write it inside I()", fixed = TRUE,
                 info = p)
    expect_error(model.frame(crf_formula(p), data = minus_data),
                 "at its top level", info = p)
  }
  msg <- conditionMessage(expect_error(
    check_formula(crf_formula("x - 1"), minus_data)
  ))
  expect_match(msg, "The predictor in crf(x - 1, \"nec3param\")", fixed = TRUE)
  expect_match(msg, "fitted on x, not on x - 1.", fixed = TRUE)
  expect_match(msg, "as in crf(I(x - 1), \"nec3param\")", fixed = TRUE)
  # Refused for what it is, not by a parse error from splitting the formula
  # text on ") + ".
  msg <- conditionMessage(expect_error(
    check_formula(crf_formula("log(x) + 1", rest = " + ogl(grp)"), minus_data)
  ))
  expect_match(msg, "fitted on log(x), not on log(x) + 1.", fixed = TRUE)
  expect_match(msg, "as in crf(I(log(x) + 1), \"nec3param\")", fixed = TRUE)
  expect_no_match(msg, "unexpected")
  # Enclosing parentheses and a unary plus are dropped first.
  expect_error(check_formula(crf_formula("+(x - 1)"), minus_data),
               "as in crf(I(x - 1), \"nec3param\")", fixed = TRUE)
  expect_error(check_formula(crf_formula("x^2"), minus_data),
               "fitted on x, not on x^2.", fixed = TRUE)
  # The argument named, and a form terms() itself refuses, which has no
  # single expression to name.
  expect_error(
    check_formula(bnf(y ~ crf(model = "nec3param", x = x^2)), minus_data),
    "crf(model = \"nec3param\", x = I(x^2))", fixed = TRUE
  )
  msg <- conditionMessage(expect_error(
    check_formula(crf_formula("x * 2"), minus_data)
  ))
  expect_match(msg, "operator * at its top level", fixed = TRUE)
  expect_no_match(msg, "fitted on")
  # Two variables are refused for naming two, as before.
  expect_error(check_formula(crf_formula("log(x) + log(grp)"), minus_data),
               "can only have one variable")
})

test_that("an operator inside a call or under I() is accepted (#479)", {
  for (p in c("I(x - 1)", "log(x + 1)", "(log(x))", "sqrt(log(x) + 1)",
              "I(log(x) + 1)", "+x")) {
    f <- crf_formula(p, rest = " + ogl(grp)")
    expect_identical(check_formula(f, minus_data), f, info = p)
  }
  mf <- model.frame(crf_formula("I(x - 1)"), data = minus_data)
  expect_equal(as.numeric(mf[[2]]), minus_data$x - 1)
  mf <- model.frame(crf_formula("sqrt(log(x) + 1)"), data = minus_data)
  expect_equal(mf[[2]], sqrt(log(minus_data$x) + 1))
})

test_that("redundant parentheses are read as R reads them (#479)", {
  bare <- crf_formula("log(x)")
  paren <- crf_formula("(log(x))")
  expect_identical(bayesnec:::crf_x_call(paren), quote(log(x)))
  expect_identical(bayesnec:::crf_x_call(crf_formula("+x")), quote(x))
  expect_identical(bayesnec:::crf_x_call(crf_formula("I(x - 1)")),
                   quote(I(x - 1)))
  expect_equal(bayesnec:::sub_x_transformation(2, paren), log(2))
  expect_identical(names(model.frame(paren, data = minus_data)),
                   names(model.frame(bare, data = minus_data)))
  # The brms formula is not wrapped in I() and matches the bare predictor.
  expect_identical(
    deparse1(make_brmsformula(paren, data = minus_data)$nec3param$formula),
    deparse1(make_brmsformula(bare, data = minus_data)$nec3param$formula)
  )
})

test_that("bnec() and the other entry points refuse before any fit (#479)", {
  fits <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      fits <<- fits + 1L
      stop("a model fit was started")
    },
    .package = "bayesnec"
  )
  set <- "c(\"nec3param\", \"ecx4param\")"
  for (p in c("x - 1", "log(x) + 1", "x^2")) {
    err <- expect_error(bnec(crf_formula(p, set), data = minus_data),
                        "at its top level", info = p)
    expect_no_match(conditionMessage(err), "None of the models")
    expect_error(make_brmsformula(crf_formula(p, set), data = minus_data),
                 "at its top level", info = p)
    expect_error(get_priors(crf_formula(p, set), data = minus_data),
                 "at its top level", info = p)
  }
  expect_equal(fits, 0L)
})

test_that("grouped and factorised hurdle fits refuse before any fit (#479)", {
  fits <- 0L
  local_mocked_bindings(
    bnec = function(...) {
      fits <<- fits + 1L
      stop("a component or level fit was started")
    },
    .package = "bayesnec"
  )
  expect_error(
    bnec_unmocked(crf_formula("log(x) + 1", "\"nec3param\", by = grp"),
                  data = minus_data, factorise = TRUE),
    "at its top level"
  )
  hurdle_data <- minus_data
  hurdle_data$y[c(6, 12)] <- 0
  expect_error(bnec_unmocked(crf_formula("x - 1"), data = hurdle_data,
                             factorise = TRUE),
               "at its top level")
  expect_equal(fits, 0L)
})

test_that("a fit holding an operator is refused where its frame is rebuilt (#479)", {
  # Relabel the fit as crf(x - 1) without refitting. ecx() and nsec() refuse
  # it when rebuilding the frame; nec() still reads x unchanged.
  f <- nec4param
  f$bayesnecformula <- bayesnecformula(y ~ crf(x - 1, model = "nec4param"))
  expect_error(suppressMessages(ecx(f)), "at its top level")
  expect_error(suppressMessages(nsec(f)), "at its top level")
  msgs <- testthat::capture_messages(value <- nec(f))
  expect_false(any(grepl("transforms its predictor inline", msgs)))
  expect_equal(value, nec(nec4param))
})

test_that("a second crf() term and a crf() with no equation are refused", {
  d <- minus_data
  d$z <- d$x
  two <- bnf(y ~ crf(x, "nec3param") + crf(z, "nec4param"))
  expect_error(check_formula(two, d),
               "The formula has 2 crf() terms, and one is allowed",
               fixed = TRUE)
  expect_error(make_brmsformula(y ~ crf(x, "nec3param") +
                                  crf(z, "nec4param"), data = d),
               "2 crf() terms", fixed = TRUE)
  expect_error(check_formula(bnf(y ~ crf(x)), d),
               "crf() needs the equations to fit as its second argument, as in crf(x, \"nec3param\")",
               fixed = TRUE)
  expect_error(make_brmsformula(y ~ crf(log(x)), data = d),
               "as in crf(log(x), \"nec3param\")", fixed = TRUE)
})

test_that("a misspelt equation is refused by name before any fit", {
  fits <- 0L
  local_mocked_bindings(
    fit_bayesnec = function(...) {
      fits <<- fits + 1L
      stop("a model fit was started")
    },
    bnec = function(...) {
      fits <<- fits + 1L
      stop("a level fit was started")
    },
    .package = "bayesnec"
  )
  msg <- "\"nec3parm\" is not an equation that bayesnec fits"
  f <- y ~ crf(x, c("nec3parm", "ecx4param"))
  expect_error(check_formula(bnf(f), minus_data), msg, fixed = TRUE)
  expect_error(make_brmsformula(f, data = minus_data), msg, fixed = TRUE)
  expect_error(get_priors(f, data = minus_data), msg, fixed = TRUE)
  expect_error(bnec_unmocked(y ~ crf(x, c("nec3parm", "ecx4param"), by = grp),
                             data = minus_data, factorise = TRUE),
               msg, fixed = TRUE)
  expect_error(
    check_formula(bnf(y ~ crf(x, c("nec3parm", "ecxfoo"))), minus_data),
    "\"nec3parm\", \"ecxfoo\" are not equations", fixed = TRUE
  )
  # A group name is accepted.
  expect_s3_class(check_formula(bnf(y ~ crf(x, "ecx")), minus_data),
                  "bayesnecformula")
  expect_equal(fits, 0L)
})
