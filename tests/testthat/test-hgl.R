hgl_data <- function() {
  d <- nec_data
  d$g <- factor(rep(letters[1:4], length.out = nrow(d)))
  d$h <- factor(rep(c("u", "v"), length.out = nrow(d)))
  d
}

test_that("hgl() builds the explicit pair's formula for every equation", {
  d <- hgl_data()
  for (pair in list(
    c("hgl(g)", "(ec50 | g) + (nec | g)"),
    c("(top | h) + hgl(g)",
      "(top | h) + (ec50 | g) + (nec | g)"),
    c("hgl(g) + (top | h)",
      "(ec50 | g) + (nec | g) + (top | h)")
  )) {
    horizontal <- make_brmsformula(
      bnf(paste0('y ~ crf(x, "all") + ', pair[1])), d,
      family = gaussian()
    )
    explicit <- suppressMessages(make_brmsformula(
      bnf(paste0('y ~ crf(x, "all") + ', pair[2])), d,
      family = gaussian()
    ))
    expect_setequal(names(horizontal), names(models("all")))
    for (m in names(horizontal)) {
      expect_identical(horizontal[[m]], explicit[[m]],
                       info = paste(m, pair[1]))
    }
  }
})

test_that("longer call names are refused as unknown terms", {
  d <- hgl_data()
  for (term in c("myhgl(g)", "xpgl(g)", "myogl(g)")) {
    f <- bnf(paste0('y ~ crf(x, "nec3param") + ', term))
    expect_error(check_formula(f, d), term, fixed = TRUE)
    expect_error(make_brmsformula(f, d, family = gaussian()),
                 term, fixed = TRUE)
  }
})

test_that("hgl() excludes exactly the equations without nec or ec50", {
  f <- bnf(y ~ crf(x, "all") + hgl(g))
  excluded <- bayesnec:::group_term_exclusions(f, names(models("all")))
  expect_setequal(excluded$model,
                  c("ecxlin", "ecxexp", "ecxsigm", "ecxflat"))
  expect_true(all(grepl('keeps no group-level term on "g"',
                        excluded$reason, fixed = TRUE)))
  expect_true(all(grepl("has neither nec nor ec50", excluded$reason,
                        fixed = TRUE)))
  report <- character()
  withCallingHandlers(
    bayesnec:::check_group_terms(names(models("all")), f),
    message = function(m) {
      report <<- c(report, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_match(report, "Dropping the model(s)", fixed = TRUE)
  for (m in excluded$model) expect_match(report, m, fixed = TRUE)
  expect_error(bayesnec:::check_group_terms(excluded$model, f),
               "No equation requested can be fitted.*hgl\\(\\)")
  for (term in c("ogl(g)", "pgl(g)")) {
    with_other <- bnf(paste0('y ~ crf(x, "ecxexp") + hgl(g) + ', term))
    expect_identical(nrow(bayesnec:::group_term_exclusions(
      with_other, "ecxexp")), 0L, info = term)
  }
  for (term in c("ogl(g)", "pgl(g)")) {
    f_by <- bnf(paste0('y ~ crf(x, "ecxflat") + ',
                       'hgl(gr(g, by = h)) + ', term))
    expect_identical(nrow(bayesnec:::group_term_exclusions(
      f_by, "ecxflat")), 0L, info = term)
  }
})

test_that("hgl() keeps the position of explicit group-level terms", {
  d <- hgl_data()
  horizontal <- make_brmsformula(
    y ~ crf(x, "ecx4param") + (ec50 | h) + hgl(g), d,
    family = gaussian()
  )[[1]]
  explicit <- make_brmsformula(
    y ~ crf(x, "ecx4param") + (ec50 | h) + (ec50 | g) + (nec | g),
    d, family = gaussian()
  )[[1]]
  expect_identical(horizontal, explicit)
  expect_identical(deparse1(horizontal$pforms$ec50),
                   "ec50 ~ 1 + (1 | h) + (1 | g)")

  for (pair in list(
    c("hgl(g) + pgl(h)", "(ec50 | g) + (nec | g) + pgl(h)"),
    c("pgl(h) + hgl(g)", "pgl(h) + (ec50 | g) + (nec | g)")
  )) {
    horizontal <- make_brmsformula(
      bnf(paste0('y ~ crf(x, "nec3param") + ', pair[1])), d,
      family = gaussian()
    )[[1]]
    explicit <- suppressMessages(make_brmsformula(
      bnf(paste0('y ~ crf(x, "nec3param") + ', pair[2])), d,
      family = gaussian()
    )[[1]])
    expect_identical(horizontal, explicit, info = pair[1])
  }

  horizontal_priors <- get_priors(
    y ~ crf(x, "nec3param") + hgl(g) + ogl(g), d,
    family = gaussian()
  )
  explicit_priors <- get_priors(
    y ~ crf(x, "nec3param") + (ec50 | g) + (nec | g) + ogl(g), d,
    family = gaussian()
  )
  expect_identical(horizontal_priors, explicit_priors)
})

test_that("hgl() expands nested, crossed and gr() groupings", {
  d <- hgl_data()
  nested <- make_brmsformula(y ~ crf(x, "nec3param") + hgl(g/h), d,
                             family = gaussian())[[1]]
  expect_identical(deparse1(nested$pforms$nec),
                   "nec ~ 1 + (1 | g) + (1 | g:h)")
  crossed <- make_brmsformula(y ~ crf(x, "ecx4param") + hgl(g*h), d,
                              family = gaussian())[[1]]
  expect_identical(deparse1(crossed$pforms$ec50),
                   "ec50 ~ 1 + (1 | g) + (1 | h) + (1 | g:h)")
  separate <- make_brmsformula(y ~ crf(x, "nec3param") + hgl(g + h), d,
                               family = gaussian())[[1]]
  expect_identical(deparse1(separate$pforms$nec),
                   "nec ~ 1 + (1 | g) + (1 | h)")
  by_group <- make_brmsformula(
    y ~ crf(x, "nec3param") + hgl(gr(g, by = h)), d,
    family = gaussian()
  )[[1]]
  expect_match(deparse1(by_group$pforms$nec),
               "(1 | gr(g, by = h))", fixed = TRUE)
  expect_s3_class(brms::standata(by_group, data = d, family = gaussian()),
                  "list")
  expect_error(check_formula(bnf(y ~ crf(x, "nec3param") + hgl(nope)), d),
               "not found in dataset")
})

test_that("hgl() uses the existing duplicate group-term rule", {
  d <- hgl_data()
  for (m in c("nec3param", "ecx4param")) {
    par <- if (m == "nec3param") "nec" else "ec50"
    combined <- bnf(paste0('y ~ crf(x, "', m,
                           '") + hgl(g) + (', par, ' | g)'))
    bfm <- make_brmsformula(combined, d, family = gaussian())[[1]]
    expect_identical(deparse1(bfm$pforms[[par]]),
                     paste0(par, " ~ 1 + (1 | g)"), info = m)
    combined <- bnf(paste0('y ~ crf(x, "', m,
                           '") + hgl(g) + pgl(g)'))
    bfm <- make_brmsformula(combined, d, family = gaussian())[[1]]
    expect_identical(deparse1(bfm$pforms[[par]]),
                     paste0(par, " ~ 1 + (1 | g)"), info = m)
  }
})

test_that("a fitted hgl() model matches the explicit pair", {
  skip_unless_full_suite()
  d <- hgl_data()
  fit <- function(term) {
    suppressWarnings(suppressMessages(bnec(
      bnf(paste0('y ~ crf(x, c("nec3param", "ecxexp")) + ', term)),
      data = d, family = gaussian(), chains = 1, iter = 300,
      warmup = 150, seed = 623, refresh = 0
    )))
  }
  horizontal <- fit("hgl(g)")
  explicit <- fit("(ec50 | g) + (nec | g)")
  record <- bnec_record(horizontal)
  expect_identical(record$excluded$model, "ecxexp")
  expect_match(record$excluded$reason, "has neither nec nor ec50",
               fixed = TRUE)
  expect_identical(stats::formula(horizontal$fit),
                   stats::formula(explicit$fit))
  expect_identical(brms::stancode(horizontal$fit),
                   brms::stancode(explicit$fit))
  expect_identical(brms::standata(horizontal$fit),
                   brms::standata(explicit$fit))
  expect_identical(horizontal$fit$prior, explicit$fit$prior)
  expect_identical(horizontal$fit$fit@inits, explicit$fit$fit@inits)
  sd <- group_level_sd(horizontal)
  expect_identical(sd$parameter, "nec")
  expect_identical(sd$group, "g")
})
