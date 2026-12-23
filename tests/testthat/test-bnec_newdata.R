test_that("bnec_newdata refuses a resolution that is not a single whole number", {
  for (bad in list(0, 2.5, c(2, 3), NA_real_, "10", Inf)) {
    expect_error(bnec_newdata(nec4param, resolution = bad),
                 "single whole number of at least 1")
  }
  expect_equal(nrow(bnec_newdata(nec4param, resolution = 1)), 1)
  expect_equal(nrow(bnec_newdata(nec4param, resolution = 7)), 7)
})

test_that("bnec and amend refuse a fractional resolution before fitting", {
  # The grid check would otherwise stop the call after every model had been
  # fitted.
  expect_error(bnec(y ~ crf(x, "nec3param"), data = nec_data,
                    resolution = 100.5), "must be one whole number")
  expect_error(amend(manec_example, drop = "nec4param", resolution = 10.5),
               "must be one whole number")
})

test_that("every grid default is 500 points, except two named defaults", {
  ns <- asNamespace("bayesnec")
  defaults <- unlist(lapply(ls(ns, all.names = TRUE), function(name) {
    fun <- get(name, envir = ns)
    if (!is.function(fun)) return(NULL)
    args <- formals(fun)
    if (is.numeric(args$resolution)) stats::setNames(args$resolution, name)
  }))
  newdata <- grep("^bnec_newdata", names(defaults), value = TRUE)
  expect_true(all(defaults[newdata] == 100))
  expect_identical(unname(defaults["compare_fitted"]), 50)
  # rounded() takes the rounding step, not a grid size.
  rest <- defaults[setdiff(names(defaults),
                           c(newdata, "compare_fitted", "rounded"))]
  expect_true("bnec" %in% names(rest))
  expect_true(all(rest == 500), info = names(rest)[rest != 500])
})
