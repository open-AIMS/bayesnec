test_that("residuals() is refused for every fitted model class", {
  classes <- c("bayesnecfit", "bayesmanecfit", "bayesnecgroupfit",
               "bayesnechurdlefit", "bayesnecjointfit")
  for (cl in classes) {
    fit <- structure(list(), class = c(cl, "bnecfit"))
    expect_error(residuals(fit), "does not calculate residuals", info = cl)
    expect_error(resid(fit), "fitted\\(\\)", info = cl)
  }
})

test_that("the residuals the refusal describes are response minus fitted", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  y <- pull_brmsfit(manec_example, model = "nec4param")$data$y
  res <- y - fitted(manec_example)[, "Estimate"]
  expect_length(res, length(y))
  expect_true(all(is.finite(res)))
  expect_lt(abs(median(res)), 0.5)
})
