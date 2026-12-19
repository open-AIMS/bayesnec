test_that("returns null", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  expect_null(check_chains(nec4param))
})

test_that("returns pdf for bayesmanec objects with filename argument", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  filename <- random_filename(15)
  check_chains(manec_example, filename = filename) |>
    expect_invisible() |>
    expect_message()
  on.exit(file.remove(paste(filename, ".pdf", sep = "")))
})

test_that("check_chains on a grouped fit writes one pdf per level", {
  if (Sys.getenv("NOT_CRAN") == "") {
    skip_on_cran()
  }
  group <- structure(list(fits = list(a = manec_example, b = manec_example),
                          levels = c("a", "b"), group_var = "site"),
                     class = c("bayesnecgroupfit", "bnecfit"))
  filename <- file.path(tempdir(), random_filename(15))
  files <- paste0(filename, c("-a", "-b", ""), ".pdf")
  on.exit(unlink(files))
  expect_error(check_chains(group, filename = 1), "filename")
  messages <- capture_messages(check_chains(group, filename = filename))
  expect_length(grep("Chain plots saved", messages), 2)
  expect_true(all(file.exists(files[1:2])))
  expect_false(file.exists(files[3]))
  expect_message(check_chains(group, filename = filename, level = "a"),
                 "Chain plots saved")
  expect_true(file.exists(files[3]))
})

test_that("check_chains keeps both hurdle components' chain plots", {
  skip_on_cran()
  hurdle <- structure(list(growth = manec_example, survival = manec_example),
                      class = c("bayesnechurdlefit", "bnecfit"))
  filename <- tempfile()
  files <- paste0(filename, c("-growth", "-survival", ""), ".pdf")
  on.exit(unlink(files))
  result <- suppressMessages(check_chains(hurdle, filename = filename))
  expect_named(result, c("growth", "survival"))
  expect_true(all(file.size(files[1:2]) > 0))
  expect_false(file.exists(files[3]))
  expect_true(is.na(bayesnec:::plot_filename(NA, "growth")))
  expect_error(suppressMessages(check_chains(hurdle, filename = FALSE)),
               "filename")
})
