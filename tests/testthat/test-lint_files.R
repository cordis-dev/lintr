test_that("lint_files skips relative paths excluded from settings without linting them", {
  the_dir <- withr::local_tempdir()
  dir.create(file.path(the_dir, "data-raw"))
  writeLines("x <- 1", file.path(the_dir, "data-raw", "big.R"))
  writeLines('exclusions: list("data-raw/")', file.path(the_dir, ".lintr"))
  withr::local_dir(the_dir)
  local_mocked_bindings(lint = function(...) cli::cli_abort("linted an excluded file"))

  lints <- lint_files("data-raw/big.R")

  expect_length(lints, 0L)
})

test_that("lint_files lints relative paths that are not excluded", {
  the_dir <- withr::local_tempdir()
  writeLines("x = 1", file.path(the_dir, "kept.R"))
  withr::local_dir(the_dir)

  lints <- lint_files("kept.R", linters = assignment_linter(), parse_settings = FALSE)

  expect_identical(unique(names(lints)), "kept.R")
})
