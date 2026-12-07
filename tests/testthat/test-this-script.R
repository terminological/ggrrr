test_that(".this_script resolves relative scripts sourced with chdir", {
  root = withr::local_tempdir()
  withr::local_dir(root)
  dir.create("scripts")
  writeLines("script_path = .this_script()", "scripts/inner.R")
  writeLines('source("scripts/inner.R", local = TRUE, chdir = TRUE)', "outer.R")

  script_env = new.env()
  source("outer.R", local = script_env)
  expect_identical(script_env$script_path, fs::path_abs("scripts/inner.R"))
})

test_that(".this_script reports the input document while knitting", {
  skip_if_not_installed("knitr")
  root = withr::local_tempdir()
  input = fs::path(root, "input.Rmd")
  writeLines(c("```{r}", "script_path = .this_script()", "```"), input)

  knit_env = new.env()
  knitr::knit(input, fs::path(root, "output.md"), envir = knit_env, quiet = TRUE)
  expect_identical(knit_env$script_path, input)
})

test_that(".this_script uses a saved RStudio editor path", {
  skip_if_not_installed("rstudioapi")
  editor = tempfile(fileext = ".Rmd")
  testthat::local_mocked_bindings(
    isAvailable = function() TRUE,
    getActiveDocumentContext = function() list(id = "editor", path = editor),
    getSourceEditorContext = function(id = NULL) list(id = "editor", path = editor),
    .package = "rstudioapi"
  )

  expect_true(.is_running_in_chunk())
  expect_identical(.this_script(), fs::path_abs(editor))
})

test_that(".this_script bypasses unavailable and unsaved RStudio editors", {
  skip_if_not_installed("rstudioapi")
  script = tempfile(fileext = ".R")
  writeLines("script_path = .this_script()", script)
  script_env = new.env()

  available = FALSE
  testthat::local_mocked_bindings(
    isAvailable = function() available,
    getActiveDocumentContext = function() {
      if (!available) stop("RStudio unavailable")
      list(id = "editor", path = "")
    },
    .package = "rstudioapi"
  )

  expect_silent(expect_false(.is_running_in_chunk()))
  available = TRUE
  source(script, local = script_env)
  expect_identical(script_env$script_path, fs::path_abs(script))
})
