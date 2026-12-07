# ---
# repo: terminological/ggrrr
# file: standalone-directory-utils.R
# last-updated: 2026-12-02
# license: https://unlicense.org
# imports:
#   - fs
#   - magrittr
#   - rlang
#   - stringr
#   - testthat
#   - utils
# suggests:
#   - rstudioapi
#   - knitr
# ---

`%>%` = magrittr::`%>%`

# Project output directory tools ----
# N.B. unlike most standalones these are exported as they are useful in both
# package code and in vignettes. They are however hidden from the package help
# index with @keywords internal

#' Find a file in a data directory.
#'
#' This function generates a function that resolves a file path fragment to a
#' specific file location in an input directory.
#'
#' @param directory the root of the input
#'
#' @return a function that takes a relative path and returns the absolute path
#' of the input file. The function can take the same arguments as `fs::dir_ls`,
#' and particularly useful is `glob` and `type`. The function
#' @keywords internal
#' @concept output
#' @export
#' @unit
#' inp = .inputter(tempdir())
#' uniq = as.integer(Sys.time())
#' file_fn = function(i) return(sprintf("test_%d_%s.txt",uniq, as.character(i) ))
#' for (i in 1:10) {
#'   fs::file_touch(fs::path(tempdir(), file_fn(i)))
#' }
#'
#' testthat::expect_true(fs::file_exists(inp(file_fn(2))))
#' testthat::expect_error(inp(file_fn(0)))
#'
#' testthat::expect_equal(length(inp(glob=paste0("*/",file_fn("*")))),10)
#'
.inputter = function(
  directory = .here("input")
) {
  directory = fs::path_expand(directory)
  if (!fs::dir_exists(directory)) {
    stop("The given input directory does not exist: ", directory)
  }
  # TODO: dated subdirectories. most recent version.
  message("finding input from: ", directory)
  return(function(filename = "", ..., type = "file") {
    if (filename == "") {
      tmp = fs::dir_ls(directory, recurse = TRUE, type = type, ...)
      # tmp = fs::path_rel(tmp, directory)
      return(tmp)
    }
    path = fs::path(directory, filename)
    if (!fs::file_exists(path)) {
      stop("Could not locate file: ", path)
    }
    return(path)
  })
}

#' Generate a versioned file name in a subdirectory.
#'
#' This function generates a function that resolves a file path fragment to a
#' specific file location, accounting for a versioning strategy involving
#' the current date. The defaults create a naming strategy that places an
#' file in the "output" sub-directory of the current project with a filename suffix including
#' the date.
#'
#' @param directory the root of the output
#' @param ... not used must be empty
#' @param datedFile do you want the filename to have the date appended?
#' @param datedSubdirectory do you want the files to be placed in a dated subdirectory?
#'
#' @return a function that takes a filename and boolean delete parameter.
#' When called with a filename component this function will return the absolute path of a file which is
#' versioned with date. If the file exists and delete=TRUE it is deleted.
#' (allowing for libraries that refuse to overwrite existing files)
#' @keywords internal
#' @concept output
#' @export
#' @unit
#'
#' # default appends date to filename:
#' out = .outputter(tempdir())
#' tmp = out("test.pdf")
#' testthat::expect_match(tmp, "^.*/test-[0-9]{4}-[0-9]{2}-[0-9]{2}.pdf$")
#'
#' # default appends date to filename:
#' out2 = .outputter(tempdir(),datedSubdirectory=TRUE)
#' tmp2 = out2("test.pdf")
#' testthat::expect_match(tmp2, "^.*/[0-9]{4}-[0-9]{2}-[0-9]{2}/test.pdf$")
#'
.outputter = function(
  directory = .here("output"),
  ...,
  datedFile = !datedSubdirectory,
  datedSubdirectory = FALSE
) {
  rlang::check_dots_empty()
  directory = fs::path_norm(directory)
  fs::dir_create(directory)
  message("directing output to: ", directory)
  return(function(filename = "", delete = FALSE) {
    if (datedSubdirectory) {
      directory = fs::path(directory, Sys.Date())
      fs::dir_create(directory)
    }

    if (filename == "**BROWSE**") {
      utils::browseURL(directory)
      return(invisible(NULL))
    }

    ext = fs::path_ext(filename)
    if (datedFile) {
      filename = paste0(fs::path_ext_remove(filename), "-", Sys.Date()) %>%
        fs::path_ext_set(ext)
    }
    path = fs::path(directory, filename)
    if (delete & fs::file_exists(path)) {
      unlink(path)
    }

    return(path)
  })
}

#' Find the root of the current project
#'
#' gets a reverse directory listing and then finds the lowest directory
#' that contains an indication of there being a project in the directory
#' this should work where the `here` package does not
#' (particularly when knitting in CRAN checks for example, or running in a
#' non package project)
#'
#' @param inputFile a file to check the project root of.
#'
#' @return the file path of the root of the project
#' @keywords internal
#' @export
#' @concept output
#'
#' @unit
#' .locate_project()
.locate_project = function(inputFile = NULL) {
  . = NULL
  if (is.null(inputFile)) {
    inputFile = tryCatch(.this_script(), error = function(e) getwd())
  }
  absPath = inputFile %>% fs::path_expand()
  parent = unique(ifelse(fs::is_dir(absPath), absPath, fs::path_dir(absPath)))
  current = parent
  # add parent directories up to /user/home
  repeat {
    grandparent = unique(fs::path_dir(current))
    grandparent = grandparent[!grandparent %in% parent]
    if (length(grandparent) == 0) {
      break
    }
    parent = c(parent, grandparent)
    current = grandparent[grandparent != fs::path_home()]
  }
  root = fs::path_dir(fs::dir_ls(parent, glob = "*.Rproj", type = "file"))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(parent, glob = "*/DESCRIPTION", type = "file"))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(parent, glob = "*/NAMESPACE", type = "file"))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(parent, glob = "*/R", type = "directory"))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(
    parent,
    glob = "*/vignettes",
    type = "directory"
  ))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(
    parent,
    glob = "*/.git",
    all = TRUE,
    type = "directory"
  ))
  if (length(root) == 1) {
    return(root)
  }
  root = fs::path_dir(fs::dir_ls(
    parent,
    glob = "*/.Rproj.user",
    all = TRUE,
    type = "directory"
  ))
  if (length(root) == 1) {
    return(root)
  }
  # return the longest possible path with a .Rhistory file
  root = fs::path_dir(fs::dir_ls(
    parent,
    glob = "*/.Rhistory$",
    all = TRUE,
    type = "file"
  ))
  return(
    root %>%
      magrittr::extract(stringr::str_length(.) == max(stringr::str_length(.)))
  )
}

#' Drop in replacement for `here` (`here` pkg)
#'
#' @param ... the relative path within the project
#' @param projRoot the project root - defaults to `.locate_project()`
#'
#' @return a path
#' @keywords internal
#' @concept output
#' @export
#'
#' @unit
#' .here("vignettes")
.here = function(..., projRoot = .locate_project()) {
  return(fs::path(projRoot, ...))
}


#' Get the file path of the current script
#'
#' Finds the input document during knitting, the active saved RStudio
#' document, or the current sourced or command-line script.
#'
#' @return The absolute input path. When outside a script, warns and returns
#' the working directory.
#' @keywords internal
#' @concept output
#' @export
#' @unit
#' script = tempfile(fileext = ".R")
#' writeLines("script_path = .this_script()", script)
#' script_env = new.env()
#' source(script, local = script_env)
#' testthat::expect_identical(script_env$script_path, fs::path_abs(script))
.this_script = function() {
  if (.is_knitting() && requireNamespace("knitr", quietly = TRUE)) {
    input = knitr::current_input(dir = TRUE)
    if (isTRUE(nzchar(input, keepNA = TRUE))) {
      return(fs::path_abs(input))
    }
  }

  editor = .rstudio_script_path()
  if (!is.null(editor)) {
    return(editor)
  }

  for (frame in rev(seq_len(sys.nframe() - 1L))) {
    caller = sys.function(frame)
    context = sys.frame(frame)
    input = NULL
    if (identical(caller, base::source)) {
      input = context$ofile
    } else if (identical(caller, base::sys.source)) {
      input = context$file
    }
    if (is.character(input) && isTRUE(nzchar(input, keepNA = TRUE))) {
      root = context$owd
      if (is.null(root)) root = getwd()
      return(fs::path_abs(input, start = root))
    }
  }

  args = commandArgs(trailingOnly = FALSE)
  end = match("--args", args, nomatch = length(args) + 1L)
  file_arg = grep("^--file=", args[seq_len(end - 1L)], value = TRUE)
  input = sub("^--file=", "", file_arg)
  if (length(input) && nzchar(input[[1L]]) && input[[1L]] != "-") {
    return(fs::path_abs(input[[1L]]))
  }

  warning("not running in a script.", call. = FALSE)
  fs::path_abs(getwd())
}

.rstudio_script_path = function() {
  if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
    return(NULL)
  }

  context = tryCatch(rstudioapi::getActiveDocumentContext(), error = function(e) NULL)
  path = context$path
  if (!identical(context$id, "#console") && isTRUE(nzchar(path, keepNA = TRUE))) {
    return(fs::path_abs(path))
  }
  NULL
}


#' Check if the current code is being executed during document knitting
#'
#' @keywords internal
#' @concept output
#' @return
#' TRUE if the whole document is being knitted.
#' FALSE if running in chunk in RStudio, or otherwise outside of a knitr
.is_knitting = function() {
  isTRUE(getOption("knitr.in.progress"))
}

#' Check if the current code is being executed in a document chunk in
#' an RStudio session or when being knitted.
#'
#' @keywords internal
#' @concept output
#' @return
#' TRUE is being knitted OR running in chunk in RStudio
#' FALSE if not interactive or interactive but in console in RStudio
.is_running_in_chunk = function() {
  .is_knitting() || isTRUE(grepl("\\.Rmd$", .rstudio_script_path(), ignore.case = TRUE))
}
