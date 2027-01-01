# The lints for a given file should be the same regardless of the working
# directory

test_that("lint() results do not depend on the working directory", {
  # Helper function: run assignment_linter on a given file
  lint_assignments <- function(filename) {
    lint(filename, linters = list(assignment_linter()))
  }

  # a dummy package for use in the test
  pkg_path <- test_path("dummy_packages", "assignmentLinter")

  # put a .lintr in the package root that excludes the first line of `R/jkl.R`
  local_config("exclusions: list('R/jkl.R' = 1)", pkg_path)

  # linting the `R/jkl.R` should identify the following assignment lint on the
  # second line of the file
  expected_lines <- "mno = 789"

  # lint the file from:
  # - outside the package
  # - at the package root
  # - in the package's R/ directory

  lints_from_outside <- lint_assignments(
    file.path(pkg_path, "R", "jkl.R")
  )
  lints_from_pkg_root <- withr::with_dir(
    pkg_path,
    lint_assignments(file.path("R", "jkl.R"))
  )
  lints_from_a_subdir <- withr::with_dir(
    file.path(pkg_path, "R"),
    lint_assignments("jkl.R")
  )

  expect_identical(
    as.data.frame(lints_from_pkg_root)[["line"]],
    expected_lines
  )
  expect_identical(
    as.data.frame(lints_from_outside),
    as.data.frame(lints_from_pkg_root)
  )
  expect_identical(
    as.data.frame(lints_from_a_subdir),
    as.data.frame(lints_from_pkg_root)
  )
})

# The lints for a given file should be the same regardless of where the .lintr
# file is positioned (file-exclusions in the .lintr should be relative to the
# directory containing the .lintr)

test_that("lint() results do not depend on the position of the .lintr", {
  # .lintr config files for lint(filepath) are looked for in:
  # - the same directory as filepath
  # - the project directory
  # - the user's home directory
  lint_with_config <- function(config_string, config_dir, filename) {
    local_config(config_string, config_dir)
    lint(filename, linters = assignment_linter())
  }

  # a dummy package for use in the test
  pkg_path <- test_path("dummy_packages", "assignmentLinter")

  # we lint the file <pkg-root>/R/jkl.R using the pkg-root as working directory
  # and
  # - 1) a .lintr config in the package root,
  # - 2) a .lintr config in the source directory R/

  # The second line of jkl.R contains the following assignment lint:
  expected_lines <- "mno = 789"

  lints_with_config_at_pkg_root <- withr::with_dir(
    pkg_path,
    lint_with_config(
      config_string = "exclusions: list('R/jkl.R' = 1)",
      config_dir = ".",
      filename = file.path("R", "jkl.R")
    )
  )

  lints_with_config_in_r_dir <- withr::with_dir(
    pkg_path,
    lint_with_config(
      config_string = "exclusions: list('jkl.R' = 1)",
      config_dir = "R",
      filename = file.path("R", "jkl.R")
    )
  )

  expect_identical(
    as.data.frame(lints_with_config_at_pkg_root)[["line"]], expected_lines
  )
  expect_identical(
    as.data.frame(lints_with_config_at_pkg_root),
    as.data.frame(lints_with_config_in_r_dir),
    info = paste(
      "lints for a source file should be independent of whether the .lintr",
      "file is in the project-root or the source-file-directory"
    )
  )
})

test_that("lint uses linter names", { # nofuzz: assignment
  expect_lint(
    "a = 2",
    list(linter = "bla"),
    linters = list(bla = assignment_linter()),
    parse_settings = FALSE
  )
})

test_that("lint() results from file or text should be consistent", {
  linters <- list(assignment_linter(), infix_spaces_linter())
  lines <- c("x<-1", "x+1")
  file <- withr::local_tempfile(lines = lines)
  text <- paste(lines, collapse = "\n")
  file <- normalize_path(file)

  lint_from_file <- lint(file, linters = linters)
  lint_from_lines <- lint(linters = linters, text = lines)
  lint_from_text <- lint(linters = linters, text = text)

  # Remove file before linting to ensure that lint works and do not
  # assume that file exists when both filename and text are supplied.
  expect_identical(unlink(file), 0L)
  lint_from_text2 <- lint(file, linters = linters, text = text)

  expect_length(lint_from_file, 2L)
  expect_length(lint_from_lines, 2L)
  expect_length(lint_from_text, 2L)
  expect_length(lint_from_text2, 2L)

  expect_identical(lint_from_file, lint_from_text2)

  for (i in seq_along(lint_from_lines)) {
    lint_from_file[[i]]$filename <- ""
    lint_from_lines[[i]]$filename <- ""
    lint_from_text[[i]]$filename <- ""
  }

  expect_identical(lint_from_file, lint_from_lines)
  expect_identical(lint_from_file, lint_from_text)
})

test_that("exclusions work with custom linter names", { # nofuzz: assignment comment_injection
  expect_no_lint(
    "a = 2 # nolint: bla.",
    linters = list(bla = assignment_linter()),
    parse_settings = FALSE
  )
})

test_that("old compatibility usage errors", {
  error_msg <- rex::rex("Expected `", anything, "` to be a function of class <linter>")

  expect_error(
    expect_lint(
      "a == NA",
      "Use is.na",
      linters = equals_na_linter
    ),
    error_msg
  )

  expect_error(
    expect_lint(
      "a = 42",
      "Use <-",
      linters = assignment_linter
    ),
    error_msg
  )

  # Also within `linters_with_defaults()` (#1725)
  expect_error(
    expect_lint(
      "a = 42",
      "Use <-",
      linters = linters_with_defaults(assignment_linter)
    ),
    error_msg
  )

  expect_error(
    expect_lint(
      "a == NA",
      "Use is.na",
      linters = unclass(equals_na_linter())
    ),
    error_msg
  )

  # Trigger compatibility in auto_names()
  expect_error(
    expect_lint(
      "a == NA",
      "Use is.na",
      linters = list(unclass(equals_na_linter()))
    ),
    error_msg
  )

  expect_error(
    lint("a <- 1\n", linters = \(two, arguments) NULL),
    error_msg
  )

  expect_error(
    lint("a <- 1\n", linters = "equals_na_linter"),
    error_msg
  )
})

test_that("Linters throwing an error give a helpful error", {
  tmp_file <- withr::local_tempfile(lines = "a <- 1")
  lintr_error_msg <- "a broken linter"
  linter <- function() Linter(\(source_expression) cli_abort(lintr_error_msg))
  # NB: Some systems/setups may use e.g. symlinked files when creating under tempfile();
  #   we don't care much about that, so just check basename()
  expect_error(lint(tmp_file, linter()), lintr_error_msg, fixed = TRUE)
  expect_error(lint(tmp_file, list(broken_linter = linter())), lintr_error_msg, fixed = TRUE)
})

test_that("Linter() input is validated", {
  expect_error(Linter(1L), "`fun` must be a function taking exactly one argument", fixed = TRUE)
  expect_error(Linter(\(a, b) TRUE), "`fun` must be a function taking exactly one argument", fixed = TRUE)
})

test_that("typo in argument name gives helpful error", {
  expect_error(lint("xxx", litners = identity), "Found unknown arguments in `...`: `litners`")
})


test_that("gitlab_output() writes expected report", {
  skip_if_not_installed("jsonlite")

  tmpfile <- withr::local_tempfile()

  # zero lints: we expect an empty json array
  gitlab_output(lint(text = "", linters = infix_spaces_linter()), filename = tmpfile)
  expect_match(
    readLines(tmpfile),
    R"(\s*\[\s*\]\s*)"
  )

  # single lint
  gitlab_output(lint(text = "x<-1", linters = infix_spaces_linter()), filename = tmpfile)
  expect_identical(
    jsonlite::read_json(tmpfile),
    list(list(
      description = "Put spaces around all infix operators.",
      check_name = "infix_spaces_linter",
      fingerprint = "eb7cc117e8616bd8170fe6aa29e8b0ae849ac6c7",
      location = list(path = "<text>", lines = list(begin = 1L)),
      severity = "info"
    ))
  )

  # two lints
  gitlab_output(lint(text = c("x<-1", "y<-1"), linters = infix_spaces_linter()), filename = tmpfile)
  expect_identical(
    jsonlite::read_json(tmpfile),
    list(list(
      description = "Put spaces around all infix operators.",
      check_name = "infix_spaces_linter",
      fingerprint = "eb7cc117e8616bd8170fe6aa29e8b0ae849ac6c7",
      location = list(path = "<text>", lines = list(begin = 1L)),
      severity = "info"
    ), list(
      description = "Put spaces around all infix operators.",
      check_name = "infix_spaces_linter",
      fingerprint = "c20bd2090d08e3a5c12d670f5763ad43d233fe05",
      location = list(path = "<text>", lines = list(begin = 2L)),
      severity = "info"
    ))
  )

  # warning lint -> major severity
  gitlab_output(lint(text = "x == NA", linters = equals_na_linter()), filename = tmpfile)
  expect_identical(jsonlite::read_json(tmpfile)[[1L]]$severity, "major")

  # error lint -> blocker severity
  gitlab_output(lint(text = "x +", linters = infix_spaces_linter()), filename = tmpfile)
  expect_identical(jsonlite::read_json(tmpfile)[[1L]]$severity, "blocker")

  expect_error(gitlab_output(NULL), "must be a <lints> object", fixed = TRUE)
})

test_that("explicit parse_settings=TRUE works for inline data", {
  withr::local_dir(tempdir())
  .lintr <- withr::local_tempfile(lines = "linters: list(assignment_linter())")
  withr::local_options(list(lintr.linter_file = .lintr))

  lint_str <- "a=1\n" # assignment lints, but not infix_spaces
  foo <- withr::local_tempfile(lines = lint_str)

  expect_length(lint(foo, parse_settings = TRUE), 1L)
  expect_length(lint(text = lint_str, parse_settings = TRUE), 1L)
  expect_length(lint(lint_str, parse_settings = TRUE), 1L)

  # parse_settings=TRUE default not picked up
  expect_length(lint(text = lint_str), 2L)
})

test_that("lint(text=) handles unmarked UTF-8 text correctly", {
  skip_if_not_utf8_locale()

  tf <- withr::local_tempfile()
  writeLines('x <- "\u00e4"', tf, useBytes = TRUE)
  text_native <- readLines(tf)

  expect_no_error(
    expect_length(lint(text = text_native, linters = absolute_path_linter()), 0L)
  )

  writeLines(c('x <- "\u00e4"', 'y <- "/absolute/path"'), tf, useBytes = TRUE)
  text_native_lint <- readLines(tf)

  expect_no_error({
    res_lint <- lint(text = text_native_lint, linters = absolute_path_linter(lax = FALSE))
  })
  expect_identical(res_lint[[1L]]$line_number, 2L)
  expect_identical(res_lint[[1L]]$message, "Do not use absolute paths.")
})

test_that("lint(text=) handles UTF-8 marked text in non-UTF-8 locale", {
  # Set LC_CTYPE to C to simulate non-UTF-8 locale
  withr::local_locale(c(LC_CTYPE = "C"))

  # Create UTF-8 marked text
  text <- 'x <- "\u00e4"'
  expect_identical(Encoding(text), "UTF-8")

  expect_no_error(
    expect_length(lint(text = text, linters = absolute_path_linter()), 0L)
  )
})

test_that("lint(filename, text=) uses identity path in output", {
  lints <- lint("R/foo.R", text = "x = 1\n", linters = assignment_linter())
  expect_length(lints, 1L)
  expect_match(lints[[1L]]$filename, "foo\\.R$") # Should NOT show <text>
})

test_that("lint(filename, text=) works with non-existent files", {
  lints <- lint("R/file_that_does_not_exist.R", text = "x = 1\n", linters = assignment_linter())
  expect_length(lints, 1L)
  expect_match(lints[[1L]]$filename, "file_that_does_not_exist\\.R$")
})

test_that("lint(filename, text=) reads long tokens from the supplied text (#3248)", {
  filename <- tempfile(fileext = ".R")
  code <- paste0("`", strrep("a", 1200L), "` <- 1")
  lints <- lint(filename, text = code, linters = object_length_linter(1000L))
  expect_length(lints, 1L)
  expect_identical(basename(lints[[1L]]$filename), basename(filename))
  expect_identical(lints[[1L]]$ranges, list(c(1L, 1202L)))

  tmp <- withr::local_tempfile(fileext = ".R", lines = "x <- 1")
  long_line <- paste0('y <- "', strrep("a", 1200L), '"')
  lints <- lint(tmp, text = c("x <- 1", long_line, ""), linters = line_length_linter())
  expect_length(lints, 1L)
  expect_identical(basename(lints[[1L]]$filename), basename(tmp))
  expect_identical(lints[[1L]]$line_number, 2L)
  expect_identical(lints[[1L]]$column_number, 81L)
  expect_identical(unname(lints[[1L]]$line), long_line)
})

test_that("lint(filename, text=) reads #line directives from the supplied text (#3248)", {
  skip_unless_r(">= 4.4.0")
  filename <- tempfile(fileext = ".R")
  lints <- lint(filename, text = c('#line 10 "other.R"', "x = 1"), linters = assignment_linter())
  expect_length(lints, 1L)
  expect_identical(basename(lints[[1L]]$filename), basename(filename))
  expect_identical(lints[[1L]]$line_number, 2L)
  expect_identical(lints[[1L]]$column_number, 3L)
})

test_that("lint(filename, text=) respects nolint comments", {
  lints <- lint("new.R", text = "x = 1 # nolint: assignment_linter.\n", linters = assignment_linter())
  expect_length(lints, 0L)

  # block of skipped linting
  block_code <- paste(
    "# nolint start: assignment_linter.",
    "x = 1",
    "y = 2",
    "# nolint end",
    "z = 3",
    sep = "\n"
  )
  lints_block <- lint("R/non_existent.R", text = block_code, linters = assignment_linter())
  expect_length(lints_block, 1L)
  expect_identical(lints_block[[1L]]$line_number, 5L)

  # skip linting subsequent line
  multiline_code <- paste(
    "# nolint next: assignment_linter.",
    "a = 1",
    "b = 2",
    sep = "\n"
  )
  lints_multiline <- lint("R/non_existent.R", text = multiline_code, linters = assignment_linter())
  expect_length(lints_multiline, 1L)
  expect_identical(lints_multiline[[1L]]$line_number, 3L)
})

test_that("lint(filename, text=) discovers config via identity path with parse_settings", {
  pkg_path <- test_path("dummy_packages", "assignmentLinter")
  local_config("linters: list(assignment_linter())", pkg_path)

  lints <- lint(
    file.path(pkg_path, "R", "abc.R"),
    text = "x = 1\n",
    parse_settings = TRUE
  )
  expect_length(lints, 1L)
})

test_that("lint(filename, text=) works with cache and updates when content changes", {
  cache_path <- withr::local_tempdir()
  linter <- assignment_linter()

  env <- environment()
  calls <- 0L
  orig_lint_impl <- lint_impl_
  local_mocked_bindings(
    lint_impl_ = function(...) {
      env$calls <- env$calls + 1L
      orig_lint_impl(...)
    }
  )

  lints <- lint("R/cached_file.R", text = "x = 1\n", linters = linter, cache = cache_path)
  expect_length(lints, 1L)
  expect_identical(calls, 1L)
  expect_length(list.files(cache_path), 1L)

  # Second call should use cache (lint_impl_ not called)
  lints2 <- lint("R/cached_file.R", text = "x = 1\n", linters = linter, cache = cache_path)
  expect_length(lints2, 1L)
  expect_identical(calls, 1L)

  # Changing text with the same identity path should invalidate cache and re-lint
  lints3 <- lint("R/cached_file.R", text = "x <- 1\n", linters = linter, cache = cache_path)
  expect_length(lints3, 0L)
  expect_identical(calls, 2L)
})

test_that("lint(filename, text=) detects knitr from extension", {
  rmd_content <- paste(
    "---",
    "title: test",
    "---",
    "",
    "```{r}",
    "x = 1",
    "```",
    sep = "\n"
  )
  lints <- lint("test.Rmd", text = rmd_content, linters = assignment_linter())
  expect_length(lints, 1L)
})

test_that("lint(filename, text=) detects missing terminal newline and caches it separately", {
  linter <- trailing_blank_lines_linter()
  cache_path <- withr::local_tempdir()

  expect_length(lint(text = "x <- 1", linters = linter), 0L)
  expect_length(lint("R/empty.R", text = "", linters = linter), 0L)
  expect_length(lint("R/empty.R", text = character(), linters = linter), 0L)

  lints_missing <- lint(
    "R/terminal_newline.R",
    text = "x <- 1",
    linters = linter,
    cache = cache_path
  )
  expect_length(lints_missing, 1L)
  expect_identical(lints_missing[[1L]]$message, "Add a terminal newline.")

  lints_present_lines <- lint(
    "R/terminal_newline.R",
    text = c("x <- 1", ""),
    linters = linter,
    cache = cache_path
  )
  expect_length(lints_present_lines, 0L)

  # For .Rmd files, extract_r_source() strips attributes from expr$content, so changing the linter set
  # (missing the file-level cache) exercises obj$terminal_newline in the global-expression cache key.
  expect_length(
    lint(
      "R/terminal_newline.Rmd",
      text = c("```{r}", "x <- 1", "```", ""),
      linters = linter,
      cache = cache_path
    ),
    0L
  )
  lints_expr_cache <- lint(
    "R/terminal_newline.Rmd",
    text = c("```{r}", "x <- 1", "```"),
    linters = list(linter, assignment_linter()),
    cache = cache_path
  )
  expect_length(lints_expr_cache, 1L)
  expect_identical(lints_expr_cache[[1L]]$message, "Add a terminal newline.")

  lints_present_string <- lint(
    "R/terminal_newline.R",
    text = "x <- 1\n",
    linters = linter,
    cache = cache_path
  )
  expect_length(lints_present_string, 0L)

  lints_multiline_missing <- lint(
    "R/terminal_newline.R",
    text = c("x <- 1", "y <- 2"),
    linters = linter,
    cache = cache_path
  )
  expect_length(lints_multiline_missing, 1L)
  expect_identical(lints_multiline_missing[[1L]]$line_number, 2L)
  expect_identical(lints_multiline_missing[[1L]]$message, "Add a terminal newline.")

  lints_multiline_present <- lint(
    "R/terminal_newline.R",
    text = c("x <- 1", "y <- 2", ""),
    linters = linter,
    cache = cache_path
  )
  expect_length(lints_multiline_present, 0L)

  tmp <- withr::local_tempfile()
  cat("x <- 1", file = tmp)
  expect_length(lint(tmp, linters = linter, cache = cache_path), 1L)

  cat("x <- 1\n", file = tmp)
  expect_length(lint(tmp, linters = linter, cache = cache_path), 0L)
})

test_that("lint() flattens nested, named, and non-list linter return values", {
  make_lint <- function(source_expression, line_number) {
    Lint(
      filename = source_expression$filename,
      line_number = line_number,
      column_number = 1L,
      type = "style",
      message = sprintf("lint %d", line_number),
      line = source_expression$file_lines[[line_number]]
    )
  }

  nested_linter <- Linter(linter_level = "file", function(source_expression) {
    inner_lints <- list(make_lint(source_expression, 2L))
    class(inner_lints) <- "lints"
    list(
      a = list(make_lint(source_expression, 1L), NULL),
      list(inner_lints),
      NA
    )
  })
  named_flat_linter <- Linter(linter_level = "file", function(source_expression) {
    list(first = make_lint(source_expression, 1L))
  })
  single_linter <- Linter(linter_level = "file", \(source_expression) make_lint(source_expression, 1L))
  empty_nested_linter <- Linter(linter_level = "file", \(source_expression) list(NULL, list(), list(NULL), NA))
  non_list_linter <- Linter(linter_level = "file", \(source_expression) NA)

  code <- c("x <- 1", "y <- 2")

  nested_lints <- lint(text = code, linters = list(nested = nested_linter))
  expect_s3_class(nested_lints, "lints")
  expect_length(nested_lints, 2L)
  expect_s3_class(nested_lints[[1L]], c("lint", "list"), exact = TRUE)
  expect_null(attr(nested_lints, "names", exact = TRUE))
  expect_identical(vapply(nested_lints, `[[`, character(1L), "message"), c("lint 1", "lint 2"))

  named_lints <- lint(text = code, linters = list(named = named_flat_linter))
  expect_s3_class(named_lints, "lints")
  expect_length(named_lints, 1L)
  expect_s3_class(named_lints[[1L]], c("lint", "list"), exact = TRUE)
  expect_null(attr(named_lints, "names", exact = TRUE))
  expect_identical(named_lints[[1L]]$message, "lint 1")

  single_lints <- lint(text = code, linters = list(single = single_linter))
  expect_s3_class(single_lints, "lints")
  expect_length(single_lints, 1L)
  expect_identical(single_lints[[1L]]$message, "lint 1")

  empty_lints <- lint(text = code, linters = list(empty = empty_nested_linter))
  expect_s3_class(empty_lints, "lints")
  expect_length(empty_lints, 0L)

  expect_length(lint(text = code, linters = list(non_list = non_list_linter)), 0L)
})
