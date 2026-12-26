test_that("lint all files in a directory", {
  # NB: not using .lintr in the test packages because
  #   R CMD check doesn't like hidden files in any subdirectory
  withr::local_options(lintr.linter_file = "lintr_test_config")
  the_dir <- test_path("dummy_packages", "package", "vignettes")
  files <- list.files(the_dir)

  lints <- lint_dir(the_dir, parse_settings = FALSE)
  linted_files <- unique(names(lints))

  expect_s3_class(lints, "lints")
  expect_identical(sort(linted_files), sort(files))
})

test_that("lint all relevant directories in a package", {
  withr::local_options(lintr.linter_file = "lintr_test_config")
  the_pkg <- test_path("dummy_packages", "package")
  files <- setdiff(
    list.files(the_pkg, recursive = TRUE),
    c("package.Rproj", "DESCRIPTION", "NAMESPACE", "lintr_test_config")
  )

  lints <- lint_package(the_pkg, parse_settings = FALSE)
  linted_files <- unique(names(lints))

  # lintr paths contain backslash on windows, list.files uses forward slash.
  linted_files <- gsub("\\", "/", linted_files, fixed = TRUE)

  expect_s3_class(lints, "lints")
  expect_identical(sort(linted_files), sort(files))

  # Code coverage is not detected for default_linters.
  # We want to ensure that object_name_linter uses namespace_imports correctly.
  # assignment_linter is needed to cause a lint in all vignettes.
  linters <- list(assignment_linter(), object_name_linter())
  lints <- lint_package(the_pkg, linters = linters, parse_settings = FALSE)
  linted_files <- unique(names(lints))

  # lintr paths contain backslash on windows, list.files uses forward slash.
  linted_files <- gsub("\\", "/", linted_files, fixed = TRUE)

  expect_s3_class(lints, "lints")
  expect_identical(sort(linted_files), sort(files))
})

test_that("respects directory exclusions", {
  the_dir <- withr::local_tempdir()

  the_excluded_dir <- file.path(the_dir, "exclude-me")
  dir.create(the_excluded_dir)

  defaults_path <- test_path("default_linter_testcode.R")

  file.copy(defaults_path, the_dir)
  file.copy(defaults_path, the_excluded_dir)
  file.copy(defaults_path, file.path(the_excluded_dir, "bad2.R"))

  lints <- lint_dir(the_dir, exclusions = "exclude-me")
  linted_files <- unique(names(lints))
  expect_length(linted_files, 1L)
  expect_identical(linted_files, "default_linter_testcode.R")

  lints_norm <- lint_dir(the_dir, exclusions = "exclude-me", relative_path = FALSE)
  linted_files <- unique(names(lints_norm))
  expect_length(linted_files, 1L)
  expect_identical(linted_files, normalize_path(file.path(the_dir, "default_linter_testcode.R")))

  # relative path argument to lint_dir() should not double-prefix exclusions
  withr::local_dir(dirname(the_dir))
  rel_dir <- basename(the_dir)
  lints_rel <- lint_dir(rel_dir, exclusions = list("exclude-me", "default_linter_testcode.R"), parse_settings = FALSE)
  expect_length(lints_rel, 0L)
})

test_that("respect directory exclusions from settings", {
  the_dir <- withr::local_tempdir()

  the_excluded_dir <- file.path(the_dir, "exclude-me")
  dir.create(the_excluded_dir)

  defaults_path <- test_path("default_linter_testcode.R")

  file.copy(defaults_path, the_dir)
  file.copy(defaults_path, the_excluded_dir)
  file.copy(defaults_path, file.path(the_excluded_dir, "bad2.R"))
  cat("exclusions:\n  'exclude-me'\n", file = file.path(the_dir, ".lintr"))

  lints <- lint_dir(the_dir)
  linted_files <- unique(names(lints))
  expect_length(linted_files, 1L)
})

test_that("lint_dir works with specific linters without specifying other arguments", {
  withr::local_options(lintr.linter_file = "lintr_test_config")
  the_dir <- test_path("dummy_packages", "package", "vignettes")
  expect_length(lint_dir(the_dir, assignment_linter(), parse_settings = FALSE), 14L)
  expect_length(lint_dir(the_dir, commented_code_linter(), parse_settings = FALSE), 0L)
})

test_that("typo in argument name gives helpful error", {
  expect_error(lint_dir(litners = identity), "Found unknown arguments in `...`: `litners`")
})

test_that("linting empty directory passes", {
  expect_length(lint_dir(withr::local_tempdir(), any_duplicated_linter()), 0L)
  expect_length(lint_dir(character(), any_duplicated_linter()), 0L)
})

test_that("lint_dir vectorizes over path with settings and relative paths (#1091)", {
  the_dir <- withr::local_tempdir()
  r_dir <- file.path(the_dir, "R")
  test_r_dir <- file.path(the_dir, "test", "R")
  excluded_dir <- file.path(r_dir, "exclude-me")
  dir.create(excluded_dir, recursive = TRUE)
  dir.create(test_r_dir, recursive = TRUE)

  writeLines("linters: list(assignment_linter())", file.path(the_dir, ".lintr"))
  writeLines("a = 1\nb <- 1;", file.path(r_dir, "a.R"))
  writeLines("x = 1", file.path(excluded_dir, "skip.R"))
  writeLines("c = 1\nd <- 1;", file.path(test_r_dir, "b.R"))

  withr::local_dir(the_dir)

  lints_rel <- lint_dir(c("R", "test/R"), exclusions = "exclude-me")
  expect_s3_class(lints_rel, "lints")
  expect_named(lints_rel, c("R/a.R", "test/R/b.R"))
  expect_identical(vapply(lints_rel, `[[`, character(1L), "linter"), c("assignment_linter", "assignment_linter"))
  expect_identical(attr(lints_rel, "path"), normalize_path(the_dir))

  lints_abs <- lint_dir(c("R", "test/R"), relative_path = FALSE, exclusions = "exclude-me")
  expect_named(
    lints_abs,
    normalize_path(c(file.path(r_dir, "a.R"), file.path(test_r_dir, "b.R")))
  )
  expect_null(attr(lints_abs, "path"))

  lints_no_cfg <- lint_dir(c("R", "test/R"), parse_settings = FALSE, exclusions = "exclude-me")
  expect_named(lints_no_cfg, c("R/a.R", "R/a.R", "test/R/b.R", "test/R/b.R"))
  expect_identical(
    vapply(lints_no_cfg, `[[`, character(1L), "linter"),
    c("assignment_linter", "semicolon_linter", "assignment_linter", "semicolon_linter")
  )
})

test_that("lint_dir handles per-directory settings, overlaps, and missing paths", {
  the_dir <- withr::local_tempdir()
  dir1 <- file.path(the_dir, "dir1")
  dir2 <- file.path(the_dir, "dir2")
  sub1 <- file.path(dir1, "sub")
  dir.create(sub1, recursive = TRUE)
  dir.create(dir2, recursive = TRUE)

  writeLines("linters: list(assignment_linter())", file.path(dir1, ".lintr"))
  writeLines("linters: list(semicolon_linter())", file.path(dir2, ".lintr"))
  writeLines("a = 1\nb <- 1;", file.path(sub1, "a.R"))
  writeLines("c = 1\nd <- 1;", file.path(dir2, "b.R"))

  lints <- lint_dir(c(dir1, sub1, dir2, file.path(the_dir, "missing")))
  expect_named(lints, c("dir1/sub/a.R", "dir2/b.R"))
  expect_identical(vapply(lints, `[[`, character(1L), "linter"), c("assignment_linter", "semicolon_linter"))
  expect_identical(attr(lints, "path"), normalize_path(the_dir))

  if (.Platform$OS.type == "windows") {
    short_dir <- utils::shortPathName(the_dir)
    short_lints <- lint_dir(c(
      file.path(short_dir, "dir1"),
      file.path(short_dir, "dir2"),
      file.path(short_dir, "missing")
    ))
    expect_named(short_lints, c("dir1/sub/a.R", "dir2/b.R"))
    expect_identical(attr(short_lints, "path"), normalize_path(the_dir))
  }
})

test_that("common_path computes common ancestors and handles disjoint roots", {
  expect_null(common_path(character()))
  expect_identical(common_path("/proj/R"), "/proj/R")
  expect_identical(common_path(c("/proj/R", "/proj/test/R")), "/proj")
  expect_identical(common_path(c("/tmp/a", "/var/b")), "/")
  expect_identical(common_path(c("/", "/tmp/a")), "/")
  expect_identical(common_path(c("C:/a", "C:/b")), "C:/")
  expect_identical(common_path(c("C:/", "C:/a")), "C:/")
  expect_null(common_path(c("C:/a", "D:/b")))
  expect_identical(common_path(c("//srv/sh/a", "//srv/sh/b")), "//srv/sh")
  expect_null(common_path(c("//srv1/sh/a", "//srv2/sh/b")))
  expect_null(common_path(c("//srv/sh1/a", "//srv/sh2/b")))
  expect_identical(common_path(c("\\\\srv/sh/a", "\\\\srv/sh/b")), "\\\\srv/sh")
  expect_null(common_path(c("\\\\srv/sh1/a", "\\\\srv/sh2/b")))
  expect_null(common_path(c("\\\\srv1/sh/a", "\\\\srv2/sh/b")))
  expect_null(common_path(c("//srv/sh/a", "/tmp/b")))
  expect_null(common_path(c("\\\\srv/sh/a", "C:/b")))
})
