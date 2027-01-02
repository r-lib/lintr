test_that("it excludes properly", {
  withr::local_options(
    lintr.exclude = "# TeSt_NoLiNt",
    lintr.exclude_start = "# TeSt_NoLiNt_StArT",
    lintr.exclude_end = "# TeSt_NoLiNt_EnD"
  )

  exclusion_sample <- normalize_path(test_path("exclusions-test"))
  withr::local_dir(withr::local_tempdir())
  file.copy(exclusion_sample, ".")

  t1 <- lint("exclusions-test")
  expect_length(t1, 8L)

  t2 <- lint("exclusions-test", exclusions = list("exclusions-test" = 4L))
  expect_length(t2, 7L)

  t3 <- lint("exclusions-test", exclusions = list("exclusions-test"))
  expect_length(t3, 0L)

  cache_path <- file.path(tempdir(), "lintr_cache")
  clear_cache("exclusions-test", cache_path)
  for (info in sprintf("caching: pass %s", 1L:4L)) {
    t4 <- lint("exclusions-test", cache = cache_path)

    expect_identical(length(t4), 8L, info = info)
  }
})

test_that("it doesn't fail when encountering misspecified encodings", {
  withr::local_options(
    lintr.exclude = "#TeSt_NoLiNt",
    lintr.exclude_start = "#TeSt_NoLiNt_StArT",
    lintr.exclude_end = "#TeSt_NoLiNt_EnD",
    lintr.linter_file = tempfile()
  )

  withr::local_dir(test_path("dummy_projects", "project"))
  expect_no_error(lint("cp1252.R"))
})

test_that("it gives the expected error message when there is only one start but no end", {
  withr::local_options(
    lintr.exclude = "#TeSt_NoLiNt",
    lintr.exclude_start = "#TeSt_NoLiNt_StArT",
    lintr.exclude_end = "#TeSt_NoLiNt_EnD",
    lintr.linter_file = tempfile()
  )
  withr::local_dir(test_path("dummy_projects", "project"))

  expect_error(
    lint("one_start_no_end.R"),
    "has 1 range start (line 3) and 0 range ends",
    fixed = TRUE
  )
})

test_that("it gives the expected error message when there is mismatch between multiple starts and ends", {
  withr::local_options(
    lintr.exclude = "#TeSt_NoLiNt",
    lintr.exclude_start = "#TeSt_NoLiNt_StArT",
    lintr.exclude_end = "#TeSt_NoLiNt_EnD",
    lintr.linter_file = tempfile()
  )
  withr::local_dir(test_path("dummy_projects", "project"))

  expect_error(
    lint("mismatched_starts_ends.R"),
    "has 3 range starts (lines 3, 7, 11) and 2 range ends (lines 1, 9)",
    fixed = TRUE
  )
})

test_that("partial matching works for exclusions but warns if no linter found", { # nofuzz: assignment comment_injection
  withr::local_dir(test_path("dummy_projects", "project"))

  expect_warning(
    expect_warning(
      expect_warning(
        expect_lint(
          file = "partially_matched_exclusions.R",
          checks = rex::rex("semicolons"),
          parse_settings = FALSE
        ),
        rex::rex("Could not find linter named ", anything, "s")
      ),
      rex::rex("Could not find linter named ", anything, "bogus_linter")
    ),
    rex::rex("Could not find linters named ", anything, "hocus_pocus", anything, "bogus")
  )
})

test_that("#1413: lint_dir properly excludes files", {
  withr::local_options(lintr.linter_file = "lintr_test_config")
  tmp <- withr::local_tempdir()
  writeLines(
    trim_some("
      linters: linters_with_defaults(
          line_length_linter(10)
        )
      exclusions: list(
          'bad.R' = list(
            1, # global exclusions are unnamed
            line_length_linter = 4:6
          )
        )
    "),
    file.path(tmp, "lintr_test_config")
  )

  writeLines(
    trim_some("
      tmp = 'value'

      # comment
      # long comment
      # long comment
      # long comment
      # comment
    "),
    file.path(tmp, "bad.R")
  )

  expect_length(lint(file.path(tmp, "bad.R")), 0L)
  expect_length(lint_dir(tmp), 0L)
})

test_that("#1442: is_excluded_files works if no global exclusions are specified", {
  withr::local_options(lintr.linter_file = "lintr_test_config")
  tmp <- withr::local_tempdir()

  writeLines(
    trim_some("
      linters: linters_with_defaults(
          line_length_linter(10)
        )
      exclusions: list(
          'bad.R' = list(
            line_length_linter = 4:6
          )
        )
    "),
    file.path(tmp, "lintr_test_config")
  )

  writeLines(
    trim_some("
      tmp = 'value'

      # comment
      # long comment
      # long comment
      # long comment
      # comment
    "),
    file.path(tmp, "bad.R")
  )

  # 3 lints: assignment_linter(), quotes_linter() and line_length_linter()
  expect_lint( # nofuzz
    file = file.path(tmp, "bad.R"),
    checks = list(
      list(linter = "assignment_linter", line_number = 1L),
      list(linter = "quotes_linter", line_number = 1L),
      list(linter = "line_length_linter", line_number = 1L)
    )
  )
  expect_length(lint_dir(tmp), 3L)
})

test_that("next-line exclusion works", { # nofuzz
  withr::local_options(
    lintr.exclude = "# NL",
    lintr.exclude_next = "# NLN",
    lintr.exclude_linter = default_settings$exclude_linter
  )

  linter <- assignment_linter()

  # blanket exclusion works
  expect_no_lint(
    trim_some("
      # NLN
      x = 1
    "),
    linter
  )

  # specific exclusion works
  expect_no_lint(
    trim_some("
      # NLN: assignment_linter.
      x = 1
    "),
    linter
  )
  expect_no_lint(
    trim_some("
      # NLN: assignment.
      x = 1
    "),
    linter
  )
  expect_lint(
    trim_some("
      # NLN: line_length_linter.
      x = 1
    "),
    rex::rex("Use <- for assignment, not =."),
    list(linter, line_length_linter())
  )

  # interaction with plain nolint
  expect_lint(
    trim_some("
      x = 1 # NLN: assignment_linter.
      x = 2
    "),
    list(rex::rex("Use <- for assignment, not =."), line_number = 1L),
    linter
  )
})

test_that("capture groups work as intended (#2831)", { # nofuzz: assignment comment_injection
  linter <- assignment_linter()
  lint_msg <- rex::rex("Use <- for assignment, not =.")

  expect_lint("x = 1", lint_msg, linters = linter, exclude = "(a)|(b)")
  expect_no_lint("a = 1", linters = linter, exclude = "(a)|(b)")
  expect_no_lint("a = 1", linters = linter, exclude = "(?:a)|(?:b)")
  expect_no_lint("a = 1", linters = linter, exclude = "(?:a)|(b)")
  expect_no_lint("b = 1", linters = linter, exclude = "(a)|(?:b)")

  # named groups
  expect_no_lint("a = 1", linters = linter, exclude = "(?<group1>a)|(?<group2>b)")
  # nested groups
  expect_no_lint("a = 1", linters = linter, exclude = "((a)|(b))")

  # exclude_start / exclude_end with capture groups
  expect_no_lint(
    trim_some("
      x = 1 # nolint start
      y = 2
      z = 3 # nolint end
    "),
    linters = linter,
    exclude_start = "(# nolint start)",
    exclude_end = "(# nolint end)"
  )

  # exclude_next with capture groups
  expect_lint(
    trim_some("
      x = 1 # nolint next
      y = 2
    "),
    list(lint_msg, line_number = 1L),
    linters = assignment_linter(),
    exclude_next = "(# nolint next)"
  )
})

test_that("malformed exclusions abort informatively via public API evaluation", {
  path <- withr::local_tempdir()
  expect_error(
    lint_dir(path, exclusions = list(123L)),
    "Full file exclusions must be.*character.*vectors of length 1"
  )
  expect_error(
    lint_dir(path, exclusions = list(NA_character_)),
    "Full file exclusions must be.*character.*vectors of length 1"
  )
  expect_error(
    lint_dir(path, exclusions = stats::setNames(list(1L), NA_character_)),
    "Exclusion names must not contain.*NA"
  )
  expect_error(
    lint_dir(path, exclusions = list(file.R = "bad_lines")),
    "Full line exclusions must be.*numeric.*or.*integer.*vectors"
  )
})

test_that("source exclusions work on non-existent identity file paths", {
  expect_length(
    lint(
      "/no/such/file.R",
      text = "x = 1 # nolint: assignment_linter.\n",
      linters = assignment_linter()
    ),
    0L
  )
})

test_that("lint_dir() anchors relative exclusions across every directory in vector path", {
  d1 <- withr::local_tempdir()
  d2 <- withr::local_tempdir()
  d3 <- withr::local_tempdir()
  for (d in c(d1, d2, d3)) {
    dir.create(file.path(d, "renv"))
    dir.create(file.path(d, "packrat"))
    writeLines("x = 1", file.path(d, "a.R"))
    writeLines("x = 1", file.path(d, "renv", "skip.R"))
    writeLines("x = 1", file.path(d, "packrat", "skip.R"))
  }

  expect_length(
    lint_dir(
      c(d1, d2, d3),
      relative_path = FALSE,
      linters = assignment_linter(),
      exclusions = list("renv", "packrat", file.path(d3, "a.R")),
      parse_settings = FALSE
    ),
    2L
  )
})

test_that("filesystem absolute-path detection handles tilde filenames, colons, triple slashes, and virtual configs", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "R"))
  writeLines("x = 1", file.path(tmp, "R", "a.R"))
  writeLines("x = 1", file.path(tmp, "~backup.R"))
  writeLines("x = 1", file.path(tmp, "~1.R"))

  # Relative filenames starting with '~' (and globs like '~*.R') are treated as relative, not home paths
  expect_identical(
    unique(names(
      lint_dir(tmp, linters = assignment_linter(), exclusions = list("~*.R"), parse_settings = FALSE)
    )),
    "R/a.R"
  )
  expect_length(
    lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list("R/a.R", "~backup.R", "~1.R"),
      parse_settings = FALSE
    ),
    0L
  )

  # Relative virtual paths discover .lintr in the project root even when subdirectories do not exist yet
  writeLines("linters: linters_with_defaults(assignment_linter = NULL)", file.path(tmp, ".lintr"))
  withr::with_dir(tmp, {
    expect_length(
      lint("vignettes/unsaved.Rmd", text = c("```{r}", "x = 1", "```", ""), parse_settings = TRUE),
      0L
    )
  })

  skip_on_os("windows")

  writeLines("x = 1", file.path(tmp, "a:b.R"))
  expect_length(
    lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list("R/a.R", "~backup.R", "~1.R", "a:*.R"),
      parse_settings = FALSE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(tmp, "R", "a.R"),
      linters = assignment_linter(),
      exclusions = list(paste0("///", sub("^/", "", normalize_path(tmp)), "/R/a.R")),
      parse_settings = FALSE
    ),
    0L
  )
  withr::with_envvar(c(HOME = tmp), {
    expect_length(
      lint(
        file.path(tmp, "R", "a.R"),
        linters = assignment_linter(),
        exclusions = list("~/R/a.R"),
        parse_settings = FALSE
      ),
      0L
    )
  })
  withr::with_dir("/", {
    res <- lint("nonexistent_lintr_root_dir/a.R", text = c("x = 1", ""), linters = assignment_linter())
    expect_length(res, 1L)
    expect_identical(res[[1L]]$filename, "/nonexistent_lintr_root_dir/a.R")
  })
})

test_that("directory exclusions preserve per-linter and per-line filters and union overlapping rules (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "vignettes", "sub"), recursive = TRUE)
  dir.create(file.path(tmp, "empty_dir"))
  writeLines(c("x = 'a'", "y = 'b'"), file.path(tmp, "vignettes", "sub", "doc.R"))

  linters <- list(assignment_linter(), quotes_linter())

  # Per-linter directory exclusion only suppresses the specified linter
  res_linter <- lint_dir(
    tmp,
    linters = linters,
    exclusions = list(vignettes = list(assignment_linter = Inf), "empty_dir"),
    parse_settings = FALSE
  )
  expect_length(res_linter, 2L)
  expect_identical(vapply(res_linter, `[[`, character(1L), "linter"), c("quotes_linter", "quotes_linter"))

  # Per-line directory exclusion only suppresses the specified line numbers
  res_line <- lint_dir(
    tmp,
    linters = assignment_linter(),
    exclusions = list(vignettes = 1L),
    parse_settings = FALSE
  )
  expect_length(res_line, 1L)
  expect_identical(res_line[[1L]]$line_number, 2L)

  # Overlapping directory and file rules are unioned rather than dropping the directory rule
  res_union <- lint_dir(
    tmp,
    linters = linters,
    exclusions = list(
      vignettes = list(assignment_linter = Inf),
      "vignettes/sub/doc.R" = list(quotes_linter = 1L)
    ),
    parse_settings = FALSE
  )
  expect_length(res_union, 1L)
  expect_identical(res_union[[1L]]$linter, "quotes_linter")
  expect_identical(res_union[[1L]]$line_number, 2L)

  # Full directory exclusion plus specific file rule excludes the entire file
  expect_length(
    lint_dir(
      tmp,
      linters = linters,
      exclusions = list("vignettes", "vignettes/sub/doc.R" = 1L),
      parse_settings = FALSE
    ),
    0L
  )
})
