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

test_that("recursive ** globstar exclusions match across arbitrary directory depths (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "R"))
  dir.create(file.path(tmp, "vignettes", "articles", "deep"), recursive = TRUE)

  rmd_code <- trim_some("
    ---
    title: test
    ---

    ```{r}
    library(stats)
    x = foo(1)
    library(utils)
    ```
  ")
  r_code <- trim_some("
    library(stats)
    x = foo(1)
    library(utils)
  ")

  writeLines(rmd_code, file.path(tmp, "README.Rmd"))
  writeLines(rmd_code, file.path(tmp, "vignettes", "intro.Rmd"))
  writeLines(rmd_code, file.path(tmp, "vignettes", "articles", "deep", "nested.Rmd"))
  writeLines(r_code, file.path(tmp, "R", "code.R"))

  linters <- list(library_call_linter(), assignment_linter())

  # **/*.Rmd matches root and arbitrarily nested .Rmd files for library_call_linter only
  writeLines(
    'exclusions: list("**/*.Rmd" = list(library_call_linter = Inf))',
    file.path(tmp, ".lintr")
  )
  lints <- lint_dir(tmp, linters = linters)
  df <- as.data.frame(lints)
  expect_identical(
    sort(df$filename[df$linter == "library_call_linter"]),
    "R/code.R"
  )
  expect_identical(
    sort(df$filename[df$linter == "assignment_linter"]),
    c("R/code.R", "README.Rmd", "vignettes/articles/deep/nested.Rmd", "vignettes/intro.Rmd")
  )

  # Scoped vignettes/**/*.Rmd matches under vignettes/ but not root README.Rmd
  writeLines(
    'exclusions: list("vignettes/**/*.Rmd" = list(library_call_linter = Inf))',
    file.path(tmp, ".lintr")
  )
  scoped_df <- as.data.frame(lint_dir(tmp, linters = linters))
  expect_identical(
    sort(scoped_df$filename[scoped_df$linter == "library_call_linter"]),
    c("R/code.R", "README.Rmd")
  )

  # Full-file exclusion via **/*.Rmd skips all .Rmd files; trailing /** skips subtree
  expect_identical(
    unique(names(lint_dir(tmp, linters = linters, exclusions = list("**/*.Rmd"), parse_settings = FALSE))),
    "R/code.R"
  )
  expect_identical(
    sort(unique(names(lint_dir(tmp, linters = linters, exclusions = list("vignettes/**"), parse_settings = FALSE)))),
    c("R/code.R", "README.Rmd")
  )

  # Consecutive **/** and inline ** inside a segment work cleanly
  expect_identical(
    sort(unique(names(
      lint_dir(tmp, linters = linters, exclusions = list("vignettes/**/**/nested.Rmd"), parse_settings = FALSE)
    ))),
    c("R/code.R", "README.Rmd", "vignettes/intro.Rmd")
  )
  expect_identical(
    sort(unique(names(
      lint_dir(tmp, linters = linters, exclusions = list("vignettes/**.Rmd"), parse_settings = FALSE)
    ))),
    c("R/code.R", "README.Rmd")
  )
})

test_that("single-segment * globs stay root-anchored (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "R", "sub"), recursive = TRUE)

  writeLines("x = 1", file.path(tmp, "dev.R"))
  writeLines("x = 1", file.path(tmp, "R", "pkg.R"))
  writeLines("x = 1", file.path(tmp, "R", "sub", "deep.R"))

  # *.R excludes only root-level dev.R, not R/pkg.R or R/sub/deep.R
  expect_identical(
    sort(unique(names(lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list("*.R"),
      parse_settings = FALSE
    )))),
    c("R/pkg.R", "R/sub/deep.R")
  )

  # R/*.R excludes R/pkg.R, not R/sub/deep.R
  expect_identical(
    sort(unique(names(lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list("R/*.R"),
      parse_settings = FALSE
    )))),
    c("R/sub/deep.R", "dev.R")
  )

  # Empty exclusions list works cleanly
  expect_length(lint_dir(tmp, linters = assignment_linter(), exclusions = list(), parse_settings = FALSE), 3L)
})

test_that("?, character classes [...], and regex metacharacters work in exclusion globs (#2172)", {
  tmp <- withr::local_tempdir()
  files <- c("file_1.R", "file_2.R", "file_3.R", "file_10.R", "file_].R", "file_[1.R", "a+b(1).R")
  for (f in files) {
    writeLines("x = 1", file.path(tmp, f))
  }

  remaining <- function(exclusions) {
    sort(unique(names(lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = exclusions,
      parse_settings = FALSE
    ))))
  }

  expect_identical(remaining(list("file_?.R")), c("a+b(1).R", "file_10.R", "file_[1.R"))
  expect_identical(remaining(list("file_[12].R")), c("a+b(1).R", "file_10.R", "file_3.R", "file_[1.R", "file_].R"))
  expect_identical(remaining(list("file_[!1].R")), c("a+b(1).R", "file_1.R", "file_10.R", "file_[1.R"))
  expect_identical(remaining(list("file_[^12].R")), c("a+b(1).R", "file_1.R", "file_10.R", "file_2.R", "file_[1.R"))
  # Leading ']' inside [...] is literal
  expect_identical(remaining(list("file_[]1].R")), c("a+b(1).R", "file_10.R", "file_2.R", "file_3.R", "file_[1.R"))
  # Unclosed '[' and regex metacharacters match literally without error
  expect_identical(
    remaining(list("file_[1.R", "a+b(1).R")),
    c("file_1.R", "file_10.R", "file_2.R", "file_3.R", "file_].R")
  )
})

test_that("directory exclusions preserve per-linter and per-line filters (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "vignettes", "sub"), recursive = TRUE)
  dir.create(file.path(tmp, "R"))

  code <- c("x = 1", "y = 'a'")
  writeLines(code, file.path(tmp, "vignettes", "a.R"))
  writeLines(code, file.path(tmp, "vignettes", "sub", "b.R"))
  writeLines(code, file.path(tmp, "R", "c.R"))

  linters <- list(assignment_linter(), quotes_linter())

  # Per-linter directory exclusion only suppresses assignment_linter inside vignettes/
  df <- as.data.frame(lint_dir(
    tmp,
    linters = linters,
    exclusions = list(vignettes = list(assignment_linter = Inf)),
    parse_settings = FALSE
  ))
  expect_identical(unique(df$filename[df$linter == "assignment_linter"]), "R/c.R")
  expect_identical(
    sort(unique(df$filename[df$linter == "quotes_linter"])),
    c("R/c.R", "vignettes/a.R", "vignettes/sub/b.R")
  )

  # Per-line directory exclusion only suppresses line 1 inside vignettes/
  df_lines <- as.data.frame(lint_dir(
    tmp,
    linters = linters,
    exclusions = list("vignettes/" = 1L),
    parse_settings = FALSE
  ))
  expect_identical(
    df_lines$line_number[df_lines$filename == "vignettes/a.R"],
    c(2L, 2L)
  )
  expect_identical(
    df_lines$line_number[df_lines$filename == "vignettes/sub/b.R"],
    c(2L, 2L)
  )
})

test_that("multiple matching exclusion rules union cleanly (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "vignettes"))
  writeLines(c("x = 1", "y = 'a'"), file.path(tmp, "vignettes", "a.R"))

  linters <- list(assignment_linter(), quotes_linter())
  # Matching both a glob (suppressing quotes_linter) and a specific file line (suppressing line 1)
  df <- as.data.frame(lint_dir(
    tmp,
    linters = linters,
    exclusions = list(
      "**/*.R" = list(quotes_linter = Inf),
      "vignettes/a.R" = 1L
    ),
    parse_settings = FALSE
  ))
  expect_shape(df, nrow = 1L)
  expect_identical(df$linter, "assignment_linter")
  expect_identical(df$line_number, 2L)

  # Full-directory exclusion unions with a line-level file exclusion to exclude the whole file
  expect_length(
    lint_dir(
      tmp,
      linters = linters,
      exclusions = list("vignettes", "vignettes/a.R" = 1L),
      parse_settings = FALSE
    ),
    0L
  )

  # Overlapping line-number globs for the same linter union their lines
  writeLines(c("x = 1", "y = 2", "z = 3", "w = 4"), file.path(tmp, "vignettes", "lines.R"))
  df_overlap <- as.data.frame(lint_dir(
    tmp,
    linters = assignment_linter(),
    exclusions = list(
      "vignettes/a.R",
      "**/*.R" = list(assignment_linter = 1L:2L),
      "vignettes/*.R" = list(assignment_linter = 2L:3L)
    ),
    parse_settings = FALSE
  ))
  expect_identical(df_overlap$line_number, 4L)
})

test_that("character classes handle POSIX brackets, negated trailing dashes, and invalid ranges (#2172)", {
  tmp <- withr::local_tempdir()
  files <- c(
    "f_a.R", "f_1.R", "f_-.R", "f_ .R", "f_#.R",
    "f_+.R", "f_,.R", "f_1].R", "report_[2024-01].R"
  )
  for (f in files) {
    writeLines("x = 1", file.path(tmp, f))
  }

  remaining <- function(pat) {
    sort(unique(names(lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list(pat),
      parse_settings = FALSE
    ))))
  }

  # Negated trailing '-' does not form a PCRE range with '/'
  expect_identical(
    remaining("f_[!a-].R"),
    c("f_-.R", "f_1].R", "f_a.R", "report_[2024-01].R")
  )
  expect_identical(
    remaining("f_[!+-].R"),
    c("f_+.R", "f_-.R", "f_1].R", "report_[2024-01].R")
  )
  expect_true("f_-.R" %in% remaining("f_[!.-].R"))
  expect_identical(
    remaining("f_[! -].R"),
    c("f_ .R", "f_-.R", "f_1].R", "report_[2024-01].R")
  )

  # POSIX bracket expressions work for positive and negated classes
  rem_alpha <- remaining("f_[[:alpha:]].R")
  expect_false("f_a.R" %in% rem_alpha)
  expect_true("f_1.R" %in% rem_alpha)
  expect_false("f_1.R" %in% remaining("f_[[:digit:]].R"))
  rem_not_alpha <- remaining("f_[![:alpha:]].R")
  expect_false("f_1.R" %in% rem_not_alpha)
  expect_true(all(c("f_a.R", "f_1].R") %in% rem_not_alpha))

  # Reversed ranges and unclosed POSIX brackets fall back to literal '[' without PCRE errors
  expect_false("report_[2024-01].R" %in% remaining("report_[2024-01].R"))
  expect_length(remaining("f_[z-a].R"), length(files))
  expect_length(remaining("f_[[:alpha:.R"), length(files))
})

test_that("trailing /**, trailing /, multiple interior **, and dir boundaries behave cleanly (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "R", "sub"), recursive = TRUE)
  dir.create(file.path(tmp, "a", "x", "b", "y"), recursive = TRUE)
  dir.create(file.path(tmp, "vignettes"))
  dir.create(file.path(tmp, "vignettes2"))

  writeLines("x = 1", file.path(tmp, "R", "top.R"))
  writeLines("x = 1", file.path(tmp, "R", "sub", "deep.R"))
  writeLines("x = 1", file.path(tmp, "a", "x", "b", "y", "deep.R"))
  writeLines("x = 1", file.path(tmp, "vignettes", "v.R"))
  writeLines("x = 1", file.path(tmp, "vignettes2", "v2.R"))
  writeLines("x = 1", file.path(tmp, "vignettes.R"))

  remaining <- function(exclusions) {
    sort(unique(names(lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = exclusions,
      parse_settings = FALSE
    ))))
  }

  # R/*/** requires a slash before descendants, so R/top.R is NOT excluded
  rem_star_gs <- remaining(list("R/*/**"))
  expect_true("R/top.R" %in% rem_star_gs)
  expect_false("R/sub/deep.R" %in% rem_star_gs)

  # Trailing '/' matches directories only, not regular files
  rem_dir_glob <- remaining(list("vig*/"))
  expect_false(any(c("vignettes/v.R", "vignettes2/v2.R") %in% rem_dir_glob))
  expect_true("vignettes.R" %in% rem_dir_glob)
  expect_true("vignettes.R" %in% remaining(list("vignettes.R/")))

  # Directory exclusion respects path boundaries; globs matching directories apply beneath them
  rem_dir <- remaining(list("vignettes"))
  expect_false("vignettes/v.R" %in% rem_dir)
  expect_true(all(c("vignettes2/v2.R", "vignettes.R") %in% rem_dir))

  rem_glob_dir <- remaining(list("vig*" = list(assignment_linter = Inf)))
  expect_false(any(c("vignettes/v.R", "vignettes2/v2.R", "vignettes.R") %in% rem_glob_dir))

  # Multi-segment non-globstar glob ("vig*/v*.R") matches subdirectories cleanly
  rem_multi_seg <- remaining(list("vig*/v*.R"))
  expect_false(any(c("vignettes/v.R", "vignettes2/v2.R") %in% rem_multi_seg))
  expect_true("vignettes.R" %in% rem_multi_seg)

  # Multiple interior ** and *** collapse cleanly; '..' after a glob segment is not collapsed
  expect_false("a/x/b/y/deep.R" %in% remaining(list("a/**/b/**/*.R")))
  expect_false("a/x/b/y/deep.R" %in% remaining(list("a/***/b/***/deep.R")))
  expect_true("R/top.R" %in% remaining(list("R/*/../top.R")))
})

patrick::with_parameters_test_that(
  "exclusions work when project root contains glob metacharacters (#2172)",
  {
    parent <- withr::local_tempdir()
    proj <- file.path(parent, proj_name)
    dir.create(file.path(proj, "R"), recursive = TRUE)
    dir.create(file.path(proj, "renv"), recursive = TRUE)
    write.dcf(list(Package = "testpkg", Version = "0.1.0"), file.path(proj, "DESCRIPTION"))
    writeLines("x = 1", file.path(proj, "renv", "activate.R"))
    writeLines("x = 1", file.path(proj, "R", "RcppExports.R"))
    writeLines("x = 1", file.path(proj, "R", "a.R"))

    # Default renv exclusion and plain/glob exclusions all work without PCRE errors
    expect_identical(
      sort(unique(names(lint_dir(proj, linters = assignment_linter(), parse_settings = FALSE)))),
      c("R/RcppExports.R", "R/a.R")
    )
    expect_length(
      lint_dir(proj, linters = assignment_linter(), exclusions = list("renv", "**/*.R"), parse_settings = FALSE),
      0L
    )
    # Default R/RcppExports.R exclusion in lint_package() works too
    expect_identical(
      unique(names(lint_package(proj, linters = assignment_linter(), parse_settings = FALSE))),
      "R/a.R"
    )
  },
  proj_name = c("proj[1]", "proj[2-1]")
)

test_that("literal metacharacter root rules do not collide with parent glob rules (#2172)", {
  parent <- withr::local_tempdir()
  dir.create(file.path(parent, "proj[1]"), recursive = TRUE)
  dir.create(file.path(parent, "proj1"), recursive = TRUE)
  writeLines("x = 'a'", file.path(parent, "proj[1]", "a.R"))
  writeLines("x = 'a'", file.path(parent, "proj1", "a.R"))
  writeLines('exclusions: list("proj[1]/a.R" = list(quotes_linter = Inf))', file.path(parent, ".lintr"))

  # Parent .lintr's "proj[1]/a.R" is a glob matching proj1/a.R, not literal proj[1]/a.R
  res <- lint_dir(
    file.path(parent, "proj[1]"),
    linters = list(assignment_linter(), quotes_linter()),
    exclusions = list(a.R = list(assignment_linter = Inf)),
    parse_settings = TRUE
  )
  expect_length(res, 1L)
  expect_identical(res[[1L]]$linter, "quotes_linter")
})

test_that("exclusion path canonicalization handles dots, slashes, literal tildes, and colons (#2172)", {
  tmp <- withr::local_tempdir()
  dir.create(file.path(tmp, "R"))
  writeLines("x = 1", file.path(tmp, "R", "a.R"))
  writeLines("x = 1", file.path(tmp, "~backup.R"))
  writeLines("x = 1", file.path(tmp, "~1.R"))

  # Relative ./, .., and backslash separators normalize identically; literal tilde names stay relative
  expect_length(
    lint_dir(
      tmp,
      linters = assignment_linter(),
      exclusions = list("./R/../R\\a.R", "~backup.R", "~1.R"),
      parse_settings = FALSE
    ),
    0L
  )

  # Unexpanded tilde glob (~*.R) stays relative to root on both Unix and Windows
  expect_identical(
    unique(names(lint_dir(tmp, linters = assignment_linter(), exclusions = list("~*.R"), parse_settings = FALSE))),
    "R/a.R"
  )

  # Root-anchored absolute globstar, filesystem root, excess .., and triple slashes work cleanly
  root_prefix <- sub("^((?://|[A-Za-z]:/|/)).*$", "\\1", normalize_path(tmp), perl = TRUE)
  expect_length(
    lint(
      file.path(tmp, "R", "a.R"),
      linters = assignment_linter(),
      exclusions = list(paste0(root_prefix, "**/*.R")),
      parse_settings = FALSE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(tmp, "R", "a.R"),
      linters = assignment_linter(),
      exclusions = list(root_prefix),
      parse_settings = FALSE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(tmp, "R", "a.R"),
      linters = assignment_linter(),
      exclusions = list(paste0(root_prefix, "**")),
      parse_settings = FALSE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(tmp, "R", "a.R"),
      linters = assignment_linter(),
      exclusions = list(paste0(root_prefix, "../../**/*.R")),
      parse_settings = FALSE
    ),
    0L
  )

  if (.Platform$OS.type == "windows") {
    expect_length(
      lint_dir(tmp, linters = assignment_linter(), exclusions = list("r/a.r", "~*.r"), parse_settings = FALSE),
      0L
    )
    expect_length(
      lint_dir(
        tmp,
        linters = assignment_linter(),
        exclusions = list("R/*.r" = list(assignment_linter = Inf), "~backup.r", "~1.r"),
        parse_settings = FALSE
      ),
      0L
    )
  } else {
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
        exclusions = list(paste0("///", sub("^/", "", normalize_path(tmp)), "/**/*.R")),
        parse_settings = FALSE
      ),
      0L
    )
  }
})

test_that("virtual file glob exclusions work for absolute, relative, dot-containing, and tilde paths (#2172)", {
  tmp <- withr::local_tempdir()
  writeLines(
    'exclusions: list("**/*.Rmd" = list(assignment_linter = Inf), "vignettes/unsaved.R")',
    file.path(tmp, ".lintr")
  )
  rmd_lines <- c("```{r}", "x = 1", "```", "")

  # Absolute virtual path in non-existent subdirectory
  expect_length(
    lint(
      file.path(tmp, "vignettes", "unsaved.Rmd"),
      text = rmd_lines,
      linters = assignment_linter(),
      parse_settings = TRUE
    ),
    0L
  )

  # Relative virtual path in non-existent subdirectory, plus '.' and '..' in non-existent tails
  withr::with_dir(tmp, {
    expect_length(
      lint("vignettes/unsaved.Rmd", text = rmd_lines, linters = assignment_linter(), parse_settings = TRUE),
      0L
    )
    expect_length(
      lint("vignettes/./unsaved.R", text = c("x = 1", ""), linters = assignment_linter(), parse_settings = TRUE),
      0L
    )
    expect_length(
      lint(
        "vignettes/../vignettes/unsaved.R",
        text = c("x = 1", ""),
        linters = assignment_linter(),
        parse_settings = TRUE
      ),
      0L
    )
  })

  # Tilde expansion works on virtual paths without touching $HOME (including HOME = "/" and dots + metachars)
  expect_length(
    lint(
      "~/nonexistent_lintr_glob_dir/a.R",
      text = c("x = 1", ""),
      linters = assignment_linter(),
      exclusions = list("~/nonexistent_lintr_glob_dir/*.R")
    ),
    0L
  )
  if (.Platform$OS.type != "windows") {
    withr::with_envvar(c(HOME = "/"), {
      expect_length(
        lint(
          "/nonexistent_home_root.R",
          text = c("x = 1", ""),
          linters = assignment_linter(),
          exclusions = list("~/nonexistent_home_root.R")
        ),
        0L
      )
    })
    home_dot <- file.path(tmp, "home_dot", "sub[1]")
    dir.create(home_dot, recursive = TRUE)
    writeLines("x = 1", file.path(home_dot, "a.R"))
    withr::with_envvar(c(HOME = file.path(tmp, "home_dot", ".", "sub[1]")), {
      expect_length(
        lint(
          file.path(home_dot, "a.R"),
          text = c("x = 1", ""),
          linters = assignment_linter(),
          exclusions = list("~/a.R")
        ),
        0L
      )
      expect_length(
        lint(
          "~/a.R",
          text = c("x = 1", ""),
          linters = assignment_linter(),
          exclusions = list("~/a.R")
        ),
        0L
      )
      expect_length(
        lint_dir("~", linters = assignment_linter(), exclusions = list("a.R"), parse_settings = FALSE),
        0L
      )
    })
    withr::with_dir("/", {
      expect_length(
        lint(
          "nonexistent_lintr_root_dir/a.R",
          text = c("x = 1", ""),
          linters = assignment_linter(),
          exclusions = list("nonexistent_lintr_root_dir/a.R")
        ),
        0L
      )
    })
  }

  # Excess '..' at root on non-existent virtual paths and '..' resolving back to an existing file
  dir.create(file.path(tmp, "R"))
  writeLines("x = 1", file.path(tmp, "R", "real.R"))
  root_prefix <- sub("^((?://|[A-Za-z]:/|/)).*$", "\\1", normalize_path(tmp), perl = TRUE)
  expect_length(
    lint(
      paste0(root_prefix, "no_such_lintr_root_dir/file.R"),
      text = c("x = 1", ""),
      linters = assignment_linter(),
      exclusions = list(paste0(root_prefix, "../no_such_lintr_root_dir/file.R"))
    ),
    0L
  )
  expect_length(
    lint(
      paste0(root_prefix, "no_such_lintr_root_dir/../../no_such_lintr_root_dir/file.R"),
      text = c("x = 1", ""),
      linters = assignment_linter(),
      exclusions = list(paste0(root_prefix, "no_such_lintr_root_dir/file.R"))
    ),
    0L
  )
  expect_length(
    lint(
      file.path(tmp, "nonexistent_dir", "..", "R", "real.R"),
      text = c("x = 1", ""),
      linters = assignment_linter(),
      exclusions = list(file.path(tmp, "R", "real.R")),
      parse_settings = FALSE
    ),
    0L
  )
  # '..' after a wildcard segment is not collapsed across '*'
  expect_length(
    lint(
      file.path(tmp, "R", "real.R"),
      linters = assignment_linter(),
      exclusions = list(file.path(tmp, "R", "*", "..", "real.R")),
      parse_settings = FALSE
    ),
    1L
  )
})

test_that("glob exclusions work in lint_package(), cross-wd lint(), vector lint_dir(), and with # nolint (#2172)", {
  pkg <- withr::local_tempdir()
  dir.create(file.path(pkg, "R"))
  dir.create(file.path(pkg, "vignettes", "articles"), recursive = TRUE)
  write.dcf(list(Package = "globpkg", Version = "0.1.0"), file.path(pkg, "DESCRIPTION"))
  writeLines(
    'exclusions: list("**/*.Rmd" = list(assignment_linter = Inf), "R/a+b(1).R" = list(quotes_linter = 1:2))',
    file.path(pkg, ".lintr")
  )
  writeLines(c("```{r}", "x = 1", "```"), file.path(pkg, "vignettes", "articles", "intro.Rmd"))
  writeLines(c("x = 'a' # nolint: assignment_linter.", "y <- 'b'"), file.path(pkg, "R", "a+b(1).R"))

  linters <- list(assignment_linter(), quotes_linter())

  # lint_package() from package root and from R/ subdir
  expect_length(lint_package(pkg, linters = linters), 0L)
  expect_length(withr::with_dir(file.path(pkg, "R"), lint_package(".", linters = linters)), 0L)

  # Direct lint() invoked from a different working directory picks up .lintr ** glob
  other_wd <- withr::local_tempdir()
  expect_length(
    withr::with_dir(
      other_wd,
      lint(file.path(pkg, "vignettes", "articles", "intro.Rmd"), linters = assignment_linter())
    ),
    0L
  )

  # Multi-directory lint_dir() applies default relative exclusions across every root
  d1 <- withr::local_tempdir()
  d2 <- withr::local_tempdir()
  dir.create(file.path(d1, "renv"))
  dir.create(file.path(d2, "renv"))
  writeLines("x = 1", file.path(d1, "a.R"))
  writeLines("x = 1", file.path(d1, "renv", "skip1.R"))
  writeLines("y = 2", file.path(d2, "b.R"))
  writeLines("y = 2", file.path(d2, "renv", "skip2.R"))
  expect_length(
    lint_dir(c(d1, d2), relative_path = FALSE, linters = assignment_linter(), parse_settings = FALSE),
    2L
  )

  # Empty-after-normalization exclusions behave cleanly
  expect_length(
    lint_dir(
      d1,
      linters = assignment_linter(),
      exclusions = list(a.R = list(assignment_linter = numeric())),
      parse_settings = FALSE
    ),
    2L
  )
})

test_that("exclusions handle symlinks in excluded dirs, glob targets, .. traversal, and virtual paths (#2172)", {
  skip_on_os("windows")

  parent <- withr::local_tempdir()
  cache_pkg <- file.path(parent, "global_renv_cache", "pkg")
  real_proj <- file.path(parent, "real_proj")
  sym_proj <- file.path(parent, "sym_proj")
  dir.create(cache_pkg, recursive = TRUE)
  dir.create(file.path(real_proj, "renv", "library", "pkg"), recursive = TRUE)
  dir.create(file.path(real_proj, "R"), recursive = TRUE)
  dir.create(file.path(parent, "real_a", "sub"), recursive = TRUE)

  writeLines(c("x = 1", "y = 'a'"), file.path(cache_pkg, "cached.R"))
  writeLines("y <- 2", file.path(real_proj, "R", "ok.R"))
  writeLines("x = 1", file.path(parent, "real_a", "target.R"))

  expect_true(file.symlink(
    file.path(cache_pkg, "cached.R"),
    file.path(real_proj, "renv", "library", "pkg", "cached.R")
  ))
  expect_true(file.symlink(file.path(cache_pkg, "cached.R"), file.path(real_proj, "R", "link.R")))
  expect_true(file.symlink(file.path(parent, "real_a", "sub"), file.path(real_proj, "sym_sub")))
  expect_true(file.symlink(real_proj, sym_proj))

  # Symlink inside renv/library/ is excluded by default renv exclusion, and R/*.R excludes R/link.R
  expect_length(
    lint_dir(
      real_proj,
      linters = assignment_linter(),
      exclusions = list("renv", "R/*.R"),
      parse_settings = FALSE
    ),
    0L
  )

  # Per-linter glob applies to symlinked file in both lint_dir() and direct lint()
  linters <- list(assignment_linter(), quotes_linter())
  dir_res <- lint_dir(
    real_proj,
    linters = linters,
    exclusions = list("renv", "R/*.R" = list(assignment_linter = Inf)),
    parse_settings = FALSE
  )
  expect_length(dir_res, 1L)
  expect_identical(dir_res[[1L]]$linter, "quotes_linter")

  direct_res <- withr::with_dir(
    real_proj,
    lint(
      "R/link.R",
      linters = linters,
      exclusions = list("R/*.R" = list(assignment_linter = Inf)),
      parse_settings = FALSE
    )
  )
  expect_length(direct_res, 1L)
  expect_identical(direct_res[[1L]]$linter, "quotes_linter")

  # Symlinked directory followed by '..' resolves symlink before '..', including non-existent targets
  expect_length(
    lint(
      file.path(parent, "real_a", "target.R"),
      linters = assignment_linter(),
      exclusions = list(file.path(real_proj, "sym_sub", "..", "target.R")),
      parse_settings = FALSE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(real_proj, "sym_sub", "..", "nonexistent.R"),
      text = c("x = 1", ""),
      linters = assignment_linter(),
      exclusions = list(file.path(real_proj, "sym_sub", "..", "*.R")),
      parse_settings = FALSE
    ),
    0L
  )

  # Virtual file and multi-hop symlink chain under symlinked ancestor directory match config exclusions
  writeLines(
    'exclusions: list("renv", "**/*.Rmd" = list(assignment_linter = Inf))',
    file.path(real_proj, ".lintr")
  )
  expect_length(
    lint(
      file.path(sym_proj, "nonexistent_dir", "unsaved.Rmd"),
      text = c("```{r}", "x = 1", "```", ""),
      linters = assignment_linter(),
      parse_settings = TRUE
    ),
    0L
  )
  expect_length(
    lint(
      file.path(sym_proj, "renv", "library", "pkg", "cached.R"),
      linters = assignment_linter(),
      parse_settings = TRUE
    ),
    0L
  )

  # Broken symlink inside excluded directory does not warn or fail
  expect_true(file.symlink(
    file.path(parent, "does_not_exist.R"),
    file.path(real_proj, "renv", "library", "pkg", "broken.R")
  ))
  expect_no_warning(
    expect_length(
      lint_dir(
        real_proj,
        linters = assignment_linter(),
        exclusions = list("renv", "R/*.R"),
        parse_settings = FALSE
      ),
      0L
    )
  )

  # lint_package() preserves logical paths for symlinked top-level package directories
  ext_vig <- file.path(parent, "ext_vignettes")
  dir.create(ext_vig)
  writeLines(c("```{r}", "x = 1", "y = 'a'", "```"), file.path(ext_vig, "intro.Rmd"))
  write.dcf(list(Package = "sympkg", Version = "0.1.0"), file.path(real_proj, "DESCRIPTION"))
  expect_true(file.symlink(ext_vig, file.path(real_proj, "vignettes")))

  expect_length(
    lint_package(real_proj, linters = assignment_linter(), exclusions = list("R/*.R")),
    0L
  )
  pkg_res <- lint_package(real_proj, linters = linters, exclusions = list("R/*.R"))
  expect_length(pkg_res, 1L)
  expect_identical(pkg_res[[1L]]$linter, "quotes_linter")
})
