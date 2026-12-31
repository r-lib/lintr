lint_msg <- function(marker) rex::rex("Put a space after the comment marker `", marker, "`.")
lint_msg_one <- function(marker) rex::rex("Put only one space after the comment marker `", marker, "`.")

test_that("comment_linter skips allowed usages", {
  linter <- comment_linter()

  expect_no_lint("# comment", linter)
  expect_no_lint("x <- 1 # comment", linter)
  expect_no_lint("## comment", linter)
  expect_no_lint("#' @param x A number.", linter)
  expect_no_lint("#* @get /echo", linter)
  # more than one space is fine, e.g. to indent a continuation line
  expect_no_lint("#    (a + b)^2", linter)
  # a tab also counts as a space
  expect_no_lint("#\tcomment", linter)
  # '#' inside a string is not a comment
  expect_no_lint("x <- '#comment'", linter)
  expect_no_lint("x <- 1", linter)
  expect_no_lint("", linter)
})

test_that("comment_linter skips comments without a letter or digit", {
  linter <- comment_linter()

  expect_no_lint("#", linter)
  expect_no_lint("#'", linter)
  expect_no_lint("#  ", linter)
  expect_no_lint("#\t", linter)
  expect_no_lint("##########", linter)
  expect_no_lint("#=====", linter)
  expect_no_lint("#%%", linter)
  expect_no_lint("#'*", linter)
  expect_no_lint("#'''''", linter)
  expect_no_lint("#'*    ", linter)
  expect_no_lint("#  =====", comment_linter(spacing_style = "one"))

  expect_lint("#=== Section ===", lint_msg("#"), linter)
  expect_lint("#1", lint_msg("#"), linter)
  # letters are not only ASCII (accented e)
  expect_lint("#\u00e9", lint_msg("#"), linter)
  # but other non-ASCII characters are not letters (section sign)
  expect_no_lint("#\u00a7", linter)
})

test_that("comment_linter skips special comments", {
  linter <- comment_linter()

  expect_no_lint(
    trim_some("
      #!/usr/bin/env Rscript
      x <- 1
    "),
    linter
  )
  # knitr::spin() chunk headers and text
  expect_no_lint("#+ chunk-label, eval = FALSE", linter)
  expect_no_lint("#- chunk-label", linter)
  # Quarto chunk options
  expect_no_lint("#| echo: false", linter)
  # xaringan highlighting and printed output
  expect_no_lint("x <- 1 #<<", linter)
  expect_no_lint("#> [1] 1", linter)
  # R's #line directives
  expect_no_lint('#line 10 "x.R"', linter)
})

test_that("comment_linter blocks disallowed usages", {
  linter <- comment_linter()

  expect_lint("#comment", list(lint_msg("#"), line_number = 1L, column_number = 1L), linter)
  expect_lint("x <- 1 #comment", list(lint_msg("#"), column_number = 8L, ranges = list(c(8L, 15L))), linter)
  expect_lint("##comment", lint_msg("##"), linter)
  expect_lint("#'@param x A number.", lint_msg("#'"), linter)
  expect_lint("#'#comment", lint_msg("#'"), linter)
  expect_lint("#*@get /echo", lint_msg("#*"), linter)
  # without an override, the marker takes at most one ' or *
  expect_lint("#'*italic*", lint_msg("#'"), linter)
  # a single < is not xaringan's highlight marker
  expect_lint("#<comment", lint_msg("#"), linter)
  # only a shebang at the start of the first line is exempt
  expect_lint(
    trim_some("
      x <- 1
      #!/usr/bin/env Rscript
    "),
    list(lint_msg("#"), line_number = 2L),
    linter
  )
  expect_lint(" #!/usr/bin/env Rscript", list(lint_msg("#"), line_number = 1L, column_number = 2L), linter)
  # only a line number at the start of a line makes a #line directive
  expect_lint("#line of text", lint_msg("#"), linter)
  expect_lint(" #line 10", lint_msg("#"), linter)
})

test_that("lints vectorize", {
  expect_lint(
    trim_some("
      #'@title Foo
      foo <- function(x) {
        #comment
        x # comment
      } ##comment
    "),
    list(
      list(lint_msg("#'"), line_number = 1L),
      list(lint_msg("#"), line_number = 3L),
      list(lint_msg("##"), line_number = 5L)
    ),
    comment_linter()
  )
  expect_lint(
    trim_some("
      #comment
      #  comment
      ##\tcomment
    "),
    list(
      list(lint_msg("#"), line_number = 1L),
      list(lint_msg_one("#"), line_number = 2L),
      list(lint_msg_one("##"), line_number = 3L)
    ),
    comment_linter(spacing_style = "one")
  )
})

test_that("spacing_style = 'one' requires exactly one space", {
  linter <- comment_linter(spacing_style = "one")

  expect_no_lint("# comment", linter)
  expect_no_lint("x <- 1 # comment", linter)
  expect_no_lint("#' @param x A number.", linter)
  expect_no_lint("#", linter)
  expect_no_lint("#> [1] 1", linter)

  expect_lint("#  comment", list(lint_msg_one("#"), line_number = 1L, column_number = 1L), linter)
  expect_lint("x <- 1 #  comment", list(lint_msg_one("#"), column_number = 8L), linter)
  expect_lint("#'  @param x A number.", lint_msg_one("#'"), linter)
  # a missing space is still reported as such
  expect_lint("#comment", lint_msg("#"), linter)
  # a tab is not one space
  expect_lint("#\tcomment", lint_msg_one("#"), linter)
  expect_lint("# \tcomment", lint_msg_one("#"), linter)
})

test_that("spacing_overrides = list(one = ...) and list(one_or_more = ...) work", {
  linter_one <- comment_linter(spacing_overrides = list(one = "#'"))
  expect_lint("#'  @param x A number.", lint_msg_one("#'"), linter_one)
  expect_no_lint("#    (a + b)^2", linter_one)

  linter_one_or_more <- comment_linter(spacing_style = "one", spacing_overrides = list(one_or_more = "#"))
  expect_no_lint("#    (a + b)^2", linter_one_or_more)
  expect_lint("##  comment", lint_msg_one("##"), linter_one_or_more)
})

test_that("one_or_hanging allows more spaces only to continue the comment above", {
  linter <- comment_linter(spacing_overrides = list(one_or_hanging = "#'"))

  expect_no_lint("#' @param x A number.", linter)
  expect_no_lint(
    trim_some("
      #' @param x A number,
      #'   or a string,
      #'   or NULL.
    "),
    linter
  )
  # a blank comment line still continues the block
  expect_no_lint(
    trim_some("
      #' @examples
      #'
      #'   x <- 1
    "),
    linter
  )

  # the indentation can differ between lines, and a tab is fine too
  expect_no_lint(
    trim_some("
      #' @param x A number,
      #'       or a string,
      #'   or NULL,
      #'\tor NA.
    "),
    linter
  )

  # only the first line needs exactly one space
  expect_lint(
    trim_some("
      #'   @param x A number,
      #'   or a string.
    "),
    list(lint_msg_one("#'"), line_number = 1L),
    linter
  )
  expect_lint("#'\t@param x A number.", lint_msg_one("#'"), linter)
  # the line above has no comment
  expect_lint(
    trim_some("
      x <- 1
      #'   or a string.
    "),
    list(lint_msg_one("#'"), line_number = 2L),
    linter
  )
  # each block starts anew, so its first line needs exactly one space again
  expect_lint(
    trim_some("
      #' @param x A number,
      #'   or a string.

      #'   @param y A number,
      #'   or a string.
      y <- 1
      #' @param z A number,
      #'   or a string.
      z <- 1
      #'   @param w A number.
    "),
    list(
      list(lint_msg_one("#'"), line_number = 4L),
      list(lint_msg_one("#'"), line_number = 10L)
    ),
    linter
  )
  # the comment above has a different marker
  expect_lint(
    trim_some("
      # @param x A number,
      #'   or a string.
    "),
    list(lint_msg_one("#'"), line_number = 2L),
    linter
  )
  expect_lint(
    trim_some("
      #| echo: false
      #   comment
    "),
    list(lint_msg_one("#"), line_number = 2L),
    comment_linter(spacing_style = "one_or_hanging")
  )
  # the comment above is in a different column
  expect_lint(
    trim_some("
      x <- 1 #' @param x A number,
      #'   or a string.
    "),
    list(lint_msg_one("#'"), line_number = 2L),
    linter
  )
  # a continuation still needs its space
  expect_lint(
    trim_some("
      #' @param x A number,
      #'or a string.
    "),
    list(lint_msg("#'"), line_number = 2L),
    linter
  )
})

test_that("spacing_style = 'one_or_hanging' works across expressions", { # nofuzz: assignment comment_injection
  linter <- comment_linter(spacing_style = "one_or_hanging")

  expect_no_lint(
    trim_some("
      x <- 1 # the first
      y <- 2 #   and the second
    "),
    linter
  )
  expect_lint(
    trim_some("
      x <- 1 # the first
      y <- 22 #   and the second
    "),
    list(lint_msg_one("#"), line_number = 2L),
    linter
  )
})

test_that("spacing_overrides = list(any = ...) works", {
  linter_roxygen <- comment_linter(spacing_overrides = list(any = "#'"))
  expect_no_lint("#'@export", linter_roxygen)
  expect_no_lint("#'*italic*", linter_roxygen)
  expect_no_lint("#'**bold**", linter_roxygen)
  expect_no_lint("#''quoted'", linter_roxygen)
  expect_no_lint("#'  @export", comment_linter(spacing_style = "one", spacing_overrides = list(any = "#'")))
  expect_lint("##'@export", lint_msg("##'"), linter_roxygen)
  expect_lint("#comment", lint_msg("#"), linter_roxygen)

  linter_both <- comment_linter(spacing_overrides = list(any = c("#'", "#*")))
  expect_no_lint("#'@export", linter_both)
  expect_no_lint("#*@get /echo", linter_both)
  expect_lint("#comment", lint_msg("#"), linter_both)
})

test_that("spacing_overrides accepts markers with any punctuation", {
  linter <- comment_linter(spacing_overrides = list(any = "#%%", one = c("#%", "##|")))

  expect_no_lint("#%%cell", linter)
  expect_no_lint("#% comment", linter)
  # the longest marker matching the comment is used
  expect_lint("#%comment", lint_msg("#%"), linter)
  expect_lint("##|  echo: false", lint_msg_one("##|"), linter)
  # markers are not only ASCII (section sign)
  linter_section <- comment_linter(spacing_overrides = list(one = "#\u00a7"))
  expect_no_lint("#\u00a7 comment", linter_section)
  expect_lint("#\u00a7comment", lint_msg("#\u00a7"), linter_section)
  # "#" does not cover other markers
  linter_hash <- comment_linter(spacing_overrides = list(any = "#"))
  expect_no_lint("#comment", linter_hash)
  expect_lint("##comment", lint_msg("##"), linter_hash)
  expect_lint("#'@export", lint_msg("#'"), linter_hash)
})

test_that("spacing_overrides replaces the default", {
  expect_lint("#| echo: false", lint_msg("#"), comment_linter(spacing_overrides = list(one = "#'")))
  expect_lint("#| echo: false", lint_msg("#"), comment_linter(spacing_overrides = NULL))
  expect_lint("#|echo: false", lint_msg("#|"), comment_linter(spacing_overrides = list(one = "#|")))
})

test_that("shebangs and #line directives are skipped whatever the spacing_overrides", {
  linter <- comment_linter(spacing_overrides = list(one = "#!"))

  expect_lint(
    trim_some("
      #!/usr/bin/env Rscript
      #!comment
    "),
    list(lint_msg("#!"), line_number = 2L),
    linter
  )
  expect_no_lint('#line 10 "x.R"', linter)
  # nor do they start a hanging indent
  expect_lint(
    trim_some("
      #!/usr/bin/env Rscript
      #!   comment
    "),
    list(lint_msg_one("#!"), line_number = 2L),
    comment_linter(spacing_overrides = list(one_or_hanging = "#!"))
  )
})

test_that("arguments are validated", {
  expect_error(comment_linter(spacing_style = "none"), "should be one of")
  schema_msg <- "must be a list of character vectors, with unique names from"
  expect_error(comment_linter(spacing_overrides = c(any = "#'")), schema_msg)
  expect_error(comment_linter(spacing_overrides = list("#'")), schema_msg)
  expect_error(comment_linter(spacing_overrides = list(hanging = "#'")), schema_msg)
  expect_error(comment_linter(spacing_overrides = list(none = "#'")), schema_msg)
  expect_error(comment_linter(spacing_overrides = setNames(list("#", "##"), c("any", "any"))), schema_msg)
  expect_error(comment_linter(spacing_overrides = setNames(list("#"), NA)), schema_msg)
  expect_error(comment_linter(spacing_overrides = list(any = 1L)), schema_msg)
  expect_error(comment_linter(spacing_overrides = list(any = list(c("#", "##")))), schema_msg)
  # an empty list, or an empty element, is no overrides
  expect_lint("#comment", lint_msg("#"), comment_linter(spacing_overrides = list()))
  expect_lint("#comment", lint_msg("#"), comment_linter(spacing_overrides = list(any = NULL)))

  expect_error(comment_linter(spacing_overrides = list(any = NA_character_)), "Unknown comment marker NA")
  expect_error(comment_linter(spacing_overrides = list(any = "'")), "Unknown comment marker \"'\"", fixed = TRUE)
  expect_error(comment_linter(spacing_overrides = list(any = c("'", "x"))), "Unknown comment markers")
  expect_error(comment_linter(spacing_overrides = list(any = "#line")), "Unknown comment marker")
  expect_error(comment_linter(spacing_overrides = list(one = "#'", any = "#'")), "is given more than once")
  expect_error(comment_linter(spacing_overrides = list(one = c("#", "##"), any = c("#", "##"))), "are given more")
})
