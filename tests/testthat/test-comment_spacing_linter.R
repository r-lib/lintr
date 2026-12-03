lint_msg <- function(marker) rex::rex("Put a space after the comment marker `", marker, "`.")
lint_msg_one <- function(marker) rex::rex("Put only one space after the comment marker `", marker, "`.")
lint_msg_none <- function(marker) rex::rex("Remove the whitespace after the comment marker `", marker, "`.")
lint_msg_replace <- function(marker) {
  rex::rex("Replace the whitespace after the comment marker `", marker, "` with one space.")
}

test_that("comment_spacing_linter skips allowed usages", {
  linter <- comment_spacing_linter()

  expect_no_lint("# comment", linter)
  expect_no_lint("x <- 1 # comment", linter)
  expect_no_lint("## comment", linter)
  expect_no_lint("#' @param x A number.", linter)
  expect_no_lint("#* @get /echo", linter)
  # more than one space is fine, e.g. to indent a continuation line
  expect_no_lint("#    (a + b)^2", linter)
  # a comment marker with no text, as used in blank roxygen lines or decorations
  expect_no_lint("#", linter)
  expect_no_lint("#'", linter)
  expect_no_lint("##########", linter)
  # '#' inside a string is not a comment
  expect_no_lint("x <- '#comment'", linter)
  # trailing whitespace is not text
  expect_no_lint("#\t", linter)
  expect_no_lint("x <- 1", linter)
})

test_that("comment_spacing_linter skips special comments", {
  linter <- comment_spacing_linter()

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
})

test_that("comment_spacing_linter blocks disallowed usages", {
  linter <- comment_spacing_linter()

  expect_lint("#comment", list(lint_msg("#"), line_number = 1L, column_number = 1L), linter)
  expect_lint("x <- 1 #comment", list(lint_msg("#"), column_number = 8L, ranges = list(c(8L, 15L))), linter)
  expect_lint("##comment", lint_msg("##"), linter)
  expect_lint("#'@param x A number.", lint_msg("#'"), linter)
  expect_lint("#'#comment", lint_msg("#'"), linter)
  # the marker takes at most one ' or *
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
    comment_spacing_linter()
  )
  expect_lint(
    trim_some("
      #comment
      #  comment
      #' @export
    "),
    list(
      list(lint_msg("#"), line_number = 1L),
      list(lint_msg_one("#"), line_number = 2L),
      list(lint_msg_none("#'"), line_number = 3L)
    ),
    comment_spacing_linter(default_style = "one", overrides = list(none = "#'"))
  )
})

test_that("default_style = 'one' requires exactly one space", {
  linter <- comment_spacing_linter(default_style = "one")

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
  # trailing spaces after a bare marker are not text
  expect_no_lint("#  ", linter)
})

test_that("overrides = list(one = ...) and list(one_or_more = ...) work", {
  linter <- comment_spacing_linter(overrides = list(one = "#'"))
  expect_lint("#'  @param x A number.", lint_msg_one("#'"), linter)
  expect_no_lint("#    (a + b)^2", linter)

  linter <- comment_spacing_linter(default_style = "one", overrides = list(one_or_more = "#"))
  expect_no_lint("#    (a + b)^2", linter)
  expect_lint("##  comment", lint_msg_one("##"), linter)
})

test_that("one_or_hanging allows more spaces only to continue the comment above", {
  linter <- comment_spacing_linter(overrides = list(one_or_hanging = "#'"))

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

  expect_lint("#'   @param x A number.", list(lint_msg_one("#'"), line_number = 1L), linter)
  # the line above has no comment
  expect_lint(
    trim_some("
      x <- 1
      #'   or a string.
    "),
    list(lint_msg_one("#'"), line_number = 2L),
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

test_that("special comments don't start a one_or_hanging block", {
  linter <- comment_spacing_linter(default_style = "one_or_hanging")

  expect_lint(
    trim_some("
      #!/usr/bin/env Rscript
      #   comment
    "),
    list(lint_msg_one("#"), line_number = 2L),
    linter
  )
  expect_lint(
    trim_some("
      #| echo: false
      #   comment
    "),
    list(lint_msg_one("#"), line_number = 2L),
    linter
  )
  expect_lint(
    trim_some("
      #+ chunk-label
      #   comment
    "),
    list(lint_msg_one("#"), line_number = 2L),
    linter
  )
})

test_that("default_style = 'one_or_hanging' works across expressions", { # nofuzz: assignment comment_injection
  linter <- comment_spacing_linter(default_style = "one_or_hanging")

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

test_that("overrides = list(none = ...) works", {
  linter <- comment_spacing_linter(overrides = list(none = "#'"))

  expect_no_lint("#'@export", linter)
  expect_no_lint("#'", linter)
  expect_lint("#' @export", list(lint_msg_none("#'"), line_number = 1L, column_number = 1L), linter)
  expect_lint("#'   @export", lint_msg_none("#'"), linter)
  # other markers keep the default style
  expect_no_lint("# comment", linter)
  expect_lint("#comment", lint_msg("#"), linter)
})

test_that("overrides = list(any = ...) works", {
  linter <- comment_spacing_linter(overrides = list(any = "#'"))

  expect_no_lint("#'@export", linter)
  expect_no_lint("#'*italic*", linter)
  expect_no_lint("#'**bold**", linter)
  expect_no_lint("#''quoted'", linter)
  expect_no_lint("#'  @export", comment_spacing_linter(default_style = "one", overrides = list(any = "#'")))
  # markers match exactly
  expect_lint("##'@export", lint_msg("##'"), linter)
  expect_lint("#comment", lint_msg("#"), linter)
  # several markers in one element
  linter <- comment_spacing_linter(overrides = list(any = c("#'", "#*")))
  expect_no_lint("#'@export", linter)
  expect_no_lint("#*@get /echo", linter)
  expect_lint("#comment", lint_msg("#"), linter)
})

test_that("tabs count as extra whitespace, not as the space", {
  expect_lint("#\tcomment", lint_msg("#"), comment_spacing_linter())
  expect_lint("# \tcomment", lint_msg_one("#"), comment_spacing_linter(default_style = "one"))
  expect_lint("# \tcomment", lint_msg_one("#"), comment_spacing_linter(default_style = "one_or_hanging"))
  expect_lint("#\tcomment", lint_msg_none("#"), comment_spacing_linter(overrides = list(none = "#")))
  expect_lint("#\t comment", lint_msg_none("#"), comment_spacing_linter(overrides = list(none = "#")))
})

test_that("whitespace that is both missing the space and too long is reported once", {
  expect_lint("#\t\tcomment", lint_msg_replace("#"), comment_spacing_linter(default_style = "one"))
  expect_lint("#\t comment", lint_msg_replace("#"), comment_spacing_linter(default_style = "one"))
  # at the start of a one_or_hanging block, but not on a continuation, which allows more whitespace
  linter <- comment_spacing_linter(default_style = "one_or_hanging")
  expect_lint("#\t\tcomment", lint_msg_replace("#"), linter)
  expect_lint(
    trim_some("
      # first
      #\t\tcontinued
    "),
    list(lint_msg("#"), line_number = 2L),
    linter
  )
  # one_or_more allows any amount, so only the missing space is reported
  expect_lint("#\t\tcomment", lint_msg("#"), comment_spacing_linter())
})

test_that("arguments are validated", {
  expect_error(comment_spacing_linter(default_style = "none"), "should be one of")
  # an empty list is no overrides
  expect_lint("#comment", lint_msg("#"), comment_spacing_linter(overrides = list()))
  expect_error(comment_spacing_linter(overrides = c(any = "#'")), "must be a named list")
  expect_error(comment_spacing_linter(overrides = list("#'")), "must be a named list")
  expect_error(comment_spacing_linter(overrides = list(hanging = "#'")), "must be one of")
  expect_error(comment_spacing_linter(overrides = list(any = list(c("#", "##")))), "character")
  expect_error(comment_spacing_linter(overrides = list(any = "'")), "Unknown comment marker")
  expect_error(comment_spacing_linter(overrides = list(any = "#'*'*")), "Unknown comment marker")
  expect_error(comment_spacing_linter(overrides = list(one = "#'", any = "#'")), "given more than once")
})
