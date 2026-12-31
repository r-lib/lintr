# Comment linter

Check the spacing between the comment marker (`#`, `##`, `#'`, ...) and
the comment text, which by default must be at least one space. The
spacing can be set per marker.

## Usage

``` r
comment_linter(
  spacing_style = c("one_or_more", "one", "one_or_hanging"),
  spacing_overrides = list(any = c("#+", "#-", "#|", "#<<", "#>"))
)
```

## Arguments

- spacing_style:

  Spacing style after comment markers not listed in `spacing_overrides`:

  - `"one_or_more"` (the default) requires at least one space, so that
    text inside a comment can be indented.

  - `"one"` requires exactly one space.

  - `"one_or_hanging"` requires exactly one space, except on a line
    continuing a hanging indent, where any number of spaces is allowed.
    A line continues a hanging indent if the line above has a comment
    with the same marker in the same column. The indentation can differ
    between lines.

  A tab counts as a space for `"one_or_more"` and in a hanging indent,
  but not where exactly one space is required.

- spacing_overrides:

  Optional named list of character vectors assigning a spacing style to
  specific comment markers. Names are the style, one of `"one_or_more"`,
  `"one"`, `"one_or_hanging"` or `"any"` (not linted), and values are
  the markers. Each marker can appear only once.

  The default skips the special comments used by
  [`knitr::spin()`](https://rdrr.io/pkg/knitr/man/spin.html) (`#+` and
  `#-`), Quarto chunk options (`#|`), `{xaringan}` (`#<<`) and printed
  output (`#>`). Passing a list replaces the default, so include these
  markers to keep skipping them.

  A marker is one or more `#`, optionally followed by other punctuation.
  If several markers match a comment, the longest is used. `"#"` does
  not cover `##`, `#'` (roxygen) or `#*` (plumber), which are always
  separate markers.

  A shebang on the first line and R's `#line` directives are never
  linted, even if `spacing_overrides` includes `"#!"`.

## Details

Comments without a letter or digit after the marker (e.g. `#`, `####` or
`#=====`) are not linted. Neither are a shebang (`#!`) on the first line
and R's `#line` directives, since a space would stop them from working.

## See also

- [linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
  complete list of linters available in lintr.

- <https://style.tidyverse.org/syntax.html#comments>

## Tags

[configurable](https://lintr.r-lib.org/dev/reference/configurable_linters.md),
[default](https://lintr.r-lib.org/dev/reference/default_linters.md),
[readability](https://lintr.r-lib.org/dev/reference/readability_linters.md),
[style](https://lintr.r-lib.org/dev/reference/style_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = "#comment",
  linters = comment_linter()
)
#> <text>:1:1: style: [comment_linter] Put a space after the comment marker `#`.
#> #comment
#> ^~~~~~~~

lint(
  text = "x <- 1 #comment",
  linters = comment_linter()
)
#> <text>:1:8: style: [comment_linter] Put a space after the comment marker `#`.
#> x <- 1 #comment
#>        ^~~~~~~~

lint(
  text = "#  comment",
  linters = comment_linter(spacing_style = "one")
)
#> <text>:1:1: style: [comment_linter] Put only one space after the comment marker `#`.
#> #  comment
#> ^~~~~~~~~~

lint(
  text = "#'@export",
  linters = comment_linter()
)
#> <text>:1:1: style: [comment_linter] Put a space after the comment marker `#'`.
#> #'@export
#> ^~~~~~~~~

code <- paste(
  "#' @param x A number,",
  "#'   or a string.",
  sep = "\n"
)
writeLines(code)
#> #' @param x A number,
#> #'   or a string.
lint(
  text = code,
  linters = comment_linter(spacing_style = "one")
)
#> <text>:2:1: style: [comment_linter] Put only one space after the comment marker `#'`.
#> #'   or a string.
#> ^~~~~~~~~~~~~~~~~

# okay
lint(
  text = "# comment",
  linters = comment_linter()
)
#> ℹ No lints found.

lint(
  text = "x <- 1 # comment",
  linters = comment_linter()
)
#> ℹ No lints found.

lint(
  text = "# comment",
  linters = comment_linter(spacing_style = "one")
)
#> ℹ No lints found.

lint(
  text = "#'@export",
  linters = comment_linter(spacing_overrides = list(any = "#'"))
)
#> ℹ No lints found.

code <- paste(
  "#' @param x A number,",
  "#'   or a string.",
  sep = "\n"
)
writeLines(code)
#> #' @param x A number,
#> #'   or a string.
lint(
  text = code,
  linters = comment_linter(spacing_style = "one_or_hanging")
)
#> ℹ No lints found.
```
