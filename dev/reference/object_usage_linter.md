# Object usage linter

Check that closures have the proper usage using
[`codetools::checkUsage()`](https://rdrr.io/pkg/codetools/man/checkUsage.html).
Note that this runs [`base::eval()`](https://rdrr.io/r/base/eval.html)
on the code, so **do not use with untrusted code**.

## Usage

``` r
object_usage_linter(
  interpret_glue = NULL,
  interpret_extensions = c("glue", "rlang"),
  skip_with = TRUE
)
```

## Arguments

- interpret_glue:

  (Defunct)

- interpret_extensions:

  Character vector of extensions to interpret. These are meant to cover
  known cases where variables may be used in ways understood by the
  reader but not by `checkUsage()` to avoid false positives. Currently
  `"glue"` and `"rlang"` are supported, both of which are in the
  default.

  - For `glue`, examine
    [`glue::glue()`](https://glue.tidyverse.org/reference/glue.html)
    calls.

  - For `rlang`, examine `.env$key` usages.

- skip_with:

  A logical. If `TRUE` (default), code in
  [`with()`](https://rdrr.io/r/base/with.html) expressions will be
  skipped. This argument will be passed to `skipWith` argument of
  [`codetools::checkUsage()`](https://rdrr.io/pkg/codetools/man/checkUsage.html).

## See also

[linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
complete list of linters available in lintr.

## Tags

[configurable](https://lintr.r-lib.org/dev/reference/configurable_linters.md),
[correctness](https://lintr.r-lib.org/dev/reference/correctness_linters.md),
[default](https://lintr.r-lib.org/dev/reference/default_linters.md),
[executing](https://lintr.r-lib.org/dev/reference/executing_linters.md),
[readability](https://lintr.r-lib.org/dev/reference/readability_linters.md),
[style](https://lintr.r-lib.org/dev/reference/style_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = "foo <- function() { x <- 1 }",
  linters = object_usage_linter()
)
#> <text>:1:21: warning: [object_usage_linter] local variable 'x' assigned but may not be used
#> foo <- function() { x <- 1 }
#>                     ^

# okay
lint(
  text = "foo <- function(x) { x <- 1 }",
  linters = object_usage_linter()
)
#> ℹ No lints found.

lint(
  text = "foo <- function() { x <- 1; return(x) }",
  linters = object_usage_linter()
)
#> ℹ No lints found.
```
