# Require usage of `expect_no_*()` over `expect_*(..., NA)`

[`testthat::expect_no_error()`](https://testthat.r-lib.org/reference/expect_no_error.html),
[`testthat::expect_no_warning()`](https://testthat.r-lib.org/reference/expect_no_error.html),
[`testthat::expect_no_message()`](https://testthat.r-lib.org/reference/expect_no_error.html),
and
[`testthat::expect_no_condition()`](https://testthat.r-lib.org/reference/expect_no_error.html)
exist since `{testthat}` 3.1.5 (October 2022; stable since 3.2.0,
October 2023) specifically for testing the absence of errors, warnings,
messages, or conditions.
[`testthat::expect_error()`](https://testthat.r-lib.org/reference/expect_error.html),
[`testthat::expect_warning()`](https://testthat.r-lib.org/reference/expect_error.html),
[`testthat::expect_message()`](https://testthat.r-lib.org/reference/expect_error.html),
and
[`testthat::expect_condition()`](https://testthat.r-lib.org/reference/expect_error.html)
with `regexp = NA` can also be used for such tests, but it is better to
use the tailored functions instead.

## Usage

``` r
expect_no_condition_linter()
```

## See also

[linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
complete list of linters available in lintr.

## Tags

[best_practices](https://lintr.r-lib.org/dev/reference/best_practices_linters.md),
[package_development](https://lintr.r-lib.org/dev/reference/package_development_linters.md),
[pkg_testthat](https://lintr.r-lib.org/dev/reference/pkg_testthat_linters.md),
[readability](https://lintr.r-lib.org/dev/reference/readability_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = "expect_error(foo(), NA)",
  linters = expect_no_condition_linter()
)
#> <text>:1:1: warning: [expect_no_condition_linter] expect_no_error(x) is better than expect_error(x, NA).
#> expect_error(foo(), NA)
#> ^~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = "expect_warning(foo(), regexp = NA)",
  linters = expect_no_condition_linter()
)
#> <text>:1:1: warning: [expect_no_condition_linter] expect_no_warning(x) is better than expect_warning(x, regexp = NA).
#> expect_warning(foo(), regexp = NA)
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = "expect_message(foo(), NA)",
  linters = expect_no_condition_linter()
)
#> <text>:1:1: warning: [expect_no_condition_linter] expect_no_message(x) is better than expect_message(x, NA).
#> expect_message(foo(), NA)
#> ^~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = "expect_condition(foo(), NA)",
  linters = expect_no_condition_linter()
)
#> <text>:1:1: warning: [expect_no_condition_linter] expect_no_condition(x) is better than expect_condition(x, NA).
#> expect_condition(foo(), NA)
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~

# okay
lint(
  text = "expect_no_error(foo())",
  linters = expect_no_condition_linter()
)
#> ℹ No lints found.

lint(
  text = "expect_no_warning(foo())",
  linters = expect_no_condition_linter()
)
#> ℹ No lints found.

lint(
  text = "expect_no_message(foo())",
  linters = expect_no_condition_linter()
)
#> ℹ No lints found.

lint(
  text = "expect_no_condition(foo())",
  linters = expect_no_condition_linter()
)
#> ℹ No lints found.
```
