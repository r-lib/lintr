# Require idiomatic usage of `testthat::skip_*()` functions

Enforces best practices for skipping tests in `{testthat}`:

1.  Do not wrap
    [`testthat::test_that()`](https://testthat.r-lib.org/reference/test_that.html)
    in an `if ()` block; call
    [`testthat::skip_if()`](https://testthat.r-lib.org/reference/skip.html)
    or
    [`testthat::skip_if_not()`](https://testthat.r-lib.org/reference/skip.html)
    (at the top of the file or inside `test_that()`) so skipped tests
    are tracked and reported by `{testthat}`.

2.  Do not exit `test_that()` early with `if (...) return()`; use
    `skip_if()` or `skip_if_not()` instead.

3.  Prefer `skip_if()` and `skip_if_not()` over `if (...) skip(...)`.

4.  Prefer `skip_if_not(x)` over `skip_if(!x)` and `skip_if(x)` over
    `skip_if_not(!x)`.

5.  Prefer dedicated `{testthat}` helpers over manual condition checks:

    - [`testthat::skip_unless_r()`](https://testthat.r-lib.org/reference/skip.html)
      instead of checking
      [`getRversion()`](https://rdrr.io/r/base/numeric_version.html) /
      [`R.version`](https://rdrr.io/r/base/Version.html) or calling
      `skip_if_not_installed()` on a base R package

    - [`testthat::skip_if_not_installed()`](https://testthat.r-lib.org/reference/skip.html)
      instead of checking
      [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) or
      [`utils::packageVersion()`](https://rdrr.io/r/utils/packageDescription.html)

    - [`testthat::skip_on_os()`](https://testthat.r-lib.org/reference/skip.html)
      instead of checking `.Platform$OS.type` or
      `Sys.info()[["sysname"]]`

    - [`testthat::skip_on_cran()`](https://testthat.r-lib.org/reference/skip.html),
      [`testthat::skip_on_ci()`](https://testthat.r-lib.org/reference/skip.html),
      [`testthat::skip_on_covr()`](https://testthat.r-lib.org/reference/skip.html),
      and
      [`testthat::skip_on_bioc()`](https://testthat.r-lib.org/reference/skip.html)
      instead of checking `Sys.getenv("NOT_CRAN")`, `Sys.getenv("CI")`,
      `Sys.getenv("R_COVR")`, or `Sys.getenv("IS_BIOC_BUILD_MACHINE")`

## Usage

``` r
testthat_skip_linter()
```

## See also

[linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
complete list of linters available in lintr.

## Tags

[best_practices](https://lintr.r-lib.org/dev/reference/best_practices_linters.md),
[package_development](https://lintr.r-lib.org/dev/reference/package_development_linters.md),
[pkg_testthat](https://lintr.r-lib.org/dev/reference/pkg_testthat_linters.md),
[portability](https://lintr.r-lib.org/dev/reference/portability_linters.md),
[readability](https://lintr.r-lib.org/dev/reference/readability_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = 'if (cond) test_that("my test", { expect_true(TRUE) })',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_if() or skip_if_not() instead of wrapping test_that() in an if () block.
#> if (cond) test_that("my test", { expect_true(TRUE) })
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = 'test_that("my test", { if (cond) return(); expect_true(TRUE) })',
  linters = testthat_skip_linter()
)
#> <text>:1:24: warning: [testthat_skip_linter] Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that().
#> test_that("my test", { if (cond) return(); expect_true(TRUE) })
#>                        ^~~~~~~~~~~~~~~~~~

lint(
  text = 'if (cond) skip("reason")',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_if() instead of if (...) skip().
#> if (cond) skip("reason")
#> ^~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = 'skip_if(!is_ready)',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_if_not(x) instead of skip_if(!x).
#> skip_if(!is_ready)
#> ^~~~~~~~~~~~~~~~~~

lint(
  text = 'skip_if(getRversion() < "4.1.0")',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_unless_r() instead of checking the R version.
#> skip_if(getRversion() < "4.1.0")
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = 'skip_if_not(requireNamespace("pkg", quietly = TRUE))',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_if_not_installed() instead of checking package availability or version.
#> skip_if_not(requireNamespace("pkg", quietly = TRUE))
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = 'skip_if(.Platform$OS.type == "windows")',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_on_os() instead of checking the operating system.
#> skip_if(.Platform$OS.type == "windows")
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

lint(
  text = 'skip_if(nzchar(Sys.getenv("CI")))',
  linters = testthat_skip_linter()
)
#> <text>:1:1: warning: [testthat_skip_linter] Use skip_on_ci() instead of checking Sys.getenv('CI').
#> skip_if(nzchar(Sys.getenv("CI")))
#> ^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# okay
lint(
  text = 'test_that("my test", { skip_if_not(cond); expect_true(TRUE) })',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'test_that("my test", { skip_if(cond); expect_true(TRUE) })',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_if(cond, "reason")',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_if_not(is_ready)',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_unless_r(">= 4.1.0")',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_if_not_installed("pkg")',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_on_os("windows")',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.

lint(
  text = 'skip_on_ci()',
  linters = testthat_skip_linter()
)
#> ℹ No lints found.
```
