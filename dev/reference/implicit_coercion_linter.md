# Avoid implicit coercion to logical in `if ()` and `while ()` conditions

Relying on implicit numeric-to-logical coercion in conditional
expressions such as `if (length(x))` or `if (!nchar(s))` can be harder
to read and error-prone (for instance, negative numbers like `-1L` from
[`regexpr()`](https://rdrr.io/r/base/grep.html) coerce to `TRUE`, and
`if (grep(...))` errors on a `0`-length output where
[`grepl()`](https://rdrr.io/r/base/grep.html) returns `FALSE`). Prefer
explicit logical comparisons (`length(x) > 0L`, `length(x) == 0L`) or
dedicated functions returning logical values directly
([`grepl()`](https://rdrr.io/r/base/grep.html),
[`any()`](https://rdrr.io/r/base/any.html), `x %in% table`).

## Usage

``` r
implicit_coercion_linter(
  coercers = c("anyDuplicated", "bitwAnd", "bitwOr", "bitwXor")
)
```

## Arguments

- coercers:

  Character vector of additional function names returning numeric or
  integer values whose direct use in `if ()` or `while ()` conditions
  should be linted. Defaults to
  `c("anyDuplicated", "bitwAnd", "bitwOr", "bitwXor")`, which return
  integers, but are commonly used directly as boolean predicates (e.g.,
  checking for duplicates or bitwise flags).

## See also

- [linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
  complete list of linters available in lintr.

- [`nzchar_linter()`](https://lintr.r-lib.org/dev/reference/nzchar_linter.md)

- [`redundant_equals_linter()`](https://lintr.r-lib.org/dev/reference/redundant_equals_linter.md)

- [`implicit_integer_linter()`](https://lintr.r-lib.org/dev/reference/implicit_integer_linter.md)

- <https://style.tidyverse.org/syntax.html#if-statements>

## Tags

[best_practices](https://lintr.r-lib.org/dev/reference/best_practices_linters.md),
[configurable](https://lintr.r-lib.org/dev/reference/configurable_linters.md),
[default](https://lintr.r-lib.org/dev/reference/default_linters.md),
[readability](https://lintr.r-lib.org/dev/reference/readability_linters.md),
[robustness](https://lintr.r-lib.org/dev/reference/robustness_linters.md),
[style](https://lintr.r-lib.org/dev/reference/style_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = "if (length(x)) TRUE",
  linters = implicit_coercion_linter()
)
#> <text>:1:5: warning: [implicit_coercion_linter] Use explicit comparison (e.g., length(...) > 0L) instead of relying on implicit coercion in conditional expressions.
#> if (length(x)) TRUE
#>     ^~~~~~~~~

lint(
  text = 'if (grep("a", x)) TRUE',
  linters = implicit_coercion_linter()
)
#> <text>:1:5: warning: [implicit_coercion_linter] Use grepl() instead of relying on implicit coercion of grep() in conditional expressions.
#> if (grep("a", x)) TRUE
#>     ^~~~~~~~~~~~

lint(
  text = "if (1L) TRUE",
  linters = implicit_coercion_linter()
)
#> <text>:1:5: warning: [implicit_coercion_linter] Use explicit TRUE or FALSE instead of relying on implicit coercion of literals in conditional expressions.
#> if (1L) TRUE
#>     ^~

lint(
  text = "if (x %% 2L) TRUE",
  linters = implicit_coercion_linter()
)
#> <text>:1:5: warning: [implicit_coercion_linter] Use explicit comparison instead of relying on implicit coercion of arithmetic expressions in conditional expressions.
#> if (x %% 2L) TRUE
#>     ^~~~~~~

lint(
  text = "if (anyDuplicated(x)) TRUE",
  linters = implicit_coercion_linter()
)
#> <text>:1:5: warning: [implicit_coercion_linter] Use explicit comparison (e.g., anyDuplicated(...) > 0L) instead of relying on implicit coercion in conditional expressions.
#> if (anyDuplicated(x)) TRUE
#>     ^~~~~~~~~~~~~~~~

# okay
lint(
  text = "if (length(x) > 0L) TRUE",
  linters = implicit_coercion_linter()
)
#> ℹ No lints found.

lint(
  text = 'if (grepl("a", x)) TRUE',
  linters = implicit_coercion_linter()
)
#> ℹ No lints found.

lint(
  text = "if (TRUE) TRUE",
  linters = implicit_coercion_linter()
)
#> ℹ No lints found.

lint(
  text = "if (x %% 2L != 0L) TRUE",
  linters = implicit_coercion_linter()
)
#> ℹ No lints found.

lint(
  text = "if (anyDuplicated(x)) TRUE",
  linters = implicit_coercion_linter(coercers = character())
)
#> ℹ No lints found.
```
