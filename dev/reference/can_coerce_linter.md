# Require usage of `methods::canCoerce(x, cl)` over `try(as(x, cl))`

[`methods::canCoerce()`](https://rdrr.io/r/methods/canCoerce.html)
returns `TRUE` or `FALSE` indicating whether a coercion method exists to
convert an object to a given S4 class. Wrapping
[`methods::as()`](https://rdrr.io/r/methods/as.html) in
[`base::try()`](https://rdrr.io/r/base/try.html) to test whether an
object can be coerced is slower and less expressive. Note that
`canCoerce()` checks whether a coercion method is defined, not whether
the coercion will succeed at runtime for a particular value.

## Usage

``` r
can_coerce_linter()
```

## See also

[linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
complete list of linters available in lintr.

## Tags

[best_practices](https://lintr.r-lib.org/dev/reference/best_practices_linters.md),
[efficiency](https://lintr.r-lib.org/dev/reference/efficiency_linters.md),
[robustness](https://lintr.r-lib.org/dev/reference/robustness_linters.md)

## Examples

``` r
# will produce lints
lint(
  text = 'try(as(x, "MyClass"))',
  linters = can_coerce_linter()
)
#> <text>:1:1: warning: [can_coerce_linter] Use methods::canCoerce(x, cl) instead of try(as(x, cl)).
#> try(as(x, "MyClass"))
#> ^~~~~~~~~~~~~~~~~~~~~

# okay
lint(
  text = 'canCoerce(x, "MyClass")',
  linters = can_coerce_linter()
)
#> ℹ No lints found.
```
