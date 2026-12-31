# Create a tag-based linter configuration

Make a new list based on all linters provided by `packages` and tagged
with `tags`. The result of this function is meant to be passed to the
`linters` argument of
[`lint()`](https://lintr.r-lib.org/dev/reference/lint.md), or to be put
in your configuration file.

## Usage

``` r
linters_with_tags(tags, ..., packages = "lintr", exclude_tags = "deprecated")
```

## Arguments

- tags:

  Optional character vector of tags to search. Only linters with at
  least one matching tag will be returned. If `tags` is `NULL`, all
  linters will be returned. See `available_tags("lintr")` to find out
  what tags are already used by lintr.

- ...:

  Arguments of elements to change. If unnamed, the argument is
  automatically named. If the named argument already exists in the list
  of linters, it is replaced by the new element. If it does not exist,
  it is added. If the value is `NULL`, the linter is removed.

- packages:

  A character vector of packages to search for linters.

- exclude_tags:

  Tags to exclude from the results. Linters with at least one matching
  tag will not be returned. If `exclude_tags` is `NULL`, no linters will
  be excluded. Note that `tags` takes priority, meaning that any tag
  found in both `tags` and `exclude_tags` will be included, not
  excluded. Note that linters with tag `"defunct"` (which do not work
  and can no longer be run) cannot be queried directly.

## Value

A modified list of linters.

## See also

- [linters_with_defaults](https://lintr.r-lib.org/dev/reference/linters_with_defaults.md)
  for basing off lintr's set of default linters.

- [all_linters](https://lintr.r-lib.org/dev/reference/all_linters.md)
  for basing off all available linters in lintr.

- [available_linters](https://lintr.r-lib.org/dev/reference/available_linters.md)
  to get a data frame of available linters.

- [linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
  complete list of linters available in lintr.

## Examples

``` r
# `linters_with_defaults()` and `linters_with_tags("default")` are the same:
all.equal(linters_with_defaults(), linters_with_tags("default"))
#> [1] TRUE

# Get all linters useful for package development
linters <- linters_with_tags(tags = c("package_development", "style"))
names(linters)
#>  [1] "assignment_linter"                "backport_linter"                 
#>  [3] "brace_linter"                     "commas_linter"                   
#>  [5] "comment_linter"                   "commented_code_linter"           
#>  [7] "condition_call_linter"            "conjunct_test_linter"            
#>  [9] "consecutive_assertion_linter"     "cyclocomp_linter"                
#> [11] "expect_comparison_linter"         "expect_identical_linter"         
#> [13] "expect_length_linter"             "expect_named_linter"             
#> [15] "expect_no_condition_linter"       "expect_not_linter"               
#> [17] "expect_null_linter"               "expect_s3_class_linter"          
#> [19] "expect_s4_class_linter"           "expect_shape_linter"             
#> [21] "expect_true_false_linter"         "expect_type_linter"              
#> [23] "function_argument_linter"         "function_left_parentheses_linter"
#> [25] "implicit_assignment_linter"       "implicit_coercion_linter"        
#> [27] "implicit_integer_linter"          "indentation_linter"              
#> [29] "infix_spaces_linter"              "keyword_quote_linter"            
#> [31] "library_call_linter"              "line_length_linter"              
#> [33] "numeric_leading_zero_linter"      "object_length_linter"            
#> [35] "object_name_linter"               "object_usage_linter"             
#> [37] "one_call_pipe_linter"             "package_hooks_linter"            
#> [39] "paren_body_linter"                "pipe_call_linter"                
#> [41] "pipe_consistency_linter"          "pipe_continuation_linter"        
#> [43] "quotes_linter"                    "repeat_linter"                   
#> [45] "return_linter"                    "semicolon_linter"                
#> [47] "spaces_inside_linter"             "spaces_left_parentheses_linter"  
#> [49] "T_and_F_symbol_linter"            "testthat_skip_linter"            
#> [51] "todo_comment_linter"              "trailing_blank_lines_linter"     
#> [53] "trailing_whitespace_linter"       "undesirable_function_linter"     
#> [55] "undesirable_operator_linter"      "unnecessary_concatenation_linter"
#> [57] "whitespace_linter"                "yoda_test_linter"                

# Get all linters tagged as "default" from lintr and mypkg
if (FALSE) {
  linters_with_tags("default", packages = c("lintr", "mypkg"))
}
```
