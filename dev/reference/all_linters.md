# Create a linter configuration based on all available linters

Create a linter configuration based on all available linters

## Usage

``` r
all_linters(..., packages = "lintr")
```

## Arguments

- ...:

  Arguments of elements to change. If unnamed, the argument is
  automatically named. If the named argument already exists in the list
  of linters, it is replaced by the new element. If it does not exist,
  it is added. If the value is `NULL`, the linter is removed.

- packages:

  A character vector of packages to search for linters.

## See also

- [linters_with_defaults](https://lintr.r-lib.org/dev/reference/linters_with_defaults.md)
  for basing off lintr's set of default linters.

- [linters_with_tags](https://lintr.r-lib.org/dev/reference/linters_with_tags.md)
  for basing off tags attached to linters, possibly across multiple
  packages.

- [available_linters](https://lintr.r-lib.org/dev/reference/available_linters.md)
  to get a data frame of available linters.

- [linters](https://lintr.r-lib.org/dev/reference/linters.md) for a
  complete list of linters available in lintr.

## Examples

``` r
names(all_linters())
#>   [1] "absolute_path_linter"             "all_equal_linter"                
#>   [3] "any_duplicated_linter"            "any_is_na_linter"                
#>   [5] "assignment_linter"                "backport_linter"                 
#>   [7] "boolean_arithmetic_linter"        "brace_linter"                    
#>   [9] "can_coerce_linter"                "class_equals_linter"             
#>  [11] "coalesce_linter"                  "commas_linter"                   
#>  [13] "commented_code_linter"            "comparison_negation_linter"      
#>  [15] "condition_call_linter"            "condition_message_linter"        
#>  [17] "conjunct_test_linter"             "consecutive_assertion_linter"    
#>  [19] "consecutive_mutate_linter"        "cyclocomp_linter"                
#>  [21] "download_file_linter"             "duplicate_argument_linter"       
#>  [23] "empty_assignment_linter"          "equals_na_linter"                
#>  [25] "expect_comparison_linter"         "expect_identical_linter"         
#>  [27] "expect_length_linter"             "expect_named_linter"             
#>  [29] "expect_no_condition_linter"       "expect_not_linter"               
#>  [31] "expect_null_linter"               "expect_s3_class_linter"          
#>  [33] "expect_s4_class_linter"           "expect_shape_linter"             
#>  [35] "expect_true_false_linter"         "expect_type_linter"              
#>  [37] "fixed_regex_linter"               "for_loop_index_linter"           
#>  [39] "function_argument_linter"         "function_left_parentheses_linter"
#>  [41] "function_return_linter"           "if_not_else_linter"              
#>  [43] "if_switch_linter"                 "ifelse_censor_linter"            
#>  [45] "implicit_assignment_linter"       "implicit_coercion_linter"        
#>  [47] "implicit_integer_linter"          "indentation_linter"              
#>  [49] "infix_spaces_linter"              "inner_combine_linter"            
#>  [51] "is_numeric_linter"                "keyword_quote_linter"            
#>  [53] "length_levels_linter"             "length_test_linter"              
#>  [55] "lengths_linter"                   "library_call_linter"             
#>  [57] "line_length_linter"               "list2df_linter"                  
#>  [59] "list_comparison_linter"           "literal_coercion_linter"         
#>  [61] "matrix_apply_linter"              "missing_argument_linter"         
#>  [63] "missing_package_linter"           "namespace_linter"                
#>  [65] "nested_ifelse_linter"             "nested_pipe_linter"              
#>  [67] "nonportable_path_linter"          "nrow_subset_linter"              
#>  [69] "numeric_leading_zero_linter"      "nzchar_linter"                   
#>  [71] "object_length_linter"             "object_name_linter"              
#>  [73] "object_overwrite_linter"          "object_usage_linter"             
#>  [75] "one_call_pipe_linter"             "outer_negation_linter"           
#>  [77] "package_hooks_linter"             "paren_body_linter"               
#>  [79] "paste_linter"                     "pipe_call_linter"                
#>  [81] "pipe_consistency_linter"          "pipe_continuation_linter"        
#>  [83] "pipe_return_linter"               "print_linter"                    
#>  [85] "quotes_linter"                    "redundant_equals_linter"         
#>  [87] "redundant_ifelse_linter"          "regex_subset_linter"             
#>  [89] "rep_len_linter"                   "repeat_linter"                   
#>  [91] "return_linter"                    "routine_registration_linter"     
#>  [93] "sample_int_linter"                "scalar_in_linter"                
#>  [95] "semicolon_linter"                 "seq_linter"                      
#>  [97] "sort_linter"                      "spaces_inside_linter"            
#>  [99] "spaces_left_parentheses_linter"   "sprintf_linter"                  
#> [101] "stopifnot_all_linter"             "string_boundary_linter"          
#> [103] "strings_as_factors_linter"        "system_file_linter"              
#> [105] "T_and_F_symbol_linter"            "terminal_close_linter"           
#> [107] "testthat_skip_linter"             "todo_comment_linter"             
#> [109] "trailing_blank_lines_linter"      "trailing_whitespace_linter"      
#> [111] "undesirable_function_linter"      "undesirable_operator_linter"     
#> [113] "unnecessary_concatenation_linter" "unnecessary_lambda_linter"       
#> [115] "unnecessary_nesting_linter"       "unnecessary_placeholder_linter"  
#> [117] "unreachable_code_linter"          "unused_import_linter"            
#> [119] "vector_logic_linter"              "which_grepl_linter"              
#> [121] "whitespace_linter"                "yoda_test_linter"                
```
