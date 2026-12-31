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
#>  [13] "comment_linter"                   "commented_code_linter"           
#>  [15] "comparison_negation_linter"       "condition_call_linter"           
#>  [17] "condition_message_linter"         "conjunct_test_linter"            
#>  [19] "consecutive_assertion_linter"     "consecutive_mutate_linter"       
#>  [21] "cyclocomp_linter"                 "download_file_linter"            
#>  [23] "duplicate_argument_linter"        "empty_assignment_linter"         
#>  [25] "equals_na_linter"                 "expect_comparison_linter"        
#>  [27] "expect_identical_linter"          "expect_length_linter"            
#>  [29] "expect_named_linter"              "expect_no_condition_linter"      
#>  [31] "expect_not_linter"                "expect_null_linter"              
#>  [33] "expect_s3_class_linter"           "expect_s4_class_linter"          
#>  [35] "expect_shape_linter"              "expect_true_false_linter"        
#>  [37] "expect_type_linter"               "fixed_regex_linter"              
#>  [39] "for_loop_index_linter"            "function_argument_linter"        
#>  [41] "function_left_parentheses_linter" "function_return_linter"          
#>  [43] "if_not_else_linter"               "if_switch_linter"                
#>  [45] "ifelse_censor_linter"             "implicit_assignment_linter"      
#>  [47] "implicit_coercion_linter"         "implicit_integer_linter"         
#>  [49] "indentation_linter"               "infix_spaces_linter"             
#>  [51] "inner_combine_linter"             "is_numeric_linter"               
#>  [53] "keyword_quote_linter"             "length_levels_linter"            
#>  [55] "length_test_linter"               "lengths_linter"                  
#>  [57] "library_call_linter"              "line_length_linter"              
#>  [59] "list2df_linter"                   "list_comparison_linter"          
#>  [61] "literal_coercion_linter"          "matrix_apply_linter"             
#>  [63] "missing_argument_linter"          "missing_package_linter"          
#>  [65] "namespace_linter"                 "nested_ifelse_linter"            
#>  [67] "nested_pipe_linter"               "nonportable_path_linter"         
#>  [69] "nrow_subset_linter"               "numeric_leading_zero_linter"     
#>  [71] "nzchar_linter"                    "object_length_linter"            
#>  [73] "object_name_linter"               "object_overwrite_linter"         
#>  [75] "object_usage_linter"              "one_call_pipe_linter"            
#>  [77] "outer_negation_linter"            "package_hooks_linter"            
#>  [79] "paren_body_linter"                "paste_linter"                    
#>  [81] "pipe_call_linter"                 "pipe_consistency_linter"         
#>  [83] "pipe_continuation_linter"         "pipe_return_linter"              
#>  [85] "print_linter"                     "quotes_linter"                   
#>  [87] "redundant_equals_linter"          "redundant_ifelse_linter"         
#>  [89] "regex_subset_linter"              "rep_len_linter"                  
#>  [91] "repeat_linter"                    "return_linter"                   
#>  [93] "routine_registration_linter"      "sample_int_linter"               
#>  [95] "scalar_in_linter"                 "semicolon_linter"                
#>  [97] "seq_linter"                       "sort_linter"                     
#>  [99] "spaces_inside_linter"             "spaces_left_parentheses_linter"  
#> [101] "sprintf_linter"                   "stopifnot_all_linter"            
#> [103] "string_boundary_linter"           "strings_as_factors_linter"       
#> [105] "system_file_linter"               "T_and_F_symbol_linter"           
#> [107] "terminal_close_linter"            "testthat_skip_linter"            
#> [109] "todo_comment_linter"              "trailing_blank_lines_linter"     
#> [111] "trailing_whitespace_linter"       "undesirable_function_linter"     
#> [113] "undesirable_operator_linter"      "unnecessary_concatenation_linter"
#> [115] "unnecessary_lambda_linter"        "unnecessary_nesting_linter"      
#> [117] "unnecessary_placeholder_linter"   "unreachable_code_linter"         
#> [119] "unused_import_linter"             "vector_logic_linter"             
#> [121] "which_grepl_linter"               "whitespace_linter"               
#> [123] "yoda_test_linter"                
```
