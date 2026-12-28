#' Require usage of `expect_no_*()` over `expect_*(..., NA)`
#'
#' [testthat::expect_no_error()], [testthat::expect_no_warning()],
#'   [testthat::expect_no_message()], and [testthat::expect_no_condition()]
#'   exist since `{testthat}` 3.1.5 (October 2022; stable since 3.2.0,
#'   October 2023) specifically for testing the absence of errors, warnings,
#'   messages, or conditions.
#'   [testthat::expect_error()], [testthat::expect_warning()],
#'   [testthat::expect_message()], and [testthat::expect_condition()] with
#'   `regexp = NA` can also be used for such tests, but it is better to use the
#'   tailored functions instead.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "expect_error(foo(), NA)",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_warning(foo(), regexp = NA)",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_message(foo(), NA)",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_condition(foo(), NA)",
#'   linters = expect_no_condition_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "expect_no_error(foo())",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_no_warning(foo())",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_no_message(foo())",
#'   linters = expect_no_condition_linter()
#' )
#'
#' lint(
#'   text = "expect_no_condition(foo())",
#'   linters = expect_no_condition_linter()
#' )
#'
#' @evalRd rd_tags("expect_no_condition_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
expect_no_condition_linter <- function() {
  pipes <- setdiff(magrittr_pipes, "%$%")
  excluded_args <- xp_text_in_table(c("info", "inherit", "label"))

  na_cond <- "NUM_CONST[text() = 'NA']"
  not_kwarg_cond <- "not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])"
  has_object_cond <- glue("
    parent::expr[
      SYMBOL_SUB[text() = 'object']
      or (preceding-sibling::PIPE and not(expr/PLACEHOLDER))
      or (
        preceding-sibling::SPECIAL[{xp_text_in_table(pipes)}]
        and not(expr/SYMBOL[text() = '.'])
      )
    ]
  ")

  na_xpath <- glue("
  parent::expr[
    not(expr[1]/OP-DOLLAR)
    and not(SYMBOL_SUB[{excluded_args}])
  ]
    /expr[
      {na_cond}
      and (
        preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
          /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'regexp']]
        or (
          {not_kwarg_cond}
          and not(parent::expr/SYMBOL_SUB[text() = 'regexp'])
          and count(preceding-sibling::expr[{not_kwarg_cond}]) = 2 - count({has_object_cond})
        )
      )
    ]
    /parent::expr
  ")

  na_is_kwarg_xpath <- "boolean(SYMBOL_SUB[text() = 'regexp'])"

  expect_condition_funs <- c(
    "expect_error",
    "expect_warning",
    "expect_message",
    "expect_condition"
  )

  Linter(linter_level = "expression", function(source_expression) {
    xml_calls <- source_expression$xml_find_function_calls(expect_condition_funs)
    if (length(xml_calls) == 0L) {
      return(list())
    }
    na_expr <- xml_find_all_(xml_calls, na_xpath)
    if (length(na_expr) == 0L) {
      return(list())
    }

    matched_function <- get_r_string(na_expr, "expr[1]/SYMBOL_FUNCTION_CALL")
    replacement <- sub("^expect_", "expect_no_", matched_function)
    is_named <- xml_find_lgl_(na_expr, na_is_kwarg_xpath)
    matched_arg <- ifelse(is_named, "regexp = NA", "NA")
    lint_message <- sprintf("%s(x) is better than %s(x, %s).", replacement, matched_function, matched_arg)

    xml_nodes_to_lints(na_expr, source_expression, lint_message = lint_message, type = "warning")
  })
}
