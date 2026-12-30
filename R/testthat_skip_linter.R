#' Require idiomatic usage of `testthat::skip_*()` functions
#'
#' Enforces best practices for skipping tests in `{testthat}`:
#' 1. Do not wrap [testthat::test_that()] in an `if ()` block; call
#'    [testthat::skip_if()] or [testthat::skip_if_not()] (at the top of the file
#'    or inside `test_that()`) so skipped tests are tracked and reported by
#'    `{testthat}`.
#' 2. Do not exit `test_that()` early with `if (...) return()`; use
#'    `skip_if()` or `skip_if_not()` instead.
#' 3. Prefer `skip_if()` and `skip_if_not()` over `if (...) skip(...)`.
#' 4. Prefer `skip_if_not(x)` over `skip_if(!x)` and `skip_if(x)` over
#'    `skip_if_not(!x)`.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = 'if (cond) test_that("my test", { expect_true(TRUE) })',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'test_that("my test", { if (cond) return(); expect_true(TRUE) })',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'if (cond) skip("reason")',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'skip_if(!is_ready)',
#'   linters = testthat_skip_linter()
#' )
#'
#' # okay
#' lint(
#'   text = 'test_that("my test", { skip_if_not(cond); expect_true(TRUE) })',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'test_that("my test", { skip_if(cond); expect_true(TRUE) })',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'skip_if(cond, "reason")',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'skip_if_not(is_ready)',
#'   linters = testthat_skip_linter()
#' )
#'
#' @evalRd rd_tags("testthat_skip_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
testthat_skip_linter <- function() {
  not_kwarg_cond <- "not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])"
  no_empty_pos_before <- "
    not(preceding-sibling::OP-COMMA[
      preceding-sibling::*[not(self::COMMENT)][1][self::OP-LEFT-PAREN or self::OP-COMMA]
    ])
  "
  # Count all non-brace/comment/semicolon children (including inside <exprlist> for trailing `;`)
  #   so `=` assignments (`expr_or_assign_or_help`) are included
  single_stmt_brace <- "
    OP-LEFT-BRACE
    and count(*[not(
      self::OP-LEFT-BRACE or self::OP-RIGHT-BRACE or self::COMMENT or self::OP-SEMICOLON or self::exprlist
    )]) + count(exprlist/*[not(self::COMMENT or self::OP-SEMICOLON)]) = 1
  "

  if_test_that_xpath <- "
  parent::expr[
    not(expr[1]/OP-DOLLAR)
    and not(ancestor::expr[expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'test_that']]])
  ]
    /ancestor-or-self::expr[
      (parent::expr[IF] and preceding-sibling::OP-RIGHT-PAREN)
      or FUNCTION
      or OP-LAMBDA
    ][1][not(FUNCTION or OP-LAMBDA)]
    /parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)]
  "

  is_return_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'return']]"
  if_return_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR)]
    //IF[
      not(following-sibling::ELSE)
      and not(parent::expr/preceding-sibling::ELSE)
      and ancestor::expr[
        FUNCTION
        or OP-LAMBDA
        or expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'local' or text() = 'test_that']]
      ][1][expr[1][SYMBOL_FUNCTION_CALL[text() = 'test_that']]]
      and following-sibling::expr[2][
        {is_return_call}
        or ({single_stmt_brace} and (expr[1] | exprlist/expr[1])[{is_return_call}])
      ]
    ]
    /parent::expr
  ")

  # NB: preceding-sibling::OP-RIGHT-PAREN ensures we match the `if` body and
  #   not a braced condition like `if ({ skip() })`
  valid_if_parent <-
    "preceding-sibling::OP-RIGHT-PAREN and parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)]"
  if_skip_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR) and {valid_if_parent}]/parent::expr
  | parent::expr[not(expr[1]/OP-DOLLAR)]/parent::expr[{single_stmt_brace} and {valid_if_parent}]/parent::expr
  | parent::expr[not(expr[1]/OP-DOLLAR)]
      /parent::exprlist
      /parent::expr[{single_stmt_brace} and {valid_if_parent}]
      /parent::expr
  ")

  single_outer_neg <- "
    *[not(self::COMMENT)][1][self::OP-EXCLAMATION]
    and not(expr[1][*[not(self::COMMENT)][1][self::OP-EXCLAMATION]])
  "
  if_skip_neg_xpath <- glue("boolean(expr[1][{single_outer_neg}])")
  negated_skip_if_xpath <- glue("
  parent::expr[
    not(expr[1]/OP-DOLLAR)
    and expr[
      (
        preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'condition']]
        or (
          not(parent::expr/SYMBOL_SUB[text() = 'condition'])
          and {not_kwarg_cond}
          and {no_empty_pos_before}
          and count(preceding-sibling::expr[{not_kwarg_cond}]) = 1
        )
      )
      and {single_outer_neg}
    ]
  ]
  ")

  Linter(linter_level = "expression", function(source_expression) {
    test_that_calls <- source_expression$xml_find_function_calls("test_that")
    skip_calls <- source_expression$xml_find_function_calls("skip")
    skip_if_calls <- source_expression$xml_find_function_calls(c("skip_if", "skip_if_not"))

    if_test_that_lints <- xml_nodes_to_lints(
      xml_find_all_(test_that_calls, if_test_that_xpath),
      source_expression,
      lint_message = "Use skip_if() or skip_if_not() instead of wrapping test_that() in an if () block.",
      type = "warning"
    )
    if_return_lints <- xml_nodes_to_lints(
      xml_find_all_(test_that_calls, if_return_xpath),
      source_expression,
      # nolint next: line_length_linter.
      lint_message = "Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that().",
      type = "warning"
    )

    if_skip_expr <- xml_find_all_(skip_calls, if_skip_xpath)
    if_skip_lints <- xml_nodes_to_lints(
      if_skip_expr,
      source_expression,
      lint_message = ifelse(
        xml_find_lgl_(if_skip_expr, if_skip_neg_xpath),
        "Use skip_if_not() instead of if (!...) skip().",
        "Use skip_if() instead of if (...) skip()."
      ),
      type = "warning"
    )

    negated_skip_expr <- xml_find_all_(skip_if_calls, negated_skip_if_xpath)
    negated_skip_lints <- xml_nodes_to_lints(
      negated_skip_expr,
      source_expression,
      lint_message = ifelse(
        xp_call_name(negated_skip_expr) == "skip_if",
        "Use skip_if_not(x) instead of skip_if(!x).",
        "Use skip_if(x) instead of skip_if_not(!x)."
      ),
      type = "warning"
    )

    c(if_test_that_lints, if_return_lints, if_skip_lints, negated_skip_lints)
  })
}
