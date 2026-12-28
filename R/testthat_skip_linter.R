#' Require idiomatic usage of `testthat::skip_*()` functions
#'
#' Enforces best practices for skipping tests in `{testthat}`:
#' 1. Do not wrap [testthat::test_that()] in an `if ()` block; call
#'    [testthat::skip_if()] or [testthat::skip_if_not()] inside `test_that()`
#'    so skipped tests are tracked and reported by `{testthat}`.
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
# nolint next: cyclocomp_linter. Helpers in factory inflate complexity (gaborcsardi/cyclocomp#30).
testthat_skip_linter <- function() {
  not_kwarg_cond <- "not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])"
  # Count all non-brace/comment/semicolon children so `=` assignments (`expr_or_assign_or_help`) are included
  single_stmt_brace <- "
    OP-LEFT-BRACE
    and count(*[not(self::OP-LEFT-BRACE or self::OP-RIGHT-BRACE or self::COMMENT or self::OP-SEMICOLON)]) = 1
  "

  testthat_guard <- "not(OP-DOLLAR or OP-AT) and not(SYMBOL_PACKAGE[text() != 'testthat'])"
  base_guard <- "not(OP-DOLLAR or OP-AT) and not(SYMBOL_PACKAGE[text() != 'base'])"

  filter_testthat_calls <- function(calls) {
    if (length(calls) == 0L) {
      return(calls)
    }
    calls[xml_find_lgl_(calls, testthat_guard)]
  }

  quote_funs <- xp_text_in_table(c("quote", "bquote", "expression", "substitute"))
  test_that_barrier <- glue("
    FUNCTION
    or OP-LAMBDA
    or expr[1][not(OP-DOLLAR or OP-AT) and SYMBOL_FUNCTION_CALL[{quote_funs}]]
  ")
  nested_test_that_cond <- glue("
    ancestor::expr[expr[1][
      {testthat_guard}
      and SYMBOL_FUNCTION_CALL[text() = 'test_that']
    ]]
  ")

  find_if_wrapping_test_that <- function(test_that_calls) {
    cur <- xml_find_all_(test_that_calls, glue("parent::expr[not({nested_test_that_cond})]"))
    found <- list()
    while (length(cur) > 0L) {
      is_if_body <- xml_find_lgl_(
        cur,
        "boolean(preceding-sibling::OP-RIGHT-PAREN and parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)])"
      )
      if (any(is_if_body)) {
        found <- c(found, list(xml_find_first_(cur[is_if_body], "parent::expr")))
      }
      cur <- xml_find_all_(cur, glue("parent::expr[not({test_that_barrier})]"))
    }
    if (length(found) == 0L) {
      return(list())
    }
    res <- do.call(combine_nodesets, found)
    starts <- as.integer(xml_attr_(res, "start"))
    keep <- !duplicated(starts)
    res <- res[keep]
    res[order(starts[keep])]
  }

  return_scope_blockers <- xp_text_in_table(c("local", "quote", "bquote", "expression", "substitute"))
  is_return_call <- glue("expr[1][{base_guard} and SYMBOL_FUNCTION_CALL[text() = 'return']]")
  if_return_xpath <- glue("
  parent::expr
    //IF[
      not(following-sibling::ELSE)
      and not(parent::expr/preceding-sibling::ELSE)
      and not(ancestor::expr[
        (
          FUNCTION
          or OP-LAMBDA
          or expr[1][not(OP-DOLLAR or OP-AT) and SYMBOL_FUNCTION_CALL[{return_scope_blockers}]]
        )
        and ancestor::expr[expr[1][
          {testthat_guard}
          and SYMBOL_FUNCTION_CALL[text() = 'test_that']
        ]]
      ])
      and following-sibling::expr[2][
        {is_return_call}
        or ({single_stmt_brace} and expr[1][{is_return_call}])
      ]
    ]
    /parent::expr
  ")

  # NB: preceding-sibling::OP-RIGHT-PAREN ensures we match the `if` body and
  #   not a braced condition like `if ({ skip() })`
  if_skip_xpath <- glue("
  parent::expr[
    (
      preceding-sibling::OP-RIGHT-PAREN
      and parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)]
    ) or (
      parent::expr[
        {single_stmt_brace}
        and preceding-sibling::OP-RIGHT-PAREN
        and parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)]
      ]
    )
  ]
    /ancestor::expr[IF][1]
  ")

  skip_if_cond_xpath <- glue("
  parent::expr/expr[
    preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
      /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'condition']]
  ]
  | parent::expr[not(SYMBOL_SUB[text() = 'condition'])]/expr[{not_kwarg_cond}][2]
  ")

  is_single_outer_neg_xpath <- "
  boolean(
    *[not(self::COMMENT)][1][self::OP-EXCLAMATION]
    and not(expr[1][*[not(self::COMMENT)][1][self::OP-EXCLAMATION]])
  )
  "

  classify_conditions <- function(cond_nodes, caller_label, is_if_skip = FALSE) {
    is_outer_negated <- xml_find_lgl_(cond_nodes, is_single_outer_neg_xpath)

    if (is_if_skip) {
      return(ifelse(
        is_outer_negated,
        "Use skip_if_not() instead of if (!...) skip().",
        "Use skip_if() instead of if (...) skip()."
      ))
    }

    msg <- rep(NA_character_, length(cond_nodes))
    msg[is_outer_negated] <- ifelse(
      caller_label[is_outer_negated] == "skip_if()",
      "Use skip_if_not(x) instead of skip_if(!x).",
      "Use skip_if(x) instead of skip_if_not(!x)."
    )
    msg
  }

  Linter(linter_level = "expression", function(source_expression) {
    test_that_calls <- filter_testthat_calls(source_expression$xml_find_function_calls("test_that"))
    skip_calls <- filter_testthat_calls(source_expression$xml_find_function_calls("skip"))
    skip_if_calls <- filter_testthat_calls(source_expression$xml_find_function_calls(c("skip_if", "skip_if_not")))

    expr_list <- list()
    msg_list <- character()

    if (length(test_that_calls) > 0L) {
      if_test_that_expr <- find_if_wrapping_test_that(test_that_calls)
      if (length(if_test_that_expr) > 0L) {
        expr_list <- c(expr_list, list(if_test_that_expr))
        msg_list <- c(
          msg_list,
          rep(
            "Use skip_if() or skip_if_not() inside test_that() instead of wrapping test_that() in an if () block.",
            length(if_test_that_expr)
          )
        )
      }

      if_return_expr <- xml_find_all_(test_that_calls, if_return_xpath)
      if (length(if_return_expr) > 0L) {
        expr_list <- c(expr_list, list(if_return_expr))
        msg_list <- c(
          msg_list,
          rep(
            "Use skip_if() or skip_if_not() instead of returning early with if (...) return() inside test_that().",
            length(if_return_expr)
          )
        )
      }
    }

    if (length(skip_calls) > 0L) {
      if_skip_expr <- xml_find_all_(skip_calls, if_skip_xpath)
      if (length(if_skip_expr) > 0L) {
        if_skip_cond <- xml_find_first_(if_skip_expr, "expr[1]")
        if_skip_msg <- classify_conditions(
          if_skip_cond,
          rep("if (...) skip()", length(if_skip_expr)),
          is_if_skip = TRUE
        )
        expr_list <- c(expr_list, list(if_skip_expr))
        msg_list <- c(msg_list, if_skip_msg)
      }
    }

    if (length(skip_if_calls) > 0L) {
      cond_nodes <- xml_find_all_(skip_if_calls, skip_if_cond_xpath)
      if (length(cond_nodes) > 0L) {
        call_nodes <- xml_find_first_(cond_nodes, "parent::expr")
        caller_name <- get_r_string(call_nodes, "expr[1]/SYMBOL_FUNCTION_CALL")
        cond_msg <- classify_conditions(
          cond_nodes,
          paste0(caller_name, "()"),
          is_if_skip = FALSE
        )
        keep <- !is.na(cond_msg)
        if (any(keep)) {
          expr_list <- c(expr_list, list(call_nodes[keep]))
          msg_list <- c(msg_list, cond_msg[keep])
        }
      }
    }

    if (length(expr_list) == 0L) {
      return(list())
    }

    bad_expr <- do.call(combine_nodesets, expr_list)
    xml_nodes_to_lints(bad_expr, source_expression, lint_message = msg_list, type = "warning")
  })
}
