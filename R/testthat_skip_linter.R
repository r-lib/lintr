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
#' 5. Prefer dedicated `{testthat}` helpers over manual condition checks:
#'    - [testthat::skip_unless_r()] (introduced in `{testthat}` 3.3.0) instead
#'      of comparing [getRversion()]
#'    - [testthat::skip_if_not_installed()] instead of checking
#'      [requireNamespace()] or [utils::packageVersion()]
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
#' lint(
#'   text = 'skip_if(getRversion() < "4.1.0")',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'skip_if_not(requireNamespace("pkg", quietly = TRUE))',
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
#' lint(
#'   text = 'skip_unless_r(">= 4.1.0")',
#'   linters = testthat_skip_linter()
#' )
#'
#' lint(
#'   text = 'skip_if_not_installed("pkg")',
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

  if_test_that_xpath <- "
  //IF[
    not(following-sibling::ELSE)
    and not(parent::expr/preceding-sibling::ELSE)
    and not(ancestor::expr[expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'test_that']]])
    and following-sibling::expr[2]//SYMBOL_FUNCTION_CALL[
      text() = 'test_that'
      and not(parent::expr/OP-DOLLAR)
      and not(ancestor::expr[(FUNCTION or OP-LAMBDA) and ancestor::expr[IF]])
    ]
  ]
    /parent::expr
  "

  is_return_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'return']]"
  if_return_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR)]
    //IF[
      not(following-sibling::ELSE)
      and not(parent::expr/preceding-sibling::ELSE)
      and not(ancestor::expr[
        (
          FUNCTION
          or OP-LAMBDA
          or expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'local']]
        )
        and ancestor::expr[expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'test_that']]]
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
  valid_if_parent <-
    "preceding-sibling::OP-RIGHT-PAREN and parent::expr[IF and not(ELSE) and not(preceding-sibling::ELSE)]"
  if_skip_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR) and {valid_if_parent}]/parent::expr
  | parent::expr[not(expr[1]/OP-DOLLAR)]/parent::expr[{single_stmt_brace} and {valid_if_parent}]/parent::expr
  ")

  skip_if_cond_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR)]/expr[
    preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
      /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'condition']]
  ]
  | parent::expr[not(expr[1]/OP-DOLLAR) and not(SYMBOL_SUB[text() = 'condition'])]/expr[{not_kwarg_cond}][2]
  ")

  extract_arg_expr <- function(call_nodes, arg_name) {
    xml_find_first_(
      call_nodes,
      glue("
        expr[
          preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
            /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = '{arg_name}']]
        ]
        | self::expr[not(SYMBOL_SUB[text() = '{arg_name}'])]/expr[{not_kwarg_cond}][2]
      ")
    )
  }

  is_neg_or_paren_xpath <- "
  boolean(self::expr[
    *[not(self::COMMENT)][1][self::OP-LEFT-PAREN or self::OP-EXCLAMATION]
    and count(expr) = 1
  ])
  "
  is_single_outer_neg_xpath <- "
  boolean(
    *[not(self::COMMENT)][1][self::OP-EXCLAMATION]
    and not(expr[1][*[not(self::COMMENT)][1][self::OP-EXCLAMATION]])
  )
  "

  unwrap_negation_and_parens <- function(nodes, skips_when_true) {
    needs_unwrap <- xml_find_lgl_(nodes, is_neg_or_paren_xpath)
    while (any(needs_unwrap)) {
      idx <- which(needs_unwrap)
      is_bang <- xml_find_lgl_(nodes[idx], "boolean(*[not(self::COMMENT)][1][self::OP-EXCLAMATION])")
      skips_when_true[idx[is_bang]] <- !skips_when_true[idx[is_bang]]
      nodes[idx] <- xml_find_first_(nodes[idx], "expr")
      needs_unwrap <- xml_find_lgl_(nodes, is_neg_or_paren_xpath)
    }
    list(nodes = nodes, skips_when_true = skips_when_true)
  }

  r_version_xpath <- "
  boolean(
    (LT or LE or GT or GE or EQ or NE)
    and expr[expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'getRversion']]]
  )
  "

  require_ns_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'requireNamespace']]"
  pkg_ver_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'packageVersion']]"
  pkg_ver_lt_xpath <- glue("
    boolean(
      count(expr[{pkg_ver_call}]) = 1
      and ((LT and expr[1][{pkg_ver_call}]) or (GT and expr[2][{pkg_ver_call}]))
    )
  ")
  pkg_ver_ge_xpath <- glue("
    boolean(
      count(expr[{pkg_ver_call}]) = 1
      and ((GE and expr[1][{pkg_ver_call}]) or (LE and expr[2][{pkg_ver_call}]))
    )
  ")

  is_min_pkg_version_check <- function(nodes, skips_when_true) {
    ifelse(
      skips_when_true,
      xml_find_lgl_(nodes, pkg_ver_lt_xpath),
      xml_find_lgl_(nodes, pkg_ver_ge_xpath)
    )
  }

  is_compound_pkg_check <- function(nodes, skips_when_true) {
    has_op <- ifelse(
      skips_when_true,
      xml_find_lgl_(nodes, "boolean(OR2)"),
      xml_find_lgl_(nodes, "boolean(AND2)")
    )
    out <- logical(length(nodes))
    if (!any(has_op)) {
      return(out)
    }

    idx <- which(has_op)
    cand <- nodes[idx]
    cand_skips <- skips_when_true[idx]

    lhs <- unwrap_negation_and_parens(xml_find_first_(cand, "expr[1]"), cand_skips)
    rhs <- unwrap_negation_and_parens(xml_find_first_(cand, "expr[2]"), cand_skips)

    lhs_rn <- !lhs$skips_when_true & xml_find_lgl_(lhs$nodes, glue("boolean({require_ns_call})"))
    rhs_rn <- !rhs$skips_when_true & xml_find_lgl_(rhs$nodes, glue("boolean({require_ns_call})"))
    lhs_pv <- is_min_pkg_version_check(lhs$nodes, lhs$skips_when_true)
    rhs_pv <- is_min_pkg_version_check(rhs$nodes, rhs$skips_when_true)

    order_rn_pv <- lhs_rn & rhs_pv
    order_pv_rn <- lhs_pv & rhs_rn
    matched <- which(order_rn_pv | order_pv_rn)
    for (ii in matched) {
      if (order_rn_pv[ii]) {
        rn_node <- lhs$nodes[[ii]]
        pv_node <- rhs$nodes[[ii]]
      } else {
        rn_node <- rhs$nodes[[ii]]
        pv_node <- lhs$nodes[[ii]]
      }
      pv_call <- xml_find_first_(pv_node, glue("expr[{pkg_ver_call}]"))
      rn_arg <- extract_arg_expr(rn_node, "package")
      pv_arg <- extract_arg_expr(pv_call, "pkg")
      rn_kind <- xml_find_chr_(rn_arg, "name(*[1])")
      pv_kind <- xml_find_chr_(pv_arg, "name(*[1])")
      rn_pkg <- get_r_string(rn_arg, "STR_CONST | SYMBOL")
      pv_pkg <- get_r_string(pv_arg, "STR_CONST | SYMBOL")
      out[idx[ii]] <- !is.na(rn_pkg) && !is.na(pv_pkg) && rn_kind == pv_kind && rn_pkg == pv_pkg
    }
    out
  }

  classify_conditions <- function(cond_nodes, caller_label, skips_when_true, is_if_skip = FALSE) {
    unwrapped <- unwrap_negation_and_parens(cond_nodes, skips_when_true)
    inner_nodes <- unwrapped$nodes
    inner_skips <- unwrapped$skips_when_true
    is_outer_negated <- xml_find_lgl_(cond_nodes, is_single_outer_neg_xpath)

    msg <- rep(NA_character_, length(cond_nodes))

    if (is_if_skip) {
      msg <- ifelse(
        is_outer_negated,
        "Use skip_if_not() instead of if (!...) skip().",
        "Use skip_if() instead of if (...) skip()."
      )
    } else {
      msg[is_outer_negated] <- ifelse(
        caller_label[is_outer_negated] == "skip_if()",
        "Use skip_if_not(x) instead of skip_if(!x).",
        "Use skip_if(x) instead of skip_if_not(!x)."
      )
    }

    is_r_ver <- xml_find_lgl_(inner_nodes, r_version_xpath)
    msg[is_r_ver] <- sprintf(
      "Use skip_unless_r() instead of comparing getRversion() in %s.",
      caller_label[is_r_ver]
    )

    is_req_ns <- (!inner_skips & xml_find_lgl_(inner_nodes, glue("boolean({require_ns_call})"))) |
      is_compound_pkg_check(inner_nodes, inner_skips)
    msg[is_req_ns] <- sprintf(
      "Use skip_if_not_installed() instead of checking requireNamespace() in %s.",
      caller_label[is_req_ns]
    )

    is_pkg_ver <- !is_req_ns & is_min_pkg_version_check(inner_nodes, inner_skips)
    msg[is_pkg_ver] <- sprintf(
      "Use skip_if_not_installed() instead of checking packageVersion() in %s.",
      caller_label[is_pkg_ver]
    )

    msg
  }

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content
    test_that_calls <- source_expression$xml_find_function_calls("test_that")
    skip_calls <- source_expression$xml_find_function_calls("skip")
    skip_if_calls <- source_expression$xml_find_function_calls(c("skip_if", "skip_if_not"))

    if_test_that_lints <- list()
    if_return_lints <- list()
    if (length(test_that_calls) > 0L) {
      if_test_that_lints <- xml_nodes_to_lints(
        xml_find_all_(xml, if_test_that_xpath),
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
    }

    if_skip_expr <- xml_find_all_(skip_calls, if_skip_xpath)
    if_skip_lints <- list()
    if (length(if_skip_expr) > 0L) {
      if_skip_lints <- xml_nodes_to_lints(
        if_skip_expr,
        source_expression,
        lint_message = classify_conditions(
          xml_find_first_(if_skip_expr, "expr[1]"),
          rep("if (...) skip()", length(if_skip_expr)),
          skips_when_true = rep(TRUE, length(if_skip_expr)),
          is_if_skip = TRUE
        ),
        type = "warning"
      )
    }

    cond_nodes <- xml_find_all_(skip_if_calls, skip_if_cond_xpath)
    skip_if_lints <- list()
    if (length(cond_nodes) > 0L) {
      call_nodes <- xml_find_first_(cond_nodes, "parent::expr")
      caller_name <- xp_call_name(call_nodes)
      cond_msg <- classify_conditions(
        cond_nodes,
        paste0(caller_name, "()"),
        skips_when_true = caller_name == "skip_if",
        is_if_skip = FALSE
      )
      keep <- !is.na(cond_msg)
      skip_if_lints <- xml_nodes_to_lints(
        call_nodes[keep],
        source_expression,
        lint_message = cond_msg[keep],
        type = "warning"
      )
    }

    c(if_test_that_lints, if_return_lints, if_skip_lints, skip_if_lints)
  })
}
