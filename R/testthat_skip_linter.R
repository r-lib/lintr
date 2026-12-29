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
#'    - [testthat::skip_unless_r()] instead of comparing [getRversion()] /
#'      [R.version] or calling `skip_if_not_installed()` on a base R package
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
    preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'condition']]
  ]
  | parent::expr[not(expr[1]/OP-DOLLAR) and not(SYMBOL_SUB[text() = 'condition'])]/expr[{not_kwarg_cond}][2]
  ")

  single_outer_neg_xpath <- "
    boolean(
      *[not(self::COMMENT)][1][self::OP-EXCLAMATION]
      and not(expr[1][*[not(self::COMMENT)][1][self::OP-EXCLAMATION]])
    )
  "

  get_r_ver <- ".//SYMBOL_FUNCTION_CALL[text() = 'getRversion' and not(parent::expr/OP-DOLLAR)]"
  r_version_xpath <- glue("
    boolean(
      ((LT or LE or GT or GE or EQ or NE) and expr[{get_r_ver}])
      or (expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'grepl']] and expr[{get_r_ver}])
    )
  ")
  r_version_obj <-
    "SYMBOL[text() = 'R.version'] or expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'R.Version']]"
  r_version_key_xpath <- glue("
    self::expr[LT or LE or GT or GE or EQ or NE]/expr/descendant-or-self::expr[
      OP-DOLLAR and expr[1][{r_version_obj}]
    ]/*[self::SYMBOL or self::STR_CONST]
    | self::expr[LT or LE or GT or GE or EQ or NE]/expr/descendant-or-self::expr[
      (LBB or OP-LEFT-BRACKET) and expr[1][{r_version_obj}]
    ]/expr[2]/STR_CONST
  ")

  # Base R packages track R's version; omit "tcltk" since it can be absent on headless builds
  base_r_pkgs <- setdiff(standard_package_names()$base, "tcltk")
  skip_installed_pkg_xpath <- glue("
    expr[preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'pkg']]]/STR_CONST
    | self::expr[not(SYMBOL_SUB[text() = 'pkg'])]/expr[{not_kwarg_cond}][2]/STR_CONST
  ")

  req_ns_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'requireNamespace']]"
  pkg_ver_call <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'packageVersion']]"
  pkg_ver_lt <- glue(
    "count(expr[{pkg_ver_call}]) = 1 and ((LT and expr[1][{pkg_ver_call}]) or (GT and expr[2][{pkg_ver_call}]))"
  )
  pkg_ver_ge <- glue(
    "count(expr[{pkg_ver_call}]) = 1 and ((GE and expr[1][{pkg_ver_call}]) or (LE and expr[2][{pkg_ver_call}]))"
  )

  pkg_skip_true_xpath <- glue("
    boolean(
      ({pkg_ver_lt})
      or (OR2 and expr[OP-EXCLAMATION and expr[1][{req_ns_call}]] and expr[{pkg_ver_lt}])
    )
  ")
  pkg_skip_false_xpath <- glue("
    boolean(
      ({req_ns_call})
      or ({pkg_ver_ge})
      or (AND2 and expr[{req_ns_call}] and expr[{pkg_ver_ge}])
    )
  ")

  skip_cond_message <- function(cond_nodes, skips_when_true, default_msg) {
    if (length(cond_nodes) == 0L) {
      return(character())
    }
    msg <- default_msg
    skips_when_true <- rep_len(skips_when_true, length(cond_nodes))
    is_neg <- xml_find_lgl_(cond_nodes, single_outer_neg_xpath)
    cond_nodes[is_neg] <- xml_find_first_(cond_nodes[is_neg], "expr")
    skips_when_true[is_neg] <- !skips_when_true[is_neg]

    is_r_ver <- xml_find_lgl_(cond_nodes, r_version_xpath) |
      get_r_string(cond_nodes, r_version_key_xpath) %in% c("major", "minor")
    msg[is_r_ver] <- "Use skip_unless_r() instead of comparing the R version."
    is_pkg <- (skips_when_true & xml_find_lgl_(cond_nodes, pkg_skip_true_xpath)) |
      (!skips_when_true & xml_find_lgl_(cond_nodes, pkg_skip_false_xpath))
    msg[is_pkg] <-
      "Use skip_if_not_installed() instead of checking package availability or version."
    msg
  }

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content
    test_that_calls <- source_expression$xml_find_function_calls("test_that")
    skip_calls <- source_expression$xml_find_function_calls("skip")
    skip_if_calls <- source_expression$xml_find_function_calls(c("skip_if", "skip_if_not"))
    skip_installed_calls <- source_expression$xml_find_function_calls("skip_if_not_installed")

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
    if_skip_cond <- xml_find_first_(if_skip_expr, "expr[1]")
    if_skip_default <- ifelse(
      xml_find_lgl_(if_skip_cond, single_outer_neg_xpath),
      "Use skip_if_not() instead of if (!...) skip().",
      "Use skip_if() instead of if (...) skip()."
    )
    if_skip_lints <- xml_nodes_to_lints(
      if_skip_expr,
      source_expression,
      lint_message = skip_cond_message(if_skip_cond, skips_when_true = TRUE, if_skip_default),
      type = "warning"
    )

    skip_if_cond <- xml_find_all_(skip_if_calls, skip_if_cond_xpath)
    skip_if_expr <- xml_find_first_(skip_if_cond, "parent::expr")
    is_skip_if <- xp_call_name(skip_if_expr) == "skip_if"
    skip_if_default <- rep(NA_character_, length(skip_if_cond))
    is_neg <- xml_find_lgl_(skip_if_cond, single_outer_neg_xpath)
    skip_if_default[is_neg] <- ifelse(
      is_skip_if[is_neg],
      "Use skip_if_not(x) instead of skip_if(!x).",
      "Use skip_if(x) instead of skip_if_not(!x)."
    )
    skip_if_msg <- skip_cond_message(skip_if_cond, is_skip_if, skip_if_default)
    keep <- !is.na(skip_if_msg)
    skip_if_lints <- xml_nodes_to_lints(
      skip_if_expr[keep],
      source_expression,
      lint_message = skip_if_msg[keep],
      type = "warning"
    )

    skip_installed_expr <- xml_find_all_(
      skip_installed_calls,
      "parent::expr[not(expr[1]/OP-DOLLAR) and count(expr) >= 3 and not(expr[NULL_CONST])]"
    )
    skip_installed_pkg <- get_r_string(skip_installed_expr, skip_installed_pkg_xpath)
    base_pkg_lints <- xml_nodes_to_lints(
      skip_installed_expr[skip_installed_pkg %in% base_r_pkgs],
      source_expression,
      lint_message = "Use skip_unless_r() instead of skip_if_not_installed() on a base R package.",
      type = "warning"
    )

    c(if_test_that_lints, if_return_lints, if_skip_lints, skip_if_lints, base_pkg_lints)
  })
}
