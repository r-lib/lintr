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
#'    - [testthat::skip_unless_r()] instead of checking [getRversion()] /
#'      [`R.version`] or calling `skip_if_not_installed()` on a base R package
#'    - [testthat::skip_if_not_installed()] instead of checking
#'      [requireNamespace()] or [utils::packageVersion()]
#'    - [testthat::skip_on_os()] instead of checking `.Platform$OS.type` or
#'      `Sys.info()[["sysname"]]`
#'    - [testthat::skip_on_cran()], [testthat::skip_on_ci()],
#'      [testthat::skip_on_covr()], and [testthat::skip_on_bioc()] instead of
#'      checking `Sys.getenv("NOT_CRAN")`, `Sys.getenv("CI")`,
#'      `Sys.getenv("R_COVR")`, or `Sys.getenv("IS_BIOC_BUILD_MACHINE")`
#' 6. Prefer `skip_on_ci()` over superseded [testthat::skip_on_travis()] and
#'    [testthat::skip_on_appveyor()].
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
#' lint(
#'   text = 'skip_if(.Platform$OS.type == "windows")',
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
#' lint(
#'   text = 'skip_on_os("windows")',
#'   linters = testthat_skip_linter()
#' )
#'
#' @evalRd rd_tags("testthat_skip_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
# nolint next: cyclocomp_linter. Helpers in factory inflate complexity (gaborcsardi/cyclocomp#30).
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

  skip_if_cond_xpath <- glue("
  parent::expr[not(expr[1]/OP-DOLLAR)]/expr[
    preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'condition']]
  ]
  | parent::expr[not(expr[1]/OP-DOLLAR) and not(SYMBOL_SUB[text() = 'condition'])]
      /expr[{not_kwarg_cond} and {no_empty_pos_before}][2]
  ")

  paren_xpath <- "boolean(*[not(self::COMMENT)][1][self::OP-LEFT-PAREN])"
  single_outer_neg_xpath <- "
    boolean(
      *[not(self::COMMENT)][1][self::OP-EXCLAMATION]
      and not(expr[1][*[not(self::COMMENT)][1][self::OP-EXCLAMATION]])
    )
  "

  no_nested_fun <- "not(.//FUNCTION or .//OP-LAMBDA)"
  get_r_ver <- glue(
    "{no_nested_fun} and .//SYMBOL_FUNCTION_CALL[text() = 'getRversion' and not(parent::expr/OP-DOLLAR)]"
  )
  grepl_x_cond <- glue("
    preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'x']]
    or (
      not(parent::expr/SYMBOL_SUB[text() = 'x'])
      and {not_kwarg_cond}
      and {no_empty_pos_before}
      and count(preceding-sibling::expr[{not_kwarg_cond}]) = 2 - count(parent::expr/SYMBOL_SUB[text() = 'pattern'])
    )
  ")
  r_version_xpath <- glue("
    boolean(
      ((LT or LE or GT or GE or EQ or NE) and expr[{get_r_ver}])
      or (
        expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'grepl']]
        and expr[({grepl_x_cond}) and {get_r_ver}]
      )
    )
  ")
  r_version_obj <- "
    (not(OP-DOLLAR) and SYMBOL[text() = 'R.version'])
    or expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'R.Version']]
  "
  r_version_key_xpath <- glue("
    self::expr[LT or LE or GT or GE or EQ or NE]/expr[{no_nested_fun}]/descendant-or-self::expr[
      OP-DOLLAR and expr[1][{r_version_obj}]
    ]/*[self::SYMBOL or self::STR_CONST]
    | self::expr[LT or LE or GT or GE or EQ or NE]/expr[{no_nested_fun}]/descendant-or-self::expr[
      (LBB or OP-LEFT-BRACKET) and expr[1][{r_version_obj}]
    ]/expr[2]/STR_CONST
  ")

  # Base R packages track R's version; omit "tcltk" since it can be absent on headless builds
  base_r_pkgs <- setdiff(standard_package_names()$base, "tcltk")
  pkg_arg_xpath <- glue("
    expr[preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'pkg']]]/STR_CONST
    | self::expr[not(SYMBOL_SUB[text() = 'pkg'])]/expr[{not_kwarg_cond} and {no_empty_pos_before}][2]/STR_CONST
  ")

  req_ns_call <- "
    expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'requireNamespace']]
    and not(SYMBOL_SUB[text() = 'lib.loc'])
  "
  pkg_ver_call <- "
    expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'packageVersion']]
    and not(SYMBOL_SUB[text() = 'lib.loc'])
  "
  pkg_ver_pkg_xpath <- glue("
    expr[{pkg_ver_call}]/expr[preceding-sibling::*[not(self::COMMENT)][2][self::SYMBOL_SUB[text() = 'pkg']]]/STR_CONST
    | expr[{pkg_ver_call} and not(SYMBOL_SUB[text() = 'pkg'])]
        /expr[{not_kwarg_cond} and {no_empty_pos_before}][2]/STR_CONST
  ")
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

  platform_os <- "OP-DOLLAR and expr[1][not(OP-DOLLAR) and SYMBOL[text() = '.Platform']] and SYMBOL[text() = 'OS.type']"
  is_platform_xpath <- glue("boolean(expr[{platform_os}])")
  sys_info_sub <- "
    (LBB or OP-LEFT-BRACKET)
    and expr[1][expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'Sys.info']]]
    and expr[2][STR_CONST]
  "
  sys_info <- glue("
    ({sys_info_sub})
    or (
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'tolower']]
      and count(expr) = 2
      and expr[2][{sys_info_sub}]
    )
  ")
  str_or_c <- "
    STR_CONST
    or (
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'c']]
      and count(expr) >= 2
      and not(EQ_SUB)
      and not(expr[position() > 1 and not(STR_CONST)])
    )
  "
  os_lhs <- glue("({platform_os}) or ({sys_info})")
  os_skip_true_xpath <- glue(
    "boolean(((EQ or SPECIAL[text() = '%in%']) and expr[1][{os_lhs}] and expr[2][{str_or_c}])",
    " or (EQ and expr[2][{os_lhs}] and expr[1][{str_or_c}]))"
  )
  os_skip_false_xpath <- glue(
    "boolean(NE and ((expr[1][{os_lhs}] and expr[2][{str_or_c}]) or (expr[2][{os_lhs}] and expr[1][{str_or_c}])))"
  )
  os_val_xpath <- glue("expr[{str_or_c}]/descendant-or-self::expr/STR_CONST")
  supported_sysnames <- c("windows", "darwin", "linux", "sunos", "emscripten")

  env_helper_map <- c(
    NOT_CRAN = "skip_on_cran()",
    CI = "skip_on_ci()",
    R_COVR = "skip_on_covr()",
    IS_BIOC_BUILD_MACHINE = "skip_on_bioc()"
  )
  sys_getenv_cond <- "expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'Sys.getenv']]"
  env_str_cond <- glue("
    ({sys_getenv_cond})
    or (
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'tolower' or text() = 'toupper']]
      and count(expr) = 2
      and expr[2][{sys_getenv_cond}]
    )
  ")
  getenv_x_xpath <- glue("
    expr[
      preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
        /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'x']]
    ]/STR_CONST
    | self::expr[not(SYMBOL_SUB[text() = 'x'])]/expr[{not_kwarg_cond}][2]/STR_CONST
  ")
  truthy_lits <- c("true", "1")
  falsy_lits <- c("", "false", "0")

  is_true_xpath <- "
    boolean(
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'isTRUE']]
      and count(expr) = 2
    )
  "
  is_false_xpath <- "
    boolean(
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'isFALSE']]
      and count(expr) = 2
    )
  "
  nzchar_or_as_lgl_xpath <- glue("
    boolean(
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'nzchar' or text() = 'as.logical']]
      and count(expr) = 2
      and expr[2][{sys_getenv_cond}]
    )
  ")
  identical_env_xpath <- "
    boolean(
      expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[text() = 'identical']]
      and count(expr) = 3
      and not(EQ_SUB)
    )
  "

  match_env_var <- function(node, skips_when_true) {
    if (xml_find_lgl_(node, single_outer_neg_xpath)) {
      node <- xml_find_first_(node, "expr")
      skips_when_true <- !skips_when_true
    }
    if (xml_find_lgl_(node, is_true_xpath)) {
      node <- xml_find_first_(node, "expr[2]")
    } else if (xml_find_lgl_(node, is_false_xpath)) {
      node <- xml_find_first_(node, "expr[2]")
      skips_when_true <- !skips_when_true
    }

    getenv_node <- NULL
    tests_truthy <- NA
    if (xml_find_lgl_(node, nzchar_or_as_lgl_xpath)) {
      getenv_node <- xml_find_first_(node, "expr[2]")
      tests_truthy <- TRUE
    } else if (xml_find_lgl_(node, "boolean(EQ or NE)")) {
      is_eq <- xml_find_lgl_(node, "boolean(EQ)")
      lhs <- xml_find_first_(node, "expr[1]")
      rhs <- xml_find_first_(node, "expr[2]")
      if (xml_find_lgl_(lhs, glue("boolean({env_str_cond})")) && xml_find_lgl_(rhs, "boolean(STR_CONST)")) {
        env_side <- lhs
        lit_side <- rhs
      } else if (xml_find_lgl_(rhs, glue("boolean({env_str_cond})")) && xml_find_lgl_(lhs, "boolean(STR_CONST)")) {
        env_side <- rhs
        lit_side <- lhs
      } else {
        return(NA_character_)
      }
      lit_val <- tolower(get_r_string(lit_side, "STR_CONST"))
      if (lit_val %in% truthy_lits) {
        tests_truthy <- is_eq
      } else if (lit_val %in% falsy_lits) {
        tests_truthy <- !is_eq
      } else {
        return(NA_character_)
      }
      getenv_node <- xml_find_first_(env_side, glue("descendant-or-self::expr[{sys_getenv_cond}]"))
    } else if (xml_find_lgl_(node, identical_env_xpath)) {
      arg1 <- xml_find_first_(node, "expr[2]")
      arg2 <- xml_find_first_(node, "expr[3]")
      if (xml_find_lgl_(arg1, glue("boolean({env_str_cond})")) && xml_find_lgl_(arg2, "boolean(STR_CONST)")) {
        env_side <- arg1
        lit_side <- arg2
      } else if (xml_find_lgl_(arg2, glue("boolean({env_str_cond})")) && xml_find_lgl_(arg1, "boolean(STR_CONST)")) {
        env_side <- arg2
        lit_side <- arg1
      } else {
        return(NA_character_)
      }
      lit_val <- tolower(get_r_string(lit_side, "STR_CONST"))
      if (lit_val %in% truthy_lits) {
        tests_truthy <- TRUE
      } else if (lit_val %in% falsy_lits) {
        tests_truthy <- FALSE
      } else {
        return(NA_character_)
      }
      getenv_node <- xml_find_first_(env_side, glue("descendant-or-self::expr[{sys_getenv_cond}]"))
    } else {
      return(NA_character_)
    }

    env_var <- get_r_string(getenv_node, getenv_x_xpath)
    if (is.na(env_var) || !env_var %in% names(env_helper_map)) {
      return(NA_character_)
    }
    expected_truthy <- env_var != "NOT_CRAN"
    if ((skips_when_true == tests_truthy) != expected_truthy) {
      return(NA_character_)
    }
    env_var
  }

  unwrap_parens <- function(nodes) {
    is_paren <- xml_find_lgl_(nodes, paren_xpath)
    while (any(is_paren)) {
      nodes[is_paren] <- xml_find_first_(nodes[is_paren], "expr")
      is_paren <- xml_find_lgl_(nodes, paren_xpath)
    }
    nodes
  }

  skip_cond_message <- function(cond_nodes, skips_when_true, is_if_skip = FALSE) {
    n <- length(cond_nodes)
    if (n == 0L) {
      return(character())
    }
    skips_when_true <- rep_len(skips_when_true, n)
    cond_nodes <- unwrap_parens(cond_nodes)
    is_neg <- xml_find_lgl_(cond_nodes, single_outer_neg_xpath)
    if (is_if_skip) {
      msg <- ifelse(
        is_neg,
        "Use skip_if_not() instead of if (!...) skip().",
        "Use skip_if() instead of if (...) skip()."
      )
    } else {
      msg <- rep(NA_character_, n)
      msg[is_neg] <- ifelse(
        skips_when_true[is_neg],
        "Use skip_if_not(x) instead of skip_if(!x).",
        "Use skip_if(x) instead of skip_if_not(!x)."
      )
    }
    cond_nodes[is_neg] <- unwrap_parens(xml_find_first_(cond_nodes[is_neg], "expr"))
    skips_when_true[is_neg] <- !skips_when_true[is_neg]

    is_r_ver <- xml_find_lgl_(cond_nodes, r_version_xpath) |
      get_r_string(cond_nodes, r_version_key_xpath) %in% c("major", "minor")
    is_pkg <- (skips_when_true & xml_find_lgl_(cond_nodes, pkg_skip_true_xpath)) |
      (!skips_when_true & xml_find_lgl_(cond_nodes, pkg_skip_false_xpath))
    is_base_pkg_ver <- is_pkg & get_r_string(cond_nodes, pkg_ver_pkg_xpath) %in% base_r_pkgs

    msg[is_pkg] <-
      "Use skip_if_not_installed() instead of checking package availability or version."
    msg[is_r_ver | is_base_pkg_ver] <-
      "Use skip_unless_r() instead of checking the R version."
    is_os_cand <- (skips_when_true & xml_find_lgl_(cond_nodes, os_skip_true_xpath)) |
      (!skips_when_true & xml_find_lgl_(cond_nodes, os_skip_false_xpath))
    if (any(is_os_cand)) {
      os_nodes <- cond_nodes[is_os_cand]
      is_platform <- xml_find_lgl_(os_nodes, is_platform_xpath)
      sys_key <- get_r_string(os_nodes, "expr/descendant-or-self::expr[LBB or OP-LEFT-BRACKET]/expr[2]/STR_CONST")
      vals_ok <- vapply(
        seq_along(os_nodes),
        function(ii) {
          vals <- tolower(get_r_string(xml_find_all_(os_nodes[[ii]], os_val_xpath)))
          all(vals %in% if (is_platform[ii]) "windows" else supported_sysnames)
        },
        logical(1L)
      )
      matched <- vals_ok & (is_platform | sys_key == "sysname")
      msg[which(is_os_cand)[matched]] <- "Use skip_on_os() instead of checking the operating system."
    }
    has_sys_getenv <- xml_find_lgl_(cond_nodes, "boolean(.//SYMBOL_FUNCTION_CALL[text() = 'Sys.getenv'])")
    for (ii in which(has_sys_getenv)) {
      env_var <- match_env_var(cond_nodes[[ii]], skips_when_true[ii])
      if (!is.na(env_var)) {
        msg[ii] <- sprintf(
          "Use %s instead of checking Sys.getenv('%s').",
          env_helper_map[[env_var]],
          env_var
        )
      }
    }
    msg
  }

  if_skip_message <- function(xml) {
    skip_cond_message(xml_find_first_(xml, "expr[1]"), skips_when_true = TRUE, is_if_skip = TRUE)
  }

  Linter(linter_level = "expression", function(source_expression) {
    test_that_calls <- source_expression$xml_find_function_calls("test_that")
    skip_calls <- source_expression$xml_find_function_calls("skip")
    skip_if_calls <- source_expression$xml_find_function_calls(c("skip_if", "skip_if_not"))
    skip_installed_calls <- source_expression$xml_find_function_calls("skip_if_not_installed")
    superseded_calls <- source_expression$xml_find_function_calls(c("skip_on_travis", "skip_on_appveyor"))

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

    if_skip_lints <- xml_nodes_to_lints(
      xml_find_all_(skip_calls, if_skip_xpath),
      source_expression,
      lint_message = if_skip_message,
      type = "warning"
    )

    skip_if_cond <- xml_find_all_(skip_if_calls, skip_if_cond_xpath)
    skip_if_expr <- xml_find_first_(skip_if_cond, "parent::expr")
    skip_if_msg <- skip_cond_message(skip_if_cond, skips_when_true = xp_call_name(skip_if_expr) == "skip_if")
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
    skip_installed_pkg <- get_r_string(skip_installed_expr, pkg_arg_xpath)
    base_pkg_lints <- xml_nodes_to_lints(
      skip_installed_expr[skip_installed_pkg %in% base_r_pkgs],
      source_expression,
      lint_message = "Use skip_unless_r() instead of skip_if_not_installed() on a base R package.",
      type = "warning"
    )

    superseded_expr <- xml_find_all_(superseded_calls, "parent::expr[not(expr[1]/OP-DOLLAR)]")
    superseded_lints <- xml_nodes_to_lints(
      superseded_expr,
      source_expression,
      lint_message = sprintf("Use skip_on_ci() instead of superseded %s().", xp_call_name(superseded_expr)),
      type = "warning"
    )

    c(if_test_that_lints, if_return_lints, if_skip_lints, skip_if_lints, base_pkg_lints, superseded_lints)
  })
}
