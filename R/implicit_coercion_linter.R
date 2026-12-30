#' Avoid implicit coercion to logical in `if ()` and `while ()` conditions
#'
#' Relying on implicit numeric-to-logical coercion in conditional expressions
#'   such as `if (length(x))` or `if (!nchar(s))` can be harder to read and error-prone
#'   (for instance, negative numbers like `-1L` from [regexpr()] coerce to `TRUE`,
#'   and `if (grep(...))` errors on a `0`-length output where [grepl()] returns `FALSE`).
#'   Prefer explicit logical comparisons (`length(x) > 0L`, `length(x) == 0L`) or
#'   dedicated functions returning logical values directly ([grepl()], [any()],
#'   `x %in% table`).
#'
#' @param coercers Character vector of additional function names returning
#'   numeric or integer values whose direct use in `if ()` or `while ()`
#'   conditions should be linted. Defaults to
#'   `c("anyDuplicated", "bitwAnd", "bitwOr", "bitwXor")`, which return
#'   integers, but are commonly used directly as boolean predicates (e.g.,
#'   checking for duplicates or bitwise flags).
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "if (length(x)) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = 'if (grep("a", x)) TRUE',
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (1L) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (x %% 2L) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (anyDuplicated(x)) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "if (length(x) > 0L) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = 'if (grepl("a", x)) TRUE',
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (TRUE) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (x %% 2L != 0L) TRUE",
#'   linters = implicit_coercion_linter()
#' )
#'
#' lint(
#'   text = "if (anyDuplicated(x)) TRUE",
#'   linters = implicit_coercion_linter(coercers = character())
#' )
#'
#' @evalRd rd_tags("implicit_coercion_linter")
#' @seealso
#' - [linters] for a complete list of linters available in lintr.
#' - [nzchar_linter()]
#' - [redundant_equals_linter()]
#' - [implicit_integer_linter()]
#' - <https://style.tidyverse.org/syntax.html#if-statements>
#' @export
implicit_coercion_linter <- function(coercers = c("anyDuplicated", "bitwAnd", "bitwOr", "bitwXor")) {
  if (!is.character(coercers)) {
    cli_abort("{.arg coercers} must be a character vector.")
  }

  base_coercers <- c(
    "length", "lengths", "nrow", "ncol", "NROW", "NCOL", "dim",
    "nchar",
    "sum", "prod",
    "bitwNot", "bitwShiftL", "bitwShiftR",
    "match", "grep", "regexpr", "gregexpr",
    "diff"
  )
  all_coercers <- union(base_coercers, coercers)
  non_neg_funs <- c("length", "lengths", "nrow", "ncol", "NROW", "NCOL", "dim", "nchar", "anyDuplicated")

  coercer_table <- xp_text_in_table(all_coercers)
  # NB: not(OP-DOLLAR) avoids flagging method calls like obj$length() or foo()$length()
  call_cond <- glue("expr[1][not(OP-DOLLAR) and SYMBOL_FUNCTION_CALL[{coercer_table}]]")

  is_cond_root <- "preceding-sibling::*[self::IF or self::WHILE] and not(preceding-sibling::expr)"
  is_bool_wrapper <- "*[not(self::COMMENT)][1][self::OP-LEFT-PAREN or self::OP-EXCLAMATION] or AND or OR or AND2 or OR2"
  # Bound upward traversal at the outermost contiguous boolean wrapper so nested if/while
  #   inside an outer if/while condition still resolves to its own condition root.
  in_bool_context <- glue("
    ancestor-or-self::expr[not(parent::expr[{is_bool_wrapper}])][1][{is_cond_root}]
  ")

  num_const_cond <- "NUM_CONST[not(text() = 'TRUE' or text() = 'FALSE' or starts-with(text(), 'NA'))]"
  unary_num_const_cond <- glue("
    *[not(self::COMMENT)][1][self::OP-MINUS or self::OP-PLUS]
    and count(expr) = 1
    and expr[{num_const_cond}]
  ")
  literal_cond <- glue("{num_const_cond} or STR_CONST or ({unary_num_const_cond})")

  arith_ops <- xp_text_in_table(c("%%", "%/%", "%*%", "%o%", "%x%"))
  arith_cond <- glue("
    (
      OP-PLUS
      or OP-MINUS
      or OP-STAR
      or OP-SLASH
      or OP-CARET
      or OP-COLON
      or SPECIAL[{arith_ops}]
    )
    and not({unary_num_const_cond})
  ")

  xpath <- glue("
  (//IF | //WHILE)/following-sibling::expr[1]
    /descendant-or-self::expr[
      (({call_cond}) or ({literal_cond}) or ({arith_cond}))
      and ({in_bool_context})
    ]
  ")

  non_neg_wrapper <- "not(*[not(self::COMMENT)][1][self::OP-LEFT-PAREN or self::OP-EXCLAMATION])"
  bang_count_xpath <- glue("
    count(ancestor::expr[OP-EXCLAMATION])
    - count(ancestor::expr[{non_neg_wrapper}][1]/ancestor-or-self::expr[OP-EXCLAMATION])
  ")
  literal_xpath <- glue("boolean({literal_cond})")
  arith_xpath <- glue("boolean({arith_cond})")

  get_lint_message <- function(bad_expr, is_call, is_literal, is_arith, is_negated) {
    msg <- character(length(bad_expr))
    arithmetic_fmt <- "Use explicit %s instead of relying on implicit coercion of %s in conditional expressions."
    msg[is_literal] <- sprintf(arithmetic_fmt, "TRUE or FALSE", "literals")
    msg[is_arith] <- sprintf(arithmetic_fmt, "comparison", "arithmetic expressions")

    if (!any(is_call)) {
      return(msg)
    }

    call_nodes <- bad_expr[is_call]
    fn_name <- get_r_string(call_nodes, "expr[1]/SYMBOL_FUNCTION_CALL")
    exclamation <- ifelse(is_negated, "!", "")
    comparator <- ifelse(fn_name %in% non_neg_funs, "> 0L", "!= 0L")
    comparator[is_negated] <- "== 0L"

    call_msg <- sprintf(
      # nolint next: line_length_linter.
      "Use explicit comparison (e.g., %s(...) %s) instead of relying on implicit coercion in conditional expressions.",
      fn_name, comparator
    )
    is_grep <- fn_name %in% c("grep", "regexpr", "gregexpr")
    call_msg[is_grep] <- sprintf(
      "Use %1$sgrepl() instead of relying on implicit coercion of %1$s%2$s() in conditional expressions.",
      exclamation[is_grep], fn_name[is_grep]
    )
    msg[is_call] <- call_msg

    msg
  }

  Linter(linter_level = "file", function(source_expression) {
    xml <- source_expression$full_xml_parsed_content
    bad_expr <- xml_find_all_(xml, xpath)
    if (length(bad_expr) == 0L) {
      return(list())
    }

    is_literal <- xml_find_lgl_(bad_expr, literal_xpath)
    is_arith <- xml_find_lgl_(bad_expr, arith_xpath)
    is_call <- !is_literal & !is_arith

    target_nodes <- bad_expr
    is_negated <- logical()
    if (any(is_call)) {
      call_idx <- which(is_call)
      call_nodes <- bad_expr[call_idx]
      bang_counts <- as.integer(xml_find_num_(call_nodes, bang_count_xpath))
      is_negated <- bang_counts %% 2L == 1L
      for (k in unique(bang_counts[bang_counts > 0L])) {
        lifted_idx <- which(bang_counts == k)
        target_nodes[call_idx[lifted_idx]] <- xml_find_first_(
          call_nodes[lifted_idx],
          sprintf("ancestor::expr[OP-EXCLAMATION][%d]", k)
        )
      }
    }

    lint_message <- get_lint_message(bad_expr, is_call, is_literal, is_arith, is_negated)
    xml_nodes_to_lints(target_nodes, source_expression, lint_message = lint_message, type = "warning")
  })
}
