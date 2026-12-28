#' `T` and `F` symbol linter
#'
#' Although they can be synonyms, avoid the symbols `T` and `F`, and use `TRUE` and `FALSE`, respectively, instead.
#' `T` and `F` are not reserved keywords and can be assigned to any other values.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = "x <- T; y <- F",
#'   linters = T_and_F_symbol_linter()
#' )
#'
#' lint(
#'   text = "T = 1.2; F = 2.4",
#'   linters = T_and_F_symbol_linter()
#' )
#'
#' # okay
#' lint(
#'   text = "x <- c(TRUE, FALSE)",
#'   linters = T_and_F_symbol_linter()
#' )
#'
#' lint(
#'   text = "t = 1.2; f = 2.4",
#'   linters = T_and_F_symbol_linter()
#' )
#'
#' @evalRd rd_tags("T_and_F_symbol_linter")
#' @seealso
#' - [linters] for a complete list of linters available in lintr.
#' - <https://style.tidyverse.org/syntax.html#logical-vectors>
#' @export
T_and_F_symbol_linter <- function() { # nolint: object_name.
  quote_funs <- c("quote", "bquote", "expression")
  quote_call_cond <- glue(
    "expr[1][not(OP-DOLLAR or OP-AT)]/SYMBOL_FUNCTION_CALL[{xp_text_in_table(quote_funs)}]"
  )
  # Exempted T/F must be an unnamed arg of a plain call (not .()/..() unquoting, method call, or nested quote call)
  inner_call_cond <- glue(
    "expr[1][not(OP-DOLLAR or OP-AT)]/SYMBOL_FUNCTION_CALL[not({xp_text_in_table(c('.', '..', quote_funs))})]"
  )
  # Stop upward traversal at code/scope boundaries or bquote() unquoting;
  # single-expression braces (e.g. expression(x^{italic(T)})) remain allowed for plotmath grouping.
  stop_cond <- glue("
    FUNCTION
    or OP-LAMBDA
    or LEFT_ASSIGN
    or RIGHT_ASSIGN
    or EQ_ASSIGN
    or (OP-LEFT-BRACE and count(*) - count(COMMENT) - count(OP-SEMICOLON) > 3)
    or expr[1][OP-DOLLAR or OP-AT]
    or expr[1]/SYMBOL_FUNCTION_CALL[text() = '.' or text() = '..']
    or {quote_call_cond}
  ")
  # For bquote(expr, where = ..., splice = ...), only the `expr` argument is quoted; `where` and `splice` are evaluated.
  quoted_arg_cond <- glue("
    parent::expr[{quote_call_cond}]
    and (
      parent::expr/expr[1]/SYMBOL_FUNCTION_CALL[text() != 'bquote']
      or preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
        /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'expr']]
      or (
        not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])
        and not(parent::expr/SYMBOL_SUB[text() = 'expr'])
        and not(preceding-sibling::expr[
          position() < last()
          and not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])
        ])
      )
    )
  ")
  symbol_xpath <- glue("//SYMBOL[
    (text() = 'T' or text() = 'F')
    and not(parent::expr[OP-DOLLAR or OP-AT or following-sibling::OP-LEFT-BRACKET or following-sibling::LBB])
    and (
      not(
        ancestor::expr[OP-TILDE]
        or parent::expr
          /parent::expr[{inner_call_cond}]
          /ancestor-or-self::expr[parent::*[{stop_cond}]][1][{quoted_arg_cond}]
      )
      or parent::expr/preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
    )
  ]")
  assignment_xpath <-
    "parent::expr[following-sibling::LEFT_ASSIGN or preceding-sibling::RIGHT_ASSIGN or following-sibling::EQ_ASSIGN]"

  usage_xpath <- glue("{symbol_xpath}[not({assignment_xpath})]")
  assignment_xpath <- glue("{symbol_xpath}[{assignment_xpath}]")

  replacement_map <- c(T = "TRUE", F = "FALSE")

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content

    bad_usage <- xml_find_all_(xml, usage_xpath)
    bad_assignment <- xml_find_all_(xml, assignment_xpath)

    make_lints <- function(expr, fmt) {
      symbol <- xml_text(expr)
      lint_message <- sprintf(fmt, replacement_map[symbol], symbol)
      xml_nodes_to_lints(
        xml = expr,
        source_expression = source_expression,
        lint_message = lint_message,
        type = "style",
        column_number_xpath = "number(./@col2 + 1)", # mark at end
        range_end_xpath = "number(./@col2 + 1)" # end after T/F for easy fixing
      )
    }

    c(
      make_lints(bad_usage, "Use %s instead of the symbol %s."),
      make_lints(bad_assignment, "Don't use %2$s as a variable name, as it can break code relying on %2$s being %1$s.")
    )
  })
}
