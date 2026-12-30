#' Block unreachable code and comments following return statements
#'
#' Code after e.g. a [return()] or [stop()]
#'   or in deterministically false conditional loops like `if (FALSE)` can't be reached;
#'   typically this is vestigial code left after refactoring or sandboxing code, which
#'   is fine for exploration, but shouldn't ultimately be checked in. Comments
#'   meant for posterity should be placed *before* the final `return()`.
#'
#' @param allow_comment_regex Character vector of regular expressions which identify
#'   comments to exclude when finding unreachable terminal comments. By default, this
#'   includes the default "skip region" end marker for `{covr}`
#'   (option "covr.exclude_end", or `"# nocov end"` if unset).
#'   The end marker for `{lintr}` (`settings$exclude_end`) is always included.
#'   Note that the regexes should include the initial comment character `#`.
#'
#' @examples
#' # will produce lints
#' code_lines <- "f <- function() {\n  return(1 + 1)\n  2 + 2\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "if (FALSE) {\n 2 + 2\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "while (FALSE) {\n 2 + 2\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "f <- function() {\n  return(1)\n  # end skip\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' # okay
#' code_lines <- "f <- function() {\n  return(1 + 1)\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "if (foo) {\n 2 + 2\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "while (foo) {\n 2 + 2\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter()
#' )
#'
#' code_lines <- "f <- function() {\n  return(1)\n  # end skip\n}"
#' writeLines(code_lines)
#' lint(
#'   text = code_lines,
#'   linters = unreachable_code_linter(allow_comment_regex = "# end skip")
#' )
#'
#' @evalRd rd_tags("unreachable_code_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
unreachable_code_linter <- function(allow_comment_regex = getOption("covr.exclude_end", "# nocov end")) {
  # normal case: expression after terminal call is on the next line
  unreachable_expr_cond_ws <- "
  following-sibling::*[
    parent::expr/OP-LEFT-BRACE
    and not(self::OP-RIGHT-BRACE or self::OP-SEMICOLON or self::ELSE or preceding-sibling::ELSE)
    and (not(self::COMMENT) or @line2 > preceding-sibling::*[not(self::COMMENT)][1]/@line2)
  ][1]"
  # robustness case: expression after terminal call is on the same line (after a semicolon),
  #   wherefore the condition is a bit different due to <exprlist> nodes
  unreachable_expr_cond_sc <- "
  parent::exprlist[OP-SEMICOLON]
    /following-sibling::*[
      not(self::OP-RIGHT-BRACE)
      and (not(self::COMMENT) or @line1 > preceding-sibling::exprlist/expr/@line2)
    ][1]
  "

  xpath_after_terminal_expr <- glue("{unreachable_expr_cond_ws} | {unreachable_expr_cond_sc}")

  # NB: use not(OP-DOLLAR) to prevent matching process$stop(), #1051
  terminal_call_xpath <- "
  self::*[
    not(OP-DOLLAR or OP-AT)
    and SYMBOL_FUNCTION_CALL[text() = 'return' or text() = 'stop']
  ]/parent::expr
  "

  in_control_cond <- "
    preceding-sibling::REPEAT
    or preceding-sibling::FOR
    or preceding-sibling::ELSE
    or ((preceding-sibling::IF or preceding-sibling::WHILE) and preceding-sibling::expr)
  "
  in_fun_cond <- "
    OP-LEFT-BRACE
    and (preceding-sibling::FUNCTION or preceding-sibling::OP-LAMBDA)
    and not(following-sibling::expr[OP-LEFT-BRACE])
  "
  in_control_xpath <- glue("boolean(ancestor::expr[{in_control_cond}])")
  in_control_or_fun_xpath <- glue("boolean(ancestor::expr[{in_control_cond} or ({in_fun_cond})])")

  xpath_terminal_node <- "string(
    (preceding-sibling::exprlist//expr | preceding-sibling::expr)
      /*[
        self::expr/SYMBOL_FUNCTION_CALL[text() = 'return' or text() = 'stop']
        or self::NEXT
        or self::BREAK
      ]
  )"

  xpath_if_while <- "
    (//IF | //WHILE)[following-sibling::expr[1]/NUM_CONST[text() = 'FALSE']]
      /parent::expr
  "

  xpath_else <- "
  //IF[following-sibling::expr[1]/NUM_CONST[text() = 'TRUE']]
    /following-sibling::ELSE/following-sibling::expr[1]
  "

  find_unreachable_after <- function(terminal_exprs, ancestor_xpath) {
    if (length(terminal_exprs) == 0L) {
      return(list())
    }
    nodes <- xml_find_all_(terminal_exprs, xpath_after_terminal_expr)
    if (length(nodes) == 0L) {
      return(list())
    }
    nodes[xml_find_lgl_(nodes, ancestor_xpath)]
  }

  handle_inline_conditions <- function(expr) {
    if (length(expr) == 0L) {
      return(list())
    }
    expr <- lapply(
      expr,
      function(x) {
        if (xml_name_(xml_child_(x)) == "OP-LEFT-BRACE") {
          xml_find_first_(x, "expr")
        } else {
          x
        }
      }
    )
    expr[vapply(expr, xml2::xml_length, integer(1L)) != 0L]
  }

  Linter(linter_level = "expression", function(source_expression) {
    xml <- source_expression$xml_parsed_content

    terminal_calls <- source_expression$xml_find_function_calls(c("return", "stop"))
    if (length(terminal_calls) > 0L) {
      terminal_calls <- xml_find_all_(terminal_calls, terminal_call_xpath)
    }
    after_terminal_call <- find_unreachable_after(terminal_calls, in_control_or_fun_xpath)

    jump_exprs <- xml_find_all_(xml, "//NEXT/parent::expr | //BREAK/parent::expr")
    after_jump <- find_unreachable_after(jump_exprs, in_control_xpath)

    expr_after_terminal_node <- combine_nodesets(after_terminal_call, after_jump)

    if (length(expr_after_terminal_node) > 0L) {
      # run here because 'settings$exclude_end' may not be set correctly at "compile time".
      # also build with '|', not rex::rex(or(.)), the latter which will double-escape the regex.
      allow_comment_regex <- paste(union(allow_comment_regex, settings$exclude_end), collapse = "|")

      is_valid_comment <- xml_name_(expr_after_terminal_node) == "COMMENT" &
        re_matches_logical(xml_text(expr_after_terminal_node), allow_comment_regex)

      expr_after_terminal_node <- expr_after_terminal_node[!is_valid_comment]
      terminal_node <- xml_find_chr_(expr_after_terminal_node, xpath_terminal_node)
      terminal_node <-
        ifelse(terminal_node %in% c("return", "stop"), paste0(terminal_node, "()"), paste0("`", terminal_node, "`"))

      lints_after_terminal_node <- xml_nodes_to_lints(
        expr_after_terminal_node,
        source_expression = source_expression,
        lint_message = sprintf("Remove code and comments coming after %s.", terminal_node),
        type = "warning"
      )
    } else {
      lints_after_terminal_node <- list()
    }

    expr_if_while <- handle_inline_conditions(xml_find_all_(xml, xpath_if_while))

    lints_if_while <- xml_nodes_to_lints(
      expr_if_while,
      source_expression = source_expression,
      lint_message = "Remove code inside a conditional loop with a deterministically false condition.",
      type = "warning"
    )

    expr_else <- handle_inline_conditions(xml_find_all_(xml, xpath_else))

    lints_else <- xml_nodes_to_lints(
      expr_else,
      source_expression = source_expression,
      lint_message = "Remove code inside an else block after a deterministically true condition.",
      type = "warning"
    )

    c(lints_after_terminal_node, lints_if_while, lints_else)
  })
}
