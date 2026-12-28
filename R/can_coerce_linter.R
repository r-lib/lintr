#' Require usage of `methods::canCoerce(x, cl)` over `try(as(x, cl))`
#'
#' [methods::canCoerce()] returns `TRUE` or `FALSE` indicating whether a
#'   coercion method exists to convert an object to a given S4 class. Wrapping
#'   [methods::as()] in [base::try()] or [base::tryCatch()] to test whether an
#'   object can be coerced is slower and less expressive. Note that
#'   `canCoerce()` checks whether a coercion method is defined, not whether the
#'   coercion will succeed at runtime for a particular value.
#'
#' @examples
#' # will produce lints
#' lint(
#'   text = 'try(as(x, "MyClass"))',
#'   linters = can_coerce_linter()
#' )
#'
#' lint(
#'   text = 'tryCatch(as(x, "MyClass"), error = function(e) NULL)',
#'   linters = can_coerce_linter()
#' )
#'
#' # okay
#' lint(
#'   text = 'canCoerce(x, "MyClass")',
#'   linters = can_coerce_linter()
#' )
#'
#' lint(
#'   text = 'if (canCoerce(x, "MyClass")) as(x, "MyClass")',
#'   linters = can_coerce_linter()
#' )
#'
#' @evalRd rd_tags("can_coerce_linter")
#' @seealso [linters] for a complete list of linters available in lintr.
#' @export
can_coerce_linter <- function() {
  not_kwarg_cond <- "not(preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB])"
  error_handlers <- xp_text_in_table(c("error", "simpleError", "condition"))
  forward_pipes <- xp_text_in_table(setdiff(magrittr_pipes, "%$%"))

  as_call_head <- "
    expr[1][
      not(OP-DOLLAR or OP-AT)
      and not(SYMBOL_PACKAGE[text() != 'methods'])
      and SYMBOL_FUNCTION_CALL[text() = 'as' or text() = '`as`']
    ]
  "
  no_strict_or_ext <- "not(SYMBOL_SUB[text() = 'strict' or text() = 'ext'])"

  is_as_call <- glue("
    (
      {as_call_head}
      and count(expr) = 3
      and {no_strict_or_ext}
    ) or (
      PIPE
      and expr[2][
        {as_call_head}
        and {no_strict_or_ext}
        and count(expr) = 2 + count(expr[PLACEHOLDER])
      ]
    ) or (
      SPECIAL[text() = '%>%' or text() = '%!>%']
      and expr[2][
        {as_call_head}
        and {no_strict_or_ext}
        and count(expr) = 2 + number(boolean(expr[SYMBOL[text() = '.']]))
      ]
    )
  ")

  # Match either a direct as() call or a single-statement brace block `{ as(x, cl) }`
  is_as_expr <- glue("
    ({is_as_call})
    or (
      OP-LEFT-BRACE
      and count(*[not(self::OP-LEFT-BRACE or self::OP-RIGHT-BRACE or self::COMMENT or self::OP-SEMICOLON)]) = 1
      and expr[{is_as_call}]
    )
  ")

  # Only |> and %>% evaluate LHS lazily inside try() / tryCatch()
  is_as_arg <- glue("
    ({is_as_expr})
    or (
      PLACEHOLDER
      and parent::expr[preceding-sibling::PIPE and preceding-sibling::expr[1][{is_as_expr}]]
    ) or (
      SYMBOL[text() = '.']
      and parent::expr[preceding-sibling::SPECIAL[text() = '%>%'] and preceding-sibling::expr[1][{is_as_expr}]]
    )
  ")

  has_piped_lhs <- glue("
    (preceding-sibling::PIPE and not(expr/PLACEHOLDER))
    or (preceding-sibling::SPECIAL[{forward_pipes}] and not(expr/SYMBOL[text() = '.']))
  ")

  xpath <- glue("
  parent::expr[
    expr[1][not(OP-DOLLAR or OP-AT) and not(SYMBOL_PACKAGE[text() != 'base'])]
    and (
      not(expr[1]/SYMBOL_FUNCTION_CALL[contains(text(), 'tryCatch')])
      or SYMBOL_SUB[{error_handlers}]
    )
    and (
      expr[
        preceding-sibling::*[not(self::COMMENT)][1][self::EQ_SUB]
          /preceding-sibling::*[not(self::COMMENT)][1][self::SYMBOL_SUB[text() = 'expr']]
        and ({is_as_arg})
      ]
      or (
        not(SYMBOL_SUB[text() = 'expr'])
        and (
          (
            not({has_piped_lhs})
            and expr[{not_kwarg_cond}][2][{is_as_arg}]
          ) or (
            ({has_piped_lhs})
            and (preceding-sibling::PIPE or preceding-sibling::SPECIAL[text() = '%>%'])
            and preceding-sibling::expr[1][{is_as_expr}]
          )
        )
      )
    )
  ]
  ")

  Linter(linter_level = "expression", function(source_expression) {
    xml_calls <- source_expression$xml_find_function_calls(c("try", "tryCatch"))
    if (length(xml_calls) == 0L) {
      return(list())
    }
    bad_expr <- xml_find_all_(xml_calls, xpath)
    if (length(bad_expr) == 0L) {
      return(list())
    }

    matched_function <- get_r_string(bad_expr, "expr[1]/SYMBOL_FUNCTION_CALL")
    observed <- ifelse(matched_function == "try", "try(as(x, cl))", "tryCatch(as(x, cl), ...)")
    lint_message <- sprintf("Use methods::canCoerce(x, cl) instead of %s.", observed)

    xml_nodes_to_lints(bad_expr, source_expression, lint_message = lint_message, type = "warning")
  })
}
